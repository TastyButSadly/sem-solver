"""High-level facade: the one class most users need."""

from __future__ import annotations

from collections.abc import Iterable
from contextlib import closing
from pathlib import Path
from typing import Any

from .aggregate import aggregate
from .batch import DEFAULT_FLOWS, BatchSearch, presentation_sign_pairs
from .checkpoint import Checkpoint
from .engine import Engine, WolframEngine
from .errors import InvalidRequestError
from .models import PoleBalanceRequest, SolveRequest, VerifyRequest, _Request
from .results import Result, ScanSummary
from .worker import SearchWorker


class Solver:
    """Solve, analyse and verify nonlinear differential equations.

    Parameters
    ----------
    engine:
        Anything implementing :class:`~simplest_equation.engine.Engine`. Defaults to the
        locally installed Wolfram Engine, discovered lazily on the first call.
    """

    def __init__(self, engine: Engine | None = None) -> None:
        self._engine: Engine = engine or WolframEngine()

    def _execute(self, request: _Request) -> Result:
        data = self._engine.run(request.ACTION, request.to_payload(), request.timeout)
        return Result(action=request.ACTION, data=data)

    def solve(
        self,
        equation: str,
        *,
        auxiliaries: Iterable[str] | None = None,
        relations: str | Iterable[tuple[str, str]] | None = None,
        checkpoint: str | Path | None = None,
        progress=None,
        detect_log_derivative: bool = True,
        **options: Any,
    ) -> Result:
        """Plan all bases for each flow, or use explicit (formula, coefficients) pairs.

        Each time_limit applies to one candidate. A checkpoint saves completed
        attempts for resume(). Inspect runs for the exact requests and diagnostics.
        """
        if auxiliaries is not None and "auxiliary_equation" in options:
            raise InvalidRequestError("Use auxiliaries and auxiliary_equation separately.")
        if relations is not None and {"ansatz", "coefficients"} & options.keys():
            raise InvalidRequestError("Use relations and ansatz/coefficients separately.")
        if auxiliaries is None:
            auxiliaries = options.pop("auxiliary_equation", DEFAULT_FLOWS)
        ansatz = options.pop("ansatz", "auto")
        coeffs = options.pop("coefficients", "")
        if ansatz != "auto":
            relations = [(ansatz, coeffs)]
        elif coeffs:
            raise InvalidRequestError("coefficients requires an explicit ansatz.")
        if not isinstance(auxiliaries, Iterable) or isinstance(auxiliaries, dict):
            raise InvalidRequestError("Expected auxiliary equations.")
        flows = [auxiliaries] if isinstance(auxiliaries, str) else list(auxiliaries)
        if relations is None:
            relations = "auto"
        elif not isinstance(relations, str):
            if not isinstance(relations, Iterable) or isinstance(relations, dict):
                raise InvalidRequestError("Expected (expression, coefficients) pairs.")
            relations = list(relations)
        if type(detect_log_derivative) is not bool:
            raise InvalidRequestError("detect_log_derivative must be a boolean.")
        request = dict(equation=equation, auxiliaries=flows, relations=relations, **options)
        if not detect_log_derivative:
            request["detect_log_derivative"] = False
        cache = Checkpoint(checkpoint, request) if checkpoint else None
        return aggregate(self._search(equation, flows, relations, options, cache, progress, detect_log_derivative), options)

    def resume(self, checkpoint: str | Path) -> Result:
        """Restore completed candidates and retry missing, failed or unresolved ones."""
        return self.solve(**Checkpoint.read(checkpoint)["request"], checkpoint=checkpoint)

    def replay(self, run: dict[str, Any], *, time_limit: float | None = None) -> Result:
        """Replay a recorded attempt with validation and an optional larger budget."""
        request = dict(run.get("request", {}))
        action = request.pop("action", None)
        index = request.pop("plan_index", None)
        batch_extra = {k: request.pop(k) for k in ("detect_log_derivative", "candidate_label") if k in request}
        if action not in {"scan_plan", "solve"} or (index is not None and (type(index) is not int or index < 1)):
            raise InvalidRequestError("Expected a recorded search run.")
        if time_limit is not None:
            request["time_limit"] = time_limit
        request["input_format"] = "wolfram"
        model = SolveRequest.from_dict(request)
        extra = batch_extra if index is None else dict(batch_extra, plan_index=index)
        return BatchSearch(self._engine).execute(model, action, **extra)

    def _search(self, equation, flows, relations, options, cache=None, progress=None, detect_log_derivative=False) -> ScanSummary:
        if isinstance(self._engine, WolframEngine):
            with closing(SearchWorker(self._engine)) as worker:
                summary = BatchSearch(worker, cache, progress).run(
                    equation, flows, relations, options, detect_log_derivative)
                summary.sign_pairs = presentation_sign_pairs(worker, summary.entries)
                return summary
        return BatchSearch(self._engine, cache, progress).run(equation, flows, relations, options, detect_log_derivative)

    def export_latex(self, equation: str, **options: Any) -> Result:
        """Export the same search as solve(), including its joint alternatives."""
        content_path = options.pop("content_path", "solutions-content.tex")
        options["include_latex"] = True
        result = self.solve(equation, **options)
        if result.ok and options.get("latex_mode") == "wrapper":
            from .report import render_union

            render_union(result.data, dict(options, content_path=content_path))
        return result

    def pole_balance(self, equation: str, **options: Any) -> Result:
        """Pole-order / Fuchs-index analysis and ansatz suggestions."""
        return self._execute(PoleBalanceRequest(equation=equation, **options))

    def verify(self, equation: str, ansatz: str, coefficients: str, auxiliary_formula: str, **options: Any) -> Result:
        """Check a candidate formula against the equation by direct substitution."""
        return self._execute(
            VerifyRequest(
                equation=equation,
                ansatz=ansatz,
                coefficients=coefficients,
                auxiliary_formula=auxiliary_formula,
                **options,
            )
        )

    def scan(
        self,
        equation: str,
        auxiliaries: Iterable[str] = DEFAULT_FLOWS,
        *,
        relations: str | Iterable[tuple[str, str]] | None = None,
        **options: Any,
    ) -> ScanSummary:
        """Use relations="auto" for guarded search, or supply (expression, coefficients) pairs."""
        return self._search(equation, auxiliaries, "auto" if relations is None else relations, options)

    def log_derivative_reduction(self, equation: str, **options: Any) -> Result:
        """Find guarded linear equations for an auxiliary function q with u = q'/q."""
        request = PoleBalanceRequest(equation=equation, **options)
        action = "log_derivative_reduction"
        return Result(action, self._engine.run(action, request.to_payload(), request.timeout))

    def _display_worker(self):
        return SearchWorker(self._engine) if isinstance(self._engine, WolframEngine) else None

    def _preview_latex(self, equation: str, *, worker=None) -> dict:
        return (worker or self._engine).run("preview", {"equation": equation}, 15)

    def plot_sample(self, sources: list[dict], variable: str, domain: str = "complexes", *, worker=None) -> dict:
        """Sample recorded formulas after checking the original conditions."""
        return (worker or self._engine).run("plot_sample", {
            "sources": sources, "variable": variable, "domain": domain,
        }, 35)

    def call(self, tool: str, arguments: dict[str, Any], *, progress=None) -> Result:
        """Dispatch by MCP tool name (used by the MCP server and the web UI)."""
        from .models import REQUESTS

        if tool in {"sem_solve", "sem_export_latex"}:
            if "checkpoint" in arguments or not arguments.get("equation"):
                raise InvalidRequestError("Supply an equation. Checkpoints are local-only.")
            if tool == "sem_solve":
                if "progress" in arguments:
                    raise InvalidRequestError("Provide progress as a local callback.")
                return self.solve(**arguments, progress=progress)
            return self.export_latex(**arguments)
        cls = REQUESTS[tool]
        return self._execute(cls.from_dict(arguments))  # type: ignore[arg-type]
