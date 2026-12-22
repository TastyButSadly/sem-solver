"""High-level facade: the one class most users need."""

from __future__ import annotations

from collections.abc import Iterable
from typing import Any

from .engine import Engine, WolframEngine
from .models import ExportLatexRequest, PoleBalanceRequest, SolveRequest, VerifyRequest, _Request
from .results import Result, ScanSummary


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

    # Each method accepts the same keyword arguments as the matching request dataclass.
    def solve(self, equation: str, **options: Any) -> Result:
        """Exact solutions of an ODE/PDE. See :class:`SolveRequest` for all options."""
        return self._execute(SolveRequest(equation=equation, **options))

    def export_latex(self, equation: str, **options: Any) -> Result:
        """Like :meth:`solve`, with LaTeX split into body and standalone document."""
        return self._execute(ExportLatexRequest(equation=equation, **options))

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
        auxiliaries: Iterable[str] = ("riccati", "cubic", "quartic", "bernoulli"),
        **options: Any,
    ) -> ScanSummary:
        """Run several auxiliary equation presets on the same ODE/PDE and collect a summary table."""
        entries: list[tuple[str, Result]] = []
        for preset in auxiliaries:
            res = self.solve(equation, auxiliary_equation=preset, **options)
            entries.append((preset, res))
        return ScanSummary(equation=equation, entries=entries)

    def call(self, tool: str, arguments: dict[str, Any]) -> Result:
        """Dispatch by MCP tool name (used by the MCP server and the web UI)."""
        from .models import REQUESTS

        cls = REQUESTS[tool]
        return self._execute(cls.from_dict(arguments))  # type: ignore[arg-type]
