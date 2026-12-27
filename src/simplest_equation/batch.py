"""Validated candidate planning with restartable execution."""

from __future__ import annotations

import logging
from collections.abc import Callable, Iterable
from dataclasses import dataclass
from time import perf_counter
from typing import Any

from .checkpoint import Checkpoint
from .engine import Engine
from .errors import InvalidRequestError, SemError
from .models import SolveRequest
from .results import Result, ScanSummary

logger = logging.getLogger(__name__)
DEFAULT_FLOWS = ("riccati", "cubic", "quartic", "bernoulli", "linear")


def presentation_sign_pairs(engine: Engine, entries: Iterable[tuple[str, Result]]) -> list[dict]:
    formulas = dict.fromkeys(
        view["formula"]
        for _, result in entries
        for family in result.data.get("families", ())
        if (presentation := family.get("presentation"))
        for view in (presentation, presentation.get("projection"))
        if view and view.get("symbolic")
    )
    if len(formulas) < 2:
        return []
    try:
        result = engine.run("presentation_sign_pairs", {"formulas": list(formulas)}, 30)
    except SemError as exc:
        logger.warning("Could not compare signs symbolically: %s", exc)
        return []
    return result.get("pairs", [])


@dataclass(frozen=True)
class BatchSearch:
    engine: Engine
    cache: Checkpoint | None = None
    progress: Callable[[dict[str, Any]], None] | None = None

    def execute(self, request: SolveRequest, action: str, **extra: Any) -> Result:
        key = f"{request.auxiliary_equation!r}/{action}/{extra.get('plan_index')}/{request.ansatz!r}/{request.coefficients!r}"
        if extra.get("candidate_label") == "log_derivative":
            key += "/" + request.assumptions
        if extra.get("detect_log_derivative"):
            key += "/log_derivative"
        saved = self.cache.records.get(key) if self.cache else None
        if saved and saved.get("ok") and not saved.get("unresolved_count"):
            logger.info("Restored %s", key)
            return Result(action, dict(saved, restored=True))
        logger.info("%s %s %s", request.auxiliary_equation, action, extra.get("plan_index", request.ansatz))
        event = {"action": action, "flow": extra.get("candidate_label", request.auxiliary_equation),
                 "candidate": extra.get("plan_index")}
        if self.progress:
            self.progress(dict(event, phase="started"))
        started = perf_counter()
        try:
            data = self.engine.run(action, {**request.to_payload(), "batch": True, **extra}, request.timeout)
        except SemError as exc:
            data = {"ok": False, "error": str(exc), "exception": type(exc).__name__}
        logger.info("%s", data.get("error") or data.get("status", "planned"))
        data = dict(data)
        data["elapsed_seconds"] = round(perf_counter() - started, 2)
        if self.progress:
            formulas = list(dict.fromkeys(
                row["formula_latex"] for row in data.get("families", [])
                if row.get("formula_latex")
            ))[:8]
            self.progress(dict(event, phase="finished", seconds=data["elapsed_seconds"],
                               solutions=data.get("family_count", 0), ok=data["ok"],
                               formulas=formulas))
        data["request"] = dict(request.to_payload(), action=action, **extra)
        if self.cache:
            self.cache.store(key, data)
        return Result(action, data)

    def _planned(self, request: SolveRequest, summary: ScanSummary, detect: bool) -> Iterable[Result]:
        plan = self.execute(request, "scan_plan", **({"detect_log_derivative": True} if detect else {}))
        if detect:
            summary.log_reductions.extend(plan.data.get("log_reductions", []))
        if not plan.ok or plan.status == "NoBasis":
            yield plan
            return
        if not plan.data.get("plans"):
            yield Result("scan_plan", {"ok": False, "error": "Engine returned no plans. Check the installed kernel version."})
            return
        for index, row in enumerate(plan.data["plans"], 1):
            logger.info("Candidate %d/%d: %s under %s", index, len(plan.data["plans"]), row.get("basis"), row.get("guard"))
            result = self.execute(request, "solve", plan_index=index)
            result.data["plan"] = row
            if index == 1 and plan.data.get("reading"):
                result.data["reading"] = plan.data["reading"]
            yield result

    def run(
        self,
        equation: str,
        auxiliaries: Iterable[str],
        relations: str | Iterable[tuple[str, str]] | None,
        options: dict[str, Any],
        detect_log_derivative: bool = False,
    ) -> ScanSummary:
        if not isinstance(auxiliaries, Iterable) or isinstance(auxiliaries, dict):
            raise InvalidRequestError("Expected a sequence of auxiliary equations.")
        if relations is not None and (not isinstance(relations, Iterable) or isinstance(relations, dict)):
            raise InvalidRequestError("Expected a sequence of relation pairs.")
        if relations is None:
            relations = "auto"
        if isinstance(relations, str) and relations != "auto":
            raise InvalidRequestError('Expected "auto" or (expression, coefficients) pairs')
        if relations is not None and {"ansatz", "coefficients"} & options.keys():
            raise InvalidRequestError("Specify relations or ansatz/coefficients separately")
        manual = list(relations) if relations is not None and not isinstance(relations, str) else []
        if relations is not None and not isinstance(relations, str) and not manual:
            raise InvalidRequestError("Provide at least one relation")
        flows = [auxiliaries] if isinstance(auxiliaries, str) else list(auxiliaries)
        if not flows or not all(isinstance(flow, str) and flow.strip() for flow in flows):
            raise InvalidRequestError("Provide at least one non-empty auxiliary equation.")
        for pair in manual:
            if (
                not isinstance(pair, (tuple, list))
                or len(pair) != 2
                or not all(isinstance(x, str) for x in pair)
                or not pair[0].strip()
            ):
                raise InvalidRequestError('Each relation must be a pair, e.g. ("r+s*q[z]", "r,s").')
        # Repeated manual requests carry the same flow, expression, parameters,
        # domain and assumptions. Submit each exact pair once per flow.
        unique_manual = list(dict.fromkeys((expr.strip(), coeffs.strip()) for expr, coeffs in manual))
        summary = ScanSummary(equation)
        for index, flow in enumerate(dict.fromkeys(flow.strip() for flow in flows)):
            kwargs = dict(options, equation=equation, auxiliary_equation=flow)
            if relations == "auto":
                for result in self._planned(SolveRequest.from_dict(kwargs), summary, index == 0 and detect_log_derivative):
                    summary.entries.append((flow, result))
            else:
                for expr, coeffs in unique_manual:
                    request = SolveRequest.from_dict(dict(kwargs, ansatz=expr, coefficients=coeffs))
                    attempt = self.execute(request, "solve")
                    attempt.data.setdefault("ansatz", expr)
                    attempt.data["coefficients"] = coeffs
                    summary.entries.append((flow, attempt))
        if summary.log_reductions:
            self._run_reductions(summary, SolveRequest.from_dict(dict(options, equation=equation)))
        return summary

    def _run_reductions(self, summary: ScanSummary, original: SolveRequest) -> None:
        candidates = set()
        for row in summary.log_reductions:
            if row["candidate"] is None:
                continue
            key = row["candidate"], row["condition"], row["relation"]
            if key in candidates:
                continue
            candidates.add(key)
            request = SolveRequest.from_dict(dict(
                original.to_payload(), input_format="wolfram",
                auxiliary_equation=row["candidate"], ansatz=row["relation"], coefficients="",
                assumptions=f"({original.assumptions}) && ({row['condition']})",
            ))
            result = self.execute(request, "solve", candidate_label="log_derivative")
            result.data["origin"] = "log_derivative"
            result.data["scope"] = row["scope"]
            row["run"] = len(summary.entries) + 1
            summary.entries.append(("log_derivative", result))

