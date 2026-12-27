"""Typed result dataclasses (pure data; presentation lives in ``formatters.py``)."""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Any

from .compact import preferred_solution_group_key
from .formatters import get_formatter


@dataclass(frozen=True)
class Family:
    """One verified family of solutions."""

    index: int
    formula: str
    conditions: str
    status: str
    method: str = ""
    domain_condition: str = "True"
    reality_condition: str = "True"
    integration_constants: tuple[str, ...] = ()
    formula_latex: str = ""
    conditions_latex: str = ""
    domain_condition_latex: str = ""
    reality_condition_latex: str = ""

    @classmethod
    def from_json(cls, d: dict[str, Any]) -> Family:
        return cls(
            index=int(d.get("index", 0)),
            formula=str(d.get("formula", "")),
            conditions=str(d.get("conditions", "True")),
            status=str(d.get("status", "")),
            method=str(d.get("method", "")),
            domain_condition=str(d.get("domain_condition", "True")),
            reality_condition=str(d.get("reality_condition", "True")),
            integration_constants=tuple(d.get("integration_constants", ()) or ()),
            formula_latex=str(d.get("formula_latex", "") or ""),
            conditions_latex=str(d.get("conditions_latex", "") or ""),
            domain_condition_latex=str(d.get("domain_condition_latex", "") or ""),
            reality_condition_latex=str(d.get("reality_condition_latex", "") or ""),
        )


@dataclass
class Result:
    """Outcome of a bridge action. ``data`` keeps the full raw JSON for advanced users."""

    action: str
    data: dict[str, Any] = field(default_factory=dict)

    @property
    def solution_groups(self) -> list[dict[str, Any]]:
        """Compact groups shared with the web view and report.

        Symbolic groups expose Wolfram expressions in `formulas`. Each
        entry of `guard_alternatives` is a conjunction of Wolfram conditions.
        If a signed display formula has different guard alternatives for
        each sign, `parameterized_formula` uses that sign and `variants`
        gives each original formula with its own conjunctions.
        """
        key = preferred_solution_group_key(self.data)
        return self.data[key] if key else []

    @property
    def normal_forms(self) -> list[dict[str, Any]]:
        """Guarded normal forms. Each source pair indexes a run and a family (1-based)."""
        return self.data.get("normal_forms", [])

    @property
    def ok(self) -> bool:
        return bool(self.data.get("ok", False))

    @property
    def error(self) -> str | None:
        return None if self.ok else str(self.data.get("error", "unknown error"))

    @property
    def status(self) -> str:
        return str(self.data.get("status", ""))

    @property
    def runs(self) -> list[dict[str, Any]]:
        """Ordered search attempts, including failed plans and timeouts."""
        return self.data.get("runs", [])

    @property
    def union(self) -> list[dict[str, Any]]:
        """Groups of identical formulas with joint alternatives and source indices."""
        if "union" in self.data:
            return self.data["union"]
        return ScanSummary("", [("", self)]).union

    @property
    def failures(self) -> list[str]:
        return self.data.get("failures", [])

    @property
    def families(self) -> list[Family]:
        return [Family.from_json(f) for f in self.data.get("families", []) or []]

    @property
    def verified_families(self) -> list[Family]:
        """Only residual checks with an established nonempty local domain."""
        return [family for family in self.families if family.status == "Verified"]

    def summary(self) -> str:
        """Short report suitable for large searches."""
        if not self.ok:
            return f"Failed: {self.error}"
        return (
            f"{self.status}: {len(self.families)} families, {len(self.verified_families)} verified, "
            f"{self.data.get('unresolved_count', 0)} unresolved branches, {len(self.failures)} failed attempts"
        )

    @property
    def latex_content(self) -> str | None:
        return self.data.get("latex_content")

    @property
    def latex_document(self) -> str | None:
        return self.data.get("latex_document")

    def render(self, fmt: str = "text") -> str:
        return get_formatter(fmt).format(self)

    def to_text(self) -> str:
        return self.render("text")

    def to_markdown(self) -> str:
        return self.render("markdown")

    def _repr_markdown_(self) -> str:
        """Automatic rich LaTeX rendering in Jupyter, VS Code notebooks, and IPython."""
        return self.to_markdown()


@dataclass
class ScanSummary:
    """Comparison table produced by :meth:`Solver.scan` across multiple auxiliary presets."""

    equation: str
    entries: list[tuple[str, Result]] = field(default_factory=list)

    log_reductions: list[dict[str, Any]] = field(default_factory=list)
    sign_pairs: list[dict[str, Any]] = field(default_factory=list)

    @property
    def union(self) -> list[dict[str, Any]]:
        """Disjoin joint guards only within identical formula, constants and verification status."""
        groups: dict[tuple[Any, ...], dict[str, Any]] = {}
        for run, (_, result) in enumerate(self.entries, 1):
            if not result.ok:
                continue
            for f in result.families:
                if not f.formula or f.formula == "Null":
                    continue
                key = (f.formula, f.integration_constants, f.status)
                row = groups.setdefault(key, {
                    "formula": f.formula, "constants": list(f.integration_constants),
                    "status": f.status, "alternatives": [],
                })
                guard = {"conditions": f.conditions, "domain": f.domain_condition, "reality": f.reality_condition}
                cases = row["alternatives"]
                case = next((item for item in cases if item["guard"] == guard), None)
                if case is None:
                    case = {"guard": guard, "sources": []}
                    cases.append(case)
                case["sources"].append([run, f.index])
        return list(groups.values())

    def _labels(self):
        for flow, result in self.entries:
            basis = result.data.get("plan", {}).get("basis")
            yield (f"{flow} {basis}" if basis else flow), result

    def to_text(self) -> str:
        lines = [f"Scan for: {self.equation}", f"{'Auxiliary':14s} {'Status':18s} {'Families':>8s} {'Unresolved':>10s}"]
        lines.append("-" * 54)
        for preset, res in self._labels():
            status = res.status if res.ok else f"Error: {res.error}"
            fams = len(res.families) if res.ok else 0
            unres = int(res.data.get("unresolved_count", 0)) if res.ok else 0
            lines.append(f"{preset:14s} {status[:18]:18s} {fams:8d} {unres:10d}")
        return "\n".join(lines)

    def to_markdown(self) -> str:
        lines = [f"### Auxiliary Scan: `{self.equation}`", "", "| Auxiliary | Status | Families | Unresolved |", "| --- | --- | ---: | ---: |"]
        for preset, res in self._labels():
            status = f"`{res.status}`" if res.ok else f"Error: {res.error}"
            fams = len(res.families) if res.ok else 0
            unres = int(res.data.get("unresolved_count", 0)) if res.ok else 0
            lines.append(f"| `{preset}` | {status} | {fams} | {unres} |")
        return "\n".join(lines)

    def _repr_markdown_(self) -> str:
        return self.to_markdown()
