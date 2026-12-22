"""Typed result dataclasses (pure data; presentation lives in ``formatters.py``)."""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Any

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
    def ok(self) -> bool:
        return bool(self.data.get("ok", False))

    @property
    def error(self) -> str | None:
        return None if self.ok else str(self.data.get("error", "unknown error"))

    @property
    def status(self) -> str:
        return str(self.data.get("status", ""))

    @property
    def families(self) -> list[Family]:
        return [Family.from_json(f) for f in self.data.get("families", []) or []]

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

    def to_text(self) -> str:
        lines = [f"Scan for: {self.equation}", f"{'Auxiliary':14s} {'Status':18s} {'Families':>8s} {'Unresolved':>10s}"]
        lines.append("-" * 54)
        for preset, res in self.entries:
            status = res.status if res.ok else f"Error: {res.error}"
            fams = len(res.families) if res.ok else 0
            unres = int(res.data.get("unresolved_count", 0)) if res.ok else 0
            lines.append(f"{preset:14s} {status[:18]:18s} {fams:8d} {unres:10d}")
        return "\n".join(lines)

    def to_markdown(self) -> str:
        lines = [f"### Auxiliary Scan: `{self.equation}`", "", "| Auxiliary | Status | Families | Unresolved |", "| --- | --- | ---: | ---: |"]
        for preset, res in self.entries:
            status = f"`{res.status}`" if res.ok else f"Error: {res.error}"
            fams = len(res.families) if res.ok else 0
            unres = int(res.data.get("unresolved_count", 0)) if res.ok else 0
            lines.append(f"| `{preset}` | {status} | {fams} | {unres} |")
        return "\n".join(lines)

    def _repr_markdown_(self) -> str:
        return self.to_markdown()
