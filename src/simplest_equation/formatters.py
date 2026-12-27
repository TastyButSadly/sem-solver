"""Decoupled output formatters using the Strategy + Factory pattern.

Adding a new presentation format (e.g. HTML, AsciiMath, Typst) means adding one class
and registering it in ``_FORMATTERS`` — ``Result`` itself stays a lean data object.
"""

from __future__ import annotations

import json
from typing import TYPE_CHECKING, Protocol

if TYPE_CHECKING:
    from .results import Result

#: Plain-English meaning of verification statuses (shown to both professors and students).
STATUS_LABELS: dict[str, str] = {
    "Verified": "Verified (residual = 0, non-empty domain certified)",
    "ResidualVerified": "Residual = 0 (domain non-emptiness not certified)",
    "Unresolved": "Unresolved (timed out or unsupported form)",
    "Rejected": "Rejected (nonzero residual)",
}

_PREAMBLE_NOTE = "% Requires \\usepackage{amsmath,amssymb} in your LaTeX preamble.\n"


def _status_note(status: str) -> str:
    return STATUS_LABELS.get(status, status)


class Formatter(Protocol):
    """Renders a :class:`Result` into a string."""

    def format(self, result: Result) -> str: ...


class TextFormatter:
    """Compact plain-text report suitable for terminals."""

    def format(self, result: Result) -> str:
        d = result.data
        if not result.ok:
            return f"Error: {result.error}"
        lines: list[str] = []
        if result.action == "pole_balance":
            lines.append(f"Reduced ODE: {d.get('reduced_ode', '')}")
            for b in d.get("pole_balance", []):
                lines.append(f"  pole order {b.get('order')}: {b.get('leading_equation')}   Fuchs: {b.get('fuchs_indices')}")
            for a in d.get("suggested_ansatzes", []):
                lines.append(
                    f"  suggested ansatz (pole {a.get('pole_order')}): {a.get('relation')}   "
                    f"coefficients: {', '.join(a.get('coefficients', []))}"
                )
            return "\n".join(lines)
        if result.action == "verify_solution":
            lines.append(f"Verification: {_status_note(str(d.get('status', '')))}")
            lines.append(f"Checks:       {d.get('checks')}")
            lines.append(f"Formula:      u = {d.get('formula')}")
            lines.append(f"Conditions:   {d.get('conditions')}")
            return "\n".join(lines)

        lines.append(f"Equation:   {d.get('reduced_ode', '')}")
        if result.runs:
            lines.append(f"Search: {len(result.runs)} attempts, {len(result.failures)} failed")
            lines.extend(f"  Failed: {error}" for error in result.failures)
        else:
            lines.append(f"Auxiliary:  {d.get('auxiliary_equation', '')}")
            lines.append(f"Ansatz:     {d.get('ansatz', '')}")
        lines.append(
            f"Status: {result.status}   coverage: {d.get('coverage', '')}   "
            f"unresolved: {d.get('unresolved_count', 0)}"
        )
        lines.append("Search covers only the attempted bases. Completeness is not guaranteed.")
        fams = result.families
        lines.append(f"{len(fams)} solution family(ies):")
        for fam in fams:
            lines.append(f"\n[{fam.index}] {_status_note(fam.status)}")
            lines.append(f"      u = {fam.formula}")
            if fam.conditions not in ("True", ""):
                lines.append(f"      when: {fam.conditions}")
            if fam.domain_condition not in ("True", ""):
                lines.append(f"      domain: {fam.domain_condition}")
            if fam.reality_condition not in ("True", ""):
                lines.append(f"      reality: {fam.reality_condition}")
            if fam.integration_constants:
                lines.append(f"      free constants: {', '.join(fam.integration_constants)}")
                if any(c in ("z0", "C[1]") for c in fam.integration_constants):
                    lines.append("      note: autonomous ODE admits arbitrary translation z -> z - z0")
        return "\n".join(lines)


class MarkdownFormatter:
    """Markdown with LaTeX math blocks (Jupyter, VS Code, Obsidian, LLM chats)."""

    def format(self, result: Result) -> str:
        d = result.data
        if not result.ok:
            return f"**Error:** {result.error}"
        lines: list[str] = []
        if result.action == "pole_balance":
            eq_tex = d.get("reduced_ode_latex") or f"\\mathrm{{{d.get('reduced_ode', '')}}}"
            lines += ["### Pole Balance", "", f"$$\n{eq_tex}\n$$", ""]
            for b in d.get("pole_balance", []):
                lines.append(f"- Pole order **{b.get('order')}**: `{b.get('leading_equation')}` (Fuchs indices: `{b.get('fuchs_indices')}`)")
            if d.get("suggested_ansatzes"):
                lines += ["", "**Suggested ansatzes:**"]
                for a in d.get("suggested_ansatzes", []):
                    lines.append(f"- (order {a.get('pole_order')}) `{a.get('relation')}` — coefficients: `{', '.join(a.get('coefficients', []))}`")
            return "\n".join(lines)
        if result.action == "verify_solution":
            f_tex = d.get("formula_latex") or d.get("formula", "")
            c_tex = d.get("conditions_latex") or d.get("conditions", "")
            lines += [f"### Verification: {_status_note(str(d.get('status', '')))}", "", f"Checks: `{d.get('checks')}`", "", f"$$\nu(z) = {f_tex}\n$$"]
            if c_tex and c_tex != "True":
                lines += ["", f"Conditions: ${c_tex}$"]
            return "\n".join(lines)

        lines.append("### Simplest Equation Method Result\n")
        if d.get("reduced_ode_latex"):
            lines.append(f"**Equation:**\n$$\n{d['reduced_ode_latex']}\n$$")
        else:
            lines.append(f"**Equation:** `{d.get('reduced_ode', '')}`")
        if result.runs:
            lines.append(f"**Search:** {len(result.runs)} attempts, {len(result.failures)} failed")
            lines.extend(f"- Failed: `{error}`" for error in result.failures)
        if d.get("auxiliary_equation_latex"):
            lines.append(f"**Auxiliary equation:** ${d['auxiliary_equation_latex']}$")
        if d.get("ansatz_latex"):
            lines.append(f"**Ansatz:** $u = {d['ansatz_latex']}$")
        lines.append(
            f"\n**Status:** `{result.status}` · **Coverage:** `{d.get('coverage', '')}` · "
            f"**Unresolved:** `{d.get('unresolved_count', 0)}`  \n"
            f"*Note: only the attempted bases were searched. Completeness is not guaranteed.*\n"
        )
        for fam in result.families:
            f_tex = fam.formula_latex or fam.formula
            lines.append(f"#### Family {fam.index} — {_status_note(fam.status)}\n")
            lines.append(f"$$\nu(z) = {f_tex}\n$$")
            if fam.conditions_latex:
                lines.append(f"- **Conditions:** ${fam.conditions_latex}$")
            elif fam.conditions not in ("True", ""):
                lines.append(f"- **Conditions:** `{fam.conditions}`")
            if fam.domain_condition_latex:
                lines.append(f"- **Domain:** ${fam.domain_condition_latex}$")
            elif fam.domain_condition not in ("True", ""):
                lines.append(f"- **Domain:** `{fam.domain_condition}`")
            if fam.reality_condition not in ("True", ""):
                lines.append(f"- **Reality:** `{fam.reality_condition}`")
            if fam.integration_constants:
                lines.append(f"- **Free constants:** `{', '.join(fam.integration_constants)}`")
            lines.append("")
        return "\n".join(lines).rstrip()


class LatexFormatter:
    """Embeddable LaTeX body fragment ready for Overleaf ``\\input{...}``."""

    def format(self, result: Result) -> str:
        body = result.latex_content or result.latex_document
        if body:
            return body if "\\documentclass" in body else _PREAMBLE_NOTE + body
        return _PREAMBLE_NOTE + get_formatter("markdown").format(result)


class JsonFormatter:
    """Structured JSON output."""

    def format(self, result: Result) -> str:
        return json.dumps(result.data, ensure_ascii=False, indent=2)


_FORMATTERS: dict[str, type[Formatter]] = {
    "text": TextFormatter,
    "markdown": MarkdownFormatter,
    "latex": LatexFormatter,
    "json": JsonFormatter,
}


def available_formats() -> tuple[str, ...]:
    return tuple(_FORMATTERS)


def get_formatter(name: str) -> Formatter:
    """Factory returning a :class:`Formatter` instance by name."""
    cls = _FORMATTERS.get(name.lower())
    if cls is None:
        raise ValueError(f"Unknown format {name!r}. Choose one of: {', '.join(_FORMATTERS)}.")
    return cls()
