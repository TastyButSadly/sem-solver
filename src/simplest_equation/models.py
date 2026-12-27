"""Typed requests.

Dataclasses validate individual engine requests and supply the base MCP
schema. The public search API expands flows and relations into requests.
"""

from __future__ import annotations

import dataclasses
from dataclasses import MISSING, dataclass, field
from typing import Any, ClassVar

from .errors import InvalidRequestError
from .latex_input import normalize_equation
from .safety import check_formula

DEFAULT_TIME_LIMIT = 300.0
STARTUP_MARGIN = 45.0

_TEXT_FIELDS = {"title", "content_path", "latex_mode", "domain", "input_format"}
_INPUT_FORMATS = ("auto", "wolfram", "latex")

_JSON_TYPES = {str: "string", bool: "boolean", int: "integer", float: "number"}

AUX_PRESETS = ("linear", "riccati", "riccati_full", "cubic", "cubic_full", "quartic", "quartic_full", "bernoulli")


def _f(default: Any, doc: str, kind: type | None = None, enum: tuple[str, ...] | None = None, required: bool = False):
    if kind is None:
        kind = type(default) if default is not None and type(default) in _JSON_TYPES else str
    meta = {"doc": doc, "kind": kind, "enum": enum}
    if required:
        return field(metadata=meta)
    return field(default=default, metadata=meta)


@dataclass(kw_only=True)
class _Request:
    """Base class: validation, payload and JSON Schema generation."""

    #: Name of the bridge action implemented by the Wolfram side.
    ACTION: ClassVar[str] = ""
    #: One-paragraph description shown to LLM agents.
    DESCRIPTION: ClassVar[str] = ""

    def __post_init__(self) -> None:
        for fld in dataclasses.fields(self):
            value = getattr(self, fld.name)
            kind = fld.metadata["kind"]
            enum = fld.metadata.get("enum")
            if value is None:
                continue
            if kind is float and isinstance(value, int) and not isinstance(value, bool):
                value = float(value)
                setattr(self, fld.name, value)
            if not isinstance(value, kind) or (kind is int and isinstance(value, bool)):
                raise InvalidRequestError(f"Field `{fld.name}` must be {_JSON_TYPES[kind]}, got {type(value).__name__}.")
            if enum and value not in enum:
                raise InvalidRequestError(f"Field `{fld.name}` must be one of {list(enum)}, got {value!r}.")
            if kind is str and fld.default is MISSING and not value.strip():
                raise InvalidRequestError(f"Field `{fld.name}` must not be empty.")
        if hasattr(self, "time_limit") and (self.time_limit is None or not 0 < self.time_limit < float("inf")):
            raise InvalidRequestError("time_limit must be a positive finite number of seconds per candidate.")
        # Normalize optional LaTeX equation input into unambiguous Wolfram InputForm,
        # then validate every formula field against the safety filter.
        if hasattr(self, "equation") and hasattr(self, "input_format"):
            eq_wl = normalize_equation(
                self.equation,
                input_format=self.input_format,
                target=getattr(self, "target", "u[z]"),
                is_pde=bool(getattr(self, "is_pde", False)),
            )
            self.equation = eq_wl
        for fld in dataclasses.fields(self):
            value = getattr(self, fld.name)
            if value is not None and fld.metadata["kind"] is str and fld.name not in _TEXT_FIELDS:
                check_formula(fld.name, value)

    # -- serialisation -------------------------------------------------------------
    def to_payload(self) -> dict[str, Any]:
        return {
            f.name: getattr(self, f.name)
            for f in dataclasses.fields(self)
            if getattr(self, f.name) is not None and f.name != "input_format"
        }

    @classmethod
    def from_dict(cls, data: dict[str, Any]) -> _Request:
        names = {f.name for f in dataclasses.fields(cls)}
        unknown = sorted(set(data) - names)
        if unknown:
            raise InvalidRequestError(f"Unknown field(s): {', '.join(unknown)}.", hint=f"Allowed: {', '.join(sorted(names))}.")
        missing = [f.name for f in dataclasses.fields(cls) if f.default is MISSING and f.name not in data]
        if missing:
            raise InvalidRequestError(f"Missing required field(s): {', '.join(missing)}.")
        return cls(**data)

    @classmethod
    def json_schema(cls) -> dict[str, Any]:
        props: dict[str, Any] = {}
        required: list[str] = []
        for fld in dataclasses.fields(cls):
            prop: dict[str, Any] = {"type": _JSON_TYPES[fld.metadata["kind"]], "description": fld.metadata["doc"]}
            if fld.metadata.get("enum"):
                prop["enum"] = list(fld.metadata["enum"])
            if fld.default is MISSING:
                required.append(fld.name)
            elif fld.default is not None:
                prop["default"] = fld.default
            props[fld.name] = prop
        schema: dict[str, Any] = {"type": "object", "properties": props}
        if required:
            schema["required"] = required
        return schema

    @property
    def timeout(self) -> float:
        """Wall-clock budget for the subprocess (solver budget + start-up margin)."""
        budget = getattr(self, "time_limit", DEFAULT_TIME_LIMIT)
        return max(60.0, float(budget) + STARTUP_MARGIN)


@dataclass(kw_only=True)
class _EquationFields(_Request):
    equation: str = _f(None, 'Target ODE/PDE in Wolfram or LaTeX syntax, e.g. "u\'\'[z] - 2*u[z]^3 + 2*u[z] == 0" or '
                             '"u_t + a u u_x + c u_{xxx} = 0".', required=True)
    input_format: str = _f("auto", "Input syntax for `equation`: 'auto', 'wolfram', or 'latex'.", enum=_INPUT_FORMATS)
    target: str = _f("u[z]", 'Unknown function: "u[z]" for an ODE, "u[x,t]" for a PDE.')
    ode_target: str = _f("y[z]", "Name of the reduced ODE function when the equation is a PDE.")
    is_pde: bool = _f(False, "True for a PDE (also detected automatically when the target has two arguments).")
    variable: str = _f("z", "Independent variable of the ODE.")
    wave_substitution: str | None = _f(None, 'Traveling-wave coordinate, e.g. "x - c0*t" (PDE only; chosen automatically if omitted).')
    integrate: bool = _f(True, "Integrate exact total derivatives after the PDE reduction.")
    max_integrations: int = _f(2, "Maximum number of such integrations.")
    auxiliary_equation: str = _f(
        "riccati",
        "Simplest equation: a preset (" + ", ".join(AUX_PRESETS) + ") or any ODE in q[z], e.g. \"q'[z] == p0 + p1*q[z] + p2*q[z]^2\".",
    )
    auxiliary_target: str = _f("q[z]", "Auxiliary function (do not use x or t for PDEs).")
    bernoulli_degree: int = _f(3, "Exponent k for the 'bernoulli' preset: q' = a1*q + a2*q^k.")
    assumptions: str = _f("True", 'Assumptions on parameters, e.g. "a != 0 && b != 0".')
    domain: str = _f("complexes", "Search for complex or real solutions.", enum=("complexes", "reals"))


@dataclass(kw_only=True)
class SolveRequest(_EquationFields):
    ACTION: ClassVar[str] = "solve"
    DESCRIPTION: ClassVar[str] = (
        "Find exact solutions of a nonlinear ODE or PDE with Kudryashov's simplest-equation method. Handles "
        "symbolic parameters (returns the conditions on them), PDE traveling-wave reduction, automatic ansatz "
        "selection by pole balance, and LaTeX output. Every returned formula is re-checked by direct substitution."
    )
    ansatz: str = _f("auto", 'Relation u = F(q), e.g. "a0 + a1*q[z] + a2*q[z]^2", or "auto" (pole-balance synthesis).')
    coefficients: str = _f("", 'Comma-separated unknown coefficients of the ansatz, e.g. "a0, a1, a2" (not needed for "auto").')
    gauge_normalize: bool = _f(False, "Remove redundant shift/scale freedom of full-parameter auxiliary equations.")
    canonical: bool = _f(True, "Merge equivalent families into a canonical presentation.")
    time_limit: float = _f(DEFAULT_TIME_LIMIT, "Wolfram seconds per candidate, independent of the number of flows.", kind=float)
    include_logs: bool = _f(False, "Include solver steps and unresolved branches.")
    include_latex: bool = _f(True, "Include publication-ready LaTeX.")
    latex_mode: str = _f("both", "Which LaTeX parts to return.", enum=("content", "wrapper", "standalone", "both"))
    title: str = _f("Simplest Equation Method Solution", "Title used in the LaTeX output.")


@dataclass(kw_only=True)
class ExportLatexRequest(SolveRequest):
    ACTION: ClassVar[str] = "export_latex"
    DESCRIPTION: ClassVar[str] = (
        "Solve like `sem_solve` and return LaTeX strictly split into an embeddable body (for \\input{...}) "
        "and a standalone compilable document."
    )
    content_path: str = _f("solutions-content.tex", "File name referenced by the wrapper's \\input.")


@dataclass(kw_only=True)
class PoleBalanceRequest(_Request):
    ACTION: ClassVar[str] = "pole_balance"
    DESCRIPTION: ClassVar[str] = (
        "Leading-order (pole) analysis: dominant pole orders, leading-amplitude equations, Fuchs resonances and "
        "suggested ansatzes. Use it first when you do not know which ansatz or auxiliary equation to choose."
    )
    equation: str = _f(None, "Target ODE/PDE in Wolfram or LaTeX syntax.", required=True)
    input_format: str = _f("auto", "Input syntax for `equation`: 'auto', 'wolfram', or 'latex'.", enum=_INPUT_FORMATS)
    target: str = _f("u[z]", 'Unknown function, e.g. "u[z]" or "u[x,t]".')
    ode_target: str = _f("y[z]", "Reduced ODE function name for PDEs.")
    is_pde: bool = _f(False, "True for a PDE.")
    variable: str = _f("z", "Independent variable of the ODE.")
    wave_substitution: str | None = _f(None, "Traveling-wave coordinate (PDE only).")
    integrate: bool = _f(True, "Integrate exact total derivatives after PDE reduction.")
    auxiliary_equation: str = _f("riccati", "Simplest-equation preset or custom ODE in q[z].")
    auxiliary_target: str = _f("q[z]", "Auxiliary function.")
    assumptions: str = _f("True", "Assumptions on parameters.")


@dataclass(kw_only=True)
class VerifyRequest(_Request):
    ACTION: ClassVar[str] = "verify_solution"
    DESCRIPTION: ClassVar[str] = (
        "Independently verify a candidate formula: substitute it into the target equation and the auxiliary "
        "equation and simplify the residual."
    )
    equation: str = _f(None, "Target ODE in Wolfram syntax.", required=True)
    ansatz: str = _f(None, 'Relation u = F(q), e.g. "a0 + a1*q[z]".', required=True)
    coefficients: str = _f(None, 'Comma-separated ansatz coefficients, e.g. "a0, a1".', required=True)
    auxiliary_formula: str = _f(None, 'Explicit candidate for the auxiliary function, e.g. "Tanh[z]".', required=True)
    target: str = _f("u[z]", "Unknown function.")
    variable: str = _f("z", "Independent variable.")
    auxiliary_equation: str = _f("riccati", "Preset or custom ODE in q[z] that the candidate must satisfy.")
    auxiliary_target: str = _f("q[z]", "Auxiliary function.")
    conditions: str = _f("True", 'Conditions on coefficients/parameters, e.g. "a0 == 0 && a1 == 1".')
    assumptions: str = _f("True", "Assumptions on parameters.")
    domain: str = _f("complexes", "Real or complex domain.", enum=("complexes", "reals"))


REQUESTS: dict[str, type[_Request]] = {
    "sem_solve": SolveRequest,
    "sem_pole_balance": PoleBalanceRequest,
    "sem_verify_solution": VerifyRequest,
    "sem_export_latex": ExportLatexRequest,
}
