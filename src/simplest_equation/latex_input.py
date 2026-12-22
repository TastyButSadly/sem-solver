"""Unambiguous LaTeX-to-Wolfram input parser for scalar ODEs and PDEs.

Converts standard LaTeX differential equations into Wolfram ``InputForm`` so users can
type equations the way they write them in papers::

    u'' - 2 u^3 + 2 u = 0                        ->  u''[z] - 2*u[z]^3 + 2*u[z] == 0
    u_t + a u u_x + c u_{xxx} = 0                ->  D[u[x,t], t] + a*u[x,t]*D[u[x,t], x] + c*D[u[x,t], {x, 3}] == 0
    \\frac{d^2 u}{dz^2} - 2 u^3 + 2 u = 0        ->  Derivative[2][u][z] - 2*u[z]^3 + 2*u[z] == 0
    u^{(4)} + \\sigma u''' + u'' + a u u' = 0    ->  Derivative[4][u][z] + sigma*u'''[z] + u''[z] + a*u[z]*u'[z] == 0

No third-party dependencies. Intentionally rejects ambiguous or non-mathematical LaTeX
with :class:`InvalidRequestError` and an actionable hint instead of guessing silently.
"""

from __future__ import annotations

import re

from .errors import InvalidRequestError

_GREEK_MAP = {
    "alpha": "alpha", "beta": "beta", "gamma": "gamma", "delta": "delta",
    "epsilon": "epsilon", "varepsilon": "epsilon", "zeta": "zeta", "eta": "eta",
    "theta": "theta", "vartheta": "theta", "iota": "iota", "kappa": "kappa",
    "lambda": "lambda", "mu": "mu", "nu": "nu", "xi": "xi", "rho": "rho",
    "sigma": "sigma", "tau": "tau", "upsilon": "upsilon", "phi": "phi",
    "varphi": "phi", "chi": "chi", "psi": "psi", "omega": "omega",
    "Gamma": "Gamma", "Delta": "Delta", "Theta": "Theta", "Lambda": "Lambda",
    "Xi": "Xi", "Sigma": "Sigma", "Phi": "Phi", "Psi": "Psi", "Omega": "Omega",
    "pi": "Pi",
}

_FUNC_MAP = {
    "tanh": "Tanh", "coth": "Coth", "sech": "Sech", "csch": "Csch",
    "sinh": "Sinh", "cosh": "Cosh", "tan": "Tan", "cot": "Cot",
    "sin": "Sin", "cos": "Cos", "exp": "Exp", "ln": "Log", "log": "Log",
}


def looks_like_latex(text: str) -> bool:
    """Heuristic check for ``input_format='auto'``."""
    stripped = text.strip()
    if any(tok in stripped for tok in ("\\frac", "\\partial", "\\neq", "\\ne ", "\\cdot", "\\left", "\\right", "\\operatorname", "\\wp")):
        return True
    if any(f"\\{g}" in stripped for g in _GREEK_MAP):
        return True
    # Single '=' (not '==', '!=', '<=', '>=') strongly indicates LaTeX/math input.
    if re.search(r"(?<![=!<>])=(?!=)", stripped):
        return True
    return False


def _replace_frac(expr: str) -> str:
    """Convert ``\\frac{A}{B}`` (including nested braces) to ``((A)/(B))`` or derivatives."""
    while "\\frac" in expr:
        idx = expr.find("\\frac")
        pos = idx + 5
        args: list[str] = []
        for _ in range(2):
            while pos < len(expr) and expr[pos].isspace():
                pos += 1
            if pos >= len(expr) or expr[pos] != "{":
                raise InvalidRequestError(
                    f"Malformed \\frac near: {expr[idx:idx + 20]!r}",
                    hint="Use braces around both numerator and denominator: \\frac{a}{b}.",
                )
            depth = 0
            start = pos + 1
            while pos < len(expr):
                if expr[pos] == "{":
                    depth += 1
                elif expr[pos] == "}":
                    depth -= 1
                    if depth == 0:
                        args.append(expr[start:pos])
                        pos += 1
                        break
                pos += 1
            else:
                raise InvalidRequestError(
                    "Unclosed brace in \\frac{...}{...}.",
                    hint="Check that every '{' has a matching '}'.",
                )
        num, den = args[0].strip(), args[1].strip()
        # Leibniz ODE derivative: \frac{d^n u}{dz^n} or \frac{du}{dz}
        m_ode = re.fullmatch(r"d(?:\^\{?(\d+)\}?)?\s*([A-Za-z])\s*", num)
        m_ode_d = re.fullmatch(r"d([A-Za-z])(?:\^\{?(\d+)\}?)?", den)
        if m_ode and m_ode_d:
            ord_n = m_ode.group(1) or m_ode_d.group(2) or "1"
            fn, var = m_ode.group(2), m_ode_d.group(1)
            replacement = f"Derivative[{ord_n}][{fn}][{var}]"
        else:
            # Leibniz PDE derivative: \frac{\partial^n u}{\partial x^n} or \frac{\partial u}{\partial t}
            m_pde = re.fullmatch(r"\\partial(?:\^\{?(\d+)\}?)?\s*([A-Za-z])\s*", num)
            m_pde_d = re.fullmatch(r"\\partial\s*([A-Za-z])(?:\^\{?(\d+)\}?)?", den)
            if m_pde and m_pde_d:
                ord_n = m_pde.group(1) or m_pde_d.group(2) or "1"
                fn, var = m_pde.group(2), m_pde_d.group(1)
                replacement = f"__PDERIV_{fn}_{var}_{ord_n}__"
            else:
                replacement = f"(({num})/({den}))"
        expr = expr[:idx] + replacement + expr[pos:]
    return expr


def _parse_target(target: str) -> tuple[str, list[str]]:
    """Extract function head and argument list from Wolfram target string like ``u[z]`` or ``u[x,t]``."""
    m = re.fullmatch(r"\s*([A-Za-z][A-Za-z0-9]*)\s*\[([^\]]+)\]\s*", target)
    if not m:
        return "u", ["z"]
    return m.group(1), [v.strip() for v in m.group(2).split(",") if v.strip()]


def latex_to_wolfram(latex: str, target: str = "u[z]", is_pde: bool = False) -> str:
    """Convert a LaTeX ODE/PDE equation or expression into Wolfram ``InputForm``.

    Parameters
    ----------
    latex:
        Input string in LaTeX notation (may be wrapped in ``$...$`` or ``$$...$$``).
    target:
        Wolfram target expression such as ``"u[z]"`` or ``"u[x,t]"``.
    is_pde:
        Whether to treat the input as a PDE (also inferred if ``target`` has 2+ variables).
    """
    text = latex.strip()
    if not text:
        raise InvalidRequestError("LaTeX input must not be empty.")
    # Strip optional outer math delimiters.
    for delim in ("$$", "\\[", "\\]", "$"):
        if text.startswith(delim) and text.endswith(delim) and len(text) >= 2 * len(delim):
            text = text[len(delim) : -len(delim)].strip()
    text = text.strip().rstrip(".,;")

    fn, vars_ = _parse_target(target)
    pde_mode = is_pde or len(vars_) >= 2
    if pde_mode and len(vars_) == 1:
        vars_ = ["x", "t"]
    target_wl = f"{fn}[{','.join(vars_)}]"

    # Normalize formatting commands and operators.
    text = re.sub(r"\\(?:left|right|displaystyle|quad|qquad|,|;|!|:)", " ", text)
    text = text.replace("\\cdot", "*").replace("\\times", "*")
    text = text.replace("\\neq", "!=").replace("\\ne ", "!= ").replace("\\land", "&&")
    text = re.sub(r"\\operatorname\{([A-Za-z]+)\}", r"\\\1", text)
    # Remove explicit spaces around scripts and handle single '=' -> '=='.
    text = re.sub(r"(?<![=!<>])=(?!=)", "==", text)

    # Convert \frac{...}{...} (including Leibniz derivatives).
    text = _replace_frac(text)

    # Restore PDE partial derivatives with full target variable list.
    def _restore_pde_deriv(m: re.Match[str]) -> str:
        dfn, dvar, dord = m.group(1), m.group(2), int(m.group(3))
        if dfn == fn:
            return f"D[{target_wl}, {{{dvar}, {dord}}}]" if dord > 1 else f"D[{target_wl}, {dvar}]"
        return f"D[{dfn}[{','.join(vars_)}], {{{dvar}, {dord}}}]" if dord > 1 else f"D[{dfn}[{','.join(vars_)}], {dvar}]"

    text = re.sub(r"__PDERIV_([A-Za-z])_([A-Za-z])_(\d+)__", _restore_pde_deriv, text)

    # Convert higher-order Lagrange notation: u^{(n)} or u^{(n)}(z) -> Derivative[n][u][z]
    var0 = vars_[0]
    text = re.sub(
        rf"\b{re.escape(fn)}\s*\^\s*\{{\s*\(\s*(\d+)\s*\)\s*\}}(?:\s*\([^)]*\))?",
        lambda m: f"Derivative[{m.group(1)}][{fn}][{var0}]",
        text,
    )

    # Convert prime notation: u'''(z) or u''' -> Derivative[3][u][z]
    text = re.sub(
        rf"\b{re.escape(fn)}\s*('+)(?:\s*\([^)]*\))?",
        lambda m: f"Derivative[{len(m.group(1))}][{fn}][{var0}]",
        text,
    )

    # Convert PDE subscript derivatives: u_{xxx}, u_t, u_{xt}
    if pde_mode:
        allowed = "".join(vars_)

        def _sub_deriv(m: re.Match[str]) -> str:
            sub = m.group(1)
            if not sub or any(ch not in allowed for ch in sub):
                return m.group(0)
            specs = []
            for v in vars_:
                cnt = sub.count(v)
                if cnt == 1:
                    specs.append(v)
                elif cnt > 1:
                    specs.append(f"{{{v}, {cnt}}}")
            return f"D[{target_wl}, {', '.join(specs)}]"

        text = re.sub(rf"\b{re.escape(fn)}_\{{\s*([A-Za-z]+)\s*\}}(?:\s*\([^)]*\))?", _sub_deriv, text)
        text = re.sub(rf"\b{re.escape(fn)}_([{allowed}])(?![A-Za-z0-9])(?:\s*\([^)]*\))?", _sub_deriv, text)

    # Convert \sqrt{...} -> Sqrt[...], known functions \tanh(...) -> Tanh[...]
    text = re.sub(r"\\sqrt\{([^{}]+)\}", r"Sqrt[\1]", text)
    for lx_fn, wl_fn in _FUNC_MAP.items():
        text = re.sub(rf"\\{lx_fn}\s*\(([^()]+)\)", rf"{wl_fn}[\1]", text)
        text = re.sub(rf"\\{lx_fn}\s+([A-Za-z0-9_]+)", rf"{wl_fn}[\1]", text)

    # Convert Greek commands \alpha -> alpha, etc.
    for lx_g, wl_g in sorted(_GREEK_MAP.items(), key=lambda kv: -len(kv[0])):
        text = re.sub(rf"\\{lx_g}(?![A-Za-z])", wl_g, text)

    # Remove remaining simple braces around subscripts like C_0 or C_{1} -> C0, C1
    text = re.sub(r"([A-Za-z])_\{(\d+)\}", r"\1\2", text)
    text = re.sub(r"([A-Za-z])_(\d+)", r"\1\2", text)
    # Braces in exponents: ^{3} -> ^(3) or ^3
    text = re.sub(r"\^\{\s*(-?\d+)\s*\}", r"^\1", text)
    text = re.sub(r"\^\{([^{}]+)\}", r"^(\1)", text)

    # Reject unknown backslash commands loudly rather than passing garbage to Wolfram.
    leftover = re.search(r"\\[A-Za-z]+", text)
    if leftover:
        raise InvalidRequestError(
            f"Unsupported LaTeX command `{leftover.group(0)}`.",
            hint="Supported: \\frac, \\partial, \\sqrt, Greek letters, \\tanh/\\sech/\\sin/\\cos/\\exp/\\ln, \\neq, primes, u_{xxx}. Or switch input format to Wolfram.",
        )

    # Replace standalone target function u or u(z) / u(x,t) with u[z] / u[x,t].
    # Protect already-built Derivative[...][u][...], D[u[...], ...], and function names.
    protected: list[str] = []

    def _protect(m: re.Match[str]) -> str:
        protected.append(m.group(0))
        return f"__SEMPROT_{len(protected) - 1}__"

    text = re.sub(r"Derivative\[\d+\]\[[A-Za-z]+\]\[[A-Za-z]+\]", _protect, text)
    text = re.sub(r"D\[[A-Za-z]+\[[^\]]+\],[^\]]+(?:\{[^}]+\}[^\]]*)?\]", _protect, text)
    text = re.sub(r"\b(?:Tanh|Coth|Sech|Csch|Sinh|Cosh|Tan|Cot|Sin|Cos|Exp|Log|Sqrt|WeierstrassP|WeierstrassPPrime)\b", _protect, text)
    text = re.sub(rf"\b{re.escape(fn)}\s*\([^)]*\)", target_wl, text)
    text = re.sub(rf"\b{re.escape(fn)}(?![A-Za-z0-9_\[])", target_wl, text)
    for i, tok in enumerate(protected):
        text = text.replace(f"__SEMPROT_{i}__", tok)

    # Clean redundant whitespace and insert explicit '*' for common implicit multiplication:
    #   2 u[z] -> 2*u[z],  a u[x,t] -> a*u[x,t],  ) ( -> )*(
    text = re.sub(r"\s+", " ", text).strip()
    text = re.sub(r"(\d)\s+([A-Za-z])", r"\1*\2", text)
    text = re.sub(r"(\])\s+([A-Za-z0-9(\[])", r"\1*\2", text)
    text = re.sub(r"(\))\s+(\()", r"\1*\2", text)
    text = re.sub(r"\b([A-Za-z][A-Za-z0-9]*)\s+([A-Za-z][A-Za-z0-9]*\[)", r"\1*\2", text)
    # Handle single-letter parameter product before another identifier: `a b` -> `a*b`.
    text = re.sub(r"\b([a-zA-Z])\s+(?=[a-zA-Z]\b)", r"\1*", text)
    # Remove any spaces right before `^`.
    text = re.sub(r"\s*\^\s*", "^", text)
    # Clean stray `*` before keywords/operators if any.
    text = re.sub(r"\*\s*(==|!=|\+|-|\)|,|$)", r" \1", text)
    return text.strip()


def normalize_equation(text: str, input_format: str = "auto", target: str = "u[z]", is_pde: bool = False) -> str:
    """Return Wolfram ``InputForm`` for ``text`` according to ``input_format``."""
    fmt = (input_format or "auto").lower()
    if fmt == "wolfram":
        return text
    if fmt == "latex":
        return latex_to_wolfram(text, target=target, is_pde=is_pde)
    if fmt == "auto":
        return latex_to_wolfram(text, target=target, is_pde=is_pde) if looks_like_latex(text) else text
    raise InvalidRequestError(f"Unknown input_format: {input_format!r}.", hint="Use 'auto', 'wolfram', or 'latex'.")
