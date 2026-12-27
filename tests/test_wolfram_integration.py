"""Integration tests against a real activated Wolfram Engine.

Automatically skipped if no Wolfram Engine is available on this machine.
"""

from __future__ import annotations

import pytest

from simplest_equation import Solver, locator

pytestmark = pytest.mark.wolfram


def _require_wolfram() -> None:
    if locator.locate() is None:
        pytest.skip("Wolfram Engine not found on this machine")


def test_real_pole_balance() -> None:
    _require_wolfram()
    res = Solver().pole_balance(
        "y''''[z] + sigma*y'''[z] + y''[z] - c0*y'[z] + a*y[z]*y'[z] == 0",
        target="y[z]",
        assumptions="a != 0",
    )
    assert res.ok, res.error
    assert any(b.get("order") == 3 for b in res.data.get("pole_balance", []))


def test_real_verify_phi4_tanh() -> None:
    _require_wolfram()
    res = Solver().verify(
        "u''[z] - 2*u[z]^3 + 2*u[z] == 0",
        ansatz="a0 + a1*q[z]",
        coefficients="a0, a1",
        auxiliary_formula="Tanh[z]",
        auxiliary_equation="q'[z] == 1 - q[z]^2",
        conditions="a0 == 0 && a1 == 1",
    )
    assert res.ok, res.error
    assert res.status in ("Verified", "ResidualVerified"), res.data


def test_real_solve_kdv_burgers_pde() -> None:
    _require_wolfram()
    res = Solver().solve(
        "D[u[x,t], t] + a*u[x,t]*D[u[x,t], x] + b*D[u[x,t], {x, 2}] + c*D[u[x,t], {x, 3}] == 0",
        target="u[x,t]",
        is_pde=True,
        auxiliary_equation="riccati_full",
        ansatz="auto",
        assumptions="a != 0 && b != 0 && c != 0",
        gauge_normalize=True,
        include_latex=True,
        time_limit=25,
    )
    assert res.ok, res.error
    assert len(res.families) > 0
    assert res.latex_content is not None and "\\documentclass" not in res.latex_content
    assert res.latex_document is not None and "\\documentclass" in res.latex_document
    assert res.families[0].formula_latex


def test_real_solve_duffing_bernoulli() -> None:
    _require_wolfram()
    res = Solver().solve(
        "u''[z] + alpha*u[z] + beta*u[z]^3 == 0",
        auxiliary_equation="bernoulli",
        bernoulli_degree=3,
        ansatz="a0 + a1*q[z]",
        coefficients="a0, a1",
        assumptions="alpha != 0 && beta != 0",
        time_limit=20,
    )
    assert res.ok, res.error
    assert len(res.families) > 0


def test_real_solve_kdv_weierstrass_cubic() -> None:
    _require_wolfram()
    res = Solver().solve(
        "u''[z] - c*u[z] + 3*u[z]^2 + A == 0",
        auxiliary_equation="cubic",
        ansatz="a0 + a1*q[z]",
        coefficients="a0, a1",
        time_limit=25,
    )
    assert res.ok, res.error
    assert len(res.families) > 0


def test_real_solve_sto_log_derivative() -> None:
    _require_wolfram()
    res = Solver().solve(
        "u''[z] + 3*u[z]*u'[z] + u[z]^3 - c*u[z] - A == 0",
        auxiliary_equation="q'''[z] == c*q'[z] + A*q[z]",
        ansatz="a*q'[z]/q[z]",
        coefficients="a",
        time_limit=20,
    )
    assert res.ok, res.error


def test_real_automatic_solve_no_poles():
    _require_wolfram()
    result = Solver().solve("u'[z] == a*u[z]", include_latex=False)
    assert result.ok, result.error
    assert not result.failures
    assert any(run["flow"] == "linear" and run["plan"]["orders"] for run in result.runs)
    assert any("z" in family.formula for family in result.families)
    assert len(result.union) == len(result.families)


def test_planned_preset_does_not_bind_ode_parameters():
    _require_wolfram()
    from simplest_equation import SolveRequest
    from simplest_equation.engine import WolframEngine

    request = SolveRequest(equation="u'[z] + a2*u[z]^2 == 0", auxiliary_equation="bernoulli")
    response = WolframEngine().run("scan_plan", request.to_payload(), request.timeout)
    assert response["ok"], response
    guards = " ".join(row["guard"] for row in response["plans"])
    assert "a2" in guards and "semAux" in guards

def test_real_sign_notation_uses_plus_minus_for_a_single_signed_term():
    _require_wolfram()
    from simplest_equation.engine import WolframEngine

    result = WolframEngine().run("presentation_sign_pairs", {
        "formulas": ["a-x", "a+x", "1/(b-x)", "1/(b+x)", "(a-x)/(b-y)", "(a+x)/(b+y)", "(p-x)/(q+y)", "(p+x)/(q-y)"],
    }, 30)
    assert result["ok"], result
    by_first = {row["first"]: row for row in result["pairs"]}
    direct = by_first["a-x"]
    assert direct["upper_sign"] == -1
    assert r"\pm" in direct["tex"] and r"\epsilon" not in direct["tex"]
    reciprocal = by_first["1/(b-x)"]
    assert reciprocal["upper_sign"] == -1
    assert r"\pm" in reciprocal["tex"] and r"\epsilon" not in reciprocal["tex"]
    correlated = by_first["(a-x)/(b-y)"]
    assert correlated["correlated_signs"] and correlated["tex"].count(r"\pm") == 2
    opposed = by_first["(p-x)/(q+y)"]
    assert opposed["correlated_signs"]
    assert r"\pm" in opposed["tex"] and r"\mp" in opposed["tex"]
