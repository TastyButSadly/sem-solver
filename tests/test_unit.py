"""Unit tests for simplest_equation (no Wolfram Engine required)."""

from __future__ import annotations

import io
import json
from typing import Any

import pytest

from simplest_equation import (
    EngineNotFoundError,
    InvalidRequestError,
    Result,
    Solver,
    SolveRequest,
    VerifyRequest,
    latex_to_wolfram,
    locator,
)
from simplest_equation.cli import main as cli_main
from simplest_equation.doctor import format_report, run_checks
from simplest_equation.formatters import available_formats, get_formatter
from simplest_equation.mcp_server import McpServer
from simplest_equation.safety import check_formula


class FakeEngine:
    """In-memory Engine implementation for testing without Wolfram."""

    def __init__(self, response: dict[str, Any] | None = None) -> None:
        self.calls: list[tuple[str, dict[str, Any], float]] = []
        self._response = response

    def run(self, action: str, payload: dict[str, Any], timeout: float = 90.0) -> dict[str, Any]:
        self.calls.append((action, payload, timeout))
        if self._response is not None:
            return self._response
        if action == "scan_plan":
            return {"ok": True, "plans": [{"basis": "{1,q[z]}"}]}
        if action == "pole_balance":
            return {
                "ok": True,
                "action": "pole_balance",
                "reduced_ode": "y''[z] - y[z]^2 == 0",
                "pole_balance": [{"order": 2, "leading_equation": "6 + a == 0", "fuchs_indices": "{-1, 6}"}],
                "suggested_ansatzes": [{"pole_order": 2, "relation": "a0 + a1*q[z] + a2*q[z]^2", "coefficients": ["a0", "a1", "a2"]}],
            }
        if action == "verify_solution":
            return {
                "ok": True,
                "action": "verify_solution",
                "status": "Verified",
                "checks": [True, True],
                "formula": "Tanh[z]",
                "conditions": "a0 == 0 && a1 == 1",
            }
        return {
            "ok": True,
            "action": action,
            "status": "SolutionsFound",
            "coverage": "CompleteForRegisteredAuxiliary",
            "reduced_ode": payload.get("equation", ""),
            "auxiliary_equation": "q'[z] == K - q[z]^2",
            "ansatz": "a0 + a1*q[z]",
            "unresolved_count": 0,
            "families": [
                {
                    "index": 1,
                    "formula": "Tanh[z]",
                    "formula_latex": "\\tanh\\!\\left(z\\right)",
                    "conditions": "a0 == 0 && a1 == 1",
                    "conditions_latex": "a_0 = 0,\\quad a_1 = 1",
                    "status": "Verified",
                    "domain_condition": "True",
                    "integration_constants": ["z0"],
                }
            ],
            "latex_content": "\\[u(z) = \\tanh(z)\\]",
            "latex_document": "\\documentclass{article}\\begin{document}\\[u(z) = \\tanh(z)\\]\\end{document}",
        }


def test_request_validation_and_schema() -> None:
    req = SolveRequest(equation="u''[z] - 2*u[z]^3 + 2*u[z] == 0")
    payload = req.to_payload()
    assert payload["equation"] == "u''[z] - 2*u[z]^3 + 2*u[z] == 0"
    assert payload["auxiliary_equation"] == "riccati"
    assert req.timeout >= 60.0

    schema = SolveRequest.json_schema()
    assert schema["type"] == "object"
    assert "equation" in schema["required"]
    assert "auxiliary_equation" in schema["properties"]

    with pytest.raises(InvalidRequestError):
        SolveRequest.from_dict({"equation": "u'[z] == 0", "no_such_field": 1})

    with pytest.raises(InvalidRequestError):
        SolveRequest.from_dict({})

    with pytest.raises(InvalidRequestError):
        SolveRequest(equation="   ")

    with pytest.raises(InvalidRequestError):
        SolveRequest(equation="u'[z] == 0", domain="quaternions")

    with pytest.raises(InvalidRequestError):
        VerifyRequest(equation="u'[z] == 0", ansatz="q[z]", coefficients="a0", auxiliary_formula="")


def test_safety_filter() -> None:
    check_formula("equation", "D[u[x,t], {x, 3}] + a*u[x,t]*D[u[x,t], x] == 0")
    check_formula("equation", "u''[z] - 2*u[z]^3 + 2*u[z] == 0")
    check_formula("auxiliary_formula", "Tanh[z] + WeierstrassP[z, g2, g3]")

    for bad in [
        "Run[\"whoami\"]",
        "DeleteFile[\"secret\"]",
        "Import[\"/etc/passwd\"]",
        "System`Run[\"id\"]",
        "u[z]; Print[1]",
        "Global`x",
        "ToExpression[\"1+1\"]",
    ]:
        with pytest.raises(InvalidRequestError):
            check_formula("equation", bad)


def test_solver_facade_and_result() -> None:
    engine = FakeEngine()
    solver = Solver(engine=engine)

    res = solver.solve("u''[z] - 2*u[z]^3 + 2*u[z] == 0", auxiliary_equation="riccati")
    assert res.ok
    assert res.status == "SolutionsFound"
    assert len(res.families) == 1
    assert res.families[0].formula == "Tanh[z]"
    assert res.latex_content is not None and "\\documentclass" not in res.latex_content
    assert res.latex_document is not None and "\\documentclass" in res.latex_document
    assert "Tanh[z]" in res.to_text()
    md = res.to_markdown()
    assert "$$" in md and "\\tanh" in md and "a_0 = 0" in md

    pb = solver.pole_balance("y''[z] - y[z]^2 == 0", target="y[z]")
    assert pb.ok and "pole order 2" in pb.to_text()

    ver = solver.verify("u''[z] - 2*u[z]^3 + 2*u[z] == 0", "a0 + a1*q[z]", "a0, a1", "Tanh[z]")
    assert ver.ok and "Verified" in ver.to_text()

    assert [c[0] for c in engine.calls] == ["scan_plan", "solve", "pole_balance", "verify_solution"]


def test_mcp_server_protocol() -> None:
    solver = Solver(engine=FakeEngine())
    server = McpServer(solver=solver)

    # Notification produces no reply
    assert server.handle({"jsonrpc": "2.0", "method": "notifications/initialized"}) is None

    init = server.handle({"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {}})
    assert init is not None
    assert init["result"]["serverInfo"]["name"] == "simplest-equation"
    assert "instructions" in init["result"]

    tools = server.handle({"jsonrpc": "2.0", "id": 2, "method": "tools/list"})
    assert tools is not None
    names = {t["name"] for t in tools["result"]["tools"]}
    assert {"sem_solve", "sem_pole_balance", "sem_verify_solution", "sem_export_latex", "sem_check_environment"} == names

    call = server.handle({
        "jsonrpc": "2.0",
        "id": 3,
        "method": "tools/call",
        "params": {"name": "sem_solve", "arguments": {"equation": "u''[z] - u[z] == 0"}},
    })
    assert call is not None and not call["result"]["isError"]
    body = json.loads(call["result"]["content"][0]["text"])
    assert body["ok"] is True

    # Safety filter surfaces as a clean tool error, not a crash
    bad = server.handle({
        "jsonrpc": "2.0",
        "id": 4,
        "method": "tools/call",
        "params": {"name": "sem_solve", "arguments": {"equation": "Run[\"ls\"]"}},
    })
    assert bad is not None and bad["result"]["isError"]
    bad_body = json.loads(bad["result"]["content"][0]["text"])
    assert bad_body["error_type"] == "InvalidRequestError"

    # Unknown tool & unknown method return JSON-RPC errors
    unk_tool = server.handle({"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "nope"}})
    assert unk_tool is not None and unk_tool["error"]["code"] == -32602
    unk_method = server.handle({"jsonrpc": "2.0", "id": 6, "method": "foo/bar"})
    assert unk_method is not None and unk_method["error"]["code"] == -32601

    # Stdio transport roundtrip including invalid JSON line
    stdin = io.StringIO("not json\n" + json.dumps({"jsonrpc": "2.0", "id": 7, "method": "ping"}) + "\n")
    stdout = io.StringIO()
    assert server.serve(stdin=stdin, stdout=stdout) == 0
    lines = [json.loads(ln) for ln in stdout.getvalue().splitlines()]
    assert lines[0]["error"]["code"] == -32700
    assert lines[1]["id"] == 7 and lines[1]["result"] == {}


def test_locator_and_doctor_shallow() -> None:
    assert locator.bridge_script().is_file()
    assert locator.paclet_root() is not None
    checks = run_checks(deep=False)
    report = format_report(checks)
    assert "Python >= 3.10" in report
    assert "SimplestEquation paclet files" in report


def test_cli_examples_and_mcp_config(capsys: pytest.CaptureFixture[str]) -> None:
    assert cli_main(["examples"]) == 0
    out = capsys.readouterr().out
    assert "phi4" in out and "kdv" in out

    assert cli_main(["mcp-config", "--client", "claude"]) == 0
    snippet = json.loads(capsys.readouterr().out)
    assert "mcpServers" in snippet and "simplest-equation" in snippet["mcpServers"]

    assert cli_main(["mcp-config", "--client", "vscode"]) == 0
    snippet = json.loads(capsys.readouterr().out)
    assert "servers" in snippet


def test_result_error_formatting() -> None:
    r = Result(action="solve", data={"ok": False, "error": "boom"})
    assert not r.ok
    assert r.error == "boom"
    assert "Error: boom" in r.to_text()


def test_engine_missing_message(monkeypatch: pytest.MonkeyPatch) -> None:
    from simplest_equation.engine import WolframEngine

    monkeypatch.setattr(locator, "locate", lambda *a, **k: None)
    eng = WolframEngine()
    with pytest.raises(EngineNotFoundError) as exc_info:
        _ = eng.installation
    assert "wolfram.com/engine" in exc_info.value.hint


def test_latex_input_parser() -> None:
    assert "Derivative[2][u][z]" in latex_to_wolfram(r"u'' - 2 u^3 + 2 u = 0")
    assert "==" in latex_to_wolfram(r"u'' - 2 u^3 + 2 u = 0")
    assert "Derivative[2][u][z]" in latex_to_wolfram(r"\frac{d^2 u}{dz^2} - 2 u^3 + 2 u = 0")
    assert "Derivative[4][u][z]" in latex_to_wolfram(r"u^{(4)} + \sigma u''' + u'' - C_0 u' + a u u' = 0")
    pde = latex_to_wolfram(r"u_t + a u u_x + c u_{xxx} = 0", target="u[x,t]", is_pde=True)
    assert "D[u[x,t], t]" in pde and "D[u[x,t], {x, 3}]" in pde and "==" in pde

    with pytest.raises(InvalidRequestError):
        latex_to_wolfram(r"\unknowncommand u = 0")

    # LaTeX input is normalized into SolveRequest payload (and input_format is stripped).
    req = SolveRequest(equation=r"u'' - 2 u^3 + 2 u = 0", input_format="auto")
    assert "input_format" not in req.to_payload()
    assert "Derivative[2][u][z]" in req.equation and "==" in req.equation


def test_formatters_factory_and_jupyter_repr() -> None:
    assert set(available_formats()) == {"text", "markdown", "latex", "json"}
    solver = Solver(engine=FakeEngine())
    res = solver.solve("u''[z] - 2*u[z]^3 + 2*u[z] == 0")
    assert "$$" in res._repr_markdown_()
    assert "residual = 0" in res.render("text").lower()
    assert "\\usepackage{amsmath,amssymb}" in res.render("latex")
    assert json.loads(res.render("json"))["ok"] is True
    with pytest.raises(ValueError):
        get_formatter("nonexistent")


def test_solver_scan() -> None:
    engine = FakeEngine()
    solver = Solver(engine=engine)
    summary = solver.scan("u''[z] - 2*u[z]^3 + 2*u[z] == 0", auxiliaries=("riccati", "cubic"))
    assert len(summary.entries) == 2
    assert "riccati" in summary.to_text() and "cubic" in summary.to_text()
    assert "| `riccati {1,q[z]}` |" in summary._repr_markdown_()
    assert [c[1]["auxiliary_equation"] for c in engine.calls] == ["riccati", "riccati", "cubic", "cubic"]
