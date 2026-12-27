import json

import pytest

from simplest_equation import InvalidRequestError, Result, Solver
from simplest_equation.cli import main
from simplest_equation.errors import EngineTimeoutError


class SearchEngine:
    def __init__(self):
        self.calls = []

    def run(self, action, payload, timeout):
        flow = payload["auxiliary_equation"]
        self.calls.append((action, flow))
        if action == "scan_plan":
            return {"ok": True, "plans": [{"basis": "B1"}, {"basis": "B2"}]}
        if flow == "slow":
            raise EngineTimeoutError("time limit reached")
        i = payload.get("plan_index", 1)
        return {
            "ok": True,
            "status": "SolutionsFound",
            "families": [
                {
                    "index": 1,
                    "formula": "z",
                    "status": "Verified",
                    "conditions": f"a == {i}",
                    "domain_condition": f"z != {i}",
                }
            ],
        }


def test_default_is_guarded_union_with_sources():
    engine = SearchEngine()
    result = Solver(engine).solve("u'[z] == a")
    assert isinstance(result, Result) and result.ok and result.status == "SolutionsFound"
    assert len(result.runs) == 10 and len(result.families) == 1
    assert {run["flow"] for run in result.runs} == {"linear", "riccati", "cubic", "quartic", "bernoulli"}
    assert result.families[0].conditions == "((a == 1) && (z != 1)) || ((a == 2) && (z != 2))"
    assert len(result.union[0]["alternatives"][0]["sources"]) == 5
    assert json.loads(result.render("json"))["family_count"] == 1


def test_partial_and_failed_search_are_distinct():
    solver = Solver(SearchEngine())
    result = solver.solve("u'[z] == a", auxiliaries=["slow", "linear"])
    assert result.ok and result.status == "Partial" and len(result.failures) == 2
    assert "time limit reached" in result.to_text()
    failed = solver.solve("u'[z] == a", auxiliaries=["slow"])
    assert not failed.ok and failed.status == "Failed" and not failed.union


def test_manual_inputs_bypass_planning():
    engine = SearchEngine()
    result = Solver(engine).solve("u'[z] == a", auxiliaries=["q'[z] == k"], relations=[("b*q[z]", "b")])
    assert engine.calls == [("solve", "q'[z] == k")]
    assert result.runs[0]["coefficients"] == "b"


@pytest.mark.parametrize(
    "kwargs",
    [
        {"auxiliaries": []},
        {"relations": ["q[z]"]},
        {"relations": []},
        {"relations": [("q[z]", "")], "ansatz": "q[z]"},
        {"time_limit": 0},
        {"time_lmit": 1},
    ],
)
def test_bad_arguments_are_actionable(kwargs):
    engine = SearchEngine()
    with pytest.raises(InvalidRequestError):
        Solver(engine).solve("u'[z] == a", **kwargs)
    assert not engine.calls


def test_cli_defaults_and_manual_overrides(monkeypatch, capsys):
    engine = SearchEngine()
    monkeypatch.setattr("simplest_equation.cli.Solver", lambda: Solver(engine))
    assert main(["solve", "u'[z] == a", "--json"]) == 0
    assert len(json.loads(capsys.readouterr().out)["runs"]) == 10
    assert main(["solve", "u'[z] == a", "--flow", "linear", "--relation", "r*q[z]", "r", "--json"]) == 0
    assert len(json.loads(capsys.readouterr().out)["runs"]) == 1
    assert main(["solve", "u'[z] == a", "--flow", "linear", "--aux", "cubic"]) == 2
    assert "separately" in capsys.readouterr().err


def test_shared_solver_budget_and_subprocess_margin():
    from simplest_equation import SolveRequest
    from simplest_equation.cli import build_parser

    parser = build_parser()
    eq = "u'[z] == a*u[z]"
    req = SolveRequest(equation=eq)
    assert req.time_limit == 300 and req.timeout == 345
    assert SolveRequest.json_schema()["properties"]["time_limit"]["default"] == 300
    for cmd in ("solve", "scan"):
        assert parser.parse_args([cmd, eq]).time_limit == 300
        assert parser.parse_args([cmd, eq, "--time-limit", "1200"]).time_limit == 1200
    assert SolveRequest(equation=eq, time_limit=1200).timeout == 1245

def test_log_derivative_candidate_is_additive_and_only_automatic():
    class DetectingEngine(SearchEngine):
        def run(self, action, payload, timeout):
            result = super().run(action, payload, timeout)
            if action == "scan_plan" and payload.get("detect_log_derivative"):
                result["log_reductions"] = [{
                    "candidate": "q''[z] == q'[z]", "condition": "a != 0",
                    "relation": "q'[z]/q[z]", "scope": "zero_level",
                }]
            if payload.get("candidate_label") == "log_derivative":
                assert payload["ansatz"] == "q'[z]/q[z]" and "a != 0" in payload["assumptions"]
                result["families"][0]["formula"] = "Exp[z]"
            return result

    solver = Solver(DetectingEngine())
    options = dict(auxiliaries=["riccati"], include_latex=False)
    detected = solver.solve("u''[z] == a", **options)
    baseline = solver.solve("u''[z] == a", detect_log_derivative=False, **options)
    assert len(detected.families) == len(baseline.families) + 1
    assert detected.runs[-1]["origin"] == "log_derivative"
    assert detected.data["log_reductions"][0]["run"] == len(detected.runs)
    assert not baseline.data["log_reductions"]
