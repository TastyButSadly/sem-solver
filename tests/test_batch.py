from simplest_equation import Solver
from simplest_equation.errors import EngineTimeoutError


class PlanningEngine:
    def run(self, action, payload, timeout):
        if action == "scan_plan":
            return {"ok": True, "plans": [{"basis": str(i)} for i in range(3)]}
        i = payload.get("plan_index", 0)
        if i == 1:
            raise EngineTimeoutError("timeout")
        return {
            "ok": True,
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


def test_scan_continues_and_disjoins_joint_guards():
    summary = Solver(PlanningEngine()).scan("u'[z] == a", ["q'[z] == k*q[z]"], relations="auto")
    assert len(summary.entries) == 3
    assert summary.entries[0][1].data["exception"] == "EngineTimeoutError"
    assert len(summary.union) == 1
    alternatives = summary.union[0]["alternatives"]
    assert [case["sources"] for case in alternatives] == [[[2, 1]], [[3, 1]]]
    for i, case in enumerate(alternatives, 2):
        assert case["guard"]["conditions"] == f"a == {i}"
        assert case["guard"]["domain"] == f"z != {i}"


def test_manual_relations_are_reused_for_each_flow():
    pairs = iter([("r*q[z]", "r"), ("s/q[z]", "s")])
    summary = Solver(PlanningEngine()).scan("u'[z] == a", ["q'[z] == k*q[z]", "q'[z] == q[z]^2"], relations=pairs)
    assert len(summary.entries) == 4
    assert len(summary.union[0]["alternatives"][0]["sources"]) == 4

def test_exact_manual_attempt_is_submitted_once_per_flow():
    pairs = [("r*q[z]", "r"), ("r*q[z]", "r"), ("r*q[z]", "s")]
    result = Solver(PlanningEngine()).scan("u'[z] == a", ["q'[z] == k*q[z]"], relations=pairs)
    assert len(result.entries) == 2
    assert [res.data["coefficients"] for _, res in result.entries] == ["r", "s"]
