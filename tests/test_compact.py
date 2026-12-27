from simplest_equation.compact import compact_groups, present_cases


def test_legacy_rows_are_preserved_without_symbolic_sign_certificates():
    groups = compact_groups([{"index": 1, "formula_latex": "x"}, {"index": 2, "formula_latex": "-x"}])
    assert [g["indices"] for g in groups] == [[1], [2]]


def test_common_conditions_and_distinct_cases():
    equation = {"key": "x==0", "tex": "x=0"}
    guards = [{"key": k, "tex": k} for k in ("a", "b", "c")]
    rows = [{"index": n, "display_conditions": [[equation], [guards[0], guards[j]]]}
            for n, j in enumerate([1, 1, 2], 1)]
    group = {"indices": [1]}
    data = {"display_groups": [group], "runs": [{"families": rows}],
            "families": [{"index": 1, "alternatives": [{"sources": [[1, n]]} for n in (1, 2, 3)]}]}
    present_cases(data)
    assert group["common"] == [["x=0"], ["a"]]
    assert group["cases"] == [[[], ["b"]], [[], ["c"]]]
    assert group["guard_alternatives"] == [["x==0", "a", "b"], ["x==0", "a", "c"]]
    rows[2]["display_conditions"] = rows[0]["display_conditions"]
    present_cases(data)
    assert group["common"] == [["x=0"], ["a", "b"]]
    assert group["cases"] == []

def test_consolidation_uses_already_normalized_symbolic_coordinates():
    sources = [{"index": n, "presentation": {
        "symbolic": True, "formula": "semA1/z", "tex": "semA_1/z",
        "parts": [[{"key": "semA2 == 0", "tex": "semA_2=0"}],
                  [{"key": "semA1 != 0", "tex": "semA_1 != 0"}]]}}
               for n in (1, 2)]
    data = {"families": [{"index": n, "alternatives": [{"sources": [[1, n]]}]} for n in (1, 2)],
            "runs": [{"families": sources}]}
    present_cases(data)
    group, = data["display_groups"]
    assert group["indices"] == [1, 2]
    assert group["common"] == [["semA_2=0"], ["semA_1 != 0"]]
    assert not group["cases"]


def test_profile_preserves_sources_and_rejects_missing_certificates():
    records = [{"index": n, "presentation": {
        "formula": "v", "tex": "v", "parts": [[], [{"key": guard, "tex": guard}]],
        "energy": {"kind": "level", "value": "e"}}}
        for n, guard in enumerate(("p>0", "p<0"), 1)]
    data = {"families": [{"index": 1, "alternatives": [
        {"sources": [[1, n]]} for n in (1, 2)]}],
        "runs": [{"families": records, "variable": "t", "quartic_parameters": ["a", "b"]}]}
    present_cases(data)
    profile, = data["profiles"]
    assert profile["kind"] == "elliptic" and "w=t-{t}_0" in profile["conditions"]
    assert [r["source"] for r in data["levels"]["level"]] == [[1, 1], [1, 2]]
    assert len(data["display_groups"][0]["cases"]) == 2
    records[1]["presentation"]["energy"] = None
    present_cases(data)
    assert "profiles" not in data


def test_normal_forms_keep_joint_guard_and_zero_leading_coefficient():
    from simplest_equation.normal_forms import collect_forms

    def record(n, guard):
        chart = {"kind": "rational", "basis": ["z"],
                 "terms": [[[[n], "a"]], [[[0], "1"]]]}
        return {"presentation": {"chart": chart}, "conditions": guard}

    sources = {(1, 1): record(1, "a>0"), (2, 1): record(1, "a<0"),
               (3, 1): record(2, "a!=0")}
    form, = collect_forms(sources)
    a, b = form["cases"]
    assert a["sources"] == [[1, 1], [2, 1]]
    assert a["coefficients"] == [["a", "0"], ["1"]]
    assert b["coefficients"] == [["0", "a"], ["1"]]
    assert not collect_forms({**sources, (4, 1): {}})


def test_guard_union_reports_only_complete_conjunction_inclusion():
    from simplest_equation.normal_forms import guard_union
    result = guard_union({1: ["a", "z!=0"], 2: ["a"], 3: ["a"], 4: ["b or c"]})
    assert result == [{"representative": 2, "duplicates": [3], "covered": [1]},
                      {"representative": 4, "duplicates": [], "covered": []}]
    assert guard_union({1: ["x"], 2: []})[0]["covered"] == [1]


def test_shared_guards_preserve_stricter_restrictions():
    from simplest_equation.normal_forms import shared_guards
    guards = shared_guards({(1, n): {"presentation": {"guard_keys": keys}}
                            for n, keys in enumerate([["a", "b"], ["a"], ["b", "a"]], 1)})
    assert guards[1]["parent"] == guards[0]["id"]
    assert guards[1]["extra"] == ["b"]
    assert guards[1]["sources"] == [[1, 1], [1, 3]]


def test_partial_projection_uses_original_view_for_unsupported_chart():
    original = {"formula": "a/z", "tex": "a/z", "parts": [[], []]}
    projected = {"formula": "1/z", "tex": "1/z", "parts": [[], []]}
    data = {"families": [{"index": n, "alternatives": [{"sources": [[1, n]]}]}
                         for n in (1, 2)],
            "runs": [{"families": [
                {"index": 1, "presentation": {**original, "projection": projected}},
                {"index": 2, "presentation": original},
            ]}]}
    present_cases(data)
    assert data["projected_count"] == 1
    assert {g["formula"] for g in data["projected_groups"]} == {"1/z", "a/z"}

def test_projected_cards_only_reference_sources_with_their_formula():
    original = {"formula": "a/z", "tex": "a/z", "parts": [[], []]}
    projected = {"formula": "1/z", "tex": "1/z", "parts": [[], []]}
    data = {
        "families": [{"index": 1, "status": "Verified",
                      "alternatives": [{"sources": [[1, 1], [1, 2]]}]}],
        "runs": [{"families": [{"index": 1, "presentation": {**original, "projection": projected}},
                               {"index": 2, "presentation": original}]}],
    }
    present_cases(data)
    assert {g["formula"]: g["sources"] for g in data["projected_groups"]} == {
        "1/z": [[1, 1]],
        "a/z": [[1, 2]],
    }

def test_report_uses_guarded_groups_instead_of_reference_profiles():
    from simplest_equation.report import render_union

    data = {
        "reduced_ode": "u'' == 0",
        "families": [{"index": 1}],
        "projected_groups": [{"indices": [1], "formula_latex": "z",
                              "common": [[], [r"a\ne 0"]], "cases": [], "sources": [[1, 1]]}],
        "runs": [],
        "failures": [],
        "unresolved_count": 0,
        "profiles": [{"formula": "reference_formula", "conditions": []}],
    }
    render_union(data, {})
    assert r"a\ne 0" in data["latex_document"]
    assert "reference_formula" not in data["latex_document"]

def test_symbolic_sign_certificate_is_only_used_with_identical_guards():
    def source(index, formula, guard):
        return {
            "index": index,
            "presentation": {"symbolic": True, "formula": formula, "tex": formula,
                             "parts": [[], [{"key": guard, "tex": guard}]]},
        }

    data = {
        "families": [{"index": n, "status": "Verified",
                      "alternatives": [{"sources": [[1, n]]}]} for n in (1, 2)],
        "runs": [{"families": [source(1, "x", "x!=0"), source(2, "-x", "x!=0")]}],
        "sign_pairs": [{"first": "x", "second": "-x", "tex": r"\epsilon_1 x",
                        "parameter": r"\epsilon_1"}],
    }
    present_cases(data)
    group, = data["display_groups"]
    assert group["indices"] == [1, 2] and group["sign_parameter"] == r"\epsilon_1"
    assert group["formulas"] == ["x", "-x"]
    assert group["guard_alternatives"] == [["x!=0"]]
    assert group["status"] == "Verified"
    data["runs"][0]["families"][1] = source(2, "-x", "x>0")
    present_cases(data)
    assert len(data["display_groups"]) == 2


def test_symbolic_sign_pair_with_different_guards_keeps_joint_cases():
    def source(index, formula, guard):
        return {
            "index": index,
            "presentation": {"symbolic": True, "formula": formula, "tex": formula,
                             "parts": [[], [{"key": guard, "tex": guard}]]},
        }

    data = {
        "families": [{"index": n, "status": "Verified",
                      "alternatives": [{"sources": [[1, n]]}]} for n in (1, 2)],
        "runs": [{"families": [source(1, "x", "z!=0"), source(2, "-x", "z!=1")]}],
        "sign_pairs": [{"first": "x", "second": "-x", "tex": r"\pm x",
                        "parameter": r"\epsilon", "symbol": "sgn", "formula": "sgn*x", "upper_sign": 1}],
    }
    present_cases(data)
    group, = data["display_groups"]
    assert group["parameterized_formula"] == "sgn*x"
    assert group["upper_sign"] == 1 and "sign_parameter" not in group
    assert group["cases"] == [[[r"	ext{Upper sign}"], ["z!=0"]],
                               [[r"	ext{Lower sign}"], ["z!=1"]]]
    assert group["guard_alternatives"] == [["z!=0", "sgn == 1"], ["z!=1", "sgn == -1"]]
    assert group["variants"] == [
        {"formula": "x", "sign": 1, "guard_alternatives": [["z!=0"]]},
        {"formula": "-x", "sign": -1, "guard_alternatives": [["z!=1"]]},
    ]
    assert group["sources"] == [[1, 1], [1, 2]]
