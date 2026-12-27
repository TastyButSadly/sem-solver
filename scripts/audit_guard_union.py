"""Check each coefficient vector and guard witness against the trusted exports."""
import json
import sys
from collections import Counter, defaultdict
from pathlib import Path

from simplest_equation.normal_forms import collect_forms, guard_union, shared_guards


def load(path):
    return json.loads(path.read_text(encoding="utf-8-sig"))


def audit(paths, input_dir):
    charts = {}
    files = []
    for run, path in enumerate(sorted(paths), 1):
        files.append(path.name.removeprefix("forms-"))
        original = load(input_dir / files[-1])["records"]
        for n, (chart, row) in enumerate(zip(load(path), original, strict=True), 1):
            assert chart and row["Checks"] == "{True, True}"
            charts[run, n] = chart

    sources = {ref: {"presentation": {"chart": chart, "guard_keys": chart["simplified"]}}
               for ref, chart in charts.items()}
    forms = collect_forms(sources)
    recovered = []
    groups = []
    for form in forms:
        for case in form["cases"]:
            groups.extend(case["guards"])
            for index in case["sources"]:
                ref = tuple(index)
                recovered.append(ref)
                chart = charts[ref]
                assert case["basis"] == chart["basis"] and form["kind"] == chart["kind"]
                for support, vector, terms in zip(
                    form["support"], case["coefficients"], chart["terms"], strict=True
                ):
                    assert {p: x for p, x in zip(support, vector, strict=True) if x != "0"} == {
                        tuple(p): x for p, x in terms if x != "0"}
    assert sorted(recovered) == sorted(charts)
    for group in groups:
        keys = set(charts[group["representative"]]["simplified"])
        for ref in group["duplicates"]:
            assert keys == set(charts[ref]["simplified"])
        for ref in group["covered"]:
            assert keys < set(charts[ref]["simplified"])

    info = dict(files=files, input=len(charts), forms=len(forms),
                maps=sum(len(f["cases"]) for f in forms),
                kept=len(groups), merged=[g for g in groups if g["covered"] or g["duplicates"]],
                raw_atoms=sum(c["rawCount"] for c in charts.values()),
                simplified_atoms=sum(len(c["simplified"]) for c in charts.values()))
    expanded = {None: set()}
    shared = shared_guards(sources)
    info["shared_atoms"] = sum(len(item["extra"]) for item in shared)
    for item in shared:
        full = expanded[item["parent"]] | set(item["extra"])
        expanded[item["id"]] = full
        for ref in item["sources"]:
            assert full == set(charts[tuple(ref)]["simplified"])
    for key in ("duplicates", "covered"):
        info[key] = sum(len(g[key]) for g in groups)
    assert info["input"] == info["kept"] + info["duplicates"] + info["covered"]
    projected = [c["projected"] for c in charts.values() if c.get("projected") is not None]
    info["projected"] = len(projected)
    info["projected_distinct"] = len({(c["Formula"], c["Condition"]) for c in projected})
    info["projection_failures"] = dict(Counter(
        c.get("projectionFailure") or "Unclassified"
        for c in charts.values() if c.get("projected") is None))
    groups_by_formula = defaultdict(dict)
    for ref, chart in charts.items():
        projection = chart.get("projected")
        if projection is not None:
            keys = projection.get("ConditionKeys", [projection["Condition"]])
            groups_by_formula[projection["Formula"]][ref] = keys
    info["projected_guard_witnesses"] = [
        group for guards in groups_by_formula.values() for group in guard_union(guards)
        if group["duplicates"] or group["covered"]
    ]
    info["projected_cover"] = sum(len(guard_union(g)) for g in groups_by_formula.values())
    # Independent counts, never used for deleting formulas.
    for key in ("parameters", "guard", "parameterSimplified", "simplified"):
        guards = {ref: c[key] for ref, c in charts.items()}
        info[key] = dict(unique=len(set(map(frozenset, guards.values()))),
                         cover=len(guard_union(guards)))
    return info


if __name__ == "__main__":
    input_dir, charts_dir, output = map(Path, sys.argv[1:])
    by_ode = defaultdict(list)
    for path in charts_dir.glob("forms-ode-*.json"):
        by_ode[int(path.stem.split("-")[2])].append(path)
    assert by_ode and sum(map(len, by_ode.values())) == len(list(input_dir.glob("ode-*.json")))
    summary = {k: audit(v, input_dir) for k, v in sorted(by_ode.items())}
    output.write_text(json.dumps(summary, indent=2), encoding="utf-8")
    fields = ("input", "maps", "forms", "kept", "duplicates", "covered", "raw_atoms", "simplified_atoms", "projected", "projected_distinct", "projected_cover")
    print({key: sum(d[key] for d in summary.values()) for key in fields})
