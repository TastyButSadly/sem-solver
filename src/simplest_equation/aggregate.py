"""Convert a search into the same Result interface as a single solve."""

from __future__ import annotations

from dataclasses import asdict
from typing import Any

from .compact import compact_groups, present_cases
from .report import render_union
from .results import Family, Result, ScanSummary
from .version import __version__


def _joint_conditions(family: Family, latex: bool) -> str:
    fields = ("conditions", "domain_condition", "reality_condition")
    values = []
    for field in fields:
        value = getattr(family, field)
        if value in ("True", ""):
            continue
        if latex:
            value = getattr(family, field + "_latex")
            if not value:
                return ""
        values.append(value)
    if not values:
        return "True"
    if len(values) == 1:
        return values[0]
    return (r" \land " if latex else " && ").join(f"({v})" for v in values)


def _merged_family(index: int, group: dict[str, Any], sources: dict[tuple[int, int], Family]) -> dict[str, Any]:
    cases = [sources[tuple(case["sources"][0])] for case in group["alternatives"]]
    record = asdict(cases[0])
    record.update(index=index, alternatives=group["alternatives"])
    if len(cases) == 1:
        return record
    # Keep domain and reality guards inside each disjunct.
    for latex in (False, True):
        suffix = "_latex" if latex else ""
        guards = [_joint_conditions(f, latex) for f in cases]
        operator = r" \lor " if latex else " || "
        record["conditions" + suffix] = operator.join(f"({g})" for g in guards) if all(guards) else ""
        record["domain_condition" + suffix] = record["reality_condition" + suffix] = "" if latex else "True"
    record["method"] = "Union"
    return record


def aggregate(summary: ScanSummary, options: dict[str, Any]) -> Result:
    runs = [{"flow": flow, **res.data} for flow, res in summary.entries]
    successes = [res for _, res in summary.entries if res.ok and res.status != "NoBasis"]
    failures = [f"{flow}: {res.error}" for flow, res in summary.entries if not res.ok]
    unresolved = sum(int(res.data.get("unresolved_count", 0)) for res in successes)
    sources = {(i, f.index): f for i, (_, res) in enumerate(summary.entries, 1) if res.ok for f in res.families}
    groups = summary.union
    families = [_merged_family(i, group, sources) for i, group in enumerate(groups, 1)]
    first = successes[0].data if successes else {}
    partial = bool(failures or unresolved)
    status = "Partial" if partial else ("SolutionsFound" if families else "NoFamiliesFound")
    data: dict[str, Any] = {
        "ok": bool(successes),
        "action": "solve",
        "status": status if successes else "Failed",
        "coverage": "PlannedBases",
        "reduced_ode": first.get("reduced_ode", summary.equation),
        "reduced_ode_latex": first.get("reduced_ode_latex", ""),
        "version": __version__,
        "kernel_versions": sorted({r["kernel_version"] for r in runs if r.get("kernel_version")}),
        "runs": runs,
        "log_reductions": summary.log_reductions,
        "sign_pairs": summary.sign_pairs,
        "failures": failures,
        "unresolved_count": unresolved,
        "union": groups,
        "families": families,
        "family_count": len(families),
        "display_groups": compact_groups(families),
    }
    present_cases(data)
    if not successes:
        data["error"] = "\n".join(failures) or "No compatible basis. Supply explicit relations or another auxiliary equation."
    if successes and options.get("include_latex", True):
        render_union(data, options)
    return Result("solve", data)
