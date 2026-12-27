"""Group certified presentation formulas with their complete conditions."""
from __future__ import annotations

from collections import defaultdict

from .normal_forms import collect_forms, shared_guards


def compact_groups(families: list[dict]) -> list[dict]:
    """Fallback rows for results without a symbolic presentation."""
    return [{"indices": [row["index"]], "formula_latex": row.get("formula_latex") or ""}
            for row in families]


def preferred_solution_group_key(data):
    """Select the same view for the browser and the exported report."""
    return next((key for key in ("projected_groups", "display_groups") if data.get(key)), None)


def _factor_cases(group, cases):
    # A and (A and B) in a disjunction reduce to A.
    minimal = [keys for keys in cases if not any(other < keys for other in cases)]
    common = set.intersection(*(set(keys) for keys in minimal))

    def section(keys, selected):
        return [[term["tex"] for key, term in cases[keys].items() if key in selected and key[0] == kind]
                for kind in (0, 1)]

    group["guard_alternatives"] = [
        [term["key"] for term in cases[keys].values()] for keys in minimal
    ]
    group["common"] = section(minimal[0], common)
    group["cases"] = [] if len(minimal) == 1 else [
        section(keys, keys - common) for keys in minimal]


def _terms(parts):
    return {(kind, term.get("canonical", term["key"])): term
            for kind, section in enumerate(parts) for term in section}


def _notation_size(notation):
    return len(notation["formula_latex"]) + sum(map(len, notation["definitions_latex"]))


def _reduced_groups(rows, sources, sign_pairs):
    """Use formula and guard from the same symbolic reduction, never from another case."""
    buckets = {}
    symbolic_pairs = defaultdict(dict)
    for pair in sign_pairs:
        first, second = pair["first"], pair["second"]
        symbolic_pairs[first][second] = pair
        symbolic_pairs[second][first] = pair
    for row in rows:
        for case in row["alternatives"]:
            for ref in case["sources"]:
                view = sources[tuple(ref)].get("presentation")
                if not view:
                    return None
                symbolic = bool(view.get("symbolic"))
                formula = view["formula"]
                constants = () if view.get("value_coordinate") else tuple(row.get("integration_constants", ()))
                key = (formula, row.get("status"), constants, symbolic)
                group, cases, refs, indices = buckets.setdefault(key, (
                    {"formula": formula, "formula_latex": view["tex"]}, {}, {}, {}))
                if compact := view.get("compact"):
                    if "compact" not in group or _notation_size(compact) < _notation_size(group["compact"]):
                        group["compact"] = compact
                indices[row["index"]] = None
                refs[tuple(ref)] = ref
                terms = _terms(view["parts"])
                cases.setdefault(frozenset(terms), terms)

    groups = []
    waiting = defaultdict(dict)
    for (formula, status, constants, symbolic), (group, cases, refs, indices) in buckets.items():
        group["formulas"] = [formula]
        group["status"] = status
        group["indices"] = list(indices)
        group["sources"] = list(refs.values())
        _factor_cases(group, cases)
        pool = waiting[status, constants]
        pairs = symbolic_pairs[formula]
        match = next(
            (key for key, certificate in pairs.items()
             if key in pool and (pool[key][1].keys() == cases.keys() or certificate.get("symbol"))),
            None,
        ) if symbolic else None
        if match is None:
            if symbolic:
                pool[formula] = group, cases
            groups.append(group)
            continue
        other, other_cases = pool.pop(match)
        certificate = pairs[match]
        label = certificate["parameter"]
        upper_sign = certificate.get("upper_sign")
        if upper_sign is None:
            other["sign_parameter"] = label
        else:
            other["upper_sign"] = upper_sign
            if certificate.get("correlated_signs"):
                other["correlated_signs"] = True
        other["formula_latex"] = certificate["tex"]
        other["paired"] = True
        if symbol := certificate.get("symbol"):
            other["parameterized_formula"] = certificate["formula"]
            if other_cases.keys() != cases.keys():
                variants = []
                signed_cases = {}
                for expression, branch, guards in ((match, other, other_cases), (formula, group, cases)):
                    sign = 1 if expression == certificate["first"] else -1
                    sign_tex = f"{label} = {sign}"
                    if upper_sign is not None:
                        sign_tex = r"	ext{Upper sign}" if sign == upper_sign else r"	ext{Lower sign}"
                    selector = {"key": f"{symbol} == {sign}", "tex": sign_tex}
                    variants.append({"formula": expression, "sign": sign,
                                     "guard_alternatives": branch["guard_alternatives"]})
                    for terms in guards.values():
                        joint = {**terms, (0, selector["key"]): selector}
                        signed_cases[frozenset(joint)] = joint
                other["variants"] = variants
                _factor_cases(other, signed_cases)
        other["formulas"].append(formula)
        other.pop("compact", None)
        other["indices"] = sorted(set(other["indices"] + group["indices"]))
        other["sources"] = list({tuple(ref): ref for ref in other["sources"] + group["sources"]}.values())
    return groups


def present_cases(data: dict) -> None:
    """Factor common conjunctions out of alternatives without mixing their guards."""
    sources = {(i, f["index"]): f for i, run in enumerate(data["runs"], 1)
               for f in run.get("families", [])}
    data["normal_forms"] = collect_forms(sources)
    data["guard_sets"] = shared_guards(sources)
    rows = {f["index"]: f for f in data["families"]}
    data.pop("profiles", None)
    data.pop("levels", None)
    projected = {ref: {**source, "presentation": {**view, "tex": view.get("tex", view.get("formula_latex"))}}
                 for ref, source in sources.items()
                 if (view := source.get("presentation", {}).get("projection"))}
    data["projected_count"] = len(projected)
    sign_pairs = data.get("sign_pairs", ())
    if projected:
        data["projected_groups"] = _reduced_groups(rows.values(), sources | projected, sign_pairs)
    else:
        data.pop("projected_groups", None)
    reduced = _reduced_groups(rows.values(), sources, sign_pairs)
    if reduced is not None:
        _collect_levels(data, rows, sources)
        data["display_groups"] = reduced
        return
    for group in data["display_groups"]:
        cases = {}
        for case in rows[group["indices"][0]]["alternatives"]:
            parts = sources[tuple(case["sources"][0])].get("display_conditions")
            if parts is None:
                break
            terms = _terms(parts)
            cases.setdefault(frozenset(terms), terms)
        else:
            if cases:
                _factor_cases(group, cases)


def _collect_levels(data, rows, sources):
    """Index guarded parameter charts by energy stratum, retaining each phase."""
    levels = defaultdict(list)
    for index, row in rows.items():
        for case in row["alternatives"]:
            for run, number in case["sources"]:
                source = sources[run, number]
                energy = source.get("presentation", {}).get("energy")
                kind = energy["kind"] if energy else "other"
                levels[kind].append({"index": index, "source": [run, number],
                                     "energy": energy and energy.get("value")})
    data["levels"] = dict(levels)
    active = [r for r in data["runs"] if r.get("families")]
    if not active or not levels or "other" in levels:
        return
    parameters = active[0].get("quartic_parameters")
    variable = active[0].get("variable", "z")
    if not parameters or any(r.get("quartic_parameters") != parameters or
                             r.get("variable", "z") != variable for r in active):
        return
    if any(item["energy"] != "0" for item in levels.get("linear", [])):
        return
    data["profiles"] = quartic_profiles(parameters, levels, variable)


def quartic_profiles(parameters, levels, variable="z"):
    """Normal forms over C. Parameter/phase restrictions belong to the source charts."""
    import re

    a, b = parameters

    def grouped(value):
        return value if re.fullmatch(r"[A-Za-z0-9]+|\\[A-Za-z]+", value) else rf"({value})"

    ag, bg = grouped(a), grouped(b)
    scale = rf"M^2=2/{bg}"
    shift = rf"w={variable}-{{{variable}}}_0"
    nonzero = rf"{b}\ne 0"
    regular = rf"{a}\ne 0"
    result = []

    def add(kind, formula, *conditions):
        result.append(dict(kind=kind, formula=formula, conditions=list(conditions)))

    if "level" in levels:
        add("elliptic", rf"\frac{{M\wp'(w;g_2,g_3)}}{{2(\wp(w;g_2,g_3)-{ag}/6)}}",
            shift, scale, nonzero, rf"\wp(w;g_2,g_3)\ne {ag}/6",
            rf"H({ag}^2-2{bg} H)\ne 0",
            rf"g_2={ag}^2/12+H/M^2", rf"g_3={ag}^3/216-{ag} H/(6M^2)")
    if "zero-energy" in levels:
        add("sec", r"M k\sec(k w)", shift, scale, rf"k^2={a}", nonzero, regular,
            r"\cos(k w)\ne 0")
    if "double-root" in levels:
        add("tanh", r"M k\tanh(k w)", shift, scale, rf"k^2={ag}/2", nonzero, regular,
            r"\cosh(k w)\ne 0")
    if "pole" in levels:
        add("pole", r"\frac{M}{w}", shift, scale, nonzero, rf"{a}=0", r"w\ne0")
    if "equilibrium" in levels:
        add("constant", "c", rf"c({ag}-{bg} c^2)=0")
    if "linear" in levels:
        add("linear", rf"C e^{{\lambda {variable}}}",
            rf"{b}=0", rf"\lambda^2=-{ag}", r"\lambda\ne0")
    return result
