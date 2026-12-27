"""Finite unions of guarded coefficient maps, indexed by function generator."""
from __future__ import annotations


def _polynomial(support, letter):
    terms = []
    for powers in support:
        index = ",".join(map(str, powers))
        monomial = "".join(symbol if n == 1 else rf"{symbol}^{{{n}}}"
                           for symbol, n in zip(("X", "Y"), powers, strict=False) if n)
        terms.append(rf"{letter}_{{{index}}}" + monomial)
    return "+".join(terms) or "0"


def guard_union(guards):
    """Return a cover of a disjunction, with a witness for every absorption.

    Values are complete conjunctions of canonical atoms. An opaque atom
    (including an OR) is only comparable by equality.
    """
    distinct = {}
    for ref, terms in guards.items():
        distinct.setdefault(frozenset(terms), []).append(ref)
    kept = {}
    for terms in sorted(distinct, key=len):
        covering = next((other for other in kept if other < terms), None)
        if covering is None:
            kept[terms] = {"representative": distinct[terms][0],
                           "duplicates": distinct[terms][1:], "covered": []}
        else:
            kept[covering]["covered"].extend(distinct[terms])
    return list(kept.values())


def shared_guards(sources):
    """Factor nested sets for display. A child still requires its extra atoms."""
    distinct = {}
    for ref, source in sources.items():
        terms = source.get("presentation", {}).get("guard_keys")
        if not isinstance(terms, list):
            return []
        distinct.setdefault(frozenset(terms), []).append(list(ref))
    indices = {}
    groups = []
    for terms in sorted(distinct, key=len):
        parent = next((p for p in reversed(indices) if p < terms), None)
        indices[terms] = len(groups) + 1
        groups.append({"id": indices[terms], "parent": indices.get(parent),
                       "extra": sorted(terms.difference(parent or ())),
                       "sources": distinct[terms]})
    return groups


def collect_forms(sources):
    """Only equal coordinate maps share a case. Each source supplies a whole guard."""
    buckets = {}
    for ref, source in sources.items():
        chart = source.get("presentation", {}).get("chart")
        if not chart:
            # A partial overview could silently omit valid solutions.
            return []
        parts = tuple(tuple(sorted((tuple(power), value) for power, value in terms))
                      for terms in chart["terms"])
        key = (tuple(chart["basis"]), parts)
        bucket = buckets.setdefault(chart["kind"], {})
        bucket.setdefault(key, []).append(list(ref))

    forms = []
    for kind, bucket in buckets.items():
        supports = [sorted({power for _, parts in bucket for power, _ in parts[j]})
                    for j in (0, 1)]
        num, den = (_polynomial(s, letter) for s, letter in zip(supports, "AB", strict=True))
        cases = []
        for (basis, parts), refs in bucket.items():
            vectors = []
            for terms, support in zip(parts, supports, strict=True):
                coeffs = dict(terms)
                vectors.append([coeffs.get(power, "0") for power in support])
            case = {"basis": list(basis), "coefficients": vectors, "sources": refs}
            guards = {tuple(ref): sources[tuple(ref)]["presentation"].get("guard_keys")
                      for ref in refs}
            if all(isinstance(value, list) for value in guards.values()):
                case["guards"] = guard_union(guards)
            cases.append(case)
        formula = "A_0" if kind == "constant" else rf"\frac{{{num}}}{{{den}}}"
        forms.append({"kind": kind, "formula_latex": formula, "support": supports,
                      "cases": cases})
    return forms
