# Using solve

```python
from simplest_equation import Solver

solver = Solver()
eq = "u''[z] + a*u[z]^3 + b*u[z]^2 == 0"
result = solver.solve(eq)
print(result.summary())
for family in result.verified_families:
    print(family.formula, family.conditions, family.domain_condition, family.reality_condition)
```

The Python and CLI defaults try Riccati, cubic, quartic, Bernoulli and linear
flows in sequence. A preset parameter that occurs in the original equation
is renamed during automatic planning. Supply a custom flow if you intend to
share a parameter. One worker serves a whole search. Each candidate gets a
300-second solver budget plus process overhead. An engine failure is recorded
on the affected attempt and a new process starts for the next one.
Choose one flow with `auxiliary_equation="riccati"` or `auxiliaries=["riccati"]`.
Supply both a flow and an explicit ansatz for exactly one attempt.

```python
# Plan all supported bases for one or more supplied flows.
selected = solver.solve(eq, auxiliaries=["q'[z] == h-q[z]^2", "cubic"])
# Try each specified pair of expression and unknowns with each selected flow.
manual = solver.solve(eq, auxiliaries=["riccati"], relations=[
    ("A0+A1*q[z]", "A0,A1"),
    ("B0+B1*q'[z]/q[z]", "B0,B1"),
])
# One exact specification, without automatic planning.
single = solver.solve(eq, auxiliary_equation="q'[z] == k*q[z]",
                      ansatz="r+s*q[z]", coefficients="r,s")
```

## Debugging

```bash
sem solve "u'' - 2 u^3 + 2 u = 0" --summary -v
sem solve "u'' - 2 u^3 + 2 u = 0" --flow riccati --flow cubic --json
sem solve "u'' - 2 u^3 + 2 u = 0" --flow riccati --relation "r+s*q[z]" "r,s"
```

```python
import logging
logging.basicConfig(level=logging.INFO)
result = solver.solve(eq, auxiliaries=["cubic"], include_logs=True, include_latex=False)
for number, run in enumerate(result.runs, 1):
    print(number, run["flow"], run.get("plan"), run.get("status"), run.get("error"))
    if run.get("unresolved_count"):
        print(run.get("unresolved"))
```

The logger is `simplest_equation.batch`. Progress goes to stderr in the CLI.
Partial means at least one successful attempt and at least one failure or
unresolved branch. Check result.failures and result.runs. NoBasis records
a skipped flow. Failed means no successful attempts. NoFamiliesFound does
not prove nonexistence. A source pair in result.union points to a run
and its original family, both numbered from one. The LaTeX report uses the
same grouped alternatives. For a derivation set include_logs=True and read
the steps in the corresponding run.

## Save, resume and diagnose

```python
result = solver.solve(eq, checkpoint="waves.json", include_logs=True)
# After interruption, restore completed attempts and retry missing or unresolved work.
result = solver.resume("waves.json")
for run in result.runs:
    if not run["ok"] or run.get("unresolved_count"):
        retried = solver.replay(run, time_limit=900)
        print(retried.status, retried.error)
```

Use one local file per search. A checkpoint stores equations, conditions,
logs and formulas in plain JSON. Keep it private when the input is private.
Use a trusted checkpoint with the same package version and one writer.
A different request cannot replace an existing checkpoint. The CLI equivalents
are `sem solve "u'' - 2 u^3 + 2 u = 0" --checkpoint waves.json` and
`sem resume waves.json --json`. Use `sem doctor --json` for the environment.
Web and MCP accept the same flows and relation pairs. Checkpoint paths are
available only to local Python and CLI callers.

For example, the Riccati preset can return NoBasis on `u'[z] == a*u[z]`,
while the linear flow produces exponential profiles. If a candidate times
out after another succeeds, Partial retains the successful families.

## Lower-level scan



Pass the equations themselves. No method registry is required.

```python
from simplest_equation import Solver

result = Solver().scan(
    "u''[z] + a*u[z]^3 + b*u[z]^2 == 0",
    auxiliaries=["q'[z] == h-q[z]^2", "q'[z]^2 == 4*q[z]^3+d*q[z]+p"],
    relations="auto",
    include_latex=False,
    include_logs=True,
    time_limit=900,
)
print(result.to_text())
for group in result.union:
    print(group["formula"], group["status"], group["alternatives"])
```

Without the relations argument, scan plans the same bases as solve. For explicit experiments pass a list of (relation, unknown coefficients)
pairs such as `relations=[("r+s/q[z]", "r,s")]`. Explicit pairs bypass planning
and go through the ordinary compiler and verification. Each pair is tried with
each supplied flow. For the CLI, repeat `--flow` and add `--json`. Time limits apply per run.
Check every entry for errors and unresolved branches before drawing conclusions.

## Wolfram Language

```wl
Needs["SimplestEquation`"];
orig = <|"Residual" -> u''[z]+a u[z]^3+b u[z]^2,
         "Variable" -> z, "Target" -> u[z]|>;
aux = <|"Equation" -> (q'[z]^2 == 4 q[z]^3+d q[z]+p), "Target" -> q[z]|>;
PoleStrata[orig["Residual"],u[z],z]
plan = AnsatzPlan[orig,aux];
Lookup[plan, {"Monomials","Guard","Orders"}]
problem = PlannedProblem[orig,aux,First[plan]];
batch = ScanSolutions[orig,{aux},"TimeLimit"->900];
batch["Union"]
```

## Mathematical scope

For a jet monomial with exponents e_k the weight is sum e_k (N+k).
Intersect weight lines at positive integer N and supplement these candidates
with numeric integral cancellation orders from PoleBalance. On each candidate
face set all higher monomial coefficients to zero. At least two active terms
must remain. Substituting a leading amplitude times a pole of order N gives
a polynomial in the amplitude. Over the complex numbers it has a nonzero
root if it vanishes identically or has at least two nonzero coefficients.
These are candidate conditions. They do not prove existence of a Laurent
series, real admissibility or compatibility at resonances.

For autonomous polynomial flows c (q')^s = P(q), s in {1,2}, split by
effective degree d, respecting supplied assumptions. For d>s the weight of
q is m=s/(d-s). Generate q^i (q')^j with j<s and i m+j(m+1)<=N.
The slope bound follows by reduction modulo the auxiliary equation.
For a root of P at zero of multiplicity r<s, q has local order s/(s-r).
The negative powers in a Laurent basis therefore stop at floor(N(s-r)/s).
The logarithmic derivative q'/q has at most simple poles at zeros and poles
of q. Explicit denominators remain in the problem. For d<=s an affine
trial is included independently of pole matching, allowing entire solutions.

This finite search does not enumerate arbitrary rational denominators,
all parameter-dependent cancellations, all entire functions, or fractional
target orders. Fractional auxiliary weights may produce branched profiles.
Residual checks are local and do not certify global meromorphicity.
See [Kudryashov](https://arxiv.org/abs/nlin/0406007) for the simplest equation
method and [Conte and Musette](https://arxiv.org/abs/0903.2009) for the
distinction between finite truncations and elliptic subequation searches.

## Reading the union

The planned scan retains raw branch equations together with verification
conditions. Each group represents the disjunction of its alternatives.
Within each alternative, parameters, domain and reality conditions hold
jointly. Source pairs are one-based run and family indices. Raw variables
local to a run are scoped to that alternative. Identical formulas, constants
and verification statuses are grouped structurally (by rendered strings
in Python) after canonicalization in the kernel. A bijective affine change
of a free integration constant with exact rational scale and offset also
transforms each guard. See inverse_constant_rules in the source family.
Use canonical=False to disable this step. No general equivalence test for
arbitrary parametrizations is implied.
Verified includes a local domain certificate. ResidualVerified still requires
establishing a nonempty domain. Counts of groups are not solution-set sizes.

Run `wolframscript -file scripts/check-pole-branches.wls` to test the three
previously missed branches using symbolic conditions over the complex numbers.
The script selects the affine candidate for each regression and excludes
constant profiles. It does not time the full search.

### Reading the results

The default Wolfram solve now uses `"DomainCertification" -> "Full"`.
It first simplifies the recorded domain conditions and then tries a local
certificate for supported formulas. A failed proof of nonemptiness leaves
the conditional formula available for inspection. An established empty
domain rejects the candidate. The explicit Wolfram option
`"DomainCertification" -> "Basic"` skips the second stage.

The web view and LaTeX report share the compact groups available through
`result.solution_groups`. For symbolic groups, `formulas` lists the Wolfram
expressions represented by the group, including both expressions when a sign
pair shares one display formula. Each item of `guard_alternatives` is a list of
conditions that hold together. A group applies when any of those lists holds.
The `sources` pairs index `result.runs` and the original family records (1-based).
If two signs have different restrictions, `parameterized_formula` uses the
selector in the joint alternatives. `variants` exposes each signed formula
with its own restrictions for clients that prefer separate cases.

The kernel normalizes rational expressions, rational charts in Weierstrass
functions and constant values before grouping. It preserves exclusions from
the source expression, including removable holes. Free-coordinate changes
also transform the entire guard. The original source records remain available
for verification and plotting. In Wolfram Language, `ScanSolutions` exposes
these normalized formula charts in `result["CompactUnion"]`. Unsupported
identities stay as separate charts. For example, comparing charts on different elliptic curves requires
a map between the curves and its domain before the charts can share a formula.

Each entry refers to the original family indices. Two formulas can share
one line with paired signs only when the restrictions, including domain
and reality, match. Verification metadata stays with each source. The Wolfram formatter
removes repeated polynomial equalities within a conjunction. Original
conditions remain in the source records. In the web view, search by
`№39` to locate a family, including one displayed in a sign pair.


The catalogue substitutes explicit definitions separately in each
conjunction before grouping formulas. It keeps defining equations and
nonzero denominator constraints. It does not choose roots of nonlinear
equations. Local ansatz coefficients can be permuted bijectively in
both the formula and its guards. Compare `display_groups` to read
the result and `families` and `runs` to trace the calculation.
