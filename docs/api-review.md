# Solver API review

Scope covers the Python library, CLI, kernel bridge, packaging and first-run
documentation in the local working copy based on 87e419b. The reference
workload is the README equation u'' - 2 u^3 + 2 u = 0. No parameter sampling
is required for the comparisons below.

## Findings addressed in this change

| User task | Finding | Change and check |
| --- | --- | --- |
| Get a first result | The default solve selected one preset and the first proposed basis. | Solver.solve and sem solve plan all compatible bases for five default flows. Test the default and explicit paths in tests/test_auto_solve.py. |
| Use an existing script | Replacing Result with ScanSummary would break formatting and access to families. | Preserve Result, renderers and singular options. Specify a flow and an explicit relation for one calculation. |
| Trust a combined answer | Combining independent parameter and domain disjunctions can create spurious cases. | Disjoin joint alternatives with one-based source indices. Keep verification classes separate. Check tests/test_batch.py and SimplestEquation/Tests/SearchPlan.wlt. |
| Read the README example | The example accessed verified_families, which was missing. | Expose only status Verified through this property. Keep ResidualVerified available under families. |
| Diagnose a long calculation | No candidate-level trace. A timeout could stop later searches. | Logging, --verbose, --summary, runs, failures and Partial. The per-candidate budget is 300 seconds with a 45-second subprocess margin. |
| Protect symbolic parameters | Built-in flows reused variable names such as a2. | Rename overlapping preset parameters for planned searches. A custom flow can share names intentionally. |
| Install from source | The batch guide was absent from the source distribution. | Include the guide. Build a wheel from the source archive, install it in a separate environment and run outside the checkout. |

## Follow-up in 0.6.0

| Review item | Implementation and evidence |
| --- | --- |
| Release identity | Python, paclet and plugin metadata use 0.6.0. See the [migration notes](../CHANGELOG.md). |
| Kernel startup | A single per-search worker processes plans and candidates with independent budgets. On the local README example the log span fell from 203 s to 88 s. Both runs produced the same per-candidate counts, totaling 283 raw records, with no unresolved branches. The versions differ in more than worker startup, so the timings are descriptive. |
| Equivalent representations | Deterministic generated coefficients and exact rational affine changes of free integration constants. The new run produced 87 groups, including 25 with certified local domains. The other 62 had verified residuals only. Different group counts need not mean different solution sets. |
| Output consistency | The web UI, Python, CLI, MCP and grouped LaTeX report share the search. Source families retain the inverse substitutions and each group retains joint alternatives. |
| Reproducibility | Local atomic checkpoints, resume and per-attempt replay. The JSON doctor report includes package, platform, kernel and timeout settings. The workflow tests interrupt and resume a synthetic run. All eleven completed attempts were restored in the real benchmark. |
| CI | Public CI builds and tests the installed wheel. The restricted licensed job also tests the three symbolic regressions. Use the same commands locally if no licensed runner is available. |

The supported equivalences do not decide arbitrary transformations of
meromorphic functions or imply that all possible bases have been covered.
Check the recorded domain conditions before drawing conclusions.

## Review criteria

- [Open Source Guides](https://opensource.guide/starting-a-project/) motivates a first useful example and clear help paths.
- [PEP 387](https://peps.python.org/pep-0387/) is a compatibility checklist for argument, return and exception behavior. It governs Python itself and is used here as guidance.
- [Diataxis](https://diataxis.fr/) distinguishes tutorials, how-to guides, reference and explanation. Keep the first solve short and link to mathematical limits.
- [Python Packaging User Guide](https://packaging.python.org/en/latest/tutorials/packaging-projects/) describes the source and wheel artifacts checked for this release candidate.


## Public interfaces

Use `Solver.solve` for ordinary searches and `Solver.scan` to compare
individual auxiliary equations. The former returns a `Result`; the latter
returns a `ScanSummary` with the attempts. Use `Result.solution_groups` for the
same compact formulas and joint guards as the browser and report.
`Result.families` exposes the typed branch records.
`Result.data` holds the detailed bridge format, including source indices and
projection diagnostics.

The Python package handles requests, worker lifecycle and aggregation. The
paclet owns symbolic manipulation and verification. Browser history and
numerical rendering are independent of symbolic solving. Nonempty branch
domains are certified only when the kernel can establish them under the
reported conditions. See the [batch guide](batch.md) for the return values
and failure handling.

## Earlier baseline before normalization

Two local CLI runs used the same README ODE and the same eleven candidate
bases. The first deliberately limited each solve to five seconds. The second
used the installed wheel and its new default. These are observations on one
machine, not deterministic speed or coverage guarantees.

| Seconds per candidate | Unresolved branches | Verified groups | ResidualVerified groups |
| ---: | ---: | ---: | ---: |
| 5 | 3 | 28 | 92 |
| 300 | 0 | 29 | 134 |

The incomplete runs were two quartic bases and one Bernoulli basis.
The larger budget allowed more reconstructions. Neither row measures the
number of distinct mathematical solutions. No unresolved branches among
the planned candidates does not prove that the ansatz search is complete.

Reproduce the default run with the following command and inspect the runs
and union arrays. The progress log goes to stderr.

```bash
sem solve "u'' - 2 u^3 + 2 u = 0" --json -v > search.json
```
