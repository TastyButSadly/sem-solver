# Unreleased

- Add the optional "GroebnerBasis" coefficient strategy to SolveProblem and IdentityConditions in the Wolfram Language kernel. The default remains "AlgebraicFirst".

# 0.6.1

- Normalize rational and Weierstrass expressions before grouping solutions.
  Preserve source restrictions and transport them through changes of
  integration constants and free coefficients.
- Use direct plus/minus notation with sign-specific restrictions in the
  browser and LaTeX reports. Keep related sign choices synchronized.
- Expose the normalized charts as `CompactUnion` in Wolfram Language and
  through `Result.solution_groups` in Python.

# 0.6.0

- Python, CLI, web, MCP and LaTeX export use the same search strategy.
  An equation alone tries five flows. Selecting a flow plans all supported
  bases. To reproduce a single trial pass an explicit flow and relation.
- Use result.families for grouped results, result.runs for individual
  attempts, and result.verified_families for certified local domains.
  Formula order and counts may change. Always inspect the joint guards.
- The kernel handles parameter-dependent balances and finite Laurent,
  logarithmic derivative and polynomial bases. Reversible affine changes
  of integration constants are recorded in the source families.
- Each search reuses a worker and gives each candidate 300 seconds by
  default. Local checkpoints, resume, replay and sem doctor --json support
  long calculations. See [the guide](docs/batch.md).

- Automatic search also tries guarded logarithmic-derivative reductions.
  Compact formulas keep parameter and domain restrictions together, and
  project auxiliary parameters when the kernel can establish equivalence.
- The browser adds a guided tour, recent calculations, on-demand plots,
  LaTeX copying and LaTeX/PDF reports. The PDF includes the reduced equation
  for traveling-wave calculations.
