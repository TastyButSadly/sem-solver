---
name: simplest-equation
description: >-
  Use this skill when solving nonlinear ODEs or PDEs with N.A. Kudryashov's
  Simplest Equation Method (SEM), running pole balance / Fuchs resonance checks,
  verifying exact traveling-wave solutions (Riccati, Bernoulli, Weierstrass cubic,
  quartic), or generating modular publication-ready LaTeX reports using the
  SimplestEquation Wolfram package or MCP server.
---

# Simplest Equation Method (SEM) Workflow

This skill connects you to the `SimplestEquation` Wolfram Language solver (via
the `simplest-equation-mcp` MCP server or direct `wolframscript` execution).

## When to Call Which Tool

1. **`sem_pole_balance`** — Always use first when the pole order or ansatz is
   not yet known for a parametric PDE or ODE. Returns dominant pole orders,
   leading-amplitude equations, Fuchs indices, and suggested `AutoAnsatz`
   relations.
2. **`sem_solve`** — Main solver for exact traveling-wave solutions of ODEs or
   PDEs (including **fully parametric** target equations and auxiliary ODEs
   with symbolic coefficients).
   - Set `is_pde: true` (or pass a 2-argument target like `u[x,t]`) to run
     `ReducePDE` with optional exact integration (`integrate: true`).
   - Pick an auxiliary preset (`"riccati"`, `"riccati_full"`, `"cubic"`,
     `"cubic_full"`, `"quartic"`, `"quartic_full"`, `"bernoulli"`) or pass any
     custom Wolfram ODE in `q[z]` (avoid `x` for the auxiliary function so it
     never collides with spatial coordinate `x` in PDEs!).
   - Pass `ansatz: "auto"` to synthesize the ansatz automatically, or provide
     explicit `ansatz` and `coefficients` (comma-separated).
   - Set `gauge_normalize: true` when using free-coefficient auxiliary ODEs
     (`riccati_full`, `cubic_full`, `quartic_full`) to collapse redundant gauge
     parameters cleanly.
   - Pass `assumptions` (e.g. `"a != 0 && b != 0"`) and `domain` (`"complexes"`
     or `"reals"`).
   - Request `include_logs: true` when diagnosing unresolved branches or
     inspecting coefficient systems.
3. **`sem_verify_solution`** — Independently verify a candidate explicit
   `auxiliary_formula` against both the target equation and auxiliary ODE by
   fresh symbolic substitution.
4. **`sem_export_latex`** — Emit strictly separated LaTeX output:
   - `latex_content`: pure embeddable fragment (no preamble) suitable for
     `\input{solutions-content.tex}` inside any journal paper.
   - `latex_document` / `latex_wrapper`: standalone compilable `.tex` wrapper.

## Mathematical Guardrails

- **Always state exact parameter restrictions** returned in `conditions`,
  `domain_condition`, and `reality_condition`, separating non-degeneracy
  inequalities (`!= 0`) from algebraic compatibility equations.
- **Note degenerate strata** whenever a symbolic leading coefficient is guarded
  nonzero (e.g. `p2 != 0` excludes the linear auxiliary ODE; `g2^3 - 27*g3^2 = 0`
  reduces `\wp` to hyperbolic/rational limits; `K > 0` gives `\tanh/\coth`,
  `K < 0` gives `\tan/\cot`, `K = 0` gives `1/w`).
- **Never claim global completeness** beyond the declared ansatz and auxiliary
  equation. Report `coverage` and `unresolved_count` honestly.

## CLI Fallback (without MCP)

- Solve & export LaTeX from Wolfram directly:
  ```powershell
  wolframscript -file scripts/export-latex.wls --input kudryashov-2026 --mode content --output out-content.tex
  wolframscript -file scripts/export-latex.wls --input kudryashov-2026 --mode wrapper --content-file out-content.tex --output out-wrapper.tex
  wolframscript -file scripts/export-latex.wls --input kudryashov-2026 --mode standalone --output out.tex --compile
  ```
- Check the local installation with `sem doctor`. After connecting via MCP, call `sem_check_environment`.
