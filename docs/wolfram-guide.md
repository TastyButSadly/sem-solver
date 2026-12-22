# Using SimplestEquation directly in Wolfram Language

If you work in Mathematica or Wolfram Engine, you do not need Python at all.

## 1. Load or install the paclet

**Option A — Load from a checkout (no installation):**
```wl
PacletDirectoryLoad["/absolute/path/to/simplest-equation/SimplestEquation"];
Needs["SimplestEquation`"];
```

**Option B — Load the kernel file directly:**
```wl
Get["/absolute/path/to/simplest-equation/SimplestEquation/Kernel/SimplestEquation.wl"];
```

## 2. Minimal workflow (with readable logs and LaTeX output)

```wl
Needs["SimplestEquation`"];
Clear[u, q, z, a0, a1, a2, c0, sigma, a];

(* 1. Create the problem *)
problem = CreateProblem[
  <|"Equation" -> (u''[z] - 2 u[z]^3 + 2 u[z] == 0),
    "Target" -> u[z], "Variable" -> z|>,
  <|"Equation" -> (q'[z] == 1 - q[z]^2),
    "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z],
    "Coefficients" -> {a0, a1}|>
];

(* 2. Solve *)
result = SolveProblem[problem];

(* 3. Inspect the 5 readable stages (substitution, residual, coefficient system, Reduce, verification) *)
PrintSemSteps[result];

(* 4. Inspect verified families *)
SolutionFamilies[result]

(* 5. Export publication-ready LaTeX (embeddable body + standalone document) *)
texBody = ToLaTeXContent[result];
texDoc  = ToLaTeXWrapper[texBody, "Title" -> "phi^4 Equation", "Inline" -> True];
ExportLaTeX[result, "phi4.tex", "Mode" -> "Standalone"];
```

## 3. Trying different simplest equations and ansatzes

Because the auxiliary differential law and the ansatz are independent inputs, you can swap either one without changing the other:

| Construction | Auxiliary association | Ansatz association |
| --- | --- | --- |
| **Riccati / tanh** | `<|"Equation" -> (q'[z] == K - q[z]^2), "Target" -> q[z]|>` | `<|"Relation" -> a0 + a1 q[z] + a2 q[z]^2, "Coefficients" -> {a0, a1, a2}|>` |
| **Bernoulli** ($k = 3$) | `<|"Equation" -> (q'[z] == a1 q[z] + a2 q[z]^3), "Target" -> q[z]|>` | `<|"Relation" -> b0 + b1 q[z], "Coefficients" -> {b0, b1}|>` |
| **Weierstrass cubic** | `<|"Equation" -> (q'[z]^2 == 4 q[z]^3 - g2 q[z] - g3), "Target" -> q[z]|>` | `<|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>` |
| **Weierstrass with derivative** | `<|"Equation" -> (q'[z]^2 == 4 q[z]^3 - g2 q[z] - g3), "Target" -> q[z]|>` | `<|"Relation" -> a0 + a1 q[z] + b0 q'[z], "Coefficients" -> {a0, a1, b0}|>` |
| **Quartic / Jacobi** | `<|"Equation" -> (q'[z]^2 == q[z]^4 + r q[z]^2 + s q[z] + t), "Target" -> q[z]|>` | `<|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>` |
| **Logarithmic derivative ($G'/G$ / extended SEM)** | `<|"Equation" -> (q'''[z] == c q'[z] + A q[z]), "Target" -> q[z]|>` | `<|"Relation" -> a q'[z]/q[z], "Coefficients" -> {a}|>` |
| **Laurent ansatz** | any auxiliary equation | `LaurentAnsatz[q[z], {-2, 0}]` |
| **Rational ansatz** | any auxiliary equation | `RationalAnsatz[q[z], {1, 1}]` |

See [examples/diverse_constructions.wls](../examples/diverse_constructions.wls) for a runnable script that exercises these constructions.

## 4. Helpful utilities

- `PoleBalance[residual, u[z], z]` — dominant pole orders, leading equations, Fuchs indices.
- `ReducePDE[pde, u[x, t], y[z]]` — traveling-wave reduction with automatic exact integration.
- `AutoAnsatz[origAssoc, auxAssoc]` — suggests ansatzes automatically from pole balance.
- `GaugeNormalizeProblem[problem]` — removes redundant shift/scale parameters from free-coefficient auxiliary ODEs.
- `VerifySolution[problem, auxFormula, conditions]` — independent fresh-substitution check.
- `CertifyFamily[problem, family]` — attempts full non-empty local domain certification.
