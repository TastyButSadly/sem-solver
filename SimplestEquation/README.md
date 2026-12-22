# SimplestEquation Wolfram Language Paclet

Symbolic Wolfram Language core for N. A. Kudryashov's simplest-equation method.

## Quick Start

```wl
PacletDirectoryLoad[DirectoryName[$InputFileName]];
Needs["SimplestEquation`"];

Clear[u, q, z, a0, a1];
problem = CreateProblem[
  <|"Equation" -> (u''[z] - 2 u[z]^3 + 2 u[z] == 0), "Target" -> u[z], "Variable" -> z|>,
  <|"Equation" -> (q'[z] == 1 - q[z]^2), "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>
];

result = SolveProblem[problem];
PrintSemSteps[result];
SolutionFamilies[result]
```

See [../docs/wolfram-guide.md](../docs/wolfram-guide.md) and [../examples/quickstart_all_methods.wls](../examples/quickstart_all_methods.wls) for full usage examples.
