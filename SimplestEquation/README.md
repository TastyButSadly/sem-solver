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

## Coefficient strategies

    result = SolveProblem[problem, "CoefficientStrategy" -> "GroebnerBasis"];
    First[result["Analyses"]]["Condition"]

The default is "AlgebraicFirst". "Direct" calls Reduce without preliminary
linear elimination. "GroebnerBasis" reduces exact rational polynomial
equalities using degree reverse lexicographic order before Reduce. It keeps
nonzero factors, inequalities and other constraints, then checks the
auxiliary initial state on each branch. This can help when solving for
unknown Weierstrass invariants. It uses the same TimeLimit as the other
strategies. IdentityConditions accepts the same option.

    wolframscript -file SimplestEquation/Tests/GroebnerStrategy.wls
