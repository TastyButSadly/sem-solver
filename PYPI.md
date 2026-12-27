# SEM Solver

Find exact solutions of nonlinear ordinary differential equations and traveling waves of partial differential equations using N. A. Kudryashov's simplest equation method. Inspect parameter conditions, check candidates by substitution and export the derivation to LaTeX.

[Explore the simplest equation method](https://tastybutsadly.github.io/sem-solver/#examples) · [Documentation](https://github.com/TastyButSadly/sem-solver#quick-start) · [Source code](https://github.com/TastyButSadly/sem-solver)

## Installation

Use Python 3.10 or later. Symbolic calculations require a separately installed and activated **Wolfram Engine or Mathematica 14+** with WolframScript available on your PATH. The Python package includes the Wolfram Language paclet and bridge.

```bash
python -m pip install simplest-equation
sem examples
sem doctor
```

## Automatic search

```python
from simplest_equation import Solver

result = Solver().solve("u'' - 2 u^3 + 2 u = 0")
print(result.summary())
```

This searches five flows and merges matching formulas with their joint conditions.
To plan bases for one flow pass `auxiliary_equation="riccati"`. Use `sem solve "u'' - 2 u^3 + 2 u = 0" --summary -v`
to watch progress. Each candidate has its own time limit.

## Verify a solution

Run the built-in example to check whether the hyperbolic tangent solves the nonlinear phi-four equation.

```bash
sem examples verify-tanh
```

Use `sem web` to open the local workspace or `sem mcp` to run the stdio MCP server. See the [user guide](https://github.com/TastyButSadly/sem-solver/blob/main/docs/user-guide.md) for input syntax, MCP configuration and troubleshooting.
