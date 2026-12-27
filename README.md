# ![SEM Solver — Find and verify exact solutions of nonlinear ODEs and PDEs. A modified KdV breather at successive times](docs/assets/kdv.png)

[![Python](https://img.shields.io/badge/python-3.10%2B-3776AB.svg)](pyproject.toml)
[![Wolfram Engine](https://img.shields.io/badge/Wolfram%20Engine-14.0%2B-DD1100.svg)](https://www.wolfram.com/engine/)
[![Dependencies](https://img.shields.io/badge/python%20dependencies-0-success.svg)](pyproject.toml)
[![MCP](https://img.shields.io/badge/MCP-stdio%20server-7C3AED.svg)](#65-ai-assistants-via-mcp)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](LICENSE)

**SEM Solver** helps you find exact solutions of nonlinear ODEs and traveling-wave solutions of nonlinear PDEs. Enter an equation in LaTeX or Wolfram Language to see which solution families the method finds, when they apply and whether they satisfy the original equation.

The solver automates the algebra behind **N. A. Kudryashov’s Simplest Equation Method (SEM)**. It matches coefficients, solves for unknown parameters and checks each candidate by direct substitution. You can inspect the intermediate equations and export the derivation to LaTeX.

The `SimplestEquation` paclet performs the symbolic calculations in **Wolfram Language**. Use it directly in Mathematica or work through the Python API, command line, local browser interface or MCP server.

[Project overview](https://tastybutsadly.github.io/sem-solver/) · [Quick start](#quick-start) · [Install with an AI agent](#install-with-an-ai-agent) · [Batch search](docs/batch.md) · [User guide](docs/user-guide.md) · [Wolfram Language](docs/wolfram-guide.md) · [Worked example](#4-worked-example-from-nonlinear-pde-to-exact-formula) · [Contributing](CONTRIBUTING.md)

## The idea behind the method

[Kudryashov’s method](https://arxiv.org/pdf/nlin/0406007#page=2) expresses a particular solution of the original equation in terms of the known general solution of a simpler, lower-order differential equation. Substitution then reduces the search for the unknown coefficients in this expression to solving a system of algebraic equations.

[See the five steps of the method](#2-how-the-simplest-equation-method-works) · [Explore other auxiliary equations](#3-supported-simplest-equations--ansatzes)

## Quick start

Solving requires an activated **[Wolfram Engine](https://www.wolfram.com/engine/) or Mathematica 14+**. For the CLI, browser and Python API, use **Python 3.10+** and make sure `wolframscript` runs in your terminal. If you use Mathematica directly, [load the paclet without Python](docs/wolfram-guide.md).

### Install with an AI agent

Paste this into a coding agent with terminal access on your computer.

```text
Install SEM Solver from https://github.com/TastyButSadly/sem-solver.git in a persistent
local folder. Follow the Agent setup section in docs/user-guide.md to
connect its MCP server to this app without replacing other servers.
Verify the connection and tell me if Wolfram needs activation.
```

[Try the MCP tools](#65-ai-assistants-via-mcp) once your agent has connected.

### Python package

In an active Python 3.10+ virtual environment, install from GitHub with Git available. For a local checkout, run `python -m pip install .` from its root instead.

```bash
python -m pip install git+https://github.com/TastyButSadly/sem-solver.git
sem doctor
sem examples verify-tanh
sem web
```

Prebuilt wheels and source archives are available in [GitHub Releases](https://github.com/TastyButSadly/sem-solver/releases/latest).

In the browser, choose **Examples → Linear equation** and click **Solve** for a short first calculation.

### Docker

Run the [Docker Hub image](https://hub.docker.com/r/flash003/sem-solver) for Linux AMD64.

```bash
docker run --rm flash003/sem-solver:latest examples
```

The image includes the Python CLI, paclet and MCP server. Symbolic calculations require a compatible Linux Wolfram installation and activation inside the container. A host installation alone does not provide them.

### Install manually

[Download and extract the ZIP](https://github.com/TastyButSadly/sem-solver/archive/refs/heads/main.zip) and open a terminal in the folder containing `pyproject.toml`, or clone with Git.

```bash
git clone https://github.com/TastyButSadly/sem-solver.git
cd sem-solver
```

**Windows · PowerShell**

```powershell
python -m venv .venv
.\.venv\Scripts\Activate.ps1
```

**macOS · Linux**

```bash
python3 -m venv .venv
source .venv/bin/activate
```

**All platforms**

```bash
python -m pip install .
sem examples
sem doctor
```

`sem examples` lists four examples even without a license. Once all checks pass, verify that $u(z)=\tanh z$ solves $u''-2u^3+2u=0$.

```bash
sem examples verify-tanh
```

Look for `Verified`. If you see `Residual = 0`, the identity holds but the solver has not certified a nonempty domain. To find solutions yourself, run `sem examples phi4` or open the local workspace with `sem web`.

[Installation help](#5-installation) · [CLI](#62-command-line-interface) · [Python](#63-python--jupyter) · [MCP](#65-ai-assistants-via-mcp)

## 1. Key Capabilities

- **Decoupled auxiliary ODE and ansatz.** Define the auxiliary differential equation for $q(z)$ and the substitution $u = \Phi(z, q, q')$ independently: polynomial series, derivative terms ($a_0 + a_1 q + b_0 q'$), logarithmic derivatives ($a\,q'/q$ on higher-order linear ODEs), negative Laurent powers ($q^{-m}$), rational expressions, and explicit $z$-dependence.
- **Full parametric branching across generic and degenerate strata.** Algebraic coefficient systems are solved symbolically over $\mathbb{C}$ via `Reduce`, capturing generic hyperbolic, trigonometric, and elliptic families together with boundary strata such as zero-discriminant rational limits ($K = 0$ in Riccati or $g_2^3 = 27 g_3^2$ in Weierstrass elliptic flows) and special balance subspaces.
- **Symbolic substitution verification.** Every reconstructed closed-form expression is verified by fresh symbolic differentiation in both the target ODE/PDE and the auxiliary ODE, returning structured formulas, parameter relations, and domain conditions.
- **Auditable derivation steps & publication-ready LaTeX.** Inspect all five symbolic stages (substituted ansatz, unreduced residual, polynomial coefficient system, `Reduce` branch conditions, and verified formulas) and export modular LaTeX (`\input{...}` fragments or standalone `.tex` manuscripts).
- **Unified LaTeX & Wolfram input across every interface.** Enter equations in standard LaTeX (`u_t + u u_x - \nu u_{xx} + \beta u_{xxx} = 0`) or Wolfram syntax from the browser UI, CLI, Python/Jupyter, Wolfram scripts, or MCP-enabled AI assistants.

---

## 2. How the Simplest Equation Method Works

Given a nonlinear PDE $F(u, u_t, u_x, u_{xx}, u_{xxx}, \dots; \theta) = 0$ with symbolic parameters $\theta$, the solver executes five symbolic stages:

```mermaid
flowchart LR
    A["1. PDE / ODE Input<br/>(LaTeX or Wolfram)"] --> B["2. Traveling-Wave &<br/>Pole Balance (p, Fuchs)"]
    B --> C["3. Auxiliary Flow q(z)<br/>& Ansatz u = Φ(z, q, q')"]
    C --> D["4. Coefficient System<br/>& Parametric Reduce"]
    D --> E["5. Reconstruction &<br/>Symbolic Verification"]
```

1. **Traveling-wave reduction (`ReducePDE`).** The traveling-wave coordinate $u(x, t) = y(z)$, $z = x - C_0 t$ (or a user-defined wave variable) reduces the PDE to an ODE in $y(z)$ and integrates exact derivatives with explicit integration constants $C_1, C_2$.
2. **Dominant pole balance (`PoleBalance`).** Balancing the leading nonlinear and dispersive terms under $y(z) \sim a_0 (z - z_0)^{-p}$ determines admissible pole orders $p \in \mathbb{N}$, leading amplitudes $a_0$, and the Fuchs polynomial / indices, selecting the truncation degree $N$ of the ansatz.
3. **Elimination along the auxiliary differential flow (`CompileProblem`).** For an auxiliary function $q(z)$ satisfying a *simplest equation* with known closed-form solutions—such as $q' = P(q)$ or $(q')^2 = P(q)$—repeated differentiation of $y(z) = \Phi(z, q(z), q'(z))$ along the flow reduces the target ODE to a polynomial or rational identity in $(q, q')$.
4. **Algebraic coefficient matching (`IdentityConditions`).** Equating coefficients of independent powers of $q$ and $q'$ to zero yields an overdetermined algebraic system in the ansatz coefficients, wave speed $C_0$, auxiliary parameters, and equation parameters $\theta$, solved symbolically with `Reduce`.
5. **Closed-form reconstruction & verification (`SolveProblem`).** On each consistent parameter branch, the auxiliary ODE is integrated (covering both projective constant charts and degenerate zero-discriminant limits), substituted into $\Phi$, and checked by direct symbolic differentiation in the original equation.

---

## 3. Supported Simplest Equations & Ansatzes

### Built-in auxiliary ODE presets

| Preset | Auxiliary differential equation | Solution classes reconstructed |
| :--- | :--- | :--- |
| `riccati` | $q'(z) = K - q(z)^2$ | Hyperbolic ($\tanh$, $\coth$), trigonometric ($\tan$, $\cot$), and rational ($K = 0$) waves |
| `riccati_full` | $q'(z) = p_0 + p_1 q(z) + p_2 q(z)^2$ | Full 3-parameter quadratic flow across $\Delta > 0$, $\Delta < 0$, and $\Delta = 0$ (with optional gauge fixing) |
| `bernoulli` | $q'(z) = a_1 q(z) + a_2 q(z)^k \quad (k \ge 2)$ | Asymmetric exponential fronts, kinks, and algebraic waves |
| `cubic` | $(q'(z))^2 = 4 q(z)^3 - g_2 q(z) - g_3$ | Weierstrass elliptic waves $\wp(z + z_0; g_2, g_3)$ and degenerate limits ($g_2^3 = 27 g_3^2$) |
| `cubic_full` | $(q'(z))^2 = p_0 + p_1 q + p_2 q^2 + p_3 q^3$ | General cubic elliptic family (with affine gauge fixing) |
| `quartic` | $(q'(z))^2 = q(z)^4 + r q(z)^2 + s q(z) + t$ | Jacobi elliptic cnoidal pulses, periodic waves, and solitary-wave limits |
| `quartic_full` | $(q'(z))^2 = p_0 + p_1 q + p_2 q^2 + p_3 q^3 + p_4 q^4$ | Full 5-parameter quartic elliptic family |
| *Custom ODE* | Any explicit Wolfram ODE in `q[z]` | Higher-order linear ODEs $q'' + \alpha q' + \beta q = 0$, $q''' - \kappa q' = 0$ ($G'/G$ and extended $q'/q$ methods), or custom nonlinear flows |

### Supported ansatz structures $u = \Phi(z, q, q')$

- **Classical polynomial series:** $\displaystyle \sum_{k=0}^{N} a_k q(z)^k$ (`polynomial_degree=N` or `--degree N`).
- **Derivative-coupled elliptic / Riccati ansatz:** $a_0 + a_1 q(z) + b_0 q'(z)$ and general polynomials in $(q, q')$.
- **Laurent & negative-power ansatzes:** $\displaystyle \sum_{k=-M}^{N} a_k q(z)^k$, e.g., $a_{-2} q(z)^{-2} + a_0 + a_2 q(z)^2$.
- **Logarithmic-derivative ($G'/G$ and Kudryashov extended $q'/q$):** $a_0 + a_1 \dfrac{q'(z)}{q(z)}$ and polynomials in $q'(z)/q(z)$.
- **Explicit coordinate dependence:** Rational coefficients in $z$ (`Autonomy -> "ExplicitVariable"`).

---

## 4. Worked Example: From Nonlinear PDE to Exact Formula

Consider the parametric **Korteweg–de Vries–Burgers (KdV–Burgers)** equation combining nonlinearity, dissipation ($\nu$), and dispersion ($\beta$):

$$u_t + u\,u_x - \nu\,u_{xx} + \beta\,u_{xxx} = 0, \qquad \nu \neq 0,\; \beta \neq 0.$$

Solve directly from the LaTeX expression in Python:

```python
from simplest_equation import Solver

solver = Solver()

# 1. Compute dominant pole balance on the traveling-wave reduction
pb = solver.pole_balance(
    r"u_t + u u_x - \nu u_{xx} + \beta u_{xxx} = 0",
    target="u[x, t]",
    is_pde=True,
    assumptions="nu != 0 && beta != 0",
)
print("Pole orders:", [b["order"] for b in pb.data["pole_balance"]])  # -> [2]

# 2. Solve with the Riccati preset q'(z) = K - q(z)^2 and polynomial degree N = 2
res = solver.solve(
    r"u_t + u u_x - \nu u_{xx} + \beta u_{xxx} = 0",
    target="u[x, t]",
    is_pde=True,
    auxiliary_equation="riccati",
    ansatz="a0 + a1*q[z] + a2*q[z]^2",
    coefficients="a0, a1, a2",
    assumptions="nu != 0 && beta != 0",
)
print(res.to_markdown())
```

### Derived output

1. **Traveling-wave reduction ($z = x - C_0 t$, integrated once):**
   $$-C_0\,y(z) + \frac{1}{2} y(z)^2 - \nu\,y'(z) + \beta\,y''(z) + C_1 = 0.$$
2. **Pole balance:** Balancing $\frac{1}{2} y^2$ ($2p$) against $\beta y''$ ($p + 2$) gives pole order $p = 2$, leading amplitude $a_0 = -12\beta$, and Fuchs indices $\{-1, 6\}$.
3. **Traveling wave.** Set $K=\nu^2/(100\beta^2)$ and $q(z)=\sqrt{K}\,\tanh(\sqrt{K}(z+z_0))$. Then $q'=K-q^2$, and the following profile solves the original PDE.

   $$u(x,t)=C_0+\frac{3\nu^2}{25\beta}-\frac{12\nu}{5}q(z)-12\beta q(z)^2.$$

   The sign of the linear term follows from the coefficient of $q^3$ in the integrated equation. Replacing $\tanh$ with $\coth$ gives a second profile away from its poles.

---

## 5. Installation

Follow the [quick start](#quick-start) for a local installation. In a new terminal, repeat just the activation command. If PowerShell blocks activation, use `.\.venv\Scripts\python.exe -m pip install .` and `.\.venv\Scripts\sem.exe doctor` directly.

- If `wolframscript` is missing, [configure its path](docs/user-guide.md#custom-wolfram-engine-location).
- If the kernel reports `expired password`, renew or reactivate the Wolfram license. Check that `wolframscript -code "1+1"` prints `2`, then repeat `sem doctor`.
- For an editable installation and tests, see [Contributing](CONTRIBUTING.md).

## 6. Usage

### 6.1 Interactive Browser Workspace

```bash
sem web
```

Launches a local web workspace at `http://127.0.0.1:8765/`:

- Enter an equation in **LaTeX** or **Wolfram Language** with a live math preview. Choose **PDE · Traveling wave** to reduce a PDE to an ODE.
- Open **Simplest equations** to choose auxiliary equations, or **Settings** for assumptions and a custom relation.
- Expand a formula to see its parameters and restrictions. A plot loads when admissible parameters can be found.
- Open **Export** to download LaTeX source or a PDF. PDF export requires [Tectonic](https://tectonic-typesetting.github.io/) on PATH.
- Use **History** to reopen a recent calculation on the same machine.

### 6.2 Command-Line Interface

```bash
# Solve a nonlinear ODE in LaTeX or Wolfram notation
sem solve "u'' - 2 u^3 + 2 u = 0"

# Compute dominant pole balance on a parametric PDE
sem pole-balance "u_t + a u u_x + c u_{xxx} = 0" --pde --assume "a != 0 && c != 0"

# Solve a PDE and emit LaTeX or Markdown
sem solve "u_t + a u u_x + c u_{xxx} = 0" --pde --aux riccati --ansatz "a0 + a1*q[z] + a2*q[z]^2" --coeffs "a0, a1, a2" --assume "a != 0 && c != 0" --format latex

# Scan multiple auxiliary presets (Riccati, Bernoulli, Weierstrass cubic, quartic)
sem scan "u'' - 2 u^3 + 2 u = 0"
sem scan "u'[z] == a*u[z]" --flow "q'[z] == k*q[z]" --json

# Save successful attempts, then resume after interruption
sem solve "u'' - 2 u^3 + 2 u = 0" --checkpoint search.json --summary -v
sem resume search.json --json

# Verify a closed-form expression by direct symbolic substitution
sem verify "u''[z] - 2 u[z]^3 + 2 u[z] == 0" --ansatz "a0 + a1*q[z]" --coeffs "a0, a1" --aux "q'[z] == 1 - q[z]^2" --formula "Tanh[z]" --conditions "a0 == 0 && a1 == 1"
```

### 6.3 Python & Jupyter

```python
from simplest_equation import Solver

solver = Solver()

# Default search tries five flows. Each candidate gets its own time budget.
result = solver.solve("u'' - 2 u^3 + 2 u = 0")
print(result.summary())
for problem in result.failures:
    print(problem)

print(len(result.solution_groups), "compact formula groups")
for fam in result.verified_families:
    print(fam.status, "|", fam.formula, "| LaTeX:", fam.formula_latex)

# In Jupyter notebooks, `result` renders formatted Markdown + LaTeX automatically.
tex = solver.export_latex("u'' - 2 u^3 + 2 u = 0", auxiliary_equation="riccati")
print(tex.latex_content)
```

[Automatic and manual searches](docs/batch.md) explains how to select flows,
supply custom relations, read joint conditions and inspect partial results.
To restrict planning to one flow pass `auxiliaries=["riccati"]`. For exactly
one attempt also specify an explicit relation. [Changes in 0.6.0](CHANGELOG.md).

### 6.4 Wolfram Language

Load the `SimplestEquation` paclet directly in Mathematica or `wolframscript`:

```wl
PacletDirectoryLoad["/absolute/path/to/simplest-equation/SimplestEquation"];
Needs["SimplestEquation`"];

Clear[u, q, z, a0, a1];
problem = CreateProblem[
  <|"Equation" -> (u''[z] - 2 u[z]^3 + 2 u[z] == 0), "Target" -> u[z], "Variable" -> z|>,
  <|"Equation" -> (q'[z] == 1 - q[z]^2), "Target" -> q[z]|>,
  <|"Relation" -> a0 + a1 q[z], "Coefficients" -> {a0, a1}|>
];

result = SolveProblem[problem];
PrintSemSteps[result];           (* prints all 5 symbolic derivation stages *)
result["Families"]               (* verified formulas, parameter rules, and conditions *)
ToLaTeXContent[problem, result]  (* embeddable LaTeX fragment for \input{...} *)
```

Run the showcase covering Riccati, Bernoulli, Weierstrass cubic, derivative ansatz, quartic, extended $q'/q$, `ReducePDE`, `PoleBalance`, `PrintSemSteps`, and LaTeX export:

```bash
wolframscript -file examples/quickstart_all_methods.wls
```

### 6.5 AI Assistants via MCP

[Install with an AI agent](#install-with-an-ai-agent) or use the [manual setup instructions](docs/user-guide.md#5-connecting-to-an-ai-assistant-mcp).

**Try it after connecting** — ask the agent to “Use SimplestEquation to verify that $u(z)=\tanh z$ solves $u''-2u^3+2u=0$ and show the residual.”

The server is part of the Python package. It runs locally and needs no API key. Symbolic calculations require an activated Wolfram Engine or Mathematica 14+.

Exposed MCP tools:
- `sem_check_environment` — check Wolfram Engine and symbolic bridge readiness.
- `sem_pole_balance` — compute dominant pole orders, leading equations, Fuchs indices, and suggested ansatzes.
- `sem_solve` — run the SEM pipeline and return structured JSON + LaTeX formulas and parameter conditions.
- `sem_verify_solution` — verify a candidate closed-form formula by symbolic substitution.
- `sem_export_latex` — generate separated `\input{...}` report content and a standalone `.tex` document.

---

## 7. Documentation & License

### Guides & tests
- [User Guide (syntax table, presets, MCP configuration, troubleshooting)](docs/user-guide.md)
- [Wolfram Language Paclet Guide](docs/wolfram-guide.md)
- [Wolfram Showcase Scripts (`examples/`)](examples/quickstart_all_methods.wls)
- [Contributing](CONTRIBUTING.md)

```bash
pip install -e ".[dev]"
ruff check src tests
pytest -m "not wolfram"
pytest -m wolfram
```

### License

Released under the [MIT License](LICENSE).
