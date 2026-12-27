# User Guide

## 1. Prerequisites

1. **Python 3.10+** — check with `python --version`.
2. **Wolfram Engine 14.0+** (or Mathematica) — <https://www.wolfram.com/engine/>
   - Run `wolframscript` once in a terminal to activate it with your Wolfram ID.

## 2. Installation

Use the [platform-specific quick start](../README.md#quick-start) to create a virtual environment and check the installation. For development, follow [Contributing](../CONTRIBUTING.md).

### Custom Wolfram Engine location

If `wolframscript` is installed outside `PATH`, set `SEM_WOLFRAMSCRIPT` (and optionally `SEM_WOLFRAM_KERNEL`):

- **Windows (PowerShell):**
  ```powershell
  $env:SEM_WOLFRAMSCRIPT = "C:\Program Files\Wolfram Research\WolframScript\wolframscript.exe"
  $env:SEM_WOLFRAM_KERNEL = "D:\App\Wolfram Engine\15.0\WolframKernel.exe"
  ```
- **macOS / Linux:**
  ```bash
  export SEM_WOLFRAMSCRIPT=/usr/local/bin/wolframscript
  ```

### First search

Run `sem solve "u'' - 2 u^3 + 2 u = 0" --summary -v`. The time limit is per
candidate. See [automatic and manual search](batch.md) for the Python API,
conditional unions and how to diagnose failed attempts.

### Reading automatic results

Automatic `solve` keeps the original families and their conditions in `result.data["runs"]`.
`result.solution_groups` provides the compact view used in the browser and report. This view uses projected groups when the kernel can remove
auxiliary parameters from the conditions without changing the displayed formula.
Parameters of the input equation, constants used by the formula, and symbols used
in restrictions that depend on the independent variable are retained. The kernel
uses exact elimination for supported polynomial conditions. If elimination is
unsupported or times out, the original conditions accompany that solution.

Specialized normal forms may summarize several parameterizations. The local web
interface lets you expand each form to inspect its admissible parameters and
original formulas. Select rendered math and copy it to obtain LaTeX.

### Testing a logarithmic derivative reduction

Use Solver.log_derivative_reduction to test whether a polynomial autonomous
ODE admits a reduction through u = q'/q. The result gives the auxiliary
equation, the joint parameter conditions, and the restriction q != 0.
An empty result means that the tested identity did not match. Automatic solve tries these reductions alongside pole-balance candidates. It
runs autonomous candidates and, for a variable coefficient, the zero-level
case when that case is autonomous. Pass detect_log_derivative=False for a
pole-balance comparison, or give manual relations to run only those relations.

## 3. Equation syntax (LaTeX & Wolfram)

Equations can be entered directly in LaTeX or in Wolfram Language notation:

| Mathematical expression | LaTeX input | Wolfram input |
| --- | --- | --- |
| $u'(z),\; u''(z),\; u''''(z)$ | `u'`, `u''`, `u^{(4)}` | `u'[z]`, `u''[z]`, `u''''[z]` |
| $u_t,\; u_x,\; u_{xxx}$ | `u_t`, `u_x`, `u_{xxx}` | `D[u[x,t], t]`, `D[u[x,t], x]`, `D[u[x,t], {x, 3}]` |
| $a u u_x = 0$ | `a u u_x = 0` | `a*u[x,t]*D[u[x,t], x] == 0` |
| $\tanh(z),\; \wp(z; g_2, g_3)$ | `\tanh(z)` | `Tanh[z]`, `WeierstrassP[z, {g2, g3}]` |
| $a \neq 0 \land b \neq 0$ | — (pass via `--assume`) | `a != 0 && b != 0` |

For PDEs, pass `--pde` (or `is_pde=True` in Python). Run `sem pole-balance` to compute dominant pole orders and suggested ansatz degrees.

## 4. Built-in auxiliary presets

| Preset | Auxiliary ODE | Solution classes |
| --- | --- | --- |
| `linear` | $q' = k q$ | Exponential profiles with a fresh symbolic rate |
| `riccati` | $q' = K - q^2$ | Hyperbolic, trigonometric, and rational waves |
| `riccati_full` | $q' = p_0 + p_1 q + p_2 q^2$ | Full 3-parameter Riccati flow (use with `--gauge`) |
| `bernoulli` | $q' = a_1 q + a_2 q^k$ | Bernoulli waves (default $k = 3$) |
| `cubic` | $(q')^2 = 4 q^3 - g_2 q - g_3$ | Weierstrass elliptic waves |
| `cubic_full` | $(q')^2 = p_0 + p_1 q + p_2 q^2 + p_3 q^3$ | General cubic elliptic family (use with `--gauge`) |
| `quartic` | $(q')^2 = q^4 + r q^2 + s q + t$ | Jacobi elliptic / quartic waves |
| `quartic_full` | $(q')^2 = p_0 + p_1 q + p_2 q^2 + p_3 q^3 + p_4 q^4$ | General quartic elliptic family (use with `--gauge`) |

Any custom Wolfram ODE in `q[z]` can also be passed directly, e.g. `--aux "q'[z] == 1 - q[z]^2"`.

## 5. Connecting to an AI assistant (MCP)

For automatic setup, [paste the installation prompt into your agent](../README.md#install-with-an-ai-agent).

### Agent setup

1. Use the open SimplestEquation checkout or clone the supplied GitHub URL into a persistent local folder. If neither is available, ask for the URL.
2. Create a dedicated Python 3.10+ virtual environment. From the repository root, run `python -m pip install .` using that environment's Python.
3. Register `simplest-equation` in the current client's MCP settings. Use stdio, the absolute path to the environment's Python executable and arguments `["-m", "simplest_equation", "mcp"]`. Preserve existing servers.
4. Check that `tools/list` returns the five tools below and call `sem_check_environment`. If Wolfram is ready, run `sem examples verify-tanh` in the same environment.
5. Report which checks passed. Distinguish a local server test from a connection verified inside the client. Flag any required restart or Wolfram activation.

### Manual setup

For manual setup, [install the package](../README.md#quick-start) and keep the virtual environment active. The MCP server is included. Run the command for your client to **print** its settings. This command does not install software or change any files.

| Client | Command |
| --- | --- |
| Claude Desktop | `sem mcp-config --client claude` |
| Cursor | `sem mcp-config --client cursor` |
| VS Code | `sem mcp-config --client vscode` |
| Antigravity | `sem mcp-config --client antigravity` |

Merge the `simplest-equation` entry into the file named in the output. Keep other servers and omit the comment lines starting with `#`. For clients with a form, run `sem mcp-config` and copy the absolute Python path into **Command**. Select **stdio** and enter three arguments in order — `-m`, `simplest_equation`, `mcp`.

Restart the client and ask it to call `sem_check_environment`. If the five tools appear but the Wolfram check fails, the server is connected. Follow [Troubleshooting](#6-troubleshooting) to enable calculations.

### MCP tools

1. `sem_check_environment` — verify Wolfram Engine and bridge readiness.
2. `sem_pole_balance` — dominant pole orders, leading equations, Fuchs indices, and suggested ansatzes.
3. `sem_solve` — full SEM solve returning structured families, parameter conditions, and LaTeX formulas.
4. `sem_verify_solution` — direct symbolic substitution check of a closed-form expression.
5. `sem_export_latex` — modular LaTeX report (`\input{...}` body + standalone `.tex` wrapper).

## 6. Troubleshooting

- **`wolframscript not found`** — install Wolfram Engine or set `SEM_WOLFRAMSCRIPT`.
- **License activation** — run `wolframscript` interactively once in a terminal and sign in with your Wolfram ID.
- **Large parametric systems** — increase the default of 300 seconds per candidate with `--time-limit 900` or pass `--gauge` with `*_full` presets.
- **`sem` not on `PATH`** — invoke via `python -m simplest_equation ...`.
