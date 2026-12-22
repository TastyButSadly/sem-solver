"""Ready-to-run examples shown by ``sem examples`` and in the web page."""

from __future__ import annotations

from typing import Any

EXAMPLES: dict[str, dict[str, Any]] = {
    "phi4": {
        "title": "phi^4 kink: u'' = 2u^3 - 2u (ODE)",
        "tool": "sem_solve",
        "arguments": {
            "equation": "u''[z] - 2*u[z]^3 + 2*u[z] == 0",
            "auxiliary_equation": "riccati",
            "ansatz": "a0 + a1*q[z]",
            "coefficients": "a0, a1",
            "include_latex": False,
        },
    },
    "kdv": {
        "title": "Korteweg-de Vries PDE, parameters symbolic",
        "tool": "sem_solve",
        "arguments": {
            "equation": "D[u[x,t],t] + a*u[x,t]*D[u[x,t],x] + c*D[u[x,t],{x,3}] == 0",
            "target": "u[x,t]",
            "is_pde": True,
            "auxiliary_equation": "riccati",
            "assumptions": "a != 0 && c != 0",
            "include_latex": False,
        },
    },
    "ks-balance": {
        "title": "Kuramoto-Sivashinsky: which ansatz? (pole balance)",
        "tool": "sem_pole_balance",
        "arguments": {
            "equation": "y''''[z] + sigma*y'''[z] + y''[z] - c0*y'[z] + a*y[z]*y'[z] == 0",
            "target": "y[z]",
            "assumptions": "a != 0",
        },
    },
    "verify-tanh": {
        "title": "Check that tanh solves phi^4",
        "tool": "sem_verify_solution",
        "arguments": {
            "equation": "u''[z] - 2*u[z]^3 + 2*u[z] == 0",
            "auxiliary_equation": "q'[z] == 1 - q[z]^2",
            "ansatz": "a0 + a1*q[z]",
            "coefficients": "a0, a1",
            "auxiliary_formula": "Tanh[z]",
            "conditions": "a0 == 0 && a1 == 1",
        },
    },
}
