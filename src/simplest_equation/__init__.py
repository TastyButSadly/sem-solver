"""SimplestEquation: exact solutions of nonlinear ODEs/PDEs by the simplest-equation method.

Python front-end (library, command line, MCP server for LLM agents and a small local
web page) for the Wolfram Language paclet of the same name.

Quick start::

    from simplest_equation import Solver

    solver = Solver()                      # finds your Wolfram Engine automatically
    result = solver.solve("u''[z] - 2*u[z]^3 + 2*u[z] == 0",
                          auxiliary_equation="riccati", ansatz="a0 + a1*q[z]",
                          coefficients="a0, a1")
    for family in result.families:
        print(family.formula, "if", family.conditions)
"""

from .errors import (
    BridgeError,
    EngineError,
    EngineNotFoundError,
    EngineTimeoutError,
    InvalidRequestError,
    SemError,
)
from .latex_input import latex_to_wolfram
from .models import (
    ExportLatexRequest,
    PoleBalanceRequest,
    SolveRequest,
    VerifyRequest,
)
from .results import Family, Result, ScanSummary
from .solver import Solver
from .version import __version__

__all__ = [
    "Solver",
    "__version__",
    "Result",
    "Family",
    "ScanSummary",
    "latex_to_wolfram",
    "SolveRequest",
    "PoleBalanceRequest",
    "VerifyRequest",
    "ExportLatexRequest",
    "SemError",
    "EngineError",
    "EngineNotFoundError",
    "EngineTimeoutError",
    "BridgeError",
    "InvalidRequestError",
]
