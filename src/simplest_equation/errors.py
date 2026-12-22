"""Exception hierarchy.

Mathematical outcomes ("no solution found", "residual not zero") are *not* exceptions:
they are returned as a :class:`~simplest_equation.results.Result` with ``ok == False``.
Exceptions are reserved for problems with the environment or with the request itself.
"""

from __future__ import annotations


class SemError(Exception):
    """Base class for all errors raised by this package."""

    #: Short, user-facing advice on how to fix the problem (shown by the CLI).
    hint: str = ""

    def __init__(self, message: str, hint: str = "") -> None:
        super().__init__(message)
        if hint:
            self.hint = hint


class InvalidRequestError(SemError):
    """The request is malformed (missing field, wrong type, unknown option)."""


class EngineError(SemError):
    """The Wolfram Engine could not be used."""


class EngineNotFoundError(EngineError):
    """``wolframscript`` / the Wolfram kernel was not found on this computer."""


class EngineTimeoutError(EngineError):
    """The Wolfram computation exceeded its wall-clock budget."""


class BridgeError(EngineError):
    """The Wolfram side crashed or returned something that is not valid JSON."""
