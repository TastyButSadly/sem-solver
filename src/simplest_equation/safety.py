"""Best-effort guard against code injection through formula fields.

The Wolfram bridge turns strings into expressions with ``ToExpression``. That is exactly
what we need for maths, but a hostile string (for example one planted in a web page that an
AI assistant read) could call ``Run[...]`` or ``DeleteFile[...]``. Mathematical input never
needs those functions, so they are refused *before* anything reaches the kernel.

This is a defence-in-depth filter, **not** a sandbox: run untrusted workloads in a container
(see ``Dockerfile``).
"""

from __future__ import annotations

import re

from .errors import InvalidRequestError

_FORBIDDEN = (
    # processes / shell / system
    "Run", "RunProcess", "StartProcess", "KillProcess", "SystemOpen", "Quit", "Exit", "SetEnvironment",
    "CreateProcess", "ExternalEvaluate", "StartExternalSession", "ExternalFunction", "LinkLaunch", "Install",
    # files and network
    "Import", "ImportString", "Export", "ExportString", "Get", "Put", "PutAppend", "Save", "DumpSave", "BinaryWrite",
    "Write", "WriteString", "OpenWrite", "OpenAppend", "OpenRead", "Open", "Close", "Read", "ReadList", "ReadString",
    "DeleteFile", "DeleteDirectory", "CopyFile", "CopyDirectory", "RenameFile", "RenameDirectory", "CreateFile",
    "CreateDirectory", "SetDirectory", "URLRead", "URLExecute", "URLSubmit", "URLFetch", "URLSave", "HTTPRequest",
    "SocketConnect", "SocketOpen", "SendMail", "CloudDeploy", "CloudPut", "CloudExport", "Needs", "LoadLibrary",
    "LibraryFunctionLoad", "FindFile", "FileNames", "Directory", "FileExistsQ",
    # evaluation tricks
    "ToExpression", "Symbol", "Evaluate", "Unevaluated", "Names", "Context", "BeginPackage", "Begin", "Block",
    "Module", "With", "Function", "Apply", "Map", "Scan", "Thread", "Inactivate", "Activate", "CompoundExpression",
    "StringToStream", "Streams", "Unprotect", "Remove", "ClearAll", "Clear", "Set", "SetDelayed", "UpSet",
    "TagSet", "Hold", "ReleaseHold", "Pause", "Sleep", "TimeConstrained", "MemoryConstrained",
)
_PATTERN = re.compile(r"(?<![A-Za-z0-9$])(?:System`)?(" + "|".join(sorted(_FORBIDDEN, key=len, reverse=True)) + r")(?![A-Za-z0-9$])")
_MAX_LEN = 20_000


def check_formula(name: str, text: str) -> None:
    """Raise :class:`InvalidRequestError` if ``text`` is not plain mathematics."""
    if len(text) > _MAX_LEN:
        raise InvalidRequestError(f"Field `{name}` is too long ({len(text)} characters).")
    if "`" in text:
        raise InvalidRequestError(f"Field `{name}` must not contain backquote (Wolfram contexts are not allowed).")
    if ";" in text:
        raise InvalidRequestError(f"Field `{name}` must be a single expression (no `;`).")
    match = _PATTERN.search(text)
    if match:
        raise InvalidRequestError(
            f"Field `{name}` uses `{match.group(1)}`, which is not allowed in a formula.",
            hint="Only mathematical expressions are accepted (derivatives, powers, Tanh[z], WeierstrassP[...] ...).",
        )
