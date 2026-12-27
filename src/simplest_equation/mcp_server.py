"""Model Context Protocol (MCP) server over stdio, without third-party dependencies.

Start it with ``sem mcp`` (or ``python -m simplest_equation mcp``) and register the command in
an MCP-capable client (Claude Desktop, Cursor, VS Code, Antigravity, ...). ``sem mcp-config``
prints a ready-to-paste snippet.

Protocol notes: newline-delimited JSON-RPC 2.0 frames on stdin/stdout; *nothing else* may be
written to stdout, all diagnostics go to stderr.
"""

from __future__ import annotations

import json
import sys
from typing import Any, TextIO

from .errors import SemError
from .models import REQUESTS
from .solver import Solver
from .version import __version__

PROTOCOL_VERSION = "2024-11-05"
SERVER_NAME = "simplest-equation"

INSTRUCTIONS = (
    "Exact solutions of nonlinear ODEs/PDEs by Kudryashov's simplest-equation method (Wolfram engine). "
    "Use sem_solve with equation alone to plan all default flows, or pass auxiliaries and relations. "
    "Check failures, unresolved_count and runs. Read families for the formula, "
    "the parameter `conditions` under which it is valid, and a verification `status`; (4) report conditions "
    "honestly and never claim completeness beyond the chosen ansatz/auxiliary equation. Equations are written "
    "in Wolfram syntax: u''[z], D[u[x,t],{x,3}], ==, ^, Tanh[z]. Use sem_verify_solution to double-check any "
    "formula before presenting it."
)

_READ_ONLY = {"readOnlyHint": True, "destructiveHint": False, "idempotentHint": True, "openWorldHint": False}


def _schema(name, cls):
    schema = cls.json_schema()
    if name in {"sem_solve", "sem_export_latex"}:
        props = schema["properties"]
        props["auxiliary_equation"].pop("default", None)
        props["ansatz"].pop("default", None)
        props["coefficients"].pop("default", None)
        props["auxiliaries"] = {"type": "array", "minItems": 1, "items": {"type": "string"},
                                "description": "Presets or custom ODEs. Omit for all default flows."}
        props["relations"] = {"type": "array", "minItems": 1,
                              "items": {"type": "array", "items": {"type": "string"}, "minItems": 2, "maxItems": 2},
                              "description": "Pairs [expression, coefficients]. Omit to infer bases."}
    return schema


def _tool_list() -> list[dict[str, Any]]:
    tools = [
        {
            "name": name,
            "description": cls.DESCRIPTION,
            "inputSchema": _schema(name, cls),
            "annotations": _READ_ONLY,
        }
        for name, cls in REQUESTS.items()
    ]
    tools.append(
        {
            "name": "sem_check_environment",
            "description": "Check that Wolfram Engine and the solver bridge work. Call this first if any other tool fails.",
            "inputSchema": {"type": "object", "properties": {}},
            "annotations": _READ_ONLY,
        }
    )
    return tools


class McpServer:
    """Translates MCP JSON-RPC messages into :class:`Solver` calls."""

    def __init__(self, solver: Solver | None = None) -> None:
        self.solver = solver or Solver()

    # -- message handling ----------------------------------------------------------
    def handle(self, msg: dict[str, Any]) -> dict[str, Any] | None:
        msg_id = msg.get("id")
        method = msg.get("method", "")
        params = msg.get("params") or {}
        if msg_id is None or method.startswith("notifications/"):
            return None

        if method == "initialize":
            return self._ok(
                msg_id,
                {
                    "protocolVersion": params.get("protocolVersion", PROTOCOL_VERSION),
                    "capabilities": {"tools": {}},
                    "serverInfo": {"name": SERVER_NAME, "version": __version__},
                    "instructions": INSTRUCTIONS,
                },
            )
        if method == "ping":
            return self._ok(msg_id, {})
        if method == "tools/list":
            return self._ok(msg_id, {"tools": _tool_list()})
        if method == "tools/call":
            return self._call_tool(msg_id, params.get("name", ""), params.get("arguments") or {})
        return {"jsonrpc": "2.0", "id": msg_id, "error": {"code": -32601, "message": f"Method not found: {method}"}}

    def _call_tool(self, msg_id: Any, name: str, arguments: dict[str, Any]) -> dict[str, Any]:
        if name == "sem_check_environment":
            from .doctor import environment_report, run_checks

            checks = run_checks()
            payload = {"ok": all(c.ok for c in checks if c.required), **environment_report(checks)}
            return self._tool_result(msg_id, payload, is_error=not payload["ok"])
        if name not in REQUESTS:
            return {"jsonrpc": "2.0", "id": msg_id, "error": {"code": -32602, "message": f"Unknown tool: {name}"}}
        try:
            result = self.solver.call(name, arguments)
            return self._tool_result(
                msg_id,
                result.data,
                is_error=not result.ok,
                markdown=result.to_markdown() if result.ok else None,
            )
        except SemError as exc:
            # Environment / request problems: tell the agent what to do about it.
            payload = {"ok": False, "error": str(exc), "hint": exc.hint, "error_type": type(exc).__name__}
            return self._tool_result(msg_id, payload, is_error=True)
        except Exception as exc:  # noqa: BLE001 - never let a bug kill the server
            print(f"[simplest-equation] internal error: {exc!r}", file=sys.stderr)
            return self._tool_result(msg_id, {"ok": False, "error": f"Internal error: {exc}"}, is_error=True)

    # -- helpers -------------------------------------------------------------------
    @staticmethod
    def _ok(msg_id: Any, result: dict[str, Any]) -> dict[str, Any]:
        return {"jsonrpc": "2.0", "id": msg_id, "result": result}

    @classmethod
    def _tool_result(
        cls, msg_id: Any, payload: dict[str, Any], is_error: bool, markdown: str | None = None
    ) -> dict[str, Any]:
        content = [{"type": "text", "text": json.dumps(payload, ensure_ascii=False, indent=2)}]
        if markdown:
            content.append({"type": "text", "text": markdown})
        return cls._ok(msg_id, {"content": content, "isError": is_error})

    # -- transport -----------------------------------------------------------------
    def serve(self, stdin: TextIO | None = None, stdout: TextIO | None = None) -> int:
        stdin, stdout = stdin or sys.stdin, stdout or sys.stdout
        for raw in stdin:
            line = raw.strip()
            if not line:
                continue
            try:
                msg = json.loads(line)
                response = self.handle(msg) if isinstance(msg, dict) else None
            except json.JSONDecodeError:
                response = {"jsonrpc": "2.0", "id": None, "error": {"code": -32700, "message": "Parse error"}}
            if response is not None:
                stdout.write(json.dumps(response, ensure_ascii=False) + "\n")
                stdout.flush()
        return 0


def main() -> int:
    return McpServer().serve()


if __name__ == "__main__":
    raise SystemExit(main())
