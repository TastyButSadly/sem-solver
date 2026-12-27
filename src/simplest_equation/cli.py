"""Command line interface: ``sem <command>``."""

from __future__ import annotations

import argparse
import json
import logging
import shutil
import sys
from pathlib import Path
from typing import Any

from .batch import DEFAULT_FLOWS
from .errors import SemError
from .examples import EXAMPLES
from .models import AUX_PRESETS, DEFAULT_TIME_LIMIT
from .solver import Solver

EPILOG = """\
examples:
  sem doctor                                   check that everything is installed
  sem solve "u''[z] - 2*u[z]^3 + 2*u[z] == 0"  solve a nonlinear ODE
  sem solve "D[u[x,t],t] + u[x,t]*D[u[x,t],x] + D[u[x,t],{x,3}] == 0" --pde
  sem pole-balance "y''''[z] + y''[z] + y[z]*y'[z] == 0" --target "y[z]"
  sem web                                      open the point-and-click page
  sem mcp-config --client claude               connect an AI assistant
"""


def _common(p: argparse.ArgumentParser) -> None:
    p.add_argument("equation", help="equation in Wolfram or LaTeX syntax, e.g. \"u'' - 2 u^3 + 2 u = 0\"")
    p.add_argument("--input-format", choices=["auto", "wolfram", "latex"], default="auto",
                   help="input equation syntax (default: auto-detect LaTeX vs Wolfram)")
    p.add_argument("--target", default=None, help="unknown function (default u[z], or u[x,t] with --pde)")
    p.add_argument("--pde", action="store_true", help="the equation is a PDE (traveling-wave reduction is automatic)")
    p.add_argument("--wave", default=None, metavar="EXPR", help='traveling-wave coordinate, e.g. "x - c0*t"')
    p.add_argument("--aux", default="riccati", metavar="NAME_OR_ODE",
                   help="one preset or custom ODE in q[z]. Presets: " + ", ".join(AUX_PRESETS))
    p.add_argument("--assume", default="True", metavar="EXPR", help='assumptions on parameters, e.g. "a != 0 && c != 0"')
    p.add_argument("--reals", action="store_true", help="look for real solutions (default: complex)")
    p.add_argument("--format", choices=["text", "markdown", "latex", "json"], default="text", dest="output_format",
                   help="output format (default: text; 'markdown' emits LaTeX math blocks $$...$$)")
    p.add_argument("--json", action="store_true", dest="as_json", help="shorthand for --format json")


def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(
        prog="sem",
        description="Exact solutions of nonlinear ODEs/PDEs by the simplest-equation method.",
        epilog=EPILOG,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    sub = ap.add_subparsers(dest="command", metavar="<command>")

    doctor = sub.add_parser("doctor", help="check the installation (Wolfram Engine, files, activation)")

    doctor.add_argument("--json", action="store_true", dest="as_json")
    p = sub.add_parser("solve", help="find exact solutions")
    _common(p)
    p.set_defaults(aux=None)
    p.add_argument("--checkpoint", metavar="FILE", help="save or resume this exact search")
    resume = sub.add_parser("resume", help="restart a local checkpoint")
    resume.add_argument("checkpoint")
    resume.add_argument("--json", action="store_true", dest="as_json")
    p.add_argument("--summary", action="store_true", help="print counts instead of all formulas")
    p.add_argument("--verbose", "-v", action="store_true", help="show plans and progress on stderr")
    p.add_argument("--flow", action="append", help="preset or auxiliary ODE, repeat for automatic search over several flows")
    p.add_argument("--relation", action="append", nargs=2, metavar=("EXPR", "COEFFS"), help="repeat for several manual bases")
    p.add_argument("--ansatz", default="auto", help='u = F(q), e.g. "a0 + a1*q[z]"; default: chosen automatically')
    p.add_argument("--coeffs", default="", help='ansatz coefficients, e.g. "a0, a1"')
    p.add_argument("--gauge", action="store_true", help="remove redundant shift/scale freedom of *_full auxiliary equations")
    p.add_argument("--time-limit", type=float, default=DEFAULT_TIME_LIMIT, help="seconds per candidate (default %(default)g)")
    p.add_argument("--latex", metavar="FILE", help="also write LaTeX: FILE (standalone) and FILE-content.tex (body only)")
    p.add_argument("--logs", action="store_true", help="include solver steps and unresolved branches")

    p = sub.add_parser("pole-balance", help="leading-order analysis and ansatz suggestions")
    _common(p)

    p = sub.add_parser("scan", help="try several auxiliary presets and print a comparison table")
    _common(p)
    p.set_defaults(aux=None)
    p.add_argument("--flow", action="append", help="custom auxiliary ODE (repeat for multiple flows)")
    p.add_argument("--auxiliaries", default=",".join(DEFAULT_FLOWS),
                   help="comma-separated list of auxiliary presets to try")
    p.add_argument("--time-limit", type=float, default=DEFAULT_TIME_LIMIT, help="seconds per candidate (default %(default)g)")

    p = sub.add_parser("verify", help="check a candidate formula by substitution")
    p.add_argument("equation")
    p.add_argument("--ansatz", required=True)
    p.add_argument("--coeffs", required=True)
    p.add_argument("--formula", required=True, help='candidate auxiliary solution, e.g. "Tanh[z]"')
    p.add_argument("--aux", default="riccati")
    p.add_argument("--conditions", default="True")
    p.add_argument("--json", action="store_true", dest="as_json")

    p = sub.add_parser("examples", help="list or run built-in examples")
    p.add_argument("name", nargs="?", choices=sorted(EXAMPLES), help="example to run (omit to list)")
    p.add_argument("--json", action="store_true", dest="as_json")

    p = sub.add_parser("mcp", help="run the MCP server on stdio (for AI assistants)")

    p = sub.add_parser("mcp-config", help="print the configuration snippet for an MCP client")
    p.add_argument("--client", choices=["claude", "cursor", "vscode", "antigravity", "generic"], default="generic")
    p.add_argument("--uvx", action="store_true", help="use `uvx` instead of this Python interpreter")

    p = sub.add_parser("web", help="start a local web page (no internet needed)")
    p.add_argument("--port", type=int, default=8765)
    p.add_argument("--no-browser", action="store_true")
    return ap


# ---- command implementations ---------------------------------------------------------
def _options(args: argparse.Namespace) -> dict[str, Any]:
    opts: dict[str, Any] = {
        "input_format": args.input_format,
        "target": args.target or ("u[x,t]" if args.pde else "u[z]"),
        "is_pde": args.pde,
        "auxiliary_equation": args.aux,
        "assumptions": args.assume,
        "domain": "reals" if args.reals else "complexes",
    }
    if args.wave:
        opts["wave_substitution"] = args.wave
    return opts


def _emit(result, as_json: bool, output_format: str = "text") -> int:
    fmt = "json" if as_json else output_format
    print(result.render(fmt))
    return 0 if result.ok else 1


def _cmd_solve(args: argparse.Namespace) -> int:
    opts = _options(args)
    if args.verbose:
        logging.basicConfig(level=logging.INFO, format="%(message)s")
    need_latex = bool(args.latex) or args.output_format in ("latex", "markdown")
    if args.aux is None:
        opts.pop("auxiliary_equation")
    if args.ansatz != "auto" or args.coeffs:
        opts.update(ansatz=args.ansatz, coefficients=args.coeffs)
    opts.update(auxiliaries=args.flow, relations=args.relation, gauge_normalize=args.gauge,
                time_limit=args.time_limit, include_logs=args.logs, include_latex=need_latex)
    res = Solver().solve(args.equation, checkpoint=args.checkpoint, **opts)
    if res.ok and args.latex:
        if not res.latex_document or not res.latex_content:
            print("No complete LaTeX report available. Inspect individual runs with --json.", file=sys.stderr)
            return 1
        out = Path(args.latex)
        if res.latex_document:
            out.write_text(res.latex_document, encoding="utf-8")
        if res.latex_content:
            out.with_name(out.stem + "-content.tex").write_text(res.latex_content, encoding="utf-8")
        print(f"LaTeX written to {out} (+ {out.stem}-content.tex)\n", file=sys.stderr)
    if args.summary and not args.as_json and args.output_format == "text":
        print(res.summary())
        return 0 if res.ok else 1
    return _emit(res, args.as_json, args.output_format)


def _cmd_pole(args: argparse.Namespace) -> int:
    opts = _options(args)
    opts.pop("domain")
    return _emit(Solver().pole_balance(args.equation, **opts), args.as_json, args.output_format)


def _cmd_scan(args: argparse.Namespace) -> int:
    opts = _options(args)
    opts.pop("auxiliary_equation", None)
    opts["time_limit"] = args.time_limit
    presets = [p.strip() for p in args.auxiliaries.split(",") if p.strip()]
    summary = Solver().scan(args.equation, auxiliaries=args.flow or ([args.aux] if args.aux else presets),
                            relations="auto", **opts)
    fmt = "json" if args.as_json else args.output_format
    if fmt == "markdown":
        print(summary.to_markdown())
    elif fmt == "json":
        data = {"runs": [{"flow": p, **r.data} for p, r in summary.entries], "union": summary.union}
        print(json.dumps(data, ensure_ascii=False, indent=2))
    else:
        print(summary.to_text())
    return 0


def _cmd_verify(args: argparse.Namespace) -> int:
    res = Solver().verify(args.equation, args.ansatz, args.coeffs, args.formula,
                          auxiliary_equation=args.aux, conditions=args.conditions)
    return _emit(res, args.as_json)


def _cmd_examples(args: argparse.Namespace) -> int:
    if not args.name:
        for key, ex in EXAMPLES.items():
            print(f"{key:14s} {ex['title']}")
        print("\nRun one with:  sem examples <name>")
        return 0
    ex = EXAMPLES[args.name]
    print(f"# {ex['title']}\n# {ex['tool']}: {json.dumps(ex['arguments'], ensure_ascii=False)}\n", file=sys.stderr)
    return _emit(Solver().call(ex["tool"], ex["arguments"]), args.as_json)


def _cmd_mcp_config(args: argparse.Namespace) -> int:
    if args.uvx and shutil.which("uvx"):
        server = {"command": "uvx", "args": ["--from", "simplest-equation", "sem", "mcp"]}
    else:
        server = {"command": sys.executable, "args": ["-m", "simplest_equation", "mcp"]}
    key = "servers" if args.client == "vscode" else "mcpServers"
    snippet = {key: {"simplest-equation": server}}
    where = {
        "claude": "Claude Desktop: Settings > Developer > Edit Config (claude_desktop_config.json)",
        "cursor": "Cursor: ~/.cursor/mcp.json (or Settings > MCP)",
        "vscode": "VS Code: .vscode/mcp.json in your project",
        "antigravity": "Antigravity: Agent panel > MCP servers > Manage > View raw config",
        "generic": "Any MCP client: add this server entry to its MCP configuration",
    }[args.client]
    print(f"# {where}\n# Merge this into the existing file, then restart the application.", file=sys.stderr)
    print(json.dumps(snippet, indent=2))
    return 0


def _cmd_doctor(args: argparse.Namespace) -> int:
    from .doctor import format_report, run_checks

    checks = run_checks()
    from .doctor import environment_report

    print(json.dumps(environment_report(checks), indent=2) if args.as_json else format_report(checks))
    return 0 if all(c.ok for c in checks if c.required) else 1


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    if not args.command:
        parser.print_help()
        return 0
    try:
        if args.command == "mcp":
            from .mcp_server import McpServer

            return McpServer().serve()
        if args.command == "web":
            from .webui import serve

            return serve(port=args.port, open_browser=not args.no_browser)
        handlers = {
            "doctor": _cmd_doctor,
            "solve": _cmd_solve,
            "resume": lambda a: _emit(Solver().resume(a.checkpoint), a.as_json, "text"),
            "pole-balance": _cmd_pole,
            "scan": _cmd_scan,
            "verify": _cmd_verify,
            "examples": _cmd_examples,
            "mcp-config": _cmd_mcp_config,
        }
        return handlers[args.command](args)
    except SemError as exc:
        print(f"Error: {exc}", file=sys.stderr)
        if exc.hint:
            print(f"How to fix: {exc.hint}", file=sys.stderr)
        return 2
    except KeyboardInterrupt:
        return 130


if __name__ == "__main__":
    raise SystemExit(main())
