"""A clean local web page: type an equation in LaTeX or Wolfram syntax, inspect verified cards.

Uses only the Python standard library. Listens on 127.0.0.1 and requires a per-run secret
token plus a matching ``Host`` header. Bundled KaTeX renders mathematics offline.
"""

from __future__ import annotations

import base64
import json
import secrets
import shutil
import sqlite3
import subprocess
import tempfile
import threading
import webbrowser
from collections import OrderedDict
from functools import lru_cache
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from typing import Any

from .batch import DEFAULT_FLOWS
from .compact import preferred_solution_group_key
from .errors import SemError
from .examples import EXAMPLES
from .models import DEFAULT_TIME_LIMIT
from .report import render_union
from .results import Result
from .solver import Solver
from .web_history import WebHistory

_UI = Path(__file__).with_name("ui")
_ASSETS = {
    "/ui/" + path.relative_to(_UI).as_posix(): path
    for path in _UI.rglob("*")
    if path.suffix in {".css", ".woff2", ".js", ".svg"} and path.name != "app.js"
}


def _asset(name: str) -> str:
    return (_UI / name).read_text(encoding="utf-8-sig")


def _render(token: str, initial: str = "") -> bytes:
    config = dict(token=token, examples=EXAMPLES, defaults=DEFAULT_FLOWS, initial=initial)
    page = (
        _asset("index.html")
        .replace("__CONFIG__", json.dumps(config).replace("<", r"\u003c"))
        .replace("__BUDGET__", str(int(DEFAULT_TIME_LIMIT)))
        .replace("__SCRIPT__", _asset("app.js"))
    )
    return page.encode("utf-8")


def _payload(result: Result, args: dict) -> dict:
    variable = args.get("variable", "z")
    target = args.get("ode_target" if args.get("is_pde") else "target", "u[z]")
    symbol = target.split("[", 1)[0].strip()
    if not symbol.isalpha():
        symbol = "u"
    total = len(result.families)
    summary = (f"Solution groups: {total}. "
               f"Unresolved branches: {result.data.get('unresolved_count', 0)}. Errors: {len(result.failures)}.")
    return {
        "ok": result.ok, "text": result.to_text() if not result.ok else "",
        "summary": summary, "variable": variable, "target": f"{symbol}({variable})",
        "latex": result.latex_document or result.latex_content or "", "data": result.data,
        "solution_group_key": preferred_solution_group_key(result.data),
    }


def _compile_pdf(source: str) -> bytes:
    compiler = shutil.which("tectonic")
    if compiler is None:
        raise RuntimeError("PDF export requires Tectonic on the server.")
    with tempfile.TemporaryDirectory(prefix="sem-pdf-") as directory:
        root = Path(directory)
        (root / "solutions.tex").write_text(source, encoding="utf-8")
        try:
            subprocess.run(
                [compiler, "-X", "compile", "--untrusted", "solutions.tex"],
                cwd=root, capture_output=True, check=True, timeout=120,
            )
        except subprocess.TimeoutExpired as exc:
            raise RuntimeError("PDF compilation timed out.") from exc
        except subprocess.CalledProcessError as exc:
            detail = exc.stderr.decode("utf-8", errors="replace")
            errors = [line for line in detail.splitlines() if line.startswith("error:")]
            raise RuntimeError(errors[0] if errors else "Could not compile the PDF.") from exc
        except OSError as exc:
            raise RuntimeError("Could not start the PDF compiler.") from exc
        return (root / "solutions.pdf").read_bytes()


def make_handler(solver: Solver, token: str, port: int, initial: tuple[str, Result] | None = None):
    allowed_hosts = {f"127.0.0.1:{port}", f"localhost:{port}"}

    history = WebHistory()
    results: OrderedDict[str, tuple[Result, str]] = OrderedDict()
    results_lock = threading.Lock()
    display_lock = threading.Lock()
    display_worker = None
    warm_lock = threading.Lock()
    warmed_process = None

    def payload_for(result, args):
        payload = _payload(result, args)
        if result.action == "solve" and result.ok:
            if {"runs", "failures", "unresolved_count", "families"} <= result.data.keys():
                report = result.data.copy()
                render_union(report, {**args, "latex_mode": "both", "solution_target": payload["target"]})
                payload["latex"] = report["latex_document"]
            key = secrets.token_urlsafe(16)
            with results_lock:
                results[key] = (result, payload["latex"])
                if len(results) > 4:
                    results.popitem(last=False)
            payload["plot_key"] = key
        return payload

    def record_calculation(result, args):
        if not result.ok:
            return
        try:
            history.add(result, args)
        except (OSError, sqlite3.Error):
            return "Could not save this calculation to history."

    def display_for(call, *args):
        nonlocal display_worker
        with display_lock:
            if display_worker is None:
                display_worker = solver._display_worker()
            return call(*args, worker=display_worker)

    def warm_plot() -> bool:
        nonlocal warmed_process
        with warm_lock:
            try:
                with display_lock:
                    process = getattr(display_worker, "process", None)
                    if process is not None and process is warmed_process and process.poll() is None:
                        return True
                sample = {"formula": "1/(1+z^2)"}
                response = display_for(solver.plot_sample, [sample], "z", "complexes")
                if response.get("sample"):
                    warmed_process = getattr(display_worker, "process", None)
                    return True
            except (SemError, OSError):
                pass
            return False

    def start_plot_warmup() -> None:
        threading.Thread(target=warm_plot, daemon=True).start()

    def plot_for(args):
        with results_lock:
            entry = results.get(args["key"])
        if entry is None:
            return {"ok": False, "text": "This result has expired. Run the search again."}
        result, _ = entry
        refs = args["sources"]
        if not isinstance(refs, list) or not 1 <= len(refs) <= 4:
            raise ValueError("Invalid source list")
        sources = []
        variable = None
        domain = "complexes"
        for run, index in refs:
            if type(run) is not int or type(index) is not int or run < 1:
                raise ValueError("Invalid solution reference")
            attempt = result.runs[run - 1]
            family = next((f for f in attempt["families"] if f["index"] == index), None)
            if family is None:
                raise ValueError("Unknown solution reference")
            sources.append({k: family.get(k, "True") for k in (
                "formula", "conditions", "domain_condition", "reality_condition"
            )})
            request = attempt.get("request", {})
            variable = request.get("variable", "z")
            domain = request.get("domain", "complexes")
        return render_chart(json.dumps(sources, sort_keys=True), variable, domain)

    @lru_cache(maxsize=24)
    def render_chart(sources: str, variable: str, domain: str) -> dict:
        result = display_for(solver.plot_sample, json.loads(sources), variable, domain)
        if sample := result.get("sample"):
            svg = sample.pop("svg")
            sample["image"] = "data:image/svg+xml;base64," + base64.b64encode(svg.encode()).decode("ascii")
        return result

    class Handler(BaseHTTPRequestHandler):
        server_version = "SimplestEquationWeb"

        @staticmethod
        def close_display_worker() -> None:
            with display_lock:
                if display_worker is not None:
                    display_worker.close()

        def log_message(self, *_: Any) -> None:
            pass

        def _send(self, code: int, body: bytes, ctype: str) -> None:
            self.send_response(code)
            self.send_header("Content-Type", ctype)
            self.send_header("Content-Length", str(len(body)))
            self.send_header("Cache-Control", "no-store")
            self.send_header("X-Content-Type-Options", "nosniff")
            self.end_headers()
            self.wfile.write(body)

        def _host_ok(self) -> bool:
            return self.headers.get("Host", "") in allowed_hosts

        def do_GET(self) -> None:  # noqa: N802
            if self.path in ("/", "/index.html") and self._host_ok():
                self._send(200, _render(token, initial[0] if initial else ""), "text/html; charset=utf-8")
            elif self.path in _ASSETS and self._host_ok():
                path = _ASSETS[self.path]
                mime = {".css": "text/css", ".js": "text/javascript", ".woff2": "font/woff2", ".svg": "image/svg+xml"}
                self._send(200, path.read_bytes(), mime[path.suffix])
            else:
                self._send(404, b"not found", "text/plain")

        def _stream_solve(self, args: dict) -> None:
            self.send_response(200)
            self.send_header("Content-Type", "application/x-ndjson; charset=utf-8")
            self.send_header("Cache-Control", "no-store")
            self.send_header("Connection", "close")
            self.end_headers()
            self.close_connection = True

            write_lock = threading.Lock()
            stop = threading.Event()

            def emit(kind, data):
                with write_lock:
                    self.wfile.write((json.dumps({kind: data}) + "\n").encode())
                    self.wfile.flush()

            def heartbeat():
                while not stop.wait(10):
                    try:
                        emit("heartbeat", True)
                    except (BrokenPipeError, ConnectionResetError):
                        stop.set()

            keep_alive = threading.Thread(target=heartbeat, daemon=True)
            keep_alive.start()
            try:
                emit("progress", {"phase": "connected"})
                self.close_display_worker()
                result = solver.call("sem_solve", args, progress=lambda event: emit("progress", event))
                payload = payload_for(result, args)
                if history_error := record_calculation(result, args):
                    payload["history_error"] = history_error
                emit("result", payload)
                if result.ok and result.data.get("families"):
                    start_plot_warmup()
            except (BrokenPipeError, ConnectionResetError):
                return
            except (SemError, TypeError, ValueError) as exc:
                emit("result", {"ok": False, "text": str(exc)})
            finally:
                stop.set()
                keep_alive.join()

        def do_POST(self) -> None:  # noqa: N802
            if self.path != "/api/call" or not self._host_ok() or self.headers.get("X-SEM-Token") != token:
                self._send(403, b"forbidden", "text/plain")
                return
            try:
                length = int(self.headers.get("Content-Length", "0"))
                req = json.loads(self.rfile.read(min(length, 1_000_000)) or b"{}")
                args = req.get("arguments", {})
                if req["tool"] == "sem_solve" and self.headers.get("Accept") == "application/x-ndjson":
                    self._stream_solve(args)
                    return
                if req["tool"] == "export_pdf":
                    with results_lock:
                        entry = results.get(args.get("key"))
                    try:
                        if not entry or not entry[1]:
                            raise RuntimeError("This result has expired. Run the search again.")
                        pdf = _compile_pdf(entry[1])
                    except RuntimeError as exc:
                        self._send(422, json.dumps({"text": str(exc)}).encode(), "application/json")
                    else:
                        self._send(200, pdf, "application/pdf")
                    return
                if req["tool"] in {"history", "history_open"}:
                    try:
                        if req["tool"] == "history":
                            payload = {"ok": True, "entries": history.entries()}
                        elif saved := history.load(args["id"]):
                            result, options = saved
                            payload = payload_for(result, options)
                            payload["options"] = options
                        else:
                            payload = {"ok": False, "text": "This calculation is no longer in history."}
                    except (OSError, sqlite3.Error):
                        payload = {"ok": False, "text": "Could not open calculation history."}
                    self._send(200, json.dumps(payload).encode(), "application/json")
                    return
                if req["tool"] == "warm_plot":
                    ready = warm_plot()
                    self._send(200, json.dumps({"ok": ready}).encode(), "application/json")
                    return
                if req["tool"] == "preview":
                    equation = args.get("equation", "")
                    result = {"ok": False}
                    if isinstance(equation, str) and 0 < len(equation) <= 8192:
                        result = display_for(solver._preview_latex, equation)
                    self._send(200, json.dumps(result).encode(), "application/json")
                    return
                if req["tool"] == "plot":
                    self._send(200, json.dumps(plot_for(args)).encode(), "application/json")
                    return
                if req["tool"] == "last" and initial:
                    result = initial[1]
                    runs = [r for r in result.runs if r.get("origin") != "log_derivative"]
                    args = next((r["request"] for r in runs if r.get("request")), args)
                    payload = payload_for(result, args)
                    payload["initial_options"] = {
                        "auxiliaries": list(dict.fromkeys(r["flow"] for r in runs)),
                        **{k: args[k] for k in ("target", "variable", "is_pde")
                           if k in args},
                        "time_limit": max(
                            (run.get("request", {}).get("time_limit", DEFAULT_TIME_LIMIT) for run in runs),
                            default=DEFAULT_TIME_LIMIT,
                        ),
                    }
                    self._send(200, json.dumps(payload).encode("utf-8"), "application/json")
                    return
                else:
                    if req["tool"] == "sem_solve":
                        self.close_display_worker()
                    result = solver.call(req["tool"], args)
                payload = payload_for(result, args)
                if req["tool"] == "sem_solve" and (history_error := record_calculation(result, args)):
                    payload["history_error"] = history_error
            except SemError as exc:
                msg = f"Error: {exc}" + (f"\nHow to fix: {exc.hint}" if exc.hint else "")
                payload = {"ok": False, "text": msg, "markdown": msg, "latex_content": "", "latex": "", "data": None}
            except (IndexError, KeyError, ValueError, TypeError) as exc:
                msg = f"Bad request: {exc}"
                payload = {"ok": False, "text": msg, "markdown": msg, "latex_content": "", "latex": "", "data": None}
            self._send(200, json.dumps(payload).encode("utf-8"), "application/json")
            if payload.get("ok") and req["tool"] == "sem_solve" and result.data.get("families"):
                start_plot_warmup()

    return Handler


def serve(port: int = 8765, open_browser: bool = True, solver: Solver | None = None, initial: tuple[str, Result] | None = None) -> int:
    token = secrets.token_urlsafe(24)
    handler = make_handler(solver or Solver(), token, port, initial)
    httpd = ThreadingHTTPServer(("127.0.0.1", port), handler)
    url = f"http://127.0.0.1:{port}/"
    print(f"SimplestEquation is running at {url}   (press Ctrl+C to stop)")
    if open_browser:
        threading.Timer(0.5, lambda: webbrowser.open(url)).start()
    try:
        httpd.serve_forever()
    except KeyboardInterrupt:
        print("\nStopped.")
    finally:
        httpd.server_close()
        handler.close_display_worker()
    return 0
