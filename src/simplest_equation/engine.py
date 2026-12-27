"""Running the Wolfram bridge as a subprocess.

The Python side never evaluates Wolfram code itself. It writes a JSON request, starts
``wolframscript`` on ``sem_bridge.wls`` and reads a JSON response. Single requests use one subprocess. Batch searches reuse one
SearchWorker with a private exchange directory and one budget per request.
"""

from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any, Protocol

from . import locator
from .errors import BridgeError, EngineNotFoundError, EngineTimeoutError
from .models import DEFAULT_TIME_LIMIT, STARTUP_MARGIN


class Engine(Protocol):
    """Anything that can execute a bridge action. Tests substitute a fake implementation."""

    def run(self, action: str, payload: dict[str, Any], timeout: float) -> dict[str, Any]: ...


class WolframEngine:
    """Executes bridge actions with a locally installed Wolfram Engine / Mathematica."""

    def __init__(
        self,
        installation: locator.WolframInstallation | None = None,
        paclet: Path | None = None,
        bridge: Path | None = None,
    ) -> None:
        self._installation = installation
        self._paclet = paclet
        self._bridge = bridge or locator.bridge_script()

    # -- discovery -----------------------------------------------------------------
    @property
    def installation(self) -> locator.WolframInstallation:
        if self._installation is None:
            found = locator.locate()
            if found is None:
                raise EngineNotFoundError(
                    "Wolfram Engine (wolframscript) was not found on this computer.",
                    hint=(
                        "Install the free Wolfram Engine from https://www.wolfram.com/engine/ and activate it "
                        "(run `wolframscript` once and sign in), or set SEM_WOLFRAMSCRIPT to the full path "
                        "of wolframscript. Run `sem doctor` for a step-by-step check."
                    ),
                )
            self._installation = found
        return self._installation

    @property
    def paclet(self) -> Path:
        root = self._paclet or locator.paclet_root()
        if root is None:
            raise EngineNotFoundError(
                "The SimplestEquation Wolfram paclet files are missing.",
                hint="Reinstall the package (`pip install --force-reinstall simplest-equation`).",
            )
        return root

    # -- execution -----------------------------------------------------------------
    def _environment(self) -> dict[str, str]:
        env = os.environ.copy()
        env[locator.ENV_PACLET] = str(self.paclet)
        if sys.platform.startswith("win"):
            program_data = os.environ.get("ProgramData", r"C:\ProgramData")
            env.setdefault("WOLFRAM_BASE", str(Path(program_data) / "WolframEngine"))
            appdata = os.environ.get("APPDATA", "")
            if appdata:
                env.setdefault("WOLFRAM_USERBASE", str(Path(appdata) / "WolframEngine"))
                env.setdefault("WOLFRAM_LOCALBASE", str(Path(appdata) / "Wolfram" / "Objects"))
        return env

    def run(self, action: str, payload: dict[str, Any], timeout: float = DEFAULT_TIME_LIMIT + STARTUP_MARGIN) -> dict[str, Any]:
        request = dict(payload)
        request["action"] = action
        install = self.installation
        env = self._environment()

        with tempfile.TemporaryDirectory(prefix="sem_") as tmp:
            req_path = Path(tmp) / "request.json"
            resp_path = Path(tmp) / "response.json"
            req_path.write_text(json.dumps(request, ensure_ascii=False), encoding="utf-8")
            cmd = install.command() + ["-file", str(self._bridge), str(req_path), str(resp_path)]
            try:
                proc = subprocess.run(
                    cmd,
                    capture_output=True,
                    text=True,
                    encoding="utf-8",
                    errors="replace",
                    env=env,
                    timeout=timeout,
                )
            except subprocess.TimeoutExpired as exc:
                raise EngineTimeoutError(
                    f"The Wolfram computation did not finish within {timeout:.0f} s.",
                    hint="Increase `time_limit` or retry the affected flow separately with include_logs=True.",
                ) from exc
            except OSError as exc:
                raise EngineNotFoundError(f"Could not start wolframscript: {exc}") from exc

            if resp_path.is_file():
                try:
                    return json.loads(resp_path.read_text(encoding="utf-8"))
                except json.JSONDecodeError as exc:
                    raise BridgeError(f"The Wolfram bridge returned invalid JSON: {exc}") from exc

            detail = ((proc.stderr or "").strip() or (proc.stdout or "").strip() or f"exit code {proc.returncode}")[:600]
            hint = ""
            low = detail.lower()
            if proc.returncode == 63 or "activat" in low or "license" in low or "expired password" in low or "connection closed" in low:
                hint = (
                    "Wolfram Engine license is missing or expired (exit code "
                    f"{proc.returncode}). Run `wolframscript` once in a terminal and sign in to activate/renew it."
                )
            raise BridgeError(f"The Wolfram bridge produced no answer ({detail}).", hint=hint)

    # -- health check --------------------------------------------------------------
    def ping(self, timeout: float = 60.0) -> str:
        """Evaluate ``1+1`` through wolframscript and return the kernel's answer."""
        proc = subprocess.run(
            self.installation.command() + ["-code", "$Version"],
            capture_output=True,
            text=True,
            encoding="utf-8",
            errors="replace",
            env=self._environment(),
            timeout=timeout,
        )
        out = (proc.stdout or "").strip()
        if proc.returncode != 0 or not out:
            raise BridgeError(
                f"wolframscript did not answer ({(proc.stderr or out or proc.returncode)!s:.300}).",
                hint="Wolfram Engine is probably not activated. Run `wolframscript` once and sign in.",
            )
        return out
