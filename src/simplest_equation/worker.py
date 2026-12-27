"""A disposable Wolfram process per search, restarted after a failed exchange."""

from __future__ import annotations

import json
import subprocess
import tempfile
import time
from pathlib import Path
from typing import Any

from .engine import WolframEngine
from .errors import BridgeError, EngineTimeoutError


class SearchWorker:
    def __init__(self, engine: WolframEngine):
        self.engine = engine
        self.process: subprocess.Popen | None = None
        self.serial = 0

    def _start(self) -> None:
        env = self.engine._environment()
        cmd = self.engine.installation.command()
        self.directory = tempfile.TemporaryDirectory(prefix="sem_worker_", ignore_cleanup_errors=True)
        self.root = Path(self.directory.name)
        self.serial = 0
        self.log = (self.root / "engine.log").open("wb")
        try:
            self.process = subprocess.Popen(
                [*cmd, "-file", str(self.engine._bridge), str(self.root / "request"), str(self.root / "response"), "worker"],
                stdin=subprocess.DEVNULL,
                stdout=self.log,
                stderr=subprocess.STDOUT,
                env=env,
                creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0),
            )
        except OSError as exc:
            self.log.close()
            self.directory.cleanup()
            raise BridgeError(str(exc)) from exc

    def close(self) -> None:
        if self.process is None:
            return
        try:
            (self.root / "stop").touch()
            self.process.wait(timeout=3)
        except subprocess.TimeoutExpired:
            self.process.kill()
            self.process.wait()
        finally:
            self.process = None
            self.log.close()
            self.directory.cleanup()

    def run(self, action: str, payload: dict[str, Any], timeout: float) -> dict[str, Any]:
        if self.process is not None and self.process.poll() is not None:
            self.close()
        if self.process is None:
            self._start()
        self.serial += 1
        prefix = self.root / str(self.serial)
        req, out = prefix.with_suffix(".in"), prefix.with_suffix(".out")
        request = dict(payload, action=action, worker_seconds=timeout - 5)
        staging = prefix.with_suffix(".tmp")
        staging.write_text(json.dumps(request), encoding="utf-8")
        staging.replace(req)
        deadline = time.monotonic() + timeout
        try:
            while True:
                try:
                    raw_response = out.read_text(encoding="utf-8-sig")
                except (FileNotFoundError, PermissionError):
                    # Windows can briefly lock a newly renamed response file.
                    pass
                else:
                    break
                if self.process.poll() is not None:
                    detail = (self.root / "engine.log").read_text(encoding="utf-8", errors="replace")[-600:]
                    raise BridgeError(f"Wolfram worker exited during {action}. {detail}")
                if time.monotonic() >= deadline:
                    raise EngineTimeoutError(f"Wolfram worker exceeded {timeout:g}s during {action}")
                time.sleep(0.04)
            response = json.loads(raw_response)
            if not isinstance(response, dict) or "ok" not in response:
                raise ValueError("Missing worker result")
            if response.get("exception") == "EngineTimeoutError":
                self.close()
            return response
        except (OSError, ValueError) as exc:
            self.close()
            raise BridgeError(f"Invalid worker response: {exc}") from exc
        except BaseException:
            self.close()
            raise
