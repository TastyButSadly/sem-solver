"""One atomic, versioned JSON checkpoint per local search."""

from __future__ import annotations

import json
import os
import tempfile
from pathlib import Path
from typing import Any

from .errors import InvalidRequestError
from .version import __version__


class Checkpoint:
    def __init__(self, path: str | Path | None, request: dict[str, Any]):
        self.path = Path(path) if path else None
        self.request = json.loads(json.dumps(request))
        self.records: dict[str, dict[str, Any]] = {}
        if self.path and self.path.exists():
            previous = self.read(self.path)
            if previous["request"] != self.request:
                raise InvalidRequestError("Checkpoint belongs to another request. Use a new file or resume the saved search.")
            self.records = previous["records"]

    @staticmethod
    def read(path: str | Path) -> dict[str, Any]:
        try:
            state = json.loads(Path(path).read_text(encoding="utf-8"))
            if state["version"] != __version__ or state["format"] != 1:
                raise InvalidRequestError("Incompatible checkpoint version.")
            if not isinstance(state["records"], dict) or not isinstance(state["request"], dict):
                raise ValueError("invalid records or request")
            return state
        except (OSError, KeyError, ValueError, TypeError) as exc:
            raise InvalidRequestError(f"Cannot read checkpoint {path}: {exc}") from exc

    def save(self) -> None:
        if self.path is None:
            return
        state = {"format": 1, "version": __version__, "request": self.request, "records": self.records}
        temp = None
        try:
            self.path.parent.mkdir(parents=True, exist_ok=True)
            with tempfile.NamedTemporaryFile(mode="w", dir=self.path.parent, delete=False, encoding="utf-8") as file:
                temp = Path(file.name)
                json.dump(state, file, ensure_ascii=False)
                file.flush()
                os.fsync(file.fileno())
            temp.replace(self.path)
        except OSError as exc:
            raise InvalidRequestError(f"Cannot save checkpoint {self.path}: {exc}") from exc
        finally:
            if temp is not None:
                temp.unlink(missing_ok=True)

    def store(self, key: str, data: dict[str, Any]) -> None:
        if self.path:
            self.records[key] = data
            self.save()
