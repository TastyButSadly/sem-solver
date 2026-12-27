"""The five most recent results from the local web interface."""

from __future__ import annotations

import json
import os
import sqlite3
from contextlib import closing, contextmanager
from pathlib import Path

from .results import Result


class WebHistory:
    def __init__(self) -> None:
        local = os.environ.get("LOCALAPPDATA") or os.environ.get("XDG_DATA_HOME")
        directory = Path(local) if local else Path.home() / ".local" / "share"
        self.path = directory / "simplest-equation" / "history.sqlite3"

    @contextmanager
    def _connect(self):
        self.path.parent.mkdir(parents=True, exist_ok=True)
        with closing(sqlite3.connect(self.path)) as db, db:
            db.execute("""
                CREATE TABLE IF NOT EXISTS calculations (
                    id INTEGER PRIMARY KEY AUTOINCREMENT,
                    created TEXT NOT NULL DEFAULT (datetime('now')),
                    equation TEXT NOT NULL,
                    options TEXT NOT NULL,
                    result TEXT NOT NULL
                )
            """)
            yield db

    def add(self, result: Result, options: dict) -> None:
        with self._connect() as db:
            db.execute("INSERT INTO calculations (equation, options, result) VALUES (?, ?, ?)",
                       (options["equation"], json.dumps(options), json.dumps(result.data)))
            db.execute("""DELETE FROM calculations WHERE id NOT IN
                         (SELECT id FROM calculations ORDER BY id DESC LIMIT 5)""")

    def entries(self) -> list[dict]:
        with self._connect() as db:
            return [{"id": id_, "created": created, "equation": equation}
                    for id_, created, equation in db.execute(
                        "SELECT id, created, equation FROM calculations ORDER BY id DESC")]

    def load(self, entry_id: int) -> tuple[Result, dict] | None:
        with self._connect() as db:
            row = db.execute("SELECT result, options FROM calculations WHERE id = ?", (entry_id,)).fetchone()
            if row is None:
                return None
            return Result("solve", json.loads(row[0])), json.loads(row[1])
