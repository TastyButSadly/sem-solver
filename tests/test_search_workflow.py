import json
import re
import shutil
import subprocess

import pytest

from simplest_equation import InvalidRequestError, Solver
from simplest_equation.cli import main
from simplest_equation.mcp_server import McpServer
from simplest_equation.webui import _render


class Recorder:
    def __init__(self):
        self.calls = []
        self.interrupt = False

    def run(self, action, payload, timeout):
        self.calls.append((action, payload.get("plan_index")))
        if action == "scan_plan":
            return {"ok": True, "plans": [{"basis": "one"}, {"basis": "two"}]}
        if self.interrupt and payload.get("plan_index") == 2:
            raise KeyboardInterrupt
        return {
            "ok": True,
            "status": "SolutionsFound",
            "families": [
                {
                    "formula": "z",
                    "formula_latex": "z",
                    "index": 1,
                    "status": "Verified",
                    "conditions": "True",
                    "domain_condition": "True",
                }
            ],
        }


def test_resume_after_interrupt(tmp_path):
    path = tmp_path / "saved.json"
    engine = Recorder()
    solver = Solver(engine)
    engine.interrupt = True
    with pytest.raises(KeyboardInterrupt):
        solver.solve("u'[z]==a", auxiliary_equation="linear", checkpoint=path)
    engine.interrupt = False
    engine.calls.clear()
    result = solver.resume(path)
    assert engine.calls == [("solve", 2)]
    replay = solver.replay(result.runs[1], time_limit=900)
    assert replay.ok and replay.data["request"]["time_limit"] == 900
    assert replay.data["request"]["plan_index"] == 2
    assert result.runs[0]["restored"]
    assert len(result.families) == 1
    assert result.union[0]["alternatives"][0]["sources"] == [[1, 1], [2, 1]]
    engine.calls.clear()
    assert solver.resume(path).union == result.union
    assert not engine.calls
    with pytest.raises(InvalidRequestError):
        solver.solve("u'[z]==b", checkpoint=path)


def test_checkpoint_refuses_unrelated_files(tmp_path):
    path = tmp_path / "saved.json"
    path.write_text("unrelated")
    with pytest.raises(InvalidRequestError):
        Solver(Recorder()).solve("u'[z]==a", checkpoint=path)
    assert path.read_text() == "unrelated"


def test_api_parity_and_union_report():
    solver = Solver(Recorder())
    args = {"equation": "u'[z]==a", "auxiliaries": ["linear", "cubic"]}
    result = solver.solve(**args)
    assert solver.call("sem_solve", args).union == result.union
    exported = solver.call("sem_export_latex", args)
    assert exported.union == result.union
    assert exported.latex_content.count("Family ") == 1
    assert "1.1, 2.1, 3.1, 4.1" in exported.latex_content
    assert exported.latex_content in exported.latex_document
    assert len(solver.scan(**args).entries) == len(result.runs) == 4
    with pytest.raises(InvalidRequestError):
        solver.call("sem_solve", {**args, "checkpoint": "output.json"})


def test_mcp_multi_search():
    server = McpServer(Solver(Recorder()))
    tools = server.handle({"id": 1, "method": "tools/list"})["result"]["tools"]
    schema = next(t for t in tools if t["name"] == "sem_solve")["inputSchema"]
    assert "auxiliaries" in schema["properties"] and "relations" in schema["properties"]
    response = server.handle(
        {
            "id": 2,
            "method": "tools/call",
            "params": {
                "name": "sem_solve",
                "arguments": {"equation": "u'[z]==a", "auxiliaries": ["linear"], "relations": [["r*q[z]", "r"], ["p+q[z]", "p"]]},
            },
        }
    )
    assert len(json.loads(response["result"]["content"][0]["text"])["runs"]) == 2


def test_doctor_json(monkeypatch, capsys):
    monkeypatch.setattr("simplest_equation.doctor.run_checks", lambda: [])
    assert main(["doctor", "--json"]) == 0
    report = json.loads(capsys.readouterr().out)
    assert report["time_limit"] == 300 and report["version"] != "0.0.0"


def test_web_script(tmp_path):
    page = _render("test").decode()
    assert "Simplest equations" in page and 'id="relations"' in page
    assert 'id="incomplete"' in page and 'aria-label="Export"' in page
    assert "htmlAndMathml" in page and "__SCRIPT__" not in page
    assert 'id="budget"' in page and 'value="300"' in page
    if shutil.which("node"):
        js = tmp_path / "web.js"
        js.write_text(re.findall("<script>(.*?)</script>", page, re.S)[-1], encoding="utf-8")
        subprocess.run(["node", "--check", str(js)], check=True)


def test_worker_reads_response_after_transient_file_lock(tmp_path, monkeypatch):
    from pathlib import Path
    from unittest.mock import Mock

    from simplest_equation.worker import SearchWorker

    response = tmp_path / "1.out"
    response.write_text('{"ok": true}', encoding="utf-8")
    read_text = Path.read_text
    attempts = 0

    def temporarily_locked(path, *args, **kwargs):
        nonlocal attempts
        if path == response:
            attempts += 1
            if attempts == 1:
                raise PermissionError("response file is still locked")
        return read_text(path, *args, **kwargs)

    monkeypatch.setattr(Path, "read_text", temporarily_locked)
    worker = SearchWorker(Mock())
    worker.process = Mock()
    worker.process.poll.return_value = None
    worker.root = tmp_path

    assert worker.run("solve", {}, timeout=10) == {"ok": True}
    assert attempts == 2
    worker.process.kill.assert_not_called()
