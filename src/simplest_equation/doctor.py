"""``sem doctor``: a friendly, step-by-step environment check."""

from __future__ import annotations

import sys
from dataclasses import dataclass

from . import locator
from .engine import WolframEngine
from .errors import SemError


@dataclass
class Check:
    name: str
    ok: bool
    detail: str
    fix: str = ""
    required: bool = True


def run_checks(deep: bool = True) -> list[Check]:
    """Return the list of checks. ``deep`` actually starts the kernel (takes a few seconds)."""
    checks: list[Check] = []
    py_ok = sys.version_info >= (3, 10)
    checks.append(Check("Python >= 3.10", py_ok, sys.version.split()[0], "Install a newer Python from python.org."))

    install = locator.locate()
    if install is None:
        checks.append(
            Check(
                "Wolfram Engine found",
                False,
                "wolframscript not found",
                "Install the free Wolfram Engine: https://www.wolfram.com/engine/  (then run `wolframscript` once and sign in).",
            )
        )
    else:
        checks.append(Check("Wolfram Engine found", True, install.wolframscript + (f"  (kernel: {install.kernel})" if install.kernel else "")))

    root = locator.paclet_root()
    checks.append(
        Check(
            "SimplestEquation paclet files",
            root is not None,
            str(root) if root else "missing",
            "Reinstall: pip install --force-reinstall simplest-equation",
        )
    )
    checks.append(Check("Bridge script", locator.bridge_script().is_file(), str(locator.bridge_script())))

    if deep and install is not None and root is not None:
        engine = WolframEngine(installation=install)
        try:
            version = engine.ping()
            checks.append(Check("Kernel starts and is activated", True, version))
            res = engine.run("pole_balance", {"equation": "y''[z] - y[z]^2 == 0", "target": "y[z]", "variable": "z"}, 120)
            ok = bool(res.get("ok"))
            checks.append(Check("Solver smoke test", ok, "pole balance of y'' = y^2 OK" if ok else str(res.get("error"))))
        except SemError as exc:
            checks.append(Check("Kernel starts and is activated", False, str(exc), exc.hint))
    return checks


def environment_report(checks: list[Check]) -> dict:
    from .models import DEFAULT_TIME_LIMIT, STARTUP_MARGIN
    from .version import __version__

    return {
        "version": __version__, "python": sys.version.split()[0], "platform": sys.platform,
        "time_limit": DEFAULT_TIME_LIMIT, "process_margin": STARTUP_MARGIN,
        "kernel_version": next((c.detail for c in checks if c.ok and c.name.startswith("Kernel starts")), None),
        "checks": [vars(check) for check in checks],
    }


def format_report(checks: list[Check]) -> str:
    lines = []
    for c in checks:
        mark = "OK  " if c.ok else "FAIL"
        lines.append(f"[{mark}] {c.name}: {c.detail}")
        if not c.ok and c.fix:
            lines.append(f"       -> {c.fix}")
    good = all(c.ok for c in checks if c.required)
    lines.append("")
    lines.append("Everything is ready. Try:  sem solve \"u''[z] - 2*u[z]^3 + 2*u[z] == 0\"" if good else "Some checks failed - fix the items above and run `sem doctor` again.")
    return "\n".join(lines)
