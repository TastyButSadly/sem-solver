"""Finding a usable Wolfram Engine on Windows, macOS and Linux."""

from __future__ import annotations

import glob
import os
import shutil
import sys
from dataclasses import dataclass
from pathlib import Path

#: Environment variables a user may set to override auto-detection.
ENV_SCRIPT = "SEM_WOLFRAMSCRIPT"
ENV_KERNEL = "SEM_WOLFRAM_KERNEL"
ENV_KERNEL_LEGACY = "WOLFRAMSCRIPT_KERNELPATH"
ENV_PACLET = "SEM_PACLET_ROOT"


@dataclass(frozen=True)
class WolframInstallation:
    """What we need to start Wolfram: the launcher and (optionally) a specific kernel."""

    wolframscript: str
    kernel: str | None = None

    def command(self) -> list[str]:
        cmd = [self.wolframscript]
        if self.kernel:
            cmd += ["-local", self.kernel]
        return cmd


def _first_existing(patterns: list[str]) -> str | None:
    for pattern in patterns:
        matches = sorted(glob.glob(pattern), reverse=True)  # newest version first
        for match in matches:
            if os.path.isfile(match):
                return match
    return None


def _script_candidates() -> list[str]:
    if sys.platform.startswith("win"):
        roots = [os.environ.get("ProgramFiles", r"C:\Program Files"), r"D:\App", r"D:\Program Files"]
        out = []
        for root in roots:
            out += [
                os.path.join(root, "Wolfram Research", "WolframScript", "wolframscript.exe"),
                os.path.join(root, "Wolfram Research", "Wolfram Engine", "*", "wolframscript.exe"),
                os.path.join(root, "Wolfram Research", "Mathematica", "*", "wolframscript.exe"),
                os.path.join(root, "Wolfram", "WolframScript", "wolframscript.exe"),
            ]
        return out
    if sys.platform == "darwin":
        return [
            "/usr/local/bin/wolframscript",
            "/opt/homebrew/bin/wolframscript",
            "/Applications/Wolfram Engine.app/Contents/MacOS/wolframscript",
            "/Applications/Wolfram.app/Contents/MacOS/wolframscript",
            "/Applications/Mathematica.app/Contents/MacOS/wolframscript",
        ]
    return [
        "/usr/local/bin/wolframscript",
        "/usr/bin/wolframscript",
        "/opt/Wolfram/WolframEngine/*/Executables/wolframscript",
        "/usr/local/Wolfram/WolframEngine/*/Executables/wolframscript",
        "/usr/local/Wolfram/Mathematica/*/Executables/wolframscript",
    ]


def _kernel_candidates() -> list[str]:
    if sys.platform.startswith("win"):
        roots = [os.environ.get("ProgramFiles", r"C:\Program Files"), r"D:\App", r"D:\Program Files"]
        return [os.path.join(r, "Wolfram Research", "Wolfram Engine", "*", "WolframKernel.exe") for r in roots] + [
            os.path.join(r, "Wolfram Engine", "*", "WolframKernel.exe") for r in roots
        ]
    return []


def locate(explicit_script: str | None = None, explicit_kernel: str | None = None) -> WolframInstallation | None:
    """Return the Wolfram installation to use, or ``None`` if none is found.

    Priority: explicit arguments → environment variables → ``PATH`` → well-known folders.
    """
    script = explicit_script or os.environ.get(ENV_SCRIPT)
    if script and not os.path.isfile(script):
        script = shutil.which(script)
    script = script or shutil.which("wolframscript") or _first_existing(_script_candidates())
    if not script:
        return None

    kernel = explicit_kernel or os.environ.get(ENV_KERNEL) or os.environ.get(ENV_KERNEL_LEGACY)
    if kernel and not os.path.isfile(kernel):
        kernel = None
    if kernel is None and sys.platform.startswith("win"):
        # On Windows the stand-alone WolframScript often cannot discover a Wolfram Engine
        # install by itself, so we point it at the kernel explicitly.
        kernel = _first_existing(_kernel_candidates())
    return WolframInstallation(wolframscript=script, kernel=kernel)


def paclet_root() -> Path | None:
    """Directory of the ``SimplestEquation`` paclet (contains ``Kernel/SimplestEquation.wl``).

    Order: ``SEM_PACLET_ROOT`` → copy bundled in the installed wheel → repository checkout.
    """
    env = os.environ.get(ENV_PACLET)
    here = Path(__file__).resolve().parent
    candidates = [Path(env)] if env else []
    candidates.append(here / "_wolfram" / "SimplestEquation")
    for parent in list(here.parents)[:4]:
        candidates.append(parent / "SimplestEquation")
    for cand in candidates:
        if (cand / "Kernel" / "SimplestEquation.wl").is_file():
            return cand
    return None


def bridge_script() -> Path:
    return Path(__file__).resolve().parent / "_wolfram" / "sem_bridge.wls"
