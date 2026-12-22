"""Check the commands readers can copy, without starting a kernel."""

import shlex
from pathlib import Path

from simplest_equation.cli import build_parser


def test_readme_cli_examples():
    parser = build_parser()
    readme = Path(__file__).resolve().parents[1] / "README.md"
    commands = [line for line in readme.read_text(encoding="utf-8").splitlines() if line.startswith("sem ")]
    assert commands
    for command in commands:
        parser.parse_args(shlex.split(command, comments=True)[1:])
