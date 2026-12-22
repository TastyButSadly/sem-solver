#!/usr/bin/env bash
# One-command setup for macOS and Linux.
# Usage:  bash scripts/install.sh
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_ROOT"

echo "==> Checking Python..."
if command -v python3 >/dev/null 2>&1; then
  PY=python3
elif command -v python >/dev/null 2>&1; then
  PY=python
else
  echo "ERROR: Python 3.10+ not found. Install it from https://www.python.org/downloads/" >&2
  exit 1
fi

"$PY" -c 'import sys; sys.exit(0 if sys.version_info >= (3, 10) else 1)' || {
  echo "ERROR: Python 3.10 or newer is required." >&2
  exit 1
}
"$PY" --version

VENV_DIR="$REPO_ROOT/.venv"
if [ ! -d "$VENV_DIR" ]; then
  echo "==> Creating virtual environment at .venv..."
  "$PY" -m venv "$VENV_DIR"
fi

echo "==> Installing simplest-equation (0 external dependencies)..."
"$VENV_DIR/bin/python" -m pip install --disable-pip-version-check -e .

echo "==> Checking your environment (sem doctor)..."
"$VENV_DIR/bin/python" -m simplest_equation doctor || DOC_CODE=$?

echo ""
echo "Next steps (activate once per terminal with: source .venv/bin/activate):"
echo "  Browser UI:     sem web"
echo "  Solve an ODE:   sem solve \"u''[z] - 2*u[z]^3 + 2*u[z] == 0\""
echo "  AI / MCP setup: sem mcp-config --client claude"
exit "${DOC_CODE:-0}"
