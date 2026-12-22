# One-command setup for Windows (PowerShell).
# Usage:  powershell -ExecutionPolicy Bypass -File scripts/install.ps1
$ErrorActionPreference = "Stop"

$repoRoot = (Resolve-Path (Join-Path $PSScriptRoot "..")).Path
Set-Location $repoRoot

Write-Host "==> Checking Python..." -ForegroundColor Cyan
$py = Get-Command python -ErrorAction SilentlyContinue
if (-not $py) {
    Write-Host "ERROR: Python 3.10+ not found. Install it from https://www.python.org/downloads/ (check 'Add python.exe to PATH')." -ForegroundColor Red
    exit 1
}
python -c "import sys; sys.exit(0 if sys.version_info >= (3, 10) else 1)"
if ($LASTEXITCODE -ne 0) {
    Write-Host "ERROR: Python 3.10 or newer is required." -ForegroundColor Red
    exit 1
}
python --version

Write-Host "==> Installing simplest-equation (0 external dependencies)..." -ForegroundColor Cyan
python -m pip install --disable-pip-version-check -e .
if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }

Write-Host "==> Checking your environment (sem doctor)..." -ForegroundColor Cyan
python -m simplest_equation doctor
$docCode = $LASTEXITCODE

Write-Host ""
Write-Host "Next steps:" -ForegroundColor Green
Write-Host "  Browser UI:     python -m simplest_equation web"
Write-Host "  Solve an ODE:   python -m simplest_equation solve `"u''[z] - 2*u[z]^3 + 2*u[z] == 0`""
Write-Host "  AI / MCP setup: python -m simplest_equation mcp-config --client claude"
exit $docCode
