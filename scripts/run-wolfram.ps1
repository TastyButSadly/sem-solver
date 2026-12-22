param(
    [string]$File,
    [string]$Code,
    [string]$Kernel = $env:WOLFRAMSCRIPT_KERNELPATH
)
$ErrorActionPreference = 'Stop'
if ([bool]$File -eq [bool]$Code) { throw 'Specify exactly one of -File or -Code.' }
if (-not $Kernel) {
    $taskCandidates = @(
        'D:\App\Wolfram Engine\15.0\WolframKernel.exe',
        ([System.IO.Path]::Combine($env:ProgramFiles, 'Wolfram Research\Wolfram Engine\15.0\WolframKernel.exe'))
    )
    foreach ($taskCandidate in $taskCandidates) {
        if ([System.IO.File]::Exists($taskCandidate)) { $Kernel = $taskCandidate; break }
    }
}
if (-not $Kernel -or -not [System.IO.File]::Exists($Kernel)) { throw 'Set -Kernel to your activated WolframKernel.exe.' }
if (-not $env:WOLFRAM_BASE) { $env:WOLFRAM_BASE = [System.IO.Path]::Combine($env:ProgramData, 'WolframEngine') }
if (-not $env:WOLFRAM_USERBASE) { $env:WOLFRAM_USERBASE = [System.IO.Path]::Combine($env:APPDATA, 'WolframEngine') }
if (-not $env:WOLFRAM_LOCALBASE) { $env:WOLFRAM_LOCALBASE = [System.IO.Path]::Combine($env:APPDATA, 'Wolfram\Objects') }
if ($File) {
    & wolframscript -local $Kernel -file ([System.IO.Path]::GetFullPath($File))
} else {
    & wolframscript -local $Kernel -code $Code
}
exit $LASTEXITCODE
