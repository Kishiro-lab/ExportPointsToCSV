# Runs the SubtractInnerPolylines tests in AutoCAD Core Console (no GUI).
# Usage: pwsh -File tests\Run-SubtractInnerPolylinesTests.ps1
param([string]$CoreConsole = "C:\Program Files\Autodesk\AutoCAD 2026\accoreconsole.exe")
$root = Split-Path $PSScriptRoot -Parent
$lisp = (Join-Path $root "SubtractInnerPolylines.lsp") -replace '\\', '/'
$test = (Join-Path $PSScriptRoot "SubtractInnerPolylines.test.lsp") -replace '\\', '/'
$work = Join-Path ([IO.Path]::GetTempPath()) "subpoly-test"
New-Item -ItemType Directory -Force $work | Out-Null
$scr = Join-Path $work "test.scr"
$out = Join-Path $work "out.txt"
Set-Content $scr "(load `"$lisp`")`r`n(load `"$test`")`r`n_.QUIT`r`n_Y`r`n" -Encoding utf8
$p = Start-Process $CoreConsole -ArgumentList '/s', "`"$scr`"" -WorkingDirectory $work -NoNewWindow -PassThru -RedirectStandardOutput $out
if (-not $p.WaitForExit(300000)) { $p.Kill(); throw "Core Console timed out" }
Start-Sleep 1
$lines = [Text.Encoding]::Unicode.GetString([IO.File]::ReadAllBytes($out)) -split "`r?`n" | Where-Object { $_ -match '^TEST (PASS|FAIL)' }
$lines
if (-not $lines -or ($lines -match '^TEST FAIL')) { exit 1 }
