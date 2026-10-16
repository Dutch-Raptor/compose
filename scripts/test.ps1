#requires -Version 7.0
<#
.SYNOPSIS
Runs repository-tooling contract tests without third-party test modules.
#>
[CmdletBinding()]
param()

$ErrorActionPreference = 'Stop'
$tests = @(Get-ChildItem -LiteralPath (Join-Path $PSScriptRoot 'tests') -Filter '*.Tests.ps1' |
    Sort-Object Name)
if ($tests.Count -eq 0) { throw 'No tooling tests were found.' }
foreach ($test in $tests) {
    & $test.FullName
    Write-Host "Passed: $($test.Name)"
}
