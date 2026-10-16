#requires -Version 7.0
<#
.SYNOPSIS
Checks workspace formatting, Clippy, and tests, stopping at the first failure.
.DESCRIPTION
Runs from the repository root and restores the caller's location even on failure.
Native command exit codes are checked explicitly. Cargo checks run sequentially.
#>
[CmdletBinding()]
param()

$ErrorActionPreference = 'Stop'
. (Join-Path $PSScriptRoot 'lib/native.ps1')

Push-Location (Split-Path $PSScriptRoot -Parent)
try {
    Invoke-CheckedNative cargo @('fmt', '--all', '--check')
    Invoke-CheckedNative cargo @('clippy', '--workspace', '--all-targets', '--', '-D', 'warnings')
    Invoke-CheckedNative cargo @('test', '--workspace')
} finally {
    Pop-Location
}
