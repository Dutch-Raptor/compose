#requires -Version 7.0
<#
.SYNOPSIS
Checks crate layering, TODO tickets, formatting, Clippy, and tests, stopping at the first failure.
.DESCRIPTION
Runs from the repository root and restores the caller's location even on failure.
Native command exit codes are checked explicitly. Cargo checks run sequentially.
#>
[CmdletBinding()]
param()

$ErrorActionPreference = 'Stop'
. (Join-Path $PSScriptRoot 'lib/native.ps1')
. (Join-Path $PSScriptRoot 'lib/layers.ps1')
. (Join-Path $PSScriptRoot 'lib/todos.ps1')

function Assert-NoViolations {
    <#
    .SYNOPSIS
    Throws one error listing every violation, naming the check that found them.
    #>
    param([Parameter(Mandatory)][string]$Check, [AllowEmptyCollection()][string[]]$Violations)
    if ($Violations.Count -gt 0) {
        throw "$Check check failed:`n" + (($Violations | ForEach-Object { "  - $_" }) -join "`n")
    }
}

$root = Split-Path $PSScriptRoot -Parent
Push-Location $root
try {
    $metadata = (Invoke-CheckedNative cargo @('metadata', '--format-version', '1', '--no-deps')) -join "`n" |
        ConvertFrom-Json
    Assert-NoViolations 'Crate layering' @(Get-LayerViolations -Metadata $metadata)
    $files = @(Get-TrackedRustFiles -ExcludedDirectories @(Get-VendoredDirectories -Metadata $metadata -Root $root))
    Assert-NoViolations 'TODO ticket' @(Get-TodoViolations -Root $root -Files $files -TicketDirectory 'docs/tickets')

    Invoke-CheckedNative cargo @('fmt', '--all', '--check')
    Invoke-CheckedNative cargo @('clippy', '--workspace', '--all-targets', '--', '-D', 'warnings')
    Invoke-CheckedNative cargo @('test', '--workspace')
} finally {
    Pop-Location
}
