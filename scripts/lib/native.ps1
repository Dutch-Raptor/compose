# Executes native commands with explicit exit-code handling.

function Invoke-CheckedNative {
    <#
    .SYNOPSIS
    Runs a native command and rejects nonzero exit codes.
    #>
    param(
        [Parameter(Mandatory)][string]$Command,
        [Parameter(Mandatory)][string[]]$Arguments
    )
    $PSNativeCommandUseErrorActionPreference = $false
    & $Command @Arguments
    if ($LASTEXITCODE -ne 0) {
        throw "$Command $($Arguments -join ' ') exited with code $LASTEXITCODE."
    }
}
