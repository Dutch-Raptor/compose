# Bounds streamed inspection output without hiding the producing command's exit status.

function Write-BoundedOutput {
    <#
    .SYNOPSIS
    Caps payload lines and characters and appends a notice when any content is omitted.
    #>
    param(
        [Parameter(ValueFromPipeline)][AllowEmptyString()][object]$InputObject,
        [int]$MaxLines,
        [int]$MaxCharacters
    )
    begin {
        $remainingLines = $MaxLines
        $remainingCharacters = $MaxCharacters
        $truncated = $false
        $newlineLength = [Environment]::NewLine.Length
    }
    process {
        if ($null -ne $InputObject) {
            foreach ($line in ($InputObject.ToString() -split '\r\n|\n|\r')) {
                if ($remainingLines -le 0 -or $remainingCharacters -lt $newlineLength) {
                    $truncated = $true
                } else {
                    $length = [Math]::Min($line.Length, $remainingCharacters - $newlineLength)
                    Write-Output $line.Substring(0, $length)
                    $remainingLines--
                    $remainingCharacters -= $length + $newlineLength
                    if ($length -lt $line.Length) { $truncated = $true }
                }
            }
        }
    }
    end {
        if ($truncated) { Write-Output '[output truncated; narrow the request or read another line window]' }
    }
}

function Invoke-BoundedNative {
    <#
    .SYNOPSIS
    Streams bounded stdout and stderr and rejects unexpected native exit codes.
    #>
    param(
        [string]$Command,
        [string[]]$Arguments,
        [int]$MaxLines,
        [int]$MaxCharacters,
        [int[]]$AcceptedExitCodes = @(0)
    )
    $PSNativeCommandUseErrorActionPreference = $false
    & $Command @Arguments 2>&1 |
        Write-BoundedOutput -MaxLines $MaxLines -MaxCharacters $MaxCharacters
    if ($LASTEXITCODE -notin $AcceptedExitCodes) {
        throw "$Command exited with code $LASTEXITCODE."
    }
}
