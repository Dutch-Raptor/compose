#requires -Version 7.0
# Exercises fail-fast validation without running a real build.
$ErrorActionPreference = 'Stop'
$check = Join-Path $PSScriptRoot '../check.ps1'
$calls = [System.Collections.Generic.List[string]]::new()
$previousExitCode = $global:LASTEXITCODE
$failAt = 0

function cargo {
    $calls.Add(($args -join ' '))
    $global:LASTEXITCODE = if ($calls.Count -eq $failAt) { 17 } else { 0 }
}

try {
    $before = (Get-Location).Path
    foreach ($failAt in @(1, 2, 3, 0)) {
        $calls.Clear()
        $failure = $null
        try { & $check } catch { $failure = $_ }
        if ($failAt -eq 0) {
            if ($null -ne $failure -or $calls.Count -ne 3) {
                throw 'Successful validation must complete all three checks.'
            }
        } else {
            if ($null -eq $failure -or $failure.ToString() -notmatch 'exited with code 17') {
                throw 'Failed validation must report the native command and exit code.'
            }
            if ($calls.Count -ne $failAt) {
                throw 'Validation must stop at the first failed check.'
            }
        }
        $expected = @(
            'fmt --all --check',
            'clippy --workspace --all-targets -- -D warnings',
            'test --workspace'
        )
        for ($index = 0; $index -lt $calls.Count; $index++) {
            if ($calls[$index] -ne $expected[$index]) { throw 'Unexpected validation command.' }
        }
        if ((Get-Location).Path -ne $before) {
            throw 'Validation must restore the caller location after success or failure.'
        }
    }
} finally {
    $global:LASTEXITCODE = $previousExitCode
}
