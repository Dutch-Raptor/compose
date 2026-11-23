#requires -Version 7.0
# Exercises fail-fast validation without running a real build. The layering and TODO checks
# run against an empty mocked workspace and the repository's real tracked files.
$ErrorActionPreference = 'Stop'
$check = Join-Path $PSScriptRoot '../check.ps1'
$calls = [System.Collections.Generic.List[string]]::new()
$previousExitCode = $global:LASTEXITCODE
$failAt = 0

function cargo {
    $calls.Add(($args -join ' '))
    $global:LASTEXITCODE = if ($calls.Count -eq $failAt) { 17 } else { 0 }
    if ($args[0] -eq 'metadata') {
        '{"packages":[],"metadata":{"layering":{"layers":[],"test-tooling":[],"vendored":[]}}}'
    }
}

try {
    $before = (Get-Location).Path
    foreach ($failAt in @(1, 2, 3, 4, 0)) {
        $calls.Clear()
        $failure = $null
        try { & $check } catch { $failure = $_ }
        if ($failAt -eq 0) {
            if ($null -ne $failure -or $calls.Count -ne 4) {
                throw "Successful validation must complete all four cargo commands: $failure"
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
            'metadata --format-version 1 --no-deps',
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
