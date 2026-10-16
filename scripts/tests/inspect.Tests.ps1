#requires -Version 7.0
# Exercises the inspection command while keeping Git output independent of the worktree.
$ErrorActionPreference = 'Stop'
$inspect = Join-Path $PSScriptRoot '../inspect.ps1'
$previousExitCode = $global:LASTEXITCODE
$seen = [System.Collections.Generic.List[string]]::new()
$inspectionGitExitCode = 0
$inspectionSearchExitCode = 1

function git {
    $seen.Clear()
    foreach ($argument in $args) { $seen.Add([string]$argument) }
    foreach ($index in 1..1000) { 'x' * 100 }
    $global:LASTEXITCODE = $inspectionGitExitCode
}

function rg {
    $seen.Clear()
    foreach ($argument in $args) { $seen.Add([string]$argument) }
    if ($inspectionSearchExitCode -eq 0) { 'file.rs:2:needle' }
    if ($inspectionSearchExitCode -eq 2) { 'search failure' }
    $global:LASTEXITCODE = $inspectionSearchExitCode
}

Push-Location $PSScriptRoot
try {
    $before = (Get-Location).Path
    $output = @(& $inspect -MaxLines 3 -MaxCharacters 64)
    if ($output.Count -gt 4 -or ($output -join "`n").Length -gt 200) {
        throw 'Inspection must bound both line count and character count.'
    }
    if ($output[-1] -notmatch 'truncated') { throw 'Inspection must disclose truncated output.' }
    foreach ($flag in @('--no-pager', '--no-ext-diff', '--no-textconv', '--no-color')) {
        if ($flag -notin $seen) { throw "Git inspection must include $flag." }
    }
    $output = @(& $inspect -MaxLines 3 -MaxCharacters 4096)
    if ($output.Count -ne 4 -or $output[-1] -notmatch 'truncated') {
        throw 'The line cap must apply even when the character budget remains.'
    }
    $inspectionGitExitCode = 23
    $failure = $null
    try { $null = & $inspect -MaxLines 1 -MaxCharacters 64 } catch { $failure = $_ }
    if ($null -eq $failure -or $failure.ToString() -notmatch 'exited with code 23') {
        throw 'Output truncation must not hide a late native failure.'
    }
    $inspectionGitExitCode = 0

    $output = @(& $inspect -Read 'scripts/tests/fixtures/sample [window].txt' -StartLine 2 -LineCount 2)
    if ($output.Count -ne 2 -or $output[0] -ne '2: second' -or $output[1] -ne '3: third') {
        throw 'File windows must use repository-relative literal paths and preserve source line numbers.'
    }
    $output = @(& $inspect -Search 'absent')
    if ($output.Count -ne 0) { throw 'An empty search must succeed without invented matches.' }
    $inspectionSearchExitCode = 0
    $output = @(& $inspect -Search '-needle' -Path 'compose-ir/src' -Glob '*.rs')
    if ($output.Count -ne 1 -or $output[0] -ne 'file.rs:2:needle') {
        throw 'Search must preserve native match output.'
    }
    $separator = $seen.IndexOf('--')
    if ('*.rs' -notin $seen -or $separator -lt 0 -or $seen[$separator + 1] -ne '-needle') {
        throw 'Search patterns and globs must reach ripgrep as literal arguments.'
    }
    $inspectionSearchExitCode = 2
    $failure = $null
    try { $null = & $inspect -Search 'failure' } catch { $failure = $_ }
    if ($null -eq $failure -or $failure.ToString() -notmatch 'exited with code 2') {
        throw 'A failed search must not be treated as no matches.'
    }
    if ((Get-Location).Path -ne $before) { throw 'Search must restore location after failure.' }

    $failure = $null
    try { $null = & $inspect -Read '../Cargo.toml' } catch { $failure = $_ }
    if ($null -eq $failure -or $failure.ToString() -notmatch 'inside the repository') {
        throw 'Literal reads must reject paths outside the repository before opening them.'
    }
    $null = & $inspect -Staged -Base 'HEAD~1' -Path @('file with spaces.rs', 'src/other.rs')
    foreach ($argument in @('--cached', 'HEAD~1', '--', 'file with spaces.rs', 'src/other.rs')) {
        if ($argument -notin $seen) { throw "Diff must preserve the requested argument: $argument." }
    }
    $failure = $null
    try { $null = & $inspect -Base '--no-index' } catch { $failure = $_ }
    if ($null -eq $failure -or $failure.ToString() -notmatch 'not an option') {
        throw 'A revision argument must not enable another Git operation.'
    }
    $failure = $null
    try { $null = & $inspect -MaxCharacters 65537 } catch { $failure = $_ }
    if ($null -eq $failure) { throw 'Inspection must reject an unbounded character budget.' }
} finally {
    Pop-Location
    $global:LASTEXITCODE = $previousExitCode
}
