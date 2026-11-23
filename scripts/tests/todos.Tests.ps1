#requires -Version 7.0
# Exercises TODO ticket references against a temporary ticket directory.
$ErrorActionPreference = 'Stop'
. (Join-Path $PSScriptRoot '../lib/native.ps1')
. (Join-Path $PSScriptRoot '../lib/todos.ps1')

$root = Join-Path ([System.IO.Path]::GetTempPath()) "todos-tests-$([guid]::NewGuid())"
try {
    $tickets = New-Item -ItemType Directory -Path (Join-Path $root 'tickets')
    Set-Content -LiteralPath (Join-Path $tickets '0001-open.md') -Value "# T-0001: Open`n`nStatus: open"
    Set-Content -LiteralPath (Join-Path $tickets '0002-done.md') -Value "# T-0002: Done`n`nStatus: done"
    Set-Content -LiteralPath (Join-Path $tickets '0003-unknown.md') -Value "# T-0003: No status"
    Set-Content -LiteralPath (Join-Path $tickets 'README.md') -Value 'Not a ticket.'
    Set-Content -LiteralPath (Join-Path $root 'lib.rs') -Value @(
        '// TODO(T-0001): names an open ticket.',
        '// TODO: names nothing.',
        '// TODO(T-0002): names a done ticket.',
        '// TODO(T-0009): names a missing ticket.',
        'let TODO_LIST = todo!();'
    )

    $violations = @(Get-TodoViolations -Root $root -Files @('lib.rs') -TicketDirectory 'tickets')
    $expected = @(
        "0003-unknown.md needs a 'Status: open' or 'Status: done' line.",
        'lib.rs:2: TODO names no ticket; write TODO(T-NNNN).',
        'lib.rs:3: TODO names T-0002, which is done.',
        'lib.rs:4: TODO names T-0009, which does not exist.'
    )
    if (($violations -join "`n") -ne ($expected -join "`n")) {
        throw "Unexpected TODO violations:`n$($violations -join "`n")"
    }

    $absent = @(Get-TodoViolations -Root $root -Files @('lib.rs') -TicketDirectory 'absent')
    if (-not ($absent -contains 'lib.rs:1: TODO names T-0001, which does not exist.')) {
        throw 'A missing ticket directory must leave every reference unresolved.'
    }
    if (@(Get-TodoViolations -Root $root -Files @() -TicketDirectory 'tickets').Count -ne 1) {
        throw 'Ticket files must be checked even when no source files are given.'
    }
} finally {
    Remove-Item -LiteralPath $root -Recurse -Force -ErrorAction SilentlyContinue
}
