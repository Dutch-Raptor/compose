# Checks that every source TODO names an open local ticket.

function Get-TodoViolations {
    <#
    .SYNOPSIS
    Returns one message for each malformed ticket and each TODO that names no open ticket.
    .DESCRIPTION
    Tickets are `NNNN-slug.md` files in TicketDirectory, each with a `Status: open` or
    `Status: done` line. Every `TODO` in Files must be written `TODO(T-NNNN)` and name an open
    ticket. Files are paths relative to Root. Returns no messages when every reference holds.
    #>
    param(
        [Parameter(Mandatory)][string]$Root,
        [Parameter(Mandatory)][AllowEmptyCollection()][string[]]$Files,
        [Parameter(Mandatory)][string]$TicketDirectory
    )

    $violations = [System.Collections.Generic.List[string]]::new()
    $statuses = @{}
    $ticketPath = Join-Path $Root $TicketDirectory
    if (Test-Path -LiteralPath $ticketPath) {
        foreach ($ticket in @(Get-ChildItem -LiteralPath $ticketPath -Filter '*.md' | Sort-Object Name)) {
            if ($ticket.Name -notmatch '^(\d{4})-.+\.md$') { continue }
            $id = "T-$($Matches[1])"
            $statusLine = Select-String -LiteralPath $ticket.FullName -Pattern '^Status:\s*(\S+)\s*$' |
                Select-Object -First 1
            $status = if ($statusLine) { $statusLine.Matches[0].Groups[1].Value } else { $null }
            if ($statuses.ContainsKey($id)) {
                $violations.Add("$id is numbered by more than one ticket file.")
            } elseif ($status -notin @('open', 'done')) {
                $violations.Add("$($ticket.Name) needs a 'Status: open' or 'Status: done' line.")
            } else {
                $statuses[$id] = $status
            }
        }
    }

    foreach ($file in $Files) {
        $lineNumber = 0
        foreach ($line in Get-Content -LiteralPath (Join-Path $Root $file)) {
            $lineNumber++
            foreach ($match in [regex]::Matches($line, '\bTODO\b(?:\((?<reference>[^)]*)\))?')) {
                $reference = $match.Groups['reference'].Value
                $location = "${file}:${lineNumber}"
                if ($reference -notmatch '^T-\d{4}$') {
                    $violations.Add("${location}: TODO names no ticket; write TODO(T-NNNN).")
                } elseif (-not $statuses.ContainsKey($reference)) {
                    $violations.Add("${location}: TODO names $reference, which does not exist.")
                } elseif ($statuses[$reference] -eq 'done') {
                    $violations.Add("${location}: TODO names $reference, which is done.")
                }
            }
        }
    }
    $violations
}

function Get-TrackedRustFiles {
    <#
    .SYNOPSIS
    Returns Git-tracked Rust source paths, relative to the repository root, outside the
    excluded directories.
    #>
    param([Parameter(Mandatory)][AllowEmptyCollection()][string[]]$ExcludedDirectories)

    $prefixes = @($ExcludedDirectories | ForEach-Object { ($_ -replace '\\', '/').TrimEnd('/') + '/' })
    Invoke-CheckedNative git @('ls-files', '--', '*.rs') | Where-Object {
        $file = $_
        -not ($prefixes | Where-Object { $file.StartsWith($_) })
    }
}
