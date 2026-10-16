#requires -Version 7.0
<#
.SYNOPSIS
Shows bounded, plain-text repository diffs, file windows, or search matches.
.DESCRIPTION
Payload output is capped by both line and character count. A truncation notice is
outside those caps. Git configuration is left unchanged.
#>
[CmdletBinding(DefaultParameterSetName = 'Diff')]
param(
    [Parameter(Mandatory, ParameterSetName = 'Read')][string]$Read,
    [Parameter(ParameterSetName = 'Read')][ValidateRange(1, 2147483647)][int]$StartLine = 1,
    [Parameter(ParameterSetName = 'Read')][ValidateRange(1, 500)][int]$LineCount = 80,
    [Parameter(Mandatory, ParameterSetName = 'Search')][string]$Search,
    [Parameter(ParameterSetName = 'Search')][string[]]$Glob = @(),
    [Parameter(ParameterSetName = 'Search')]
    [Parameter(ParameterSetName = 'Diff')][string[]]$Path = @(),
    [Parameter(ParameterSetName = 'Diff')][ValidateNotNullOrEmpty()][string]$Base,
    [Parameter(ParameterSetName = 'Diff')][switch]$Staged,
    [ValidateRange(1, 500)][int]$MaxLines = 160,
    [ValidateRange(64, 65536)][int]$MaxCharacters = 16000
)

$ErrorActionPreference = 'Stop'
. (Join-Path $PSScriptRoot 'lib/output.ps1')
. (Join-Path $PSScriptRoot 'lib/read.ps1')
$repository = Split-Path $PSScriptRoot -Parent
if ($PSCmdlet.ParameterSetName -eq 'Read') {
    Read-RepositoryWindow -Repository $repository -LiteralPath $Read -StartLine $StartLine -LineCount $LineCount |
        Write-BoundedOutput -MaxLines $MaxLines -MaxCharacters $MaxCharacters
    return
}
if ($PSCmdlet.ParameterSetName -eq 'Search') {
    $arguments = @('--line-number', '--with-filename', '--no-heading', '--color', 'never')
    foreach ($filter in $Glob) { $arguments += @('--glob', $filter) }
    $arguments += @('--', $Search)
    if ($Path.Count -gt 0) { $arguments += $Path } else { $arguments += '.' }
    Push-Location $repository
    try {
        Invoke-BoundedNative -Command rg -Arguments $arguments -MaxLines $MaxLines -MaxCharacters $MaxCharacters -AcceptedExitCodes @(0, 1)
    } finally {
        Pop-Location
    }
    return
}
$arguments = @('-C', $repository, '--no-pager', 'diff', '--no-ext-diff', '--no-textconv',
    '--no-color', '--unified=3')
if ($Staged) { $arguments += '--cached' }
if ($Base) {
    if ($Base.StartsWith('-')) { throw 'Base must be a Git revision, not an option.' }
    $arguments += $Base
}
$arguments += '--'
$arguments += $Path
Invoke-BoundedNative -Command git -Arguments $arguments -MaxLines $MaxLines -MaxCharacters $MaxCharacters
