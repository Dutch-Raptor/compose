# Reads literal file windows without following links out of the selected repository.

function Get-RepositoryFile {
    <#
    .SYNOPSIS
    Resolves an ordinary file inside the repository, rejecting traversal and descendant links.
    #>
    param([string]$Repository, [string]$LiteralPath)
    $full = [IO.Path]::GetFullPath($LiteralPath, $Repository)
    $relative = [IO.Path]::GetRelativePath($Repository, $full)
    if ([IO.Path]::IsPathRooted($relative) -or $relative -eq '..' -or
        $relative.StartsWith('../') -or $relative.StartsWith('..\')) {
        throw 'Read paths must remain inside the repository.'
    }
    $file = Get-Item -LiteralPath $full -Force
    if ($file.PSIsContainer) { throw 'Read requires a file, not a directory.' }
    $item = $file
    while ($item.FullName -ne $Repository) {
        if ($item.Attributes -band [IO.FileAttributes]::ReparsePoint) {
            throw 'Read requires an ordinary repository file without descendant links.'
        }
        $parent = Split-Path $item.FullName -Parent
        $item = Get-Item -LiteralPath $parent -Force
    }
    $file.FullName
}

function Read-RepositoryWindow {
    <#
    .SYNOPSIS
    Reads a repository file window with one-based source line numbers.
    #>
    param([string]$Repository, [string]$LiteralPath, [int]$StartLine, [int]$LineCount)
    $file = Get-RepositoryFile -Repository $Repository -LiteralPath $LiteralPath
    $lineNumber = $StartLine
    Get-Content -LiteralPath $file | Select-Object -Skip ($StartLine - 1) -First $LineCount |
        ForEach-Object {
            "${lineNumber}: $_"
            $lineNumber++
        }
}
