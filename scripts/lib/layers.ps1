# Checks workspace crate dependencies against the layer map in the root Cargo.toml.

function Get-LayerViolations {
    <#
    .SYNOPSIS
    Returns one message for each crate placement or dependency that breaks the layer map.
    .DESCRIPTION
    Takes parsed `cargo metadata --no-deps` output whose workspace metadata holds a `layering`
    table. Every workspace crate belongs to exactly one layer or side layer (test tooling or
    vendored). A layer crate depends only on lower layers and on crates listed before it in its
    own layer. Any crate may depend on a vendored crate. Test tooling is allowed as a
    dev-dependency, as an optional dependency, or as any dependency of a documentation tester.
    Side-layer crates may otherwise depend on any workspace crate. Returns no messages when the
    map holds.
    #>
    param([Parameter(Mandatory)]$Metadata)

    $layering = $Metadata.metadata.layering
    if ($null -eq $layering) { return @('Cargo.toml has no [workspace.metadata.layering] table.') }

    $violations = [System.Collections.Generic.List[string]]::new()
    $members = [System.Collections.Generic.HashSet[string]]::new([string[]]@($Metadata.packages.name))
    $placements = @{}
    $entries = [System.Collections.Generic.List[object]]::new()
    $rank = 0
    foreach ($layer in @($layering.layers)) {
        $position = 0
        foreach ($crate in @($layer.crates)) {
            $entries.Add([pscustomobject]@{ Crate = $crate; Layer = $layer.name; Rank = $rank; Position = $position })
            $position++
        }
        $rank++
    }
    foreach ($side in @('test-tooling', 'vendored')) {
        foreach ($crate in @($layering.$side)) {
            $entries.Add([pscustomobject]@{ Crate = $crate; Layer = $side; Rank = $null; Position = $null })
        }
    }
    foreach ($entry in $entries) {
        if (-not $members.Contains($entry.Crate)) {
            $violations.Add("$($entry.Crate) is placed in $($entry.Layer) but is not a workspace crate.")
        } elseif ($placements.ContainsKey($entry.Crate)) {
            $violations.Add("$($entry.Crate) is placed in both $($placements[$entry.Crate].Layer) and $($entry.Layer).")
        } else {
            $placements[$entry.Crate] = $entry
        }
    }
    foreach ($crate in @($layering.'documentation-testers')) {
        if (-not $members.Contains($crate)) {
            $violations.Add("$crate is listed as a documentation tester but is not a workspace crate.")
        }
    }
    foreach ($package in @($Metadata.packages | Sort-Object name)) {
        if (-not $placements.ContainsKey($package.name)) {
            $violations.Add("$($package.name) is not placed in any layer.")
        }
    }

    $testers = @($layering.'documentation-testers')
    foreach ($package in @($Metadata.packages | Sort-Object name)) {
        $from = $placements[$package.name]
        if ($null -eq $from) { continue }
        foreach ($dependency in @($package.dependencies)) {
            $to = $placements[$dependency.name]
            if ($null -eq $to -or $to.Crate -eq $from.Crate) { continue }
            $kind = if ($dependency.kind) { $dependency.kind } else { 'normal' }
            if ($to.Layer -eq 'vendored') { continue }
            if ($to.Layer -eq 'test-tooling') {
                if ($kind -ne 'dev' -and -not $dependency.optional -and $testers -notcontains $from.Crate) {
                    $violations.Add("$($from.Crate) takes test tooling $($to.Crate) as a required $kind dependency; use a dev-dependency or an optional fixture dependency.")
                }
                continue
            }
            if ($null -eq $from.Rank) { continue }
            if ($to.Rank -gt $from.Rank) {
                $violations.Add("$($from.Crate) ($($from.Layer)) depends upward on $($to.Crate) ($($to.Layer)).")
            } elseif ($to.Rank -eq $from.Rank -and $to.Position -gt $from.Position) {
                $violations.Add("$($from.Crate) depends on $($to.Crate), which is listed after it in $($from.Layer).")
            }
        }
    }
    $violations
}

function Get-VendoredDirectories {
    <#
    .SYNOPSIS
    Returns the directories of vendored crates, relative to Root.
    #>
    param([Parameter(Mandatory)]$Metadata, [Parameter(Mandatory)][string]$Root)

    $vendored = @($Metadata.metadata.layering.vendored)
    foreach ($package in @($Metadata.packages | Where-Object { $vendored -contains $_.name })) {
        [System.IO.Path]::GetRelativePath($Root, (Split-Path $package.manifest_path -Parent))
    }
}
