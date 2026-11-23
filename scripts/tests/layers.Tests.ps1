#requires -Version 7.0
# Exercises the crate layer rules on small synthetic workspaces.
$ErrorActionPreference = 'Stop'
. (Join-Path $PSScriptRoot '../lib/layers.ps1')

function New-Dependency([string]$Name, [string]$Kind = $null, [bool]$Optional = $false) {
    [pscustomobject]@{ name = $Name; kind = $Kind; optional = $Optional }
}

function New-Metadata([hashtable]$Dependencies, [string[]]$ExtraPackages = @(), $Layering = $null) {
    if ($null -eq $Layering) {
        $Layering = [pscustomobject]@{
            layers = @(
                [pscustomobject]@{ name = 'base'; crates = @('a', 'a2') },
                [pscustomobject]@{ name = 'top'; crates = @('b', 'd') }
            )
            'test-tooling' = @('t')
            vendored = @('v')
            'documentation-testers' = @('d')
        }
    }
    $names = @('a', 'a2', 'b', 'd', 't', 'v') + $ExtraPackages
    [pscustomobject]@{
        packages = @($names | ForEach-Object {
            $packageDependencies = if ($Dependencies.ContainsKey($_)) { @($Dependencies[$_]) } else { @() }
            [pscustomobject]@{ name = $_; dependencies = $packageDependencies }
        })
        metadata = [pscustomobject]@{ layering = $Layering }
    }
}

function Assert-Violations($Metadata, [string[]]$Patterns, [string]$Case) {
    $violations = @(Get-LayerViolations -Metadata $Metadata)
    if ($violations.Count -ne $Patterns.Count) {
        throw "${Case}: expected $($Patterns.Count) violations, got:`n$($violations -join "`n")"
    }
    foreach ($pattern in $Patterns) {
        if (-not ($violations | Where-Object { $_ -match $pattern })) {
            throw "${Case}: no violation matches '$pattern' in:`n$($violations -join "`n")"
        }
    }
}

Assert-Violations -Case 'allowed dependencies' -Patterns @() -Metadata (New-Metadata @{
    a2 = @(New-Dependency 'a'; New-Dependency 'v'; New-Dependency 't' -Optional $true)
    b = @(New-Dependency 'a'; New-Dependency 'a2'; New-Dependency 't' 'dev'; New-Dependency 'b' 'dev')
    d = @(New-Dependency 'b'; New-Dependency 't')
    t = @(New-Dependency 'd')
    v = @(New-Dependency 'a')
    a = @(New-Dependency 'serde')
})

Assert-Violations -Case 'upward' -Patterns @('^a \(base\) depends upward on b \(top\)\.$') `
    -Metadata (New-Metadata @{ a = @(New-Dependency 'b' 'dev') })

Assert-Violations -Case 'later in layer' -Patterns @('^a depends on a2, which is listed after it in base\.$') `
    -Metadata (New-Metadata @{ a = @(New-Dependency 'a2') })

Assert-Violations -Case 'required test tooling' -Patterns @(
    '^b takes test tooling t as a required normal dependency',
    '^a takes test tooling t as a required build dependency'
) -Metadata (New-Metadata @{ b = @(New-Dependency 't'); a = @(New-Dependency 't' 'build') })

Assert-Violations -Case 'unplaced crate' -Patterns @('^x is not placed in any layer\.$') `
    -Metadata (New-Metadata @{} -ExtraPackages @('x'))

$layering = [pscustomobject]@{
    layers = @([pscustomobject]@{ name = 'base'; crates = @('a', 'a2', 'b', 'd', 'ghost') })
    'test-tooling' = @('t', 'a')
    vendored = @('v')
    'documentation-testers' = @('phantom')
}
Assert-Violations -Case 'malformed map' -Patterns @(
    '^ghost is placed in base but is not a workspace crate\.$',
    '^a is placed in both base and test-tooling\.$',
    '^phantom is listed as a documentation tester but is not a workspace crate\.$'
) -Metadata (New-Metadata @{} -Layering $layering)

$missing = [pscustomobject]@{ packages = @(); metadata = $null }
Assert-Violations -Case 'missing table' -Patterns @('no \[workspace\.metadata\.layering\] table') -Metadata $missing
