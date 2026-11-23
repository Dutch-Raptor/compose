# Repository commands

Run these commands with PowerShell 7 (`pwsh`). They locate the repository from their own
paths, so an absolute script path also works from another directory.

## Validation

```powershell
pwsh -NoProfile -File scripts/check.ps1
pwsh -NoProfile -File scripts/test.ps1
```

`check.ps1` first checks crate dependencies against the layer map in the root
`Cargo.toml` and checks that every tracked Rust `TODO` outside vendored crates names an open
ticket in `docs/tickets/`; each check lists every violation it finds. It then runs
formatting, strict Clippy, and workspace tests sequentially. It stops on the first failed
check or nonzero native exit code and reports it. `test.ps1` runs the tooling contract tests
without Pester or another test-module dependency.

## Bounded inspection

```powershell
pwsh -NoProfile -File scripts/inspect.ps1 -Path compose-types/src/check/report.rs
pwsh -NoProfile -File scripts/inspect.ps1 -Staged
pwsh -NoProfile -File scripts/inspect.ps1 -Base HEAD~1 -Path compose-ir
pwsh -NoProfile -File scripts/inspect.ps1 -Read compose-types/src/solver.rs -StartLine 80 -LineCount 40
pwsh -NoProfile -File scripts/inspect.ps1 -Search 'compile_fail' -Path compose-types -Glob '*.rs'
```

With no mode selected, inspection shows the ordinary unstaged tracked-file diff.
Diffs disable pagers, external diff programs, text-conversion helpers, and color for
that invocation only; global Git configuration is unchanged. `-Staged` selects the
index, and `-Base` supplies one Git revision argument. Paths after `-Path` remain
separate arguments, including names with spaces.

Reads use literal file names and one-based source line numbers, and accept only
ordinary files within the repository without descendant symlinks or junctions.
Searches use ripgrep regular expressions; provide file filters through `-Glob`,
not shell-expanded paths. No matches succeeds, while a ripgrep error fails.
Ripgrep is required only for searches.

Payload output has both a line cap and a character cap, configurable through
`-MaxLines` and `-MaxCharacters` within their declared ranges. Character accounting
includes line endings. The fixed truncation notice is outside these caps; commands
are drained so a late native failure is still reported. A read window is intentional
selection, not a promise to display the whole file.

Before patching, read the target window again. If patch context no longer matches,
refresh that window instead of replacing the whole file. Narrow paths, filters, or
line windows when output is truncated. Use `rg --files` for file discovery.
