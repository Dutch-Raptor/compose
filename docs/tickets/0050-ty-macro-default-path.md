# T-0050: The `#[ty]` macro's default path emits code that cannot compile

Status: open

Severity: low. Standards: misuse resistance (the default path is the checked, working one);
comments and documentation.

When the `cast` flag is absent, `compose-macros/src/ty.rs:171-175` emits
`::compose_library::foundations::cast! { type #ident, }`, but no `cast!` macro is exported at that
path and `CastData` (`compose-macros/src/cast.rs:116-137`) cannot parse `type X`. All 14 `#[ty]`
uses pass `cast`, so the default branch is dead and broken, and `ty.rs:272-273` documents `cast`
as "The backing type supplies its own cast implementation". A new author who omits the flag gets
an unrelated resolution error.

Fix sketch: remove the branch and the flag, or implement the default and rename the flag for what
it does (for example `own_cast`).
