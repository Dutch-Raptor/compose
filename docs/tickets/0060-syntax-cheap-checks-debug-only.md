# T-0060: Cheap syntax invariants are debug-only, so release builds continue with wrong results

Status: open

Severity: medium. Standards: misuse resistance (cheap checks stay on in every build).

- `range_as_number` (`compose-syntax/src/span.rs:189-199`) uses `debug_assert!(range.start <= max)`
  and then clamps. `max` is about 16 MiB (`RANGE_PART_BITS = 24`) and nothing limits source size,
  so a larger source panics on user input in debug builds and gets silently wrong spans in
  release.
- `matching_closing_delim` (`compose-syntax/src/scanner.rs:168-171`) uses
  `debug_assert!(current_level > 0)` and then computes `current_level - 1`, which wraps in release
  and scans to the end of input.
- The parser node budget (`compose-syntax/src/parser/mod.rs:749-757`) is debug-only by ADR 0033;
  the standards do not yet record that exception.

Fix sketch: reject oversized sources with a diagnostic at `Source::new` or parse and make the span
check an `assert!`; make the scanner precondition an `expect` with an invariant message; record
the node budget as a standards exception or amend the assertions rule.
