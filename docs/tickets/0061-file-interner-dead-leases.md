# T-0061: `FileInterner` silently ignores leases on dead identities

Status: open

Severity: medium. Standards: misuse resistance (enforcement ladder: rung 6 without a reason where a
cheap check exists); invariant ownership (lease accounting).

`retain` (`compose-syntax/src/file.rs:129-133`) does nothing when the slot is `None`, `release`
(`file.rs:136-142`) returns silently when the slot is missing, and `Lease::new` (`file.rs:280-288`)
documents that the identity "must be live" without checking it. `Source::new(stale_id, ..)` on a
released identity whose number is later reused for path P by another table takes no lease;
dropping the `Source` then decrements P's lease to zero and frees P's identity while the other
table still holds it, so its `FileId` later names an unrelated path, the misuse
`docs/file-identity-design.md` names under Consequences. Separately, `try_path` (`file.rs:354`)
treats a poisoned lock as "released" while every writer recovers from poisoning
(`file.rs:219, 233, 244, 258, 285, 295`), and its comment (`352-353`) attributes the `?` to
contention, which `read()` does not report.

Fix sketch: `retain` and `release` `expect` the slot to be live ("a lease is only taken or dropped
on a live identity"); decide one poison policy and correct the comment.
