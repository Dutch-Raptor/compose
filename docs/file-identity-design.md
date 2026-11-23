# Session-owned file identities

[ADR 0034](adr/0034-world-owns-host-services.md) forbids process-wide state that grows
without bound, because a host may run many sessions for as long as it lives. File
identities were such state: `FileId::new` and `FileId::fake` interned paths into one
process-wide table of at most 65,535 entries, leaked every path, and never released
anything. Each call to `compose_format::format` allocated two fresh identities, so a
long-lived language-server worker would panic after about 32,700 format requests.

## Decision

A `FileTable` owns the identities it hands out. A session holds one, for example
inside its `SourceStore`, and dropping the table releases every identity it holds.
Released numbers are reused, so the 16-bit limit applies to files that are live at the
same time across the process, not to every file ever named.

- `FileTable::intern(path)` returns the identity of `path`, shared with any other
  table that interned the same path while it is live. Repeated calls on one table
  hold one lease.
- `FileTable::fresh(path)` returns a new identity that no path lookup finds, for
  sources that must stay distinct from a file with the same name, such as formatter
  scratch text.
- Every `Source` also holds a lease on its identity, so a checked program, report,
  or graph that keeps its sources keeps their paths resolvable after the table that
  named them is dropped. `Source::from_string` takes a fresh identity and releases
  it when its last clone drops.
- `FileId::path` stays a process-wide lookup, now returning a shared
  `Arc<VirtualPath>` because entries can be released. Looking up a released identity
  panics; `try_path` returns `None`.
- The leaking constructors `FileId::new` and `FileId::fake` remain only for tests,
  behind `cfg(test)` and the `testing` feature of `compose-syntax`.

## Alternatives

- **Per-session numbering with no global lookup.** Each table would number its own
  files from 1 and every path lookup would go through the owning session. That removes
  the shared table entirely, but about forty call sites, every `World::name`, and
  `Debug` for spans resolve paths from a bare `FileId`, and identities from different
  sessions would collide silently if they ever met. Leased global numbering gives the
  same bound on memory with far less change.
- **Wider identities.** A span packs its file identity into 16 bits beside a 48-bit
  range. Widening the identity shrinks the largest supported file, and does not by
  itself release anything.

## Consequences

An identity must not outlive both the table that issued it and every source that
carries it. Spans and diagnostics are
values derived from a session's sources and are dropped with them. A stale identity
looked up after its table drops resolves to nothing, or, once its number is reused,
to an unrelated path. That is the same contract as any session-scoped handle and is
why tables are owned by the long-lived store rather than created per request.
