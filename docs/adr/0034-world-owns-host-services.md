# World owns host services

Compose must be embeddable in any Rust host, including `wasm32-unknown-unknown` in a
browser, with several independent sessions in one process. So the language pipeline
reaches no host service directly: sources and files, the library, program I/O and
time all come through `World`, and each host implements it. Time is one monotonic
clock returning a `Duration`, because wasm cannot construct an `Instant`; wall-clock
time is added as a further `World` method only when the library exposes it to
programs. Program file I/O, once the library supports it, goes through the same
boundary, so a browser host can serve files from memory.

## Considered options

- A wasm-only shim such as `web-time` would keep `Instant` working in the browser,
  but leaves every other host without control over time and fixes one platform
  rather than the boundary.
- Letting crates without a `World` in reach keep their own clock was rejected for the
  same reason. Such code receives what it needs from the caller that owns the
  `World`: the collector reports what it did, and the runtime times it.

## Consequences

Process-wide state that grows without bound or leaks, such as never-freed file
identities or library scopes leaked on every build, is a defect, because a host may
run many sessions for as long as it lives. Process-wide counters that only hand out
unique identities remain acceptable. Host tooling such as the CLI may still print to
the terminal directly; shared crates may not. Opt-in developer tracing is exempt and
stays disabled where no clock is available.
