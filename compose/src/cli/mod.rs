//! Static-analysis commands provided by the Compose CLI.
//!
//! Install the current CLI from the repository with Cargo:
//!
//! ```bash
//! cargo install --git https://github.com/Dutch-Raptor/compose.git
//! ```
//!
//! The typed-IR transition deliberately leaves execution and the REPL unavailable.
//! The CLI currently formats source, resolves names, checks complete programs,
//! prints inferred expression types, and explains diagnostics:
//!
//! ```bash
//! compose fmt main.cmps
//! compose resolve main.cmps
//! compose check main.cmps
//! compose infer main.cmps
//! compose explain E0003
//! ```
//!
//! `check` and `infer` load the complete module tree rooted at the supplied entry
//! source. `resolve` operates on one source file, while `fmt` does not perform
//! semantic analysis.
