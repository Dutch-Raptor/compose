//! Resolves syntax names into stable identities for later static-analysis phases.
//!
//! `compose-syntax` supplies lossless trees and `compose-project` supplies the
//! module graph. This crate indexes declarations before resolving bodies, then
//! produces scopes, symbol identities, usages, captures, and recoverable
//! diagnostics. `compose-types` consumes those identities; this crate does not
//! infer types or execute code.
//!
//! [`NameResolver`] is the low-level single-tree interface. Program clients
//! should retain [`ResolutionResult`], because its partial tables remain useful
//! when unresolved names produced diagnostics.

/// Stable expression identities shared with downstream analysis.
pub mod expr_id;
/// Source-fixture adapter for staged resolution tests and documentation.
#[cfg(feature = "fixture")]
pub mod fixture;
/// Resolver-local module namespaces.
pub mod module;
mod resolver;
/// Lexical and flow-scope representation.
pub mod scope;
/// Resolved symbol metadata and role-checked identities.
pub mod symbol;

pub use compose_typeinfo::SymbolId;
pub use expr_id::{ExprId, ExprIdTable};
/// Cross-module declaration indexing and path resolution.
pub use resolver::program;
pub use resolver::{NameResolver, ProgramResolution, ResolutionResult};
pub use symbol::{Symbol, SymbolUsage};
