//! Procedural macros connect Rust definitions to Compose runtime metadata.
//!
//! Most users encounter these macros through `compose-library`. Use [`func`] to
//! expose a Rust function, [`ty`] to define its Compose type mapping, [`interface`]
//! to describe a native interface, and [`scope`] to collect definitions into a
//! module scope. Macro arguments declare the Compose-facing contract; invalid
//! signatures are reported as compile errors at the annotated definition.

// Expansion support is shared across macro branches, so a helper can be unused
// for one compiled feature set while remaining part of another branch.
#![allow(unused)]
// Sibling expansion modules call helpers that are public within this proc-macro
// crate but intentionally unreachable to downstream crates.
#![allow(unreachable_pub)]
mod cast;
mod func;
mod interface;
mod kw;
mod scope;
mod ty;
mod util;

use proc_macro::TokenStream as BoundaryStream;

/// Exposes a Rust function as a callable Compose definition.
#[proc_macro_attribute]
pub fn func(stream: BoundaryStream, item: BoundaryStream) -> BoundaryStream {
    let item = syn::parse_macro_input!(item as syn::ItemFn);
    func::func(stream.into(), &item)
        .unwrap_or_else(|err| err.to_compile_error())
        .into()
}

/// Generates conversions between a Rust type and Compose runtime values.
#[proc_macro]
pub fn cast(stream: BoundaryStream) -> BoundaryStream {
    cast::cast(stream.into())
        .unwrap_or_else(|err| err.to_compile_error())
        .into()
}

/// Associates a Rust type with its Compose type metadata.
#[proc_macro_attribute]
pub fn ty(stream: BoundaryStream, item: BoundaryStream) -> BoundaryStream {
    let item = syn::parse_macro_input!(item as syn::Item);
    ty::ty(stream.into(), &item)
        .unwrap_or_else(|err| err.to_compile_error())
        .into()
}

/// Declares a Rust marker trait as a Compose interface.
#[proc_macro_attribute]
pub fn interface(stream: BoundaryStream, item: BoundaryStream) -> BoundaryStream {
    let item = syn::parse_macro_input!(item as syn::ItemTrait);
    interface::interface(stream.into(), &item)
        .unwrap_or_else(|err| err.to_compile_error())
        .into()
}

/// Collects native definitions from an implementation block into a Compose scope.
#[proc_macro_attribute]
pub fn scope(stream: BoundaryStream, item: BoundaryStream) -> BoundaryStream {
    let item = syn::parse_macro_input!(item as syn::Item);
    scope::scope(stream.into(), item)
        .unwrap_or_else(|err| err.to_compile_error())
        .into()
}
