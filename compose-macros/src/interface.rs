//! Expansion of marker traits into native interface metadata.

use crate::kw;
use crate::util::{determine_name_and_title, foundations, parse_string};
use proc_macro2::TokenStream;
use quote::{format_ident, quote};
use syn::parse::{Parse, ParseStream};
use syn::{ItemTrait, Result};

/// Expands a marker trait and its options into native interface metadata.
pub fn interface(stream: TokenStream, item: &ItemTrait) -> Result<TokenStream> {
    let meta: Meta = syn::parse2(stream)?;
    let (name, _) = determine_name_and_title(meta.name, None, &item.ident, None)?;
    let ident = &item.ident;
    let marker = format_ident!("{}Interface", ident);
    let visibility = &item.vis;
    let parameters = item.generics.type_params().count();

    Ok(quote! {
        #item

        /// Compose declaration marker, independent of Rust dyn compatibility.
        #visibility struct #marker;

        impl #foundations::type_info::NativeInterface for #marker {
            const NAME: &'static str = #name;
            const OWNER: &'static str = module_path!();
            fn identity() -> ::compose_typeinfo::TypeName {
                static ID: ::std::sync::LazyLock<::compose_typeinfo::TypeName> = ::std::sync::LazyLock::new(|| ::compose_typeinfo::TypeName::new(#name));
                ID.clone()
            }
            fn parameter_count() -> usize { #parameters }
        }
    })
}

/// Options accepted by the native interface attribute.
struct Meta {
    /// Override for the Compose-visible interface name.
    name: Option<String>,
}

impl Parse for Meta {
    fn parse(input: ParseStream<'_>) -> Result<Self> {
        Ok(Self {
            name: parse_string::<kw::name>(input)?,
        })
    }
}
