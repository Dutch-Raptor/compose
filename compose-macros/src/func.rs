//! Parsing and expansion of native Compose function declarations.

use crate::kw;
use crate::util::{
    bail, documentation, foundations, has_attr, parse_flag, parse_key_value, parse_string,
    take_attr,
};
use proc_macro2::{Ident, TokenStream};
use quote::quote;
use syn::parse::{Parse, ParseStream};
use syn::spanned::Spanned;
use syn::{FnArg, ItemFn, Result, ReturnType, Type, parse_quote};

/// Expands an annotated Rust function into its implementation and runtime adapter.
pub fn func(stream: TokenStream, item: &ItemFn) -> Result<TokenStream> {
    let mut func = parse(stream, item)?;
    func.type_info = create_type_info(&func)?;
    Ok(create(&func, item))
}

/// Emits the rewritten function together with its generated metadata carrier.
fn create(func: &Func, item: &ItemFn) -> TokenStream {
    let Func { rust_name, vis, .. } = func;
    let definition = rewrite_fn_item(item);

    let function_type = create_func_ty(func);
    let data = create_func_data(func);

    let data_impl = if function_type.is_some() {
        quote! {
            impl ::compose_library::foundations::types::func::NativeFunc for #rust_name {
                fn data() -> &'static #foundations::types::func::NativeFuncData {
                    static DATA: #foundations::types::func::NativeFuncData = #data;
                    &DATA
                }
            }
        }
    } else {
        let ident_data = quote::format_ident!("{rust_name}_data");
        quote! {
            #vis fn #ident_data() -> &'static #foundations::types::func::NativeFuncData {
                static DATA: #foundations::types::func::NativeFuncData = #data;
                &DATA
            }
        }
    };

    quote! {
        #definition
        #function_type
        #data_impl
    }
}

/// Removes macro-only parameters and attributes from the emitted Rust function.
fn rewrite_fn_item(item: &ItemFn) -> ItemFn {
    let inputs = item.sig.inputs.iter().cloned().filter_map(|mut input| {
        if let FnArg::Typed(typed) = &mut input {
            if typed
                .attrs
                .iter()
                .any(|attr| attr.path().is_ident("external"))
            {
                return None;
            }
            typed.attrs.clear();
        }
        Some(input)
    });
    let mut item = item.clone();
    item.attrs.clear();
    item.sig.inputs = parse_quote! { #(#inputs),* };
    item
}

/// Emits the runtime descriptor for a validated native function.
fn create_func_data(func: &Func) -> TokenStream {
    let Func {
        name,
        rust_name,
        params: _params,
        return_type: _return_type,
        scope,
        parent: _parent,
        vis: _vis,
        special,
        ..
    } = func;

    let scope = if *scope {
        quote! { <#rust_name as #foundations::scope::NativeScope>::scope() }
    } else {
        quote! { &#foundations::scope::EMPTY_SCOPE }
    };

    let closure = create_wrapper_closure(func);
    let ty = &func.type_info;

    let fn_type = match special.self_ {
        Some(Param {
            binding: Binding::RefMut,
            ..
        }) => quote! { #foundations::types::func::FuncType::MethodMut },
        Some(_) => quote! { #foundations::types::func::FuncType::Method },
        None => quote! { #foundations::types::func::FuncType::Associated },
    };

    let name = quote! { #name };

    quote! {
        #foundations::types::func::NativeFuncData {
            name: #name,
            closure: #closure,
            scope: ::std::sync::LazyLock::new(|| #scope),
            fn_type: #fn_type,
            signature: ::std::sync::LazyLock::new(|| #ty),
        }
    }
}

/// Emit checked metadata, rejecting signatures that cannot be represented faithfully.
///
/// Explicit signatures include the receiver as the first parameter, as in
/// `#[func(signature = "<T>(Vec<T>, T) -> ()")]`.
fn create_type_info(func: &Func) -> Result<TokenStream> {
    if func.runtime_only {
        if func.signature.is_some() {
            bail!(
                func.rust_name,
                "runtime_only cannot have a checked signature"
            );
        }
        return Ok(quote! { None });
    }
    let CheckedSignature {
        generics,
        parameters,
        result,
    } = checked_signature(func)?;
    let declarations = generics
        .iter()
        .map(|g| quote! { let #g = ::compose_typeinfo::TypeParameterId::fresh(); });
    let binders = generics.iter().map(|g| {
        let name = g.to_string();
        quote! { ::compose_typeinfo::GenericParameter { id:#g, name:#name.into() } }
    });
    let parameters = parameter_tokens(func, &parameters, &generics)?;
    let result = ty_tokens(&result, &generics)?;
    Ok(quote! { Some({
        #(#declarations)*
        ::compose_typeinfo::CallableSignature { type_parameters: vec![#(#binders),*], parameters: vec![#(#parameters),*], result: #result, bounds: vec![], bindings: vec![] }
    }) })
}

/// Portable signature parts selected from explicit metadata or Rust types.
struct CheckedSignature {
    /// Generic binders in declaration order.
    generics: Vec<Ident>,
    /// Compose-visible parameter types, including an instance receiver.
    parameters: Vec<Type>,
    /// Compose-visible result type.
    result: Type,
}

/// Selects and validates the source of a callable's checked signature.
fn checked_signature(func: &Func) -> Result<CheckedSignature> {
    if let Some(text) = &func.signature {
        explicit_signature(func, text)
    } else {
        rust_signature(func)
    }
}

/// Parses an authored Compose-facing signature and validates its binders and arity.
fn explicit_signature(func: &Func, text: &str) -> Result<CheckedSignature> {
    let signature: ExplicitSignature = syn::parse_str(text)?;
    let mut generics = Vec::new();
    for parameter in signature.generics.params {
        let syn::GenericParam::Type(parameter) = parameter else {
            bail!(parameter, "only type parameters are supported");
        };
        if !parameter.bounds.is_empty() || parameter.default.is_some() {
            bail!(parameter, "bounds and defaults are not supported yet");
        }
        if generics.contains(&parameter.ident) {
            bail!(parameter, "duplicate generic parameter");
        }
        generics.push(parameter.ident);
    }
    if signature.params.len() != func.params.len() + usize::from(func.special.self_.is_some()) {
        bail!(
            func.rust_name,
            "Compose signature must include the receiver and match positional arity"
        );
    }
    Ok(CheckedSignature {
        generics,
        parameters: signature.params,
        result: signature.result,
    })
}

/// Derives a Compose-facing signature from supported Rust implementation types.
fn rust_signature(func: &Func) -> Result<CheckedSignature> {
    let mut parameters: Vec<Type> = func.special.self_.iter().map(|p| p.ty.clone()).collect();
    for parameter in &func.params {
        let ty = if let Some(interface) = &parameter.interface {
            interface.clone()
        } else if parameter.variadic || parameter.named {
            let Type::Path(path) = &parameter.ty else {
                bail!(parameter.ty, "expected Vec or Option parameter");
            };
            let segment = path.path.segments.last().ok_or_else(|| {
                syn::Error::new_spanned(&parameter.ty, "expected a named container type")
            })?;
            first_generic_ty(segment)
                .ok_or_else(|| syn::Error::new_spanned(&parameter.ty, "expected one element type"))?
                .clone()
        } else {
            parameter.ty.clone()
        };
        parameters.push(ty);
    }
    Ok(CheckedSignature {
        generics: Vec::new(),
        parameters,
        result: func.return_type.clone(),
    })
}

/// Emits parameter metadata while preserving receiver, named, and variadic modes.
fn parameter_tokens(
    func: &Func,
    parameters: &[Type],
    generics: &[Ident],
) -> Result<Vec<TokenStream>> {
    let method = func.special.self_.is_some();
    let names = func
        .special
        .self_
        .iter()
        .map(|receiver| &receiver.name)
        .chain(func.params.iter().map(|parameter| &parameter.name));
    parameters
        .iter()
        .zip(names)
        .enumerate()
        .map(|(index, (ty, name))| {
            let ty = ty_tokens(ty, generics)?;
            let mode = index
                .checked_sub(usize::from(method))
                .and_then(|index| func.params.get(index));
            if mode.is_some_and(|parameter| parameter.named) {
                return Ok(quote! { ::compose_typeinfo::FunctionParameter::optional(#name.to_string(), #ty) });
            }
            if mode.is_some_and(|parameter| parameter.variadic) {
                return Ok(quote! { ::compose_typeinfo::FunctionParameter::variadic(Some(#name.to_string()), #ty) });
            }
            let name = if method {
                quote! { Some(#name.to_string()) }
            } else {
                quote! { None }
            };
            Ok(quote! { ::compose_typeinfo::FunctionParameter::new(#name, #ty) })
        })
        .collect()
}

/// Compose-facing signature syntax, independent of the Rust implementation types.
struct ExplicitSignature {
    /// Generic binders supplied by the explicit signature.
    generics: syn::Generics,
    /// Positional types, including any instance receiver.
    params: Vec<Type>,
    /// The declared result of the Compose call.
    result: Type,
}
impl Parse for ExplicitSignature {
    fn parse(input: ParseStream<'_>) -> Result<Self> {
        let generics = input.parse()?;
        let content;
        syn::parenthesized!(content in input);
        let params = content
            .parse_terminated(Type::parse, syn::Token![,])?
            .into_iter()
            .collect();
        input.parse::<syn::Token![->]>()?;
        Ok(Self {
            generics,
            params,
            result: input.parse()?,
        })
    }
}
/// Translate a supported Rust or explicit signature type into a portable declaration.
fn ty_tokens(ty: &Type, generics: &[Ident]) -> Result<TokenStream> {
    let base = quote! { ::compose_typeinfo::semantic::DeclaredType };
    Ok(match ty {
        Type::Never(_) => quote! { #base::Never },
        Type::Tuple(t) if t.elems.is_empty() => quote! { #base::Unit },
        Type::Reference(r) => return ty_tokens(&r.elem, generics),
        Type::Path(path) => {
            let segment = path.path.segments.last().expect("type path");
            let ident = &segment.ident;
            if generics.contains(ident) {
                return Ok(quote! { #base::Param(#ident) });
            }
            match ident.to_string().as_str() {
                "bool" | "Bool" => quote! { #base::Bool },
                "i64" | "usize" | "Int" => quote! { #base::Int },
                "EcoString" | "String" | "Str" => quote! { #base::Str },
                "ComposeDisplay" | "Display" => {
                    quote! { #base::App(::compose_typeinfo::semantic::display_identity(), vec![]) }
                }
                "StrResult" | "SourceResult" => {
                    return ty_tokens(
                        first_generic_ty(segment)
                            .ok_or_else(|| syn::Error::new_spanned(ty, "missing result type"))?,
                        generics,
                    );
                }
                "Vec" => {
                    let inner = ty_tokens(
                        first_generic_ty(segment).ok_or_else(|| {
                            syn::Error::new_spanned(ty, "missing Vec element type")
                        })?,
                        generics,
                    )?;
                    quote! { #base::App(<#foundations::types::VecValue as #foundations::types::NativeType>::identity(), vec![#inner]) }
                }
                "Value" | "Option" | "f64" | "Self" => bail!(
                    ty,
                    "unsupported Rust type mapping; provide an explicit Compose signature or mark runtime_only"
                ),
                _ => {
                    if !matches!(segment.arguments, syn::PathArguments::None) {
                        bail!(
                            ty,
                            "generic native types need an explicit supported mapping"
                        );
                    }
                    quote! { #base::App(<#ty as #foundations::types::NativeType>::identity(), vec![]) }
                }
            }
        }
        _ => bail!(
            ty,
            "unsupported Rust type mapping; provide an explicit Compose signature or mark runtime_only"
        ),
    })
}

/// Extract exactly one type argument; reject additional or non-type arguments.
fn first_generic_ty(segment: &syn::PathSegment) -> Option<&Type> {
    let syn::PathArguments::AngleBracketed(args) = &segment.arguments else {
        return None;
    };

    if args.args.len() != 1 {
        return None;
    }
    args.args.iter().find_map(|arg| match arg {
        syn::GenericArgument::Type(ty) => Some(ty),
        _ => None,
    })
}

/// Emits the closure that extracts runtime arguments and invokes the Rust function.
fn create_wrapper_closure(func: &Func) -> TokenStream {
    let arg_handlers = {
        let args = func.params.iter().map(create_param_parser);

        let self_handler = func.special.self_.as_ref().map(create_param_parser);

        quote! {
            #self_handler
            #(#args)*
        }
    };

    let finish = Some(quote! {args.take().finish()?;  });

    let call = {
        let self_ = func
            .special
            .self_
            .as_ref()
            .map(bind)
            .map(|tokens| quote! { #tokens, });
        let vm = func.special.vm.then(|| quote! { vm, });
        let forwarded = func.params.iter().map(bind);

        quote! {
            __func(#self_ #vm #(#forwarded,)*)
        }
    };

    let parent = func.parent.as_ref().map(|ty| quote! { #ty:: });
    let ident = &func.rust_name;
    quote! {
        |vm, args| {
            let __func = #parent #ident;
            #arg_handlers
            #finish
            let ret = #call;
            #foundations::cast::IntoResult::into_result(ret, args.span)
        }
    }
}

/// Borrows or moves a parsed argument according to its Rust binding mode.
fn bind(param: &Param) -> TokenStream {
    let Param { ident, binding, .. } = param;
    match binding {
        Binding::Owned => quote! { #ident },
        Binding::Ref => quote! { &#ident },
        Binding::RefMut => quote! { &mut #ident },
    }
}

/// Emits runtime argument extraction for one ordinary or receiver parameter.
fn create_param_parser(param: &Param) -> TokenStream {
    let Param {
        ident, ty, name, ..
    } = param;

    let value = if param.variadic {
        quote! {
            args.all()?
        }
    } else if param.named {
        quote! {
            args.named(#name)?
        }
    } else {
        quote! {
            args.expect(#name)?
        }
    };

    quote! {
        let mut #ident: #ty = #value;
    }
}

/// Generates the hidden metadata carrier for a free function.
fn create_func_ty(func: &Func) -> Option<TokenStream> {
    if func.parent.is_some() {
        return None;
    }
    let ident = &func.rust_name;
    Some(quote! {
        #[doc(hidden)]
        #[allow(
            non_camel_case_types,
            reason = "the hidden generated type preserves the annotated function's spelling"
        )]
        pub enum #ident {}
    })
}

/// Validated metadata needed to generate a native function adapter.
struct Func {
    /// Function name exposed to Compose.
    name: String,
    /// Rust identifier of the implementation function.
    rust_name: Ident,
    /// Compose-visible ordinary parameters in declaration order.
    params: Vec<Param>,
    /// Rust result type used for signature derivation.
    return_type: Type,
    /// Whether the function supplies an associated scope.
    scope: bool,
    /// Native type that owns a method or associated function.
    parent: Option<Type>,
    /// Visibility copied to generated companion items.
    vis: syn::Visibility,
    /// Parameters handled by the adapter rather than the Compose argument list.
    special: SpecialParams,
    /// Optional Compose signature overriding Rust type mapping.
    signature: Option<String>,
    /// Exclude this callable from static checking.
    runtime_only: bool,
    /// Generated checked-signature expression.
    type_info: TokenStream,
}

/// Parsed description of one runtime argument.
struct Param {
    /// Ownership mode expected by the Rust implementation.
    binding: Binding,
    /// Local identifier bound by generated extraction code.
    ident: Ident,
    /// Rust type accepted by the implementation.
    ty: Type,
    /// Parameter name exposed to Compose.
    name: String,
    /// Whether the argument consumes all remaining positional values.
    variadic: bool,
    /// Optional interface constraint for variadic elements.
    interface: Option<Type>,
    /// Whether the argument is supplied by name.
    named: bool,
    /// Documentation extracted from parameter attributes.
    docs: String,
}

/// Ownership mode used when forwarding an extracted argument.
enum Binding {
    /// Move the argument into the implementation.
    Owned,
    /// Pass an immutable reference.
    Ref,
    /// Pass a mutable reference.
    RefMut,
}

/// Parses and validates function-level metadata and Rust parameters.
fn parse(stream: TokenStream, item: &ItemFn) -> Result<Func> {
    let meta: Meta = syn::parse2(stream)?;
    let name = determine_name(&item.sig.ident, meta.name);

    let mut params = Vec::new();
    let mut special = SpecialParams::default();
    for input_param in &item.sig.inputs {
        parse_param(&mut special, &mut params, meta.parent.as_ref(), input_param)?;
    }

    if meta.parent.is_some() && meta.scope {
        bail!(item, "A function in a scope cannot have a scope")
    }

    let return_type = match &item.sig.output {
        ReturnType::Default => parse_quote! { () },
        ReturnType::Type(_, ty) => *ty.clone(),
    };

    let rust_name = item.sig.ident.clone();

    Ok(Func {
        name,
        rust_name,
        params,
        return_type,
        special,
        scope: meta.scope,
        parent: meta.parent,
        vis: item.vis.clone(),
        signature: meta.signature,
        runtime_only: meta.runtime_only,
        type_info: TokenStream::new(),
    })
}

/// The `..` in `#[func(..)]`.
pub struct Meta {
    /// Whether this function has an associated scope defined by the `#[scope]` macro.
    pub scope: bool,
    /// The function's name as exposed to Compose.
    pub name: Option<String>,
    /// The parent type of this function.
    ///
    /// Used for functions in a scope.
    pub parent: Option<Type>,
    /// Optional Compose signature overriding Rust type mapping.
    pub signature: Option<String>,
    /// Exclude this callable from static checking.
    pub runtime_only: bool,
}

impl Parse for Meta {
    fn parse(input: ParseStream<'_>) -> Result<Self> {
        let mut meta = Self {
            scope: false,
            name: None,
            parent: None,
            signature: None,
            runtime_only: false,
        };
        while !input.is_empty() {
            if input.peek(kw::scope) {
                meta.scope = parse_flag::<kw::scope>(input)?;
            } else if input.peek(kw::name) {
                meta.name = parse_string::<kw::name>(input)?;
            } else if input.peek(kw::parent) {
                meta.parent = parse_key_value::<kw::parent, _>(input)?;
            } else if input.peek(kw::signature) {
                meta.signature = parse_string::<kw::signature>(input)?;
            } else if input.peek(kw::runtime_only) {
                meta.runtime_only = parse_flag::<kw::runtime_only>(input)?;
            } else {
                return Err(input.error("unknown func option"));
            }
        }
        Ok(meta)
    }
}

/// Parameters supplied by the runtime rather than the Compose call site.
#[derive(Default)]
struct SpecialParams {
    /// Optional instance receiver.
    self_: Option<Param>,
    /// Whether the implementation receives the evaluator.
    vm: bool,
}

/// Classifies one Rust parameter as a receiver, runtime value, or Compose argument.
fn parse_param(
    special_params: &mut SpecialParams,
    params: &mut Vec<Param>,
    parent: Option<&Type>,
    input: &FnArg,
) -> Result<()> {
    let typed = match input {
        FnArg::Receiver(recv) => {
            let binding = match (&recv.reference, &recv.mutability) {
                (None, None) => Binding::Owned,
                (Some(_), None) => Binding::Ref,
                (_, Some(_)) => Binding::RefMut,
            };

            special_params.self_ = Some(Param {
                binding,
                ident: Ident::new("self_", recv.self_token.span()),
                ty: match parent {
                    Some(ty) => ty.clone(),
                    None => bail!(
                        recv,
                        "explicit parent type is required for functions with a self parameter"
                    ),
                },
                docs: documentation(&recv.attrs),
                name: "self".to_string(),
                variadic: false,
                interface: None,
                named: false,
            });
            return Ok(());
        }
        FnArg::Typed(typed) => typed,
    };

    let ident = match typed.pat.as_ref() {
        syn::Pat::Ident(syn::PatIdent { ident, .. }) => ident,
        _ => bail!(
            typed.pat,
            "expected identifier. Destructuring is not supported"
        ),
    };

    match ident.to_string().as_str() {
        "vm" => special_params.vm = true,
        _ => {
            let mut attrs = typed.attrs.clone();
            let variadic = take_variadic(&mut attrs)?;

            params.push(Param {
                binding: Binding::Owned,
                ident: ident.clone(),
                ty: *typed.ty.clone(),
                name: ident.to_string(),
                docs: documentation(&attrs),
                variadic: variadic.is_some(),
                interface: variadic.and_then(|meta| meta.interface),
                named: has_attr(&mut attrs, "named"),
            });
        }
    }

    Ok(())
}

/// Removes and parses the optional `variadic` parameter attribute.
fn take_variadic(attrs: &mut Vec<syn::Attribute>) -> Result<Option<VariadicMeta>> {
    let Some(attr) = take_attr(attrs, "variadic") else {
        return Ok(None);
    };

    match attr.meta {
        syn::Meta::Path(_) => Ok(Some(VariadicMeta { interface: None })),
        syn::Meta::List(list) => {
            let meta: VariadicMeta = syn::parse2(list.tokens)?;
            Ok(Some(meta))
        }
        syn::Meta::NameValue(_) => bail!(attr.meta, "invalid variadic attribute"),
    }
}

/// Options attached to a variadic parameter.
struct VariadicMeta {
    /// Optional interface required of every variadic argument.
    interface: Option<Type>,
}

impl Parse for VariadicMeta {
    fn parse(input: ParseStream<'_>) -> Result<Self> {
        Ok(Self {
            interface: parse_key_value::<kw::interface, Type>(input)?,
        })
    }
}

/// Chooses an explicit Compose name or falls back to the Rust identifier.
fn determine_name(ident: &Ident, name: Option<String>) -> String {
    name.unwrap_or_else(|| ident.to_string())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn checked_signatures_reject_lossy_mappings() {
        for item in [
            quote! { fn bad(value: Value) {} },
            quote! { fn bad() -> Option<i64> { todo!() } },
            quote! { fn bad() -> f64 { 1.0 } },
        ] {
            let item: ItemFn = syn::parse2(item).expect("fixture");
            assert!(func(TokenStream::new(), &item).is_err());
            assert!(func(quote! { runtime_only }, &item).is_ok());
        }
    }
    #[test]
    fn explicit_signature_checks_binders_and_receiver_arity() {
        let item: ItemFn = syn::parse_quote! { fn push(&mut self, value: Value) {} };
        assert!(
            func(
                quote! { parent = VecValue, signature = "<T>(Vec<T>, T) -> ()" },
                &item
            )
            .is_ok()
        );
        assert!(
            func(
                quote! { parent = VecValue, signature = "<T>(T) -> ()" },
                &item
            )
            .is_err()
        );
        assert!(
            func(
                quote! { parent = VecValue, signature = "<T, T>(Vec<T>, T) -> ()" },
                &item
            )
            .is_err()
        );
    }
}
