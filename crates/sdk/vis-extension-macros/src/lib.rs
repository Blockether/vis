//! Derive declarations and register async Vis tool handlers.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

use proc_macro::TokenStream;
use quote::{format_ident, quote};
use syn::{
    Data, DeriveInput, Fields, FnArg, GenericArgument, ItemFn, LitStr, PathArguments, ReturnType,
    Type, parse_macro_input,
};

#[proc_macro_attribute]
pub fn tool(options: TokenStream, input: TokenStream) -> TokenStream {
    let mut id = None;
    let mut label = None;
    let mut namespace = None;
    let parser = syn::meta::parser(|meta| {
        let slot = if meta.path.is_ident("id") {
            &mut id
        } else if meta.path.is_ident("label") {
            &mut label
        } else if meta.path.is_ident("namespace") {
            &mut namespace
        } else {
            return Err(meta.error("Use id, label or namespace."));
        };
        if slot.is_some() {
            return Err(meta.error("Give each option once."));
        }
        *slot = Some(meta.value()?.parse::<LitStr>()?);
        Ok(())
    });
    parse_macro_input!(options with parser);
    expand_tool(parse_macro_input!(input as ItemFn), id, label, namespace)
        .unwrap_or_else(syn::Error::into_compile_error)
        .into()
}

fn result_type(result: &ReturnType) -> Option<&Type> {
    let ReturnType::Type(_, ty) = result else {
        return None;
    };
    let Type::Path(path) = ty.as_ref() else {
        return None;
    };
    let segment = path.path.segments.last()?;
    let PathArguments::AngleBracketed(args) = &segment.arguments else {
        return None;
    };
    if let Some(GenericArgument::Type(result)) =
        args.args.first().filter(|_| segment.ident == "Result")
    {
        Some(result)
    } else {
        None
    }
}

fn expand_tool(
    mut function: ItemFn,
    id: Option<LitStr>,
    label: Option<LitStr>,
    namespace: Option<LitStr>,
) -> syn::Result<proc_macro2::TokenStream> {
    let sig = &function.sig;
    let invalid = || {
        syn::Error::new_spanned(
            sig,
            "Use async fn(&CallContext, Args) -> vis_extension::Result<T>.",
        )
    };
    if sig.asyncness.is_none() || sig.inputs.len() != 2 || !sig.generics.params.is_empty() {
        return Err(invalid());
    }
    let Some(FnArg::Typed(args)) = sig.inputs.last() else {
        return Err(invalid());
    };
    let args = args.ty.clone();
    let result = result_type(&sig.output).ok_or_else(invalid)?.clone();
    let name = sig.ident.clone();
    let id = id.unwrap_or_else(|| LitStr::new(&name.to_string(), name.span()));
    let label = label.unwrap_or_else(|| id.clone());
    let namespace = namespace.map(|name| {
        quote! {
            fn namespace(&self) -> Option<&'static str> { Some(#name) }
        }
    });
    let visibility = function.vis.clone();
    function.vis = syn::Visibility::Inherited;
    function.sig.ident = format_ident!("__vis_{}", name);
    let handler = &function.sig.ident;
    Ok(quote! {
        #function
        #[allow(non_camel_case_types)]
        #[derive(Debug, Clone, Copy)]
        #visibility struct #name;
        impl ::vis_extension::Tool for #name {
            fn id(&self) -> &'static str { #id }
            #namespace
            fn call<'a>(&'a self, context: &'a ::vis_extension::CallContext, arguments: ::vis_extension::Json)
                -> ::vis_extension::HandlerFuture<'a> {
                Box::pin(async move {
                    let args: #args = ::vis_extension::decode_args(arguments)?;
                    ::vis_extension::encode_result(#handler(context, args).await?)
                })
            }
            ::vis_extension::__vis_tool_declaration!(#id, #label, #args, #result);
        }
    })
}

#[proc_macro_derive(ExtensionArgs, attributes(schemars))]
pub fn extension_args(input: TokenStream) -> TokenStream {
    expand_args(parse_macro_input!(input as DeriveInput))
        .unwrap_or_else(syn::Error::into_compile_error)
        .into()
}

fn expand_args(input: DeriveInput) -> syn::Result<proc_macro2::TokenStream> {
    let name = input.ident;
    let Data::Struct(data) = input.data else {
        return Err(syn::Error::new_spanned(
            name,
            "Use a struct with named fields.",
        ));
    };
    let Fields::Named(mut fields) = data.fields else {
        return Err(syn::Error::new_spanned(
            name,
            "Use a struct with named fields.",
        ));
    };
    if !input.generics.params.is_empty() {
        return Err(syn::Error::new_spanned(
            name,
            "Use a concrete argument struct.",
        ));
    }
    let attrs = schema_attrs(input.attrs);
    for field in &mut fields.named {
        field.attrs = schema_attrs(std::mem::take(&mut field.attrs));
        let aliases = aliases(&field.attrs)?;
        if !aliases.is_empty() {
            field
                .attrs
                .push(syn::parse_quote!(#[schemars(extend("x-vis-aliases" = [#(#aliases),*]))]));
        }
    }
    Ok(quote! {
        ::vis_extension::__vis_args_schema!(#name, [#(#attrs)*], #fields);
    })
}

fn aliases(attrs: &[syn::Attribute]) -> syn::Result<Vec<syn::Expr>> {
    let mut aliases = Vec::new();
    for attr in attrs.iter().filter(|attr| attr.path().is_ident("serde")) {
        let syn::Meta::List(list) = &attr.meta else {
            continue;
        };
        let entries = list.parse_args_with(
            syn::punctuated::Punctuated::<syn::Meta, syn::Token![,]>::parse_terminated,
        )?;
        aliases.extend(entries.into_iter().filter_map(|entry| {
            let syn::Meta::NameValue(pair) = entry else {
                return None;
            };
            pair.path.is_ident("alias").then_some(pair.value)
        }));
    }
    Ok(aliases)
}

fn schema_attrs(attrs: Vec<syn::Attribute>) -> Vec<syn::Attribute> {
    attrs
        .into_iter()
        .filter(|attr| {
            ["serde", "schemars", "doc", "cfg"]
                .iter()
                .any(|key| attr.path().is_ident(key))
        })
        .collect()
}
