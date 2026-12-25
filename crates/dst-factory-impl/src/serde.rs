//! `serde::Deserialize` code generation for DST structs (`Box`, `Arc`, and `Rc`).

use proc_macro2::TokenStream;
use quote::{format_ident, quote};
use syn::{Data, DeriveInput, GenericParam, Ident, Type, Visibility, parse::Result as SynResult};

use crate::layout::{arc_path, box_path, rc_path};
use crate::macro_args::MacroArgs;
use crate::struct_info::{StructInfo, TailKind};

/// Generates a single shared shadow struct (deriving `serde::Deserialize`),
/// `impl Deserialize for Box<Self>`, and `deserialize_arc` / `deserialize_rc`
/// helper methods on `Self`.
///
/// The shadow struct mirrors `Self` with the trailing DST field replaced by an
/// intermediate type (`Vec<T>` for `[T]`, `Cow<'__borrow, str>` with
/// `#[serde(borrow)]` for `str` on both `std` and `no_std`), forwarding all
/// struct generic parameters and `#[serde(...)]` attributes.
pub(crate) fn gen_serde(macro_args: &MacroArgs, struct_info: &StructInfo, input: &DeriveInput) -> SynResult<TokenStream> {
    let no_std = macro_args.no_std;
    let box_path = box_path(no_std);
    let arc_path = arc_path(no_std);
    let rc_path = rc_path(no_std);

    let (owned_tail_type, borrow_tail, box_factory, arc_factory, rc_factory, pass_tail_by_ref) =
        serde_tail_spec(macro_args, struct_info, input)?;
    let struct_name = struct_info.struct_name;
    let shadow_name = format_ident!("__{struct_name}Intermediate");
    let shadow = build_shadow_struct(input, struct_info, &shadow_name, owned_tail_type, borrow_tail);
    let visibility = &macro_args.visibility;

    let (impl_generics, ty_generics, where_clause) = struct_info.struct_generics.split_for_impl();
    let mut de_generics = struct_info.struct_generics.clone();
    de_generics.params.insert(0, syn::parse_quote!('de));
    let (de_impl_generics, _, _) = de_generics.split_for_impl();
    let shadow_ty = build_shadow_type(&shadow_name, struct_info, borrow_tail);
    let de_predicates = build_de_where_predicates(struct_info);
    let de_where_clause = if de_predicates.is_empty() {
        quote! {}
    } else {
        quote! { where #( #de_predicates ),* }
    };
    let de_extra_bounds = if de_predicates.is_empty() {
        quote! {}
    } else {
        quote! { , #( #de_predicates ),* }
    };

    let header_accesses: Vec<TokenStream> = struct_info
        .header_field_idents
        .iter()
        .map(|ident| quote! { intermediate.#ident })
        .collect();
    let tail_ident = &struct_info.tail_field_ident;
    let tail_arg = if pass_tail_by_ref {
        quote! { &intermediate.#tail_ident }
    } else {
        quote! { intermediate.#tail_ident }
    };

    let arc_doc = format!(
        "Deserializes an `Arc<{struct_name}>` using `#[serde(deserialize_with = \"{struct_name}::deserialize_arc\")]`.\n\n\
         # Errors\n\n\
         Returns the deserializer's error if the input cannot be deserialized into `{struct_name}`.\n\n\
         # Panics\n\n\
         Panics if the deserialized payload exceeds `isize::MAX` bytes or if allocation fails in `no_std` mode."
    );
    let rc_doc = format!(
        "Deserializes an `Rc<{struct_name}>` using `#[serde(deserialize_with = \"{struct_name}::deserialize_rc\")]`.\n\n\
         # Errors\n\n\
         Returns the deserializer's error if the input cannot be deserialized into `{struct_name}`.\n\n\
         # Panics\n\n\
         Panics if the deserialized payload exceeds `isize::MAX` bytes or if allocation fails in `no_std` mode."
    );

    Ok(quote! {
        const _: () = {
            #[derive(::serde::Deserialize)]
            #shadow

            impl #de_impl_generics ::serde::Deserialize<'de> for #box_path<#struct_name #ty_generics> #de_where_clause {
                fn deserialize<__DstFactoryD>(deserializer: __DstFactoryD) -> ::core::result::Result<Self, __DstFactoryD::Error>
                where
                    __DstFactoryD: ::serde::Deserializer<'de>,
                {
                    let intermediate = <#shadow_ty as ::serde::Deserialize<'de>>::deserialize(deserializer)?;
                    ::core::result::Result::Ok(#struct_name::#box_factory(#( #header_accesses, )* #tail_arg))
                }
            }

            impl #impl_generics #struct_name #ty_generics #where_clause {
                #[doc = #arc_doc]
                #visibility fn deserialize_arc<'de, __DstFactoryD>(
                    deserializer: __DstFactoryD,
                ) -> ::core::result::Result<#arc_path<Self>, __DstFactoryD::Error>
                where
                    __DstFactoryD: ::serde::Deserializer<'de> #de_extra_bounds,
                {
                    let intermediate = <#shadow_ty as ::serde::Deserialize<'de>>::deserialize(deserializer)?;
                    ::core::result::Result::Ok(Self::#arc_factory(#( #header_accesses, )* #tail_arg))
                }

                #[doc = #rc_doc]
                #visibility fn deserialize_rc<'de, __DstFactoryD>(
                    deserializer: __DstFactoryD,
                ) -> ::core::result::Result<#rc_path<Self>, __DstFactoryD::Error>
                where
                    __DstFactoryD: ::serde::Deserializer<'de> #de_extra_bounds,
                {
                    let intermediate = <#shadow_ty as ::serde::Deserialize<'de>>::deserialize(deserializer)?;
                    ::core::result::Result::Ok(Self::#rc_factory(#( #header_accesses, )* #tail_arg))
                }
            }
        };
    })
}

fn serde_tail_spec(
    macro_args: &MacroArgs,
    struct_info: &StructInfo,
    input: &DeriveInput,
) -> SynResult<(Type, bool, Ident, Ident, Ident, bool)> {
    let no_std = macro_args.no_std;
    let base_name = &macro_args.base_factory_name;
    match &struct_info.tail_kind {
        TailKind::Slice(elem_type) => {
            let vec_ty: Type = if no_std {
                syn::parse_quote!(::alloc::vec::Vec<#elem_type>)
            } else {
                syn::parse_quote!(::std::vec::Vec<#elem_type>)
            };
            Ok((
                vec_ty,
                false,
                base_name.clone(),
                format_ident!("{}_arc", base_name),
                format_ident!("{}_rc", base_name),
                false,
            ))
        }
        TailKind::Str => {
            let cow_ty: Type = if no_std {
                syn::parse_quote!(::alloc::borrow::Cow<'__borrow, str>)
            } else {
                syn::parse_quote!(::std::borrow::Cow<'__borrow, str>)
            };
            Ok((
                cow_ty,
                true,
                base_name.clone(),
                format_ident!("{}_arc", base_name),
                format_ident!("{}_rc", base_name),
                true,
            ))
        }
        TailKind::TraitObject(_) => Err(syn::Error::new_spanned(
            input,
            "deserialize is not supported for DSTs with trait object tails",
        )),
    }
}

fn build_shadow_struct(
    input: &DeriveInput,
    struct_info: &StructInfo,
    shadow_name: &Ident,
    owned_tail_type: Type,
    borrow_tail: bool,
) -> DeriveInput {
    let mut data_struct = struct_info.data_struct.clone();
    let tail = data_struct
        .fields
        .iter_mut()
        .next_back()
        .expect("StructInfo guarantees at least one field");
    tail.ty = owned_tail_type;
    if borrow_tail {
        tail.attrs.push(syn::parse_quote!(#[serde(borrow)]));
    }

    let mut generics = input.generics.clone();
    if borrow_tail {
        generics.params.insert(0, syn::parse_quote!('__borrow));
    }

    let mut attrs = input.attrs.clone();
    attrs.retain(|attr| attr.path().is_ident("serde"));

    DeriveInput {
        attrs,
        vis: Visibility::Inherited,
        ident: shadow_name.clone(),
        generics,
        data: Data::Struct(data_struct),
    }
}

fn build_shadow_type(shadow_name: &Ident, struct_info: &StructInfo, borrow_tail: bool) -> TokenStream {
    let mut args: Vec<TokenStream> = Vec::new();
    if borrow_tail {
        args.push(quote! { 'de });
    }
    for param in &struct_info.struct_generics.params {
        match param {
            GenericParam::Lifetime(lt) => {
                let ident = &lt.lifetime;
                args.push(quote! { #ident });
            }
            GenericParam::Type(tp) => {
                let ident = &tp.ident;
                args.push(quote! { #ident });
            }
            GenericParam::Const(cp) => {
                let ident = &cp.ident;
                args.push(quote! { #ident });
            }
        }
    }

    if args.is_empty() {
        quote! { #shadow_name }
    } else {
        quote! { #shadow_name<#( #args ),*> }
    }
}

fn build_de_where_predicates(struct_info: &StructInfo) -> Vec<TokenStream> {
    let mut predicates: Vec<TokenStream> = struct_info
        .struct_generics
        .where_clause
        .as_ref()
        .map_or_else(Vec::new, |wc| wc.predicates.iter().map(|p| quote! { #p }).collect());

    for tp in struct_info.struct_generics.type_params() {
        let ident = &tp.ident;
        predicates.push(quote! { #ident: ::serde::Deserialize<'de> });
    }
    for lt in struct_info.struct_generics.lifetimes() {
        let ident = &lt.lifetime;
        predicates.push(quote! { 'de: #ident });
    }

    predicates
}
