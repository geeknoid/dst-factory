//! Struct-level trait implementation generators (`Debug`, `PartialEq`, `Eq`, `Hash`, `PartialOrd`, `Ord`).

use core::iter::once;

use proc_macro2::TokenStream;
use quote::quote;

use crate::struct_info::{StructInfo, TailKind};

pub(crate) fn merged_where_clause(struct_info: &StructInfo, extra_bounds: Vec<TokenStream>) -> TokenStream {
    let existing_predicates: Vec<TokenStream> = struct_info
        .struct_generics
        .where_clause
        .as_ref()
        .map_or_else(Vec::new, |wc| wc.predicates.iter().map(|predicate| quote! { #predicate }).collect());

    let all_bounds: Vec<TokenStream> = existing_predicates.into_iter().chain(extra_bounds).collect();

    if all_bounds.is_empty() {
        quote! {}
    } else {
        quote! { where #( #all_bounds ),* }
    }
}

pub(crate) fn header_bounds(struct_info: &StructInfo, bound: &TokenStream) -> Vec<TokenStream> {
    struct_info
        .header_fields
        .iter()
        .map(|field| {
            let ty = &field.ty;
            quote! { #ty: #bound }
        })
        .collect()
}

fn tail_bound(struct_info: &StructInfo, bound: &TokenStream) -> Option<TokenStream> {
    match &struct_info.tail_kind {
        TailKind::Slice(elem_type) => Some(quote! { #elem_type: #bound }),
        TailKind::TraitObject(_) => {
            let tail_ty = &struct_info.tail_field.ty;
            Some(quote! { #tail_ty: #bound })
        }
        TailKind::Str => None, // str always implements Debug/PartialEq/Eq/Hash/PartialOrd/Ord
    }
}

fn trait_where_clause(struct_info: &StructInfo, bound: &TokenStream) -> TokenStream {
    let mut bounds = header_bounds(struct_info, bound);
    bounds.extend(tail_bound(struct_info, bound));
    merged_where_clause(struct_info, bounds)
}

pub(crate) fn gen_debug(struct_info: &StructInfo) -> TokenStream {
    let struct_name = struct_info.struct_name;
    let (impl_generics, ty_generics, _) = struct_info.struct_generics.split_for_impl();
    let where_clause = trait_where_clause(struct_info, &quote! { ::core::fmt::Debug });

    struct_info.tail_field.ident.as_ref().map_or_else(
        || {
            let header_fields: Vec<TokenStream> = struct_info
                .header_field_idents
                .iter()
                .map(|ident| quote! { .field(&self.#ident) })
                .collect();
            let tail_ident = &struct_info.tail_field_ident;

            quote! {
                impl #impl_generics ::core::fmt::Debug for #struct_name #ty_generics #where_clause {
                    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
                        f.debug_tuple(::core::stringify!(#struct_name))
                            #( #header_fields )*
                            .field(&&self.#tail_ident)
                            .finish()
                    }
                }
            }
        },
        |tail_ident| {
            let header_fields: Vec<TokenStream> = struct_info
                .header_fields
                .iter()
                .filter_map(|field| field.ident.as_ref())
                .map(|field_ident| {
                    let field_name = field_ident.to_string();
                    quote! { .field(#field_name, &self.#field_ident) }
                })
                .collect();
            let tail_name = tail_ident.to_string();

            quote! {
                impl #impl_generics ::core::fmt::Debug for #struct_name #ty_generics #where_clause {
                    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
                        f.debug_struct(::core::stringify!(#struct_name))
                            #( #header_fields )*
                            .field(#tail_name, &&self.#tail_ident)
                            .finish()
                    }
                }
            }
        },
    )
}

pub(crate) fn gen_partial_eq(struct_info: &StructInfo) -> TokenStream {
    let struct_name = struct_info.struct_name;
    let (impl_generics, ty_generics, _) = struct_info.struct_generics.split_for_impl();
    let where_clause = trait_where_clause(struct_info, &quote! { ::core::cmp::PartialEq });

    let comparisons: Vec<TokenStream> = struct_info
        .header_field_idents
        .iter()
        .map(|ident| quote! { self.#ident == other.#ident })
        .chain(once({
            let tail_ident = &struct_info.tail_field_ident;
            quote! { self.#tail_ident == other.#tail_ident }
        }))
        .collect();

    quote! {
        impl #impl_generics ::core::cmp::PartialEq for #struct_name #ty_generics #where_clause {
            #[inline]
            fn eq(&self, other: &Self) -> bool {
                #( #comparisons )&&*
            }
        }
    }
}

pub(crate) fn gen_eq(struct_info: &StructInfo) -> TokenStream {
    let struct_name = struct_info.struct_name;
    let (impl_generics, ty_generics, _) = struct_info.struct_generics.split_for_impl();
    let where_clause = trait_where_clause(struct_info, &quote! { ::core::cmp::Eq });

    quote! {
        impl #impl_generics ::core::cmp::Eq for #struct_name #ty_generics #where_clause {}
    }
}

pub(crate) fn gen_hash(struct_info: &StructInfo) -> TokenStream {
    let struct_name = struct_info.struct_name;
    let (impl_generics, ty_generics, _) = struct_info.struct_generics.split_for_impl();
    let where_clause = trait_where_clause(struct_info, &quote! { ::core::hash::Hash });

    let header_hashes: Vec<TokenStream> = struct_info
        .header_field_idents
        .iter()
        .map(|ident| quote! { ::core::hash::Hash::hash(&self.#ident, state); })
        .collect();
    let tail_ident = &struct_info.tail_field_ident;

    quote! {
        impl #impl_generics ::core::hash::Hash for #struct_name #ty_generics #where_clause {
            #[inline]
            fn hash<H>(&self, state: &mut H)
            where
                H: ::core::hash::Hasher,
            {
                #( #header_hashes )*
                ::core::hash::Hash::hash(&self.#tail_ident, state);
            }
        }
    }
}

pub(crate) fn gen_partial_ord(struct_info: &StructInfo) -> TokenStream {
    let struct_name = struct_info.struct_name;
    let (impl_generics, ty_generics, _) = struct_info.struct_generics.split_for_impl();
    let where_clause = trait_where_clause(struct_info, &quote! { ::core::cmp::PartialOrd });

    let field_chains: Vec<TokenStream> = struct_info
        .header_field_idents
        .iter()
        .map(|ident| {
            quote! {
                match ::core::cmp::PartialOrd::partial_cmp(&self.#ident, &other.#ident) {
                    ::core::option::Option::Some(::core::cmp::Ordering::Equal) => {}
                    ord => return ord,
                }
            }
        })
        .collect();
    let tail_ident = &struct_info.tail_field_ident;

    quote! {
        impl #impl_generics ::core::cmp::PartialOrd for #struct_name #ty_generics #where_clause {
            #[inline]
            fn partial_cmp(&self, other: &Self) -> ::core::option::Option<::core::cmp::Ordering> {
                #( #field_chains )*
                ::core::cmp::PartialOrd::partial_cmp(&self.#tail_ident, &other.#tail_ident)
            }
        }
    }
}

pub(crate) fn gen_ord(struct_info: &StructInfo) -> TokenStream {
    let struct_name = struct_info.struct_name;
    let (impl_generics, ty_generics, _) = struct_info.struct_generics.split_for_impl();
    let where_clause = trait_where_clause(struct_info, &quote! { ::core::cmp::Ord });

    let field_chains: Vec<TokenStream> = struct_info
        .header_field_idents
        .iter()
        .map(|ident| {
            quote! {
                match ::core::cmp::Ord::cmp(&self.#ident, &other.#ident) {
                    ::core::cmp::Ordering::Equal => {}
                    ord => return ord,
                }
            }
        })
        .collect();
    let tail_ident = &struct_info.tail_field_ident;

    quote! {
        impl #impl_generics ::core::cmp::Ord for #struct_name #ty_generics #where_clause {
            #[inline]
            fn cmp(&self, other: &Self) -> ::core::cmp::Ordering {
                #( #field_chains )*
                ::core::cmp::Ord::cmp(&self.#tail_ident, &other.#tail_ident)
            }
        }
    }
}
