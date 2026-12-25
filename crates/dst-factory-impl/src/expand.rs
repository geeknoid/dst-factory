//! Top-level expansion orchestration for `#[make_dst_factory]`.

use proc_macro2::TokenStream;
use quote::quote;
use syn::{DeriveInput, parse::Result as SynResult};

use crate::arena::{ArenaPtrKind, factory_for_iter_arg_ap, factory_for_slice_arg_ap, factory_for_str_arg_ap, factory_for_trait_arg_ap};
use crate::box_ops::{CloneTailKind, destructurer_iterator_type, destructurer_with_iter, gen_clone};
use crate::factory::{
    PtrKind, factory_for_iter_arg, factory_for_slice_arg, factory_for_str_arg, factory_for_trait_arg, factory_for_zeroed_arg, gen_into_arc,
    gen_into_rc,
};
use crate::macro_args::MacroArgs;
use crate::serde::gen_serde;
use crate::struct_info::{StructInfo, TailKind};
use crate::traits::{gen_debug, gen_eq, gen_hash, gen_ord, gen_partial_eq, gen_partial_ord};

/// Expands the `#[make_dst_factory(...)]` attribute macro, returning generated
/// tokens or a `compile_error!` token stream on invalid input.
#[must_use]
pub fn make_dst_factory(attr_args: TokenStream, item: TokenStream) -> TokenStream {
    let result = make_dst_factory_impl(attr_args, item);
    result.unwrap_or_else(|err| err.to_compile_error())
}

fn make_dst_factory_impl(attr_args: TokenStream, item: TokenStream) -> SynResult<TokenStream> {
    let macro_args = MacroArgs::parse(attr_args)?;
    let input: DeriveInput = syn::parse2(item)?;
    let struct_info = StructInfo::new(&input)?;

    if macro_args.zeroable && !matches!(struct_info.tail_kind, TailKind::Slice(_)) {
        return Err(syn::Error::new_spanned(
            &input,
            "zeroable is only supported for DSTs with slice ([T]) tails",
        ));
    }

    let (factories, iterator_type) = collect_factories(&macro_args, &struct_info);
    let serde_tokens = macro_args
        .deserialize
        .then(|| gen_serde(&macro_args, &struct_info, &input))
        .transpose()?;
    let clone_tokens = macro_args
        .clone
        .then(|| build_clone_tokens(&macro_args, &struct_info, &input))
        .transpose()?;
    let trait_tokens = collect_trait_impls(&macro_args, &struct_info);
    let pointee_impl = macro_args.arena.then(|| crate::arena::pointee_impl(&struct_info));

    let (impl_generics, ty_generics, where_clause) = struct_info.struct_generics.split_for_impl();
    let struct_name_ident = struct_info.struct_name;

    Ok(quote! {
        #input

        impl #impl_generics #struct_name_ident #ty_generics #where_clause {
            #( #factories )*
        }

        #pointee_impl
        #iterator_type
        #serde_tokens
        #clone_tokens
        #trait_tokens
    })
}

fn collect_factories(macro_args: &MacroArgs, struct_info: &StructInfo) -> (Vec<TokenStream>, Option<TokenStream>) {
    let mut factories = vec![gen_into_arc(macro_args, struct_info), gen_into_rc(macro_args, struct_info)];
    let mut iterator_type = None;

    let ptr_kinds = [
        PtrKind::new_box(macro_args.no_std),
        PtrKind::new_arc(macro_args.no_std),
        PtrKind::new_rc(macro_args.no_std),
    ];
    let arena_ptr_kinds = [ArenaPtrKind::arc(), ArenaPtrKind::boxed(), ArenaPtrKind::rc()];

    match &struct_info.tail_kind {
        TailKind::Slice(elem_type) => {
            for ptr in &ptr_kinds {
                factories.push(factory_for_iter_arg(macro_args, struct_info, elem_type, ptr));
                factories.push(factory_for_slice_arg(macro_args, struct_info, elem_type, ptr));
                if macro_args.zeroable {
                    factories.push(factory_for_zeroed_arg(macro_args, struct_info, elem_type, ptr));
                }
            }
            if macro_args.arena {
                for ptr in &arena_ptr_kinds {
                    factories.push(factory_for_iter_arg_ap(macro_args, struct_info, elem_type, ptr));
                    factories.push(factory_for_slice_arg_ap(macro_args, struct_info, elem_type, ptr));
                }
            }
            factories.push(destructurer_with_iter(macro_args, struct_info));
            iterator_type = Some(destructurer_iterator_type(macro_args, struct_info, elem_type));
        }
        TailKind::Str => {
            for ptr in &ptr_kinds {
                factories.push(factory_for_str_arg(macro_args, struct_info, ptr));
            }
            if macro_args.arena {
                for ptr in &arena_ptr_kinds {
                    factories.push(factory_for_str_arg_ap(macro_args, struct_info, ptr));
                }
            }
        }
        TailKind::TraitObject(trait_info) => {
            for ptr in &ptr_kinds {
                factories.push(factory_for_trait_arg(macro_args, struct_info, trait_info, ptr));
            }
            if macro_args.arena {
                for ptr in &arena_ptr_kinds {
                    factories.push(factory_for_trait_arg_ap(macro_args, struct_info, trait_info, ptr));
                }
            }
        }
    }

    (factories, iterator_type)
}

fn build_clone_tokens(macro_args: &MacroArgs, struct_info: &StructInfo, input: &DeriveInput) -> SynResult<TokenStream> {
    match &struct_info.tail_kind {
        TailKind::TraitObject(_) => Err(syn::Error::new_spanned(
            input,
            "clone is not supported for DSTs with trait object tails",
        )),
        TailKind::Slice(elem_type) => Ok(gen_clone(macro_args, struct_info, &CloneTailKind::Slice(elem_type))),
        TailKind::Str => Ok(gen_clone(macro_args, struct_info, &CloneTailKind::Str)),
    }
}

fn collect_trait_impls(macro_args: &MacroArgs, struct_info: &StructInfo) -> TokenStream {
    let debug = macro_args.debug.then(|| gen_debug(struct_info));
    let partial_eq = macro_args.eq.then(|| gen_partial_eq(struct_info));
    let eq = macro_args.eq.then(|| gen_eq(struct_info));
    let partial_ord = macro_args.ord.then(|| gen_partial_ord(struct_info));
    let ord = macro_args.ord.then(|| gen_ord(struct_info));
    let hash = macro_args.hash.then(|| gen_hash(struct_info));

    quote! {
        #debug
        #partial_eq
        #eq
        #partial_ord
        #ord
        #hash
    }
}
