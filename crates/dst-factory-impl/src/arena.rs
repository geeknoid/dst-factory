//! `multitude` arena factory and `Pointee` implementation generators.

use proc_macro2::TokenStream;
use quote::{format_ident, quote};
use syn::{Ident, Index, Type};

use crate::factory::slice_where_clause;
use crate::layout::{arena_iter_guard_type, slice_or_str_layout, trait_layout_tokens};
use crate::macro_args::MacroArgs;
use crate::struct_info::{
    StructInfo, TailKind, TraitObjectInfo, arena_param_ident, args_tuple_assignment, header_field_writes, header_params,
};

/// Encapsulates everything that varies between the `multitude` arena pointer
/// types (`Arc`/`Box`/`Rc`) used by the `arena` flag's factory functions.
pub(crate) struct ArenaPtrKind {
    name_suffix: &'static str,
    display_name: &'static str,
    ptr_path: TokenStream,
    alloc_method: Ident,
    needs_send_sync: bool,
}

impl ArenaPtrKind {
    pub(crate) fn arc() -> Self {
        Self {
            name_suffix: "_arena_arc",
            display_name: "multitude::Arc",
            ptr_path: quote! { ::multitude::Arc },
            alloc_method: format_ident!("alloc_dst_arc"),
            needs_send_sync: true,
        }
    }

    pub(crate) fn boxed() -> Self {
        Self {
            name_suffix: "_arena_box",
            display_name: "multitude::Box",
            ptr_path: quote! { ::multitude::Box },
            alloc_method: format_ident!("alloc_dst_box"),
            needs_send_sync: false,
        }
    }

    pub(crate) fn rc() -> Self {
        Self {
            name_suffix: "_arena_rc",
            display_name: "multitude::Rc",
            ptr_path: quote! { ::multitude::Rc },
            alloc_method: format_ident!("alloc_dst_rc"),
            needs_send_sync: false,
        }
    }

    fn send_sync_predicate(&self) -> TokenStream {
        if self.needs_send_sync {
            quote! { , Self: ::core::marker::Send + ::core::marker::Sync }
        } else {
            quote! {}
        }
    }

    fn send_sync_where(&self) -> TokenStream {
        if self.needs_send_sync {
            quote! { where Self: ::core::marker::Send + ::core::marker::Sync }
        } else {
            quote! {}
        }
    }
}

pub(crate) fn factory_for_str_arg_ap(macro_args: &MacroArgs, struct_info: &StructInfo, ptr: &ArenaPtrKind) -> TokenStream {
    let layout_tokens = slice_or_str_layout(&quote! { u8 });
    let tuple_assignment = args_tuple_assignment(struct_info);
    let header_field_writes = header_field_writes(struct_info);
    let header_params = header_params(struct_info);
    let header_param_idents = &struct_info.header_param_idents;

    let factory_name = format_ident!("{}{}", &macro_args.base_factory_name, ptr.name_suffix);
    let inner_name = format_ident!("__dst_factory_{factory_name}_str");
    let visibility = &macro_args.visibility;
    let struct_name = &struct_info.struct_name;
    let tail_param = &struct_info.tail_param_ident;
    let tail_field = &struct_info.tail_field_ident;
    let tail_type = &struct_info.tail_field.ty;
    let tail_args_tuple_idx = Index::from(struct_info.header_fields.len());

    let ptr_path = &ptr.ptr_path;
    let alloc_method = &ptr.alloc_method;
    let send_sync_where = ptr.send_sync_where();
    let arena_param = arena_param_ident(struct_info);

    let factory_doc = format!(
        "Creates an instance of `{}<{struct_name}>` allocated in the given arena.\n\n\
         # Panics\n\n\
         Panics if the resulting layout exceeds `isize::MAX`.",
        ptr.display_name
    );

    quote! {
        #[doc = #factory_doc]
        #visibility fn #factory_name(
            #arena_param: &::multitude::Arena,
            #( #header_params, )*
            #tail_param: impl ::core::convert::AsRef<str>
        ) -> #ptr_path<Self> #send_sync_where {
            Self::#inner_name(#arena_param, #( #header_param_idents, )* #tail_param.as_ref())
        }

        #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
        fn #inner_name(
            #arena_param: &::multitude::Arena,
            #( #header_params, )*
            #tail_param: &str
        ) -> #ptr_path<Self> #send_sync_where {
            #tuple_assignment
            ::core::assert_eq!(::core::any::TypeId::of::<#tail_type>(), ::core::any::TypeId::of::<str>());
            let s: &str = args.#tail_args_tuple_idx;
            let len = s.len();
            #layout_tokens

            // SAFETY: The closure initializes all header fields and all `len` bytes of the `str` tail.
            unsafe {
                #arena_param.#alloc_method::<Self>(layout, len, |dst_ptr| {
                    let fat_ptr = ::core::ptr::slice_from_raw_parts_mut(dst_ptr.cast::<u8>(), len) as *mut Self;
                    #( #header_field_writes )*
                    // SAFETY: `fat_ptr` points to the arena-allocated `Self` storage.
                    let tail_ptr = (&raw mut (*fat_ptr).#tail_field).cast::<u8>();
                    ::core::ptr::copy_nonoverlapping(s.as_ptr(), tail_ptr, len);
                })
            }
        }
    }
}

pub(crate) fn factory_for_slice_arg_ap(
    macro_args: &MacroArgs,
    struct_info: &StructInfo,
    tail_elem_type: &Type,
    ptr: &ArenaPtrKind,
) -> TokenStream {
    let mut factory_where_clause = slice_where_clause(struct_info, tail_elem_type, &quote! { ::core::marker::Copy });
    if ptr.needs_send_sync {
        factory_where_clause
            .predicates
            .push(syn::parse_quote!(Self: ::core::marker::Send + ::core::marker::Sync));
    }

    let layout_tokens = slice_or_str_layout(tail_elem_type);
    let tuple_assignment = args_tuple_assignment(struct_info);
    let header_field_writes = header_field_writes(struct_info);
    let header_params = header_params(struct_info);

    let factory_name = format_ident!("{}{}_from_slice", &macro_args.base_factory_name, ptr.name_suffix);
    let visibility = &macro_args.visibility;
    let tail_param = &struct_info.tail_param_ident;
    let tail_field = &struct_info.tail_field_ident;
    let struct_name = &struct_info.struct_name;
    let tail_args_tuple_idx = Index::from(struct_info.header_fields.len());

    let ptr_path = &ptr.ptr_path;
    let alloc_method = &ptr.alloc_method;
    let arena_param = arena_param_ident(struct_info);

    let copy_tail = if struct_info.is_packed {
        quote! {
            ::core::ptr::copy_nonoverlapping(
                s.as_ptr().cast::<u8>(),
                tail_ptr.cast::<u8>(),
                len * ::core::mem::size_of::<#tail_elem_type>(),
            );
        }
    } else {
        quote! {
            ::core::ptr::copy_nonoverlapping(s.as_ptr(), tail_ptr, len);
        }
    };

    let factory_doc = format!(
        "Creates an instance of `{}<{struct_name}>` from a slice, allocated in the given arena.\n\n\
         # Panics\n\n\
         Panics if the resulting layout exceeds `isize::MAX`.",
        ptr.display_name
    );

    quote! {
        #[doc = #factory_doc]
        #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
        #visibility fn #factory_name (
            #arena_param: &::multitude::Arena,
            #( #header_params, )*
            #tail_param: &[#tail_elem_type]
        ) -> #ptr_path<Self> #factory_where_clause {
            #tuple_assignment
            let s = args.#tail_args_tuple_idx.as_ref();
            let len = s.len();
            #layout_tokens

            // SAFETY: The closure initializes all header fields and copies all `len` tail elements.
            unsafe {
                #arena_param.#alloc_method::<Self>(layout, len, |dst_ptr| {
                    let fat_ptr = ::core::ptr::slice_from_raw_parts_mut(dst_ptr.cast::<#tail_elem_type>(), len) as *mut Self;
                    #( #header_field_writes )*
                    let tail_ptr = (&raw mut (*fat_ptr).#tail_field).cast::<#tail_elem_type>();
                    #copy_tail
                })
            }
        }
    }
}

pub(crate) fn factory_for_iter_arg_ap(
    macro_args: &MacroArgs,
    struct_info: &StructInfo,
    tail_type: &Type,
    ptr: &ArenaPtrKind,
) -> TokenStream {
    let guard_type_tokens = arena_iter_guard_type(struct_info.is_packed);
    let layout_tokens = slice_or_str_layout(tail_type);
    let tuple_assignment = args_tuple_assignment(struct_info);
    let header_field_writes = header_field_writes(struct_info);
    let header_params = header_params(struct_info);

    let visibility = &macro_args.visibility;
    let factory_name = format_ident!("{}{}", &macro_args.base_factory_name, ptr.name_suffix);
    let iter_generic_param = &macro_args.generic_name;

    let tail_param = &struct_info.tail_param_ident;
    let tail_field = &struct_info.tail_field_ident;
    let struct_name = &struct_info.struct_name;
    let tail_args_tuple_idx = Index::from(struct_info.header_fields.len());

    let ptr_path = &ptr.ptr_path;
    let alloc_method = &ptr.alloc_method;
    let send_sync_pred = ptr.send_sync_predicate();
    let arena_param = arena_param_ident(struct_info);

    let write_elem = if struct_info.is_packed {
        quote! { ::core::ptr::write_unaligned(tail_ptr.add(guard.initialized), element); }
    } else {
        quote! { ::core::ptr::write(tail_ptr.add(guard.initialized), element); }
    };

    let factory_doc = format!(
        "Creates an instance of `{}<{struct_name}>` allocated in the given arena. \
         Prefer `{}_from_slice` for vectors or arrays instead for better performance.\n\n\
         # Panics\n\n\
         Panics if the iterator yields a different number of items than `ExactSizeIterator::len` \
         or if the resulting layout exceeds `isize::MAX`.",
        ptr.display_name, ptr.name_suffix
    );

    quote! {
        #[doc = #factory_doc]
        #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
        #[allow(clippy::zst_offset, reason = "tail element type may be zero-sized in generic or ZST DST structs")]
        #visibility fn #factory_name <#iter_generic_param> (
            #arena_param: &::multitude::Arena,
            #( #header_params, )*
            #tail_param: #iter_generic_param
        ) -> #ptr_path<Self>
        where
            #iter_generic_param: ::core::iter::IntoIterator<Item = #tail_type>,
            <#iter_generic_param as ::core::iter::IntoIterator>::IntoIter: ::core::iter::ExactSizeIterator
            #send_sync_pred
        {
            #guard_type_tokens
            #tuple_assignment
            let iter = args.#tail_args_tuple_idx.into_iter();
            let len = iter.len();
            #layout_tokens

            // SAFETY: The closure initializes all `len` tail elements (verified against `guard.initialized`)
            // and all header fields, dropping any already-initialized tail elements if the iterator panics.
            unsafe {
                #arena_param.#alloc_method::<Self>(layout, len, |dst_ptr| {
                    let fat_ptr = ::core::ptr::slice_from_raw_parts_mut(dst_ptr.cast::<#tail_type>(), len) as *mut Self;
                    let tail_ptr = (&raw mut (*fat_ptr).#tail_field).cast::<#tail_type>();
                    let mut guard = Guard { tail_ptr, initialized: 0 };

                    for element in iter {
                        assert!(
                            guard.initialized < len,
                            "Mismatch between iterator-reported length and the number of items produced by the iterator",
                        );
                        #write_elem
                        guard.initialized += 1;
                    }

                    assert_eq!(
                        guard.initialized, len,
                        "Mismatch between iterator-reported length and the number of items produced by the iterator",
                    );

                    #( #header_field_writes )*
                    ::core::mem::forget(guard);
                })
            }
        }
    }
}

pub(crate) fn factory_for_trait_arg_ap(
    macro_args: &MacroArgs,
    struct_info: &StructInfo,
    trait_info: &TraitObjectInfo,
    ptr: &ArenaPtrKind,
) -> TokenStream {
    let tuple_assignment = args_tuple_assignment(struct_info);
    let header_field_writes = header_field_writes(struct_info);
    let header_params = header_params(struct_info);
    let full_bounds = &trait_info.full_bounds;
    let trait_generic = &macro_args.generic_name;

    let factory_name = format_ident!("{}{}", &macro_args.base_factory_name, ptr.name_suffix);
    let visibility = &macro_args.visibility;
    let struct_name = &struct_info.struct_name;
    let tail_param = &struct_info.tail_param_ident;
    let tail_field = &struct_info.tail_field_ident;
    let tail_args_tuple_idx = Index::from(struct_info.header_fields.len());
    let trait_layout_and_vtable = trait_layout_tokens(struct_info, trait_info, trait_generic, &tail_args_tuple_idx);

    let ptr_path = &ptr.ptr_path;
    let alloc_method = &ptr.alloc_method;
    let send_sync_pred = ptr.send_sync_predicate();
    let arena_param = arena_param_ident(struct_info);

    let write_tail = if struct_info.is_packed {
        quote! { ::core::ptr::write_unaligned(tail_ptr, s); }
    } else {
        quote! { ::core::ptr::write(tail_ptr, s); }
    };

    let factory_doc = format!(
        "Builds an instance of `{}<{struct_name}>` allocated in the given arena.\n\n\
         # Panics\n\n\
         Panics if arena allocation fails.",
        ptr.display_name
    );

    quote! {
        #[doc = #factory_doc]
        #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
        #[allow(
            clippy::transmute_undefined_repr,
            reason = "dyn Trait wide-pointer metadata extraction requires transmute until core::ptr::from_raw_parts_mut stabilizes"
        )]
        #visibility fn #factory_name <#trait_generic> (
            #arena_param: &::multitude::Arena,
            #( #header_params, )*
            #tail_param: #trait_generic
        ) -> #ptr_path<Self>
        where
            #trait_generic: #full_bounds + ::core::marker::Sized
            #send_sync_pred
        {
            #tuple_assignment
            #trait_layout_and_vtable
            let metadata = ::multitude::dst::metadata(trait_object);

            // SAFETY: The closure initializes all header fields and moves `s` into the tail field.
            unsafe {
                #arena_param.#alloc_method::<Self>(layout, metadata, |dst_ptr| {
                    let fat_ptr = ::core::mem::transmute::<__DstFactoryRawTraitPtr, *mut Self>(__DstFactoryRawTraitPtr {
                        data: dst_ptr.cast::<u8>(),
                        vtable,
                    });
                    #( #header_field_writes )*
                    let tail_ptr = (&raw mut (*fat_ptr).#tail_field).cast::<#trait_generic>();
                    #write_tail
                })
            }
        }
    }
}

pub(crate) fn pointee_impl(struct_info: &StructInfo) -> TokenStream {
    let (impl_generics, ty_generics, where_clause) = struct_info.struct_generics.split_for_impl();
    let struct_name_ident = struct_info.struct_name;

    let metadata_type: TokenStream = match &struct_info.tail_kind {
        TailKind::Slice(_) | TailKind::Str => quote! { ::core::primitive::usize },
        TailKind::TraitObject(trait_info) => {
            let full_bounds = &trait_info.full_bounds;
            quote! { ::multitude::dst::DynMetadata<dyn #full_bounds> }
        }
    };

    quote! {
        // SAFETY: `#struct_name_ident` is a DST whose pointer metadata is identical to that of its trailing field.
        unsafe impl #impl_generics ::multitude::dst::Pointee for #struct_name_ident #ty_generics #where_clause {
            type Metadata = #metadata_type;
        }
    }
}
