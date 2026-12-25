//! Factory and conversion generators for `Box<Self>`, `Box<Self, A>`, `Arc<Self>`, and `Rc<Self>`.

use proc_macro2::TokenStream;
use quote::{format_ident, quote};
use syn::{Ident, Index, Type, WhereClause, WherePredicate, punctuated::Punctuated, spanned::Spanned, token::Where};

use crate::layout::{
    alloc_in, alloc_zeroed_in, arc_alloc_and_init, arc_path, box_path, global_path, guard_in_type, guard_type, raw_trait_ptr_type,
    rc_alloc_and_init, rc_path, slice_or_str_layout, trait_layout_tokens,
};
use crate::macro_args::MacroArgs;
use crate::struct_info::{
    StructInfo, TailKind, TraitObjectInfo, allocator_generic_ident, allocator_param_ident, args_tuple_assignment, header_field_writes,
    header_params,
};

/// Encapsulates everything that varies between `Box`/`Arc`/`Rc` pointer types.
pub(crate) struct PtrKind {
    name_suffix: &'static str,
    display_name: &'static str,
    ptr_path: TokenStream,
    alloc_tokens: TokenStream,
    alloc_zeroed_tokens: TokenStream,
    data_ptr_ident: Ident,
    guard_layout: TokenStream,
    from_raw: TokenStream,
}

impl PtrKind {
    pub(crate) fn new_box(no_std: bool) -> Self {
        let ptr_path = box_path(no_std);
        Self {
            name_suffix: "",
            display_name: "Box",
            ptr_path: ptr_path.clone(),
            alloc_tokens: TokenStream::new(),
            alloc_zeroed_tokens: TokenStream::new(),
            data_ptr_ident: format_ident!("mem_ptr"),
            guard_layout: quote! { layout },
            from_raw: quote! {
                // SAFETY: `fat_ptr` points to an initialized `Self` allocated with the global allocator.
                unsafe { #ptr_path::from_raw(fat_ptr) }
            },
        }
    }

    pub(crate) fn new_arc(no_std: bool) -> Self {
        let ptr_path = arc_path(no_std);
        Self {
            name_suffix: "_arc",
            display_name: "Arc",
            ptr_path: ptr_path.clone(),
            alloc_tokens: arc_alloc_and_init(no_std, false),
            alloc_zeroed_tokens: arc_alloc_and_init(no_std, true),
            data_ptr_ident: format_ident!("data_ptr"),
            guard_layout: quote! { arc_layout },
            from_raw: quote! {
                // SAFETY: `fat_ptr` points to the initialized data payload of a single-allocation
                // `ArcInner<Self>` whose refcounts were initialized to 1.
                unsafe { #ptr_path::from_raw(fat_ptr as *const Self) }
            },
        }
    }

    pub(crate) fn new_rc(no_std: bool) -> Self {
        let ptr_path = rc_path(no_std);
        Self {
            name_suffix: "_rc",
            display_name: "Rc",
            ptr_path: ptr_path.clone(),
            alloc_tokens: rc_alloc_and_init(no_std, false),
            alloc_zeroed_tokens: rc_alloc_and_init(no_std, true),
            data_ptr_ident: format_ident!("data_ptr"),
            guard_layout: quote! { rc_layout },
            from_raw: quote! {
                // SAFETY: `fat_ptr` points to the initialized data payload of a single-allocation
                // `RcInner<Self>` whose refcounts were initialized to 1.
                unsafe { #ptr_path::from_raw(fat_ptr as *const Self) }
            },
        }
    }
}

fn rebuilt_fat_ptr_from_existing_metadata(struct_info: &StructInfo, data_ptr_ident: &Ident) -> TokenStream {
    let tail_field = &struct_info.tail_field_ident;
    match &struct_info.tail_kind {
        TailKind::Slice(elem_type) => quote! {
            // SAFETY: `src_ptr` is a valid pointer to `Self`; reading its slice tail length is sound.
            let len = unsafe { (&raw const (*src_ptr).#tail_field).len() };
            let fat_ptr = ::core::ptr::slice_from_raw_parts_mut((#data_ptr_ident).cast::<#elem_type>(), len) as *mut Self;
        },
        TailKind::Str => quote! {
            // SAFETY: `src_ptr` is a valid pointer to `Self`; casting its `*const str` tail
            // pointer to `*const [u8]` preserves its byte-length metadata.
            let len = unsafe { ((&raw const (*src_ptr).#tail_field) as *const [u8]).len() };
            let fat_ptr = ::core::ptr::slice_from_raw_parts_mut((#data_ptr_ident).cast::<u8>(), len) as *mut Self;
        },
        TailKind::TraitObject(_) => {
            let raw_pair = raw_trait_ptr_type();
            quote! {
                #raw_pair
                // SAFETY: `src_ptr` is a valid `*mut Self` fat pointer; reassembling with
                // `#[repr(C)]` avoids `#[repr(Rust)]` tuple field reordering until
                // `core::ptr::from_raw_parts_mut` stabilizes.
                let vtable = unsafe { ::core::mem::transmute::<*mut Self, __DstFactoryRawTraitPtr>(src_ptr).vtable };
                // SAFETY: `#data_ptr_ident` points to the newly allocated `Self` payload and
                // `vtable` is the valid vtable metadata from `src_ptr`.
                let fat_ptr = unsafe {
                    ::core::mem::transmute::<__DstFactoryRawTraitPtr, *mut Self>(__DstFactoryRawTraitPtr {
                        data: #data_ptr_ident,
                        vtable,
                    })
                };
            }
        }
    }
}

fn gen_into_ptr(macro_args: &MacroArgs, struct_info: &StructInfo, ptr: &PtrKind) -> TokenStream {
    let visibility = &macro_args.visibility;
    let box_path = box_path(macro_args.no_std);
    let ptr_path = &ptr.ptr_path;
    let alloc_tokens = &ptr.alloc_tokens;
    let data_ptr_ident = &ptr.data_ptr_ident;
    let from_raw = &ptr.from_raw;
    let alloc_generic = allocator_generic_ident(struct_info, macro_args);
    let fat_ptr_rebuild = rebuilt_fat_ptr_from_existing_metadata(struct_info, data_ptr_ident);
    let fn_name = format_ident!("into{}", ptr.name_suffix);
    let factory_doc = format!(
        "Converts a `Box<{name}, A>` into a single-allocation `{display}<{name}>`.\n\n\
         # Panics\n\n\
         Panics if the combined layout exceeds `isize::MAX` or if allocation fails in `no_std` mode.",
        name = struct_info.struct_name,
        display = ptr.display_name
    );

    let transmute_allow = matches!(struct_info.tail_kind, TailKind::TraitObject(_)).then(|| {
        quote! {
            #[allow(
                clippy::transmute_undefined_repr,
                reason = "dyn Trait wide-pointer metadata reassembly requires transmute until core::ptr::from_raw_parts_mut stabilizes"
            )]
        }
    });

    quote! {
        #[doc = #factory_doc]
        #transmute_allow
        #visibility fn #fn_name<#alloc_generic: ::core::alloc::Allocator>(this: #box_path<Self, #alloc_generic>) -> #ptr_path<Self> {
            let layout = ::core::alloc::Layout::for_value(&*this);

            // Allocate destination before consuming `this` so `this` is dropped cleanly on layout overflow or OOM.
            #alloc_tokens

            let (src_ptr, alloc) = #box_path::into_raw_with_allocator(this);
            #fat_ptr_rebuild

            // SAFETY: `src_ptr` and `fat_ptr` are distinct non-overlapping allocations of `layout.size()` bytes.
            unsafe {
                ::core::ptr::copy_nonoverlapping(src_ptr.cast::<u8>(), fat_ptr.cast::<u8>(), layout.size());
            }
            let result = #from_raw;
            if layout.size() != 0 {
                // SAFETY: `src_ptr` was allocated from `alloc` with `layout`, and ownership of its
                // bytes has been moved into `result`.
                unsafe {
                    ::core::alloc::Allocator::deallocate(
                        &alloc,
                        ::core::ptr::NonNull::new_unchecked(src_ptr.cast::<u8>()),
                        layout,
                    );
                }
            }

            result
        }
    }
}

pub(crate) fn gen_into_arc(macro_args: &MacroArgs, struct_info: &StructInfo) -> TokenStream {
    gen_into_ptr(macro_args, struct_info, &PtrKind::new_arc(macro_args.no_std))
}

pub(crate) fn gen_into_rc(macro_args: &MacroArgs, struct_info: &StructInfo) -> TokenStream {
    gen_into_ptr(macro_args, struct_info, &PtrKind::new_rc(macro_args.no_std))
}

pub(crate) fn slice_where_clause(struct_info: &StructInfo, tail_elem_type: &Type, bound: &TokenStream) -> WhereClause {
    let bound_pred: WherePredicate = syn::parse_quote_spanned! {tail_elem_type.span()=>
        #tail_elem_type: #bound
    };
    let mut wc = struct_info.struct_generics.where_clause.as_ref().map_or_else(
        || WhereClause {
            where_token: Where::default(),
            predicates: Punctuated::new(),
        },
        Clone::clone,
    );
    wc.predicates.push(bound_pred);
    wc
}

pub(crate) fn factory_for_slice_arg(macro_args: &MacroArgs, struct_info: &StructInfo, tail_elem_type: &Type, ptr: &PtrKind) -> TokenStream {
    let factory_where_clause = slice_where_clause(struct_info, tail_elem_type, &quote! { ::core::marker::Copy });
    let ptr_path = &ptr.ptr_path;
    let data_ptr_ident = &ptr.data_ptr_ident;
    let layout_tokens = slice_or_str_layout(tail_elem_type);
    let tuple_assignment = args_tuple_assignment(struct_info);
    let header_field_writes = header_field_writes(struct_info);
    let header_params = header_params(struct_info);

    let factory_name = if ptr.name_suffix.is_empty() {
        format_ident!("{}_from_slice", &macro_args.base_factory_name)
    } else {
        format_ident!("{}{}_from_slice", &macro_args.base_factory_name, ptr.name_suffix)
    };
    let visibility = &macro_args.visibility;
    let tail_param = &struct_info.tail_param_ident;
    let tail_field = &struct_info.tail_field_ident;
    let struct_name = &struct_info.struct_name;
    let tail_args_tuple_idx = Index::from(struct_info.header_fields.len());

    let copy_tail = slice_copy_tokens(struct_info, tail_elem_type);
    let init_body = quote! {
        let fat_ptr = ::core::ptr::slice_from_raw_parts_mut((#data_ptr_ident).cast::<#tail_elem_type>(), len) as *mut Self;
        // SAFETY: `fat_ptr` has the exact metadata and validated layout computed above.
        ::core::debug_assert_eq!(unsafe { ::core::alloc::Layout::for_value_raw(fat_ptr) }, layout);
        #( #header_field_writes )*
        // SAFETY: `fat_ptr` points to a valid allocation for `Self`.
        let tail_ptr = unsafe { (&raw mut (*fat_ptr).#tail_field).cast::<#tail_elem_type>() };
        #copy_tail
    };

    let factory_doc = format!(
        "Creates an instance of `{}<{struct_name}>` from a slice.\n\n\
         # Panics\n\n\
         Panics if the resulting layout exceeds `isize::MAX` or if allocation fails in `no_std` mode.",
        ptr.display_name
    );

    if ptr.name_suffix.is_empty() {
        let factory_in_name = format_ident!("{factory_name}_in");
        let factory_in_doc = format!(
            "Creates an instance of `Box<{struct_name}, A>` from a slice in the provided allocator.\n\n\
             # Panics\n\n\
             Panics if the resulting layout exceeds `isize::MAX` or if allocation fails in `no_std` mode."
        );
        let alloc_generic = allocator_generic_ident(struct_info, macro_args);
        let alloc_param = allocator_param_ident(struct_info);
        let alloc_in_tokens = alloc_in(macro_args.no_std, &alloc_param);
        let global_path = global_path(macro_args.no_std);

        let body_in = quote! {
            #tuple_assignment
            let s = args.#tail_args_tuple_idx.as_ref();
            let len = s.len();
            #layout_tokens
            #alloc_in_tokens
            #init_body
            // SAFETY: `fat_ptr` was allocated from `#alloc_param` with `layout` and all fields are initialized.
            unsafe { #ptr_path::from_raw_in(fat_ptr, #alloc_param) }
        };

        return quote! {
            #[doc = #factory_doc]
            #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
            #visibility fn #factory_name (
                #( #header_params, )*
                #tail_param: &[#tail_elem_type]
            ) -> #ptr_path<Self> #factory_where_clause {
                let #alloc_param = #global_path;
                #body_in
            }

            #[doc = #factory_in_doc]
            #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
            #visibility fn #factory_in_name<#alloc_generic: ::core::alloc::Allocator>(
                #( #header_params, )*
                #tail_param: &[#tail_elem_type],
                #alloc_param: #alloc_generic
            ) -> #ptr_path<Self, #alloc_generic> #factory_where_clause {
                #body_in
            }
        };
    }

    let alloc_tokens = &ptr.alloc_tokens;
    let from_raw = &ptr.from_raw;

    quote! {
        #[doc = #factory_doc]
        #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
        #visibility fn #factory_name (
            #( #header_params, )*
            #tail_param: &[#tail_elem_type]
        ) -> #ptr_path<Self> #factory_where_clause {
            #tuple_assignment
            let s = args.#tail_args_tuple_idx.as_ref();
            let len = s.len();
            #layout_tokens
            #alloc_tokens
            #init_body
            #from_raw
        }
    }
}

pub(crate) fn factory_for_iter_arg(macro_args: &MacroArgs, struct_info: &StructInfo, tail_type: &Type, ptr: &PtrKind) -> TokenStream {
    let ptr_path = &ptr.ptr_path;
    let data_ptr_ident = &ptr.data_ptr_ident;
    let layout_tokens = slice_or_str_layout(tail_type);
    let tuple_assignment = args_tuple_assignment(struct_info);
    let header_params = header_params(struct_info);

    let visibility = &macro_args.visibility;
    let factory_name = if ptr.name_suffix.is_empty() {
        macro_args.base_factory_name.clone()
    } else {
        format_ident!("{}{}", &macro_args.base_factory_name, ptr.name_suffix)
    };
    let iter_generic_param = &macro_args.generic_name;
    let tail_param = &struct_info.tail_param_ident;
    let tail_field = &struct_info.tail_field_ident;
    let struct_name = &struct_info.struct_name;
    let tail_args_tuple_idx = Index::from(struct_info.header_fields.len());

    let fill_loop = iter_fill_loop_tokens(struct_info);

    let factory_doc = format!(
        "Creates an instance of `{}<{struct_name}>`. \
         Prefer `_from_slice` for vectors or arrays instead for better performance.\n\n\
         # Panics\n\n\
         Panics if the iterator yields a different number of items than `ExactSizeIterator::len`, \
         if the resulting layout exceeds `isize::MAX`, or if allocation fails in `no_std` mode.",
        ptr.display_name
    );

    if ptr.name_suffix.is_empty() {
        return factory_for_iter_arg_box(macro_args, struct_info, tail_type, ptr, &factory_name, &factory_doc, &fill_loop);
    }

    let guard_type_tokens = guard_type(macro_args, struct_info.is_packed);
    let alloc_tokens = &ptr.alloc_tokens;
    let guard_layout = &ptr.guard_layout;
    let from_raw = &ptr.from_raw;

    quote! {
        #[doc = #factory_doc]
        #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
        #[allow(clippy::zst_offset, reason = "tail element type may be zero-sized in generic or ZST DST structs")]
        #visibility fn #factory_name <#iter_generic_param> (
            #( #header_params, )*
            #tail_param: #iter_generic_param
        ) -> #ptr_path<Self>
        where
            #iter_generic_param: ::core::iter::IntoIterator<Item = #tail_type>,
            <#iter_generic_param as ::core::iter::IntoIterator>::IntoIter: ::core::iter::ExactSizeIterator
        {
            #guard_type_tokens
            #tuple_assignment
            let iter = args.#tail_args_tuple_idx.into_iter();
            let len = iter.len();
            #layout_tokens
            #alloc_tokens
            let fat_ptr = ::core::ptr::slice_from_raw_parts_mut((#data_ptr_ident).cast::<#tail_type>(), len) as *mut Self;
            // SAFETY: `fat_ptr` has the exact metadata and validated layout computed above.
            ::core::debug_assert_eq!(unsafe { ::core::alloc::Layout::for_value_raw(fat_ptr) }, layout);
            // SAFETY: `fat_ptr` points to a valid allocation for `Self`.
            let tail_ptr = unsafe { (&raw mut (*fat_ptr).#tail_field).cast::<#tail_type>() };
            let mut guard = Guard { mem_ptr, tail_ptr, layout: #guard_layout, initialized: 0 };
            #fill_loop
            #from_raw
        }
    }
}

pub(crate) fn factory_for_str_arg(macro_args: &MacroArgs, struct_info: &StructInfo, ptr: &PtrKind) -> TokenStream {
    let ptr_path = &ptr.ptr_path;
    let data_ptr_ident = &ptr.data_ptr_ident;
    let layout_tokens = slice_or_str_layout(&quote! { u8 });
    let tuple_assignment = args_tuple_assignment(struct_info);
    let header_field_writes = header_field_writes(struct_info);
    let header_params = header_params(struct_info);
    let header_param_idents = &struct_info.header_param_idents;

    let factory_name = if ptr.name_suffix.is_empty() {
        macro_args.base_factory_name.clone()
    } else {
        format_ident!("{}{}", &macro_args.base_factory_name, ptr.name_suffix)
    };
    let visibility = &macro_args.visibility;
    let struct_name = &struct_info.struct_name;
    let tail_param = &struct_info.tail_param_ident;
    let tail_field = &struct_info.tail_field_ident;
    let tail_type = &struct_info.tail_field.ty;
    let tail_args_tuple_idx = Index::from(struct_info.header_fields.len());

    let str_body = quote! {
        #tuple_assignment
        ::core::assert_eq!(::core::any::TypeId::of::<#tail_type>(), ::core::any::TypeId::of::<str>());
        let s: &str = args.#tail_args_tuple_idx;
        let len = s.len();
        #layout_tokens
    };
    let copy_str = quote! {
        let fat_ptr = ::core::ptr::slice_from_raw_parts_mut((#data_ptr_ident).cast::<u8>(), len) as *mut Self;
        // SAFETY: `fat_ptr` has the exact metadata and validated layout computed above.
        ::core::debug_assert_eq!(unsafe { ::core::alloc::Layout::for_value_raw(fat_ptr) }, layout);
        #( #header_field_writes )*
        // SAFETY: `fat_ptr` points to a valid allocation for `Self`.
        let tail_ptr = unsafe { (&raw mut (*fat_ptr).#tail_field).cast::<u8>() };
        // SAFETY: `s` and `tail_ptr` are non-overlapping and valid for `len` bytes.
        unsafe { ::core::ptr::copy_nonoverlapping(s.as_ptr(), tail_ptr, len); }
    };
    let factory_doc = format!(
        "Creates an instance of `{}<{struct_name}>`.\n\n# Panics\n\n\
         Panics if the resulting layout exceeds `isize::MAX` or if allocation fails in `no_std` mode.",
        ptr.display_name
    );

    if ptr.name_suffix.is_empty() {
        let factory_in_name = format_ident!("{factory_name}_in");
        let inner_name = format_ident!("__dst_factory_{factory_in_name}_str");
        let factory_in_doc = format!(
            "Creates an instance of `Box<{struct_name}, A>` in the provided allocator.\n\n# Panics\n\n\
             Panics if the resulting layout exceeds `isize::MAX` or if allocation fails in `no_std` mode."
        );
        let alloc_generic = allocator_generic_ident(struct_info, macro_args);
        let alloc_param = allocator_param_ident(struct_info);
        let alloc_in_tokens = alloc_in(macro_args.no_std, &alloc_param);
        let global_path = global_path(macro_args.no_std);

        return quote! {
            #[doc = #factory_doc]
            #visibility fn #factory_name(#( #header_params, )* #tail_param: impl ::core::convert::AsRef<str>) -> #ptr_path<Self> {
                Self::#inner_name(#( #header_param_idents, )* #tail_param.as_ref(), #global_path)
            }

            #[doc = #factory_in_doc]
            #visibility fn #factory_in_name<#alloc_generic: ::core::alloc::Allocator>(
                #( #header_params, )*
                #tail_param: impl ::core::convert::AsRef<str>,
                #alloc_param: #alloc_generic
            ) -> #ptr_path<Self, #alloc_generic> {
                Self::#inner_name(#( #header_param_idents, )* #tail_param.as_ref(), #alloc_param)
            }

            #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
            fn #inner_name<#alloc_generic: ::core::alloc::Allocator>(
                #( #header_params, )*
                #tail_param: &str,
                #alloc_param: #alloc_generic
            ) -> #ptr_path<Self, #alloc_generic> {
                #str_body
                #alloc_in_tokens
                #copy_str
                // SAFETY: `fat_ptr` was allocated from `#alloc_param` with `layout` and all fields are initialized.
                unsafe { #ptr_path::from_raw_in(fat_ptr, #alloc_param) }
            }
        };
    }

    let inner_name = format_ident!("__dst_factory_{factory_name}_str");
    let alloc_tokens = &ptr.alloc_tokens;
    let from_raw = &ptr.from_raw;

    quote! {
        #[doc = #factory_doc]
        #visibility fn #factory_name(#( #header_params, )* #tail_param: impl ::core::convert::AsRef<str>) -> #ptr_path<Self> {
            Self::#inner_name(#( #header_param_idents, )* #tail_param.as_ref())
        }

        #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
        fn #inner_name(#( #header_params, )* #tail_param: &str) -> #ptr_path<Self> {
            #str_body
            #alloc_tokens
            #copy_str
            #from_raw
        }
    }
}

pub(crate) fn factory_for_trait_arg(
    macro_args: &MacroArgs,
    struct_info: &StructInfo,
    trait_info: &TraitObjectInfo,
    ptr: &PtrKind,
) -> TokenStream {
    let ptr_path = &ptr.ptr_path;
    let data_ptr_ident = &ptr.data_ptr_ident;
    let tuple_assignment = args_tuple_assignment(struct_info);
    let header_params = header_params(struct_info);
    let full_bounds = &trait_info.full_bounds;

    let factory_name = if ptr.name_suffix.is_empty() {
        macro_args.base_factory_name.clone()
    } else {
        format_ident!("{}{}", &macro_args.base_factory_name, ptr.name_suffix)
    };
    let trait_generic = &macro_args.generic_name;
    let visibility = &macro_args.visibility;
    let struct_name = &struct_info.struct_name;
    let tail_param = &struct_info.tail_param_ident;
    let tail_args_tuple_idx = Index::from(struct_info.header_fields.len());

    let trait_layout_and_vtable = trait_layout_tokens(struct_info, trait_info, trait_generic, &tail_args_tuple_idx);
    let trait_init = trait_init_tokens(struct_info, trait_generic, data_ptr_ident);

    let factory_doc = format!(
        "Builds an instance of `{}<{struct_name}>`.\n\n\
         # Panics\n\n\
         Panics if allocation fails in `no_std` mode.",
        ptr.display_name
    );

    if ptr.name_suffix.is_empty() {
        let factory_in_name = format_ident!("{factory_name}_in");
        let factory_in_doc = format!(
            "Builds an instance of `Box<{struct_name}, A>` in the provided allocator.\n\n\
             # Panics\n\n\
             Panics if allocation fails in `no_std` mode."
        );
        let alloc_generic = allocator_generic_ident(struct_info, macro_args);
        let alloc_param = allocator_param_ident(struct_info);
        let alloc_in_tokens = alloc_in(macro_args.no_std, &alloc_param);
        let global_path = global_path(macro_args.no_std);
        let header_param_idents = &struct_info.header_param_idents;

        return quote! {
            #[doc = #factory_doc]
            #visibility fn #factory_name <#trait_generic> (
                #( #header_params, )*
                #tail_param: #trait_generic
            ) -> #ptr_path<Self>
            where
                #trait_generic: #full_bounds + ::core::marker::Sized
            {
                Self::#factory_in_name(#( #header_param_idents, )* #tail_param, #global_path)
            }

            #[doc = #factory_in_doc]
            #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
            #[allow(
                clippy::transmute_undefined_repr,
                reason = "dyn Trait wide-pointer metadata extraction requires transmute until core::ptr::from_raw_parts_mut stabilizes"
            )]
            #visibility fn #factory_in_name <#trait_generic, #alloc_generic: ::core::alloc::Allocator> (
                #( #header_params, )*
                #tail_param: #trait_generic,
                #alloc_param: #alloc_generic
            ) -> #ptr_path<Self, #alloc_generic>
            where
                #trait_generic: #full_bounds + ::core::marker::Sized
            {
                #tuple_assignment
                #trait_layout_and_vtable
                #alloc_in_tokens
                #trait_init
                // SAFETY: `fat_ptr` was allocated from `#alloc_param` with `layout` and all fields are initialized.
                unsafe { #ptr_path::from_raw_in(fat_ptr, #alloc_param) }
            }
        };
    }

    let alloc_tokens = &ptr.alloc_tokens;
    let from_raw = &ptr.from_raw;

    quote! {
        #[doc = #factory_doc]
        #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
        #[allow(
            clippy::transmute_undefined_repr,
            reason = "dyn Trait wide-pointer metadata extraction requires transmute until core::ptr::from_raw_parts_mut stabilizes"
        )]
        #visibility fn #factory_name <#trait_generic> (
            #( #header_params, )*
            #tail_param: #trait_generic
        ) -> #ptr_path<Self>
        where
            #trait_generic: #full_bounds + ::core::marker::Sized
        {
            #tuple_assignment
            #trait_layout_and_vtable
            #alloc_tokens
            #trait_init
            #from_raw
        }
    }
}

pub(crate) fn factory_for_zeroed_arg(
    macro_args: &MacroArgs,
    struct_info: &StructInfo,
    tail_elem_type: &Type,
    ptr: &PtrKind,
) -> TokenStream {
    let factory_where_clause = slice_where_clause(struct_info, tail_elem_type, &quote! { ::bytemuck::Zeroable });
    let ptr_path = &ptr.ptr_path;
    let data_ptr_ident = &ptr.data_ptr_ident;
    let layout_tokens = slice_or_str_layout(tail_elem_type);
    let tuple_assignment = args_tuple_assignment(struct_info);
    let header_field_writes = header_field_writes(struct_info);
    let header_params = header_params(struct_info);

    let factory_name = if ptr.name_suffix.is_empty() {
        format_ident!("{}_zeroed", &macro_args.base_factory_name)
    } else {
        format_ident!("{}{}_zeroed", &macro_args.base_factory_name, ptr.name_suffix)
    };
    let visibility = &macro_args.visibility;
    let tail_param = &struct_info.tail_param_ident;
    let struct_name = &struct_info.struct_name;
    let tail_args_tuple_idx = Index::from(struct_info.header_fields.len());

    let zeroed_init = quote! {
        let fat_ptr = ::core::ptr::slice_from_raw_parts_mut((#data_ptr_ident).cast::<#tail_elem_type>(), len) as *mut Self;
        // SAFETY: `fat_ptr` has the exact metadata and validated layout computed above.
        ::core::debug_assert_eq!(unsafe { ::core::alloc::Layout::for_value_raw(fat_ptr) }, layout);
        // Allocation is already zeroed; write only the header fields.
        #( #header_field_writes )*
    };

    let factory_doc = format!(
        "Creates an instance of `{}<{struct_name}>` with a zero-initialized tail of the given length.\n\n\
         # Panics\n\n\
         Panics if the resulting layout exceeds `isize::MAX` or if allocation fails in `no_std` mode.",
        ptr.display_name,
    );

    if ptr.name_suffix.is_empty() {
        let factory_in_name = format_ident!("{factory_name}_in");
        let factory_in_doc = format!(
            "Creates an instance of `Box<{struct_name}, A>` with a zero-initialized tail of the given length in the provided allocator.\n\n\
             # Panics\n\n\
             Panics if the resulting layout exceeds `isize::MAX` or if allocation fails in `no_std` mode.",
        );
        let alloc_generic = allocator_generic_ident(struct_info, macro_args);
        let alloc_param = allocator_param_ident(struct_info);
        let alloc_z_in = alloc_zeroed_in(macro_args.no_std, &alloc_param);
        let global_path = global_path(macro_args.no_std);

        let body_in = quote! {
            #tuple_assignment
            let len: usize = args.#tail_args_tuple_idx;
            #layout_tokens
            #alloc_z_in
            #zeroed_init
            // SAFETY: `fat_ptr` was allocated zeroed from `#alloc_param` with `layout` and headers are initialized.
            unsafe { #ptr_path::from_raw_in(fat_ptr, #alloc_param) }
        };

        return quote! {
            #[doc = #factory_doc]
            #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
            #visibility fn #factory_name (
                #( #header_params, )*
                #tail_param: usize
            ) -> #ptr_path<Self> #factory_where_clause {
                let #alloc_param = #global_path;
                #body_in
            }

            #[doc = #factory_in_doc]
            #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
            #visibility fn #factory_in_name<#alloc_generic: ::core::alloc::Allocator>(
                #( #header_params, )*
                #tail_param: usize,
                #alloc_param: #alloc_generic
            ) -> #ptr_path<Self, #alloc_generic> #factory_where_clause {
                #body_in
            }
        };
    }

    let alloc_zeroed_tokens = &ptr.alloc_zeroed_tokens;
    let from_raw = &ptr.from_raw;

    quote! {
        #[doc = #factory_doc]
        #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
        #visibility fn #factory_name (
            #( #header_params, )*
            #tail_param: usize
        ) -> #ptr_path<Self> #factory_where_clause {
            #tuple_assignment
            let len: usize = args.#tail_args_tuple_idx;
            #layout_tokens
            #alloc_zeroed_tokens
            #zeroed_init
            #from_raw
        }
    }
}

fn slice_copy_tokens(struct_info: &StructInfo, tail_elem_type: &Type) -> TokenStream {
    if struct_info.is_packed {
        quote! {
            // SAFETY: `s` and `tail_ptr` are non-overlapping and valid for `len * size_of::<T>()` bytes;
            // byte-wise copy handles under-aligned `#[repr(packed)]` tails.
            unsafe {
                ::core::ptr::copy_nonoverlapping(
                    s.as_ptr().cast::<u8>(),
                    tail_ptr.cast::<u8>(),
                    len * ::core::mem::size_of::<#tail_elem_type>(),
                );
            }
        }
    } else {
        quote! {
            // SAFETY: `s` and `tail_ptr` are non-overlapping, properly aligned, and valid for `len` elements.
            unsafe { ::core::ptr::copy_nonoverlapping(s.as_ptr(), tail_ptr, len); }
        }
    }
}

fn iter_fill_loop_tokens(struct_info: &StructInfo) -> TokenStream {
    let header_field_writes = header_field_writes(struct_info);
    let write_elem = if struct_info.is_packed {
        quote! {
            // SAFETY: `guard.initialized < len`, so `tail_ptr.add(guard.initialized)` is in bounds;
            // `write_unaligned` handles `#[repr(packed)]` tails.
            unsafe { ::core::ptr::write_unaligned(tail_ptr.add(guard.initialized), element); }
        }
    } else {
        quote! {
            // SAFETY: `guard.initialized < len`, so `tail_ptr.add(guard.initialized)` is in bounds
            // and properly aligned.
            unsafe { ::core::ptr::write(tail_ptr.add(guard.initialized), element); }
        }
    };

    quote! {
        iter.for_each(|element| {
            if guard.initialized == len {
                panic!("Mismatch between iterator-reported length and the number of items produced by the iterator");
            }
            #write_elem
            guard.initialized += 1;
        });

        if guard.initialized != len {
            panic!("Mismatch between iterator-reported length and the number of items produced by the iterator");
        }

        #( #header_field_writes )*
        ::core::mem::forget(guard);
    }
}

fn trait_init_tokens(struct_info: &StructInfo, trait_generic: &Ident, data_ptr_ident: &Ident) -> TokenStream {
    let header_field_writes = header_field_writes(struct_info);
    let tail_field = &struct_info.tail_field_ident;
    let write_tail = if struct_info.is_packed {
        quote! {
            // SAFETY: `tail_ptr` points to the uninitialized tail field; `write_unaligned`
            // moves `s` in without requiring alignment on `#[repr(packed)]` structs.
            unsafe { ::core::ptr::write_unaligned(tail_ptr, s); }
        }
    } else {
        quote! {
            // SAFETY: `tail_ptr` points to the properly aligned uninitialized tail field.
            unsafe { ::core::ptr::write(tail_ptr, s); }
        }
    };

    quote! {
        // SAFETY: `#data_ptr_ident` points to the allocated `Self` payload and `vtable` is valid for `#trait_generic`.
        let fat_ptr = unsafe {
            ::core::mem::transmute::<__DstFactoryRawTraitPtr, *mut Self>(__DstFactoryRawTraitPtr {
                data: #data_ptr_ident,
                vtable,
            })
        };
        // SAFETY: `fat_ptr` has the exact metadata and layout computed above.
        ::core::debug_assert_eq!(unsafe { ::core::alloc::Layout::for_value_raw(fat_ptr) }, layout);
        #( #header_field_writes )*
        // SAFETY: `fat_ptr` points to a valid allocation for `Self`.
        let tail_ptr = unsafe { (&raw mut (*fat_ptr).#tail_field).cast::<#trait_generic>() };
        #write_tail
    }
}

fn factory_for_iter_arg_box(
    macro_args: &MacroArgs,
    struct_info: &StructInfo,
    tail_type: &Type,
    ptr: &PtrKind,
    factory_name: &Ident,
    factory_doc: &str,
    fill_loop: &TokenStream,
) -> TokenStream {
    let ptr_path = &ptr.ptr_path;
    let data_ptr_ident = &ptr.data_ptr_ident;
    let layout_tokens = slice_or_str_layout(tail_type);
    let tuple_assignment = args_tuple_assignment(struct_info);
    let header_params = header_params(struct_info);
    let header_param_idents = &struct_info.header_param_idents;
    let visibility = &macro_args.visibility;
    let iter_generic_param = &macro_args.generic_name;
    let tail_param = &struct_info.tail_param_ident;
    let tail_field = &struct_info.tail_field_ident;
    let struct_name = &struct_info.struct_name;
    let tail_args_tuple_idx = Index::from(struct_info.header_fields.len());

    let factory_in_name = format_ident!("{factory_name}_in");
    let factory_in_doc = format!(
        "Creates an instance of `Box<{struct_name}, A>` in the provided allocator. \
         Prefer `_from_slice_in` for vectors or arrays instead for better performance.\n\n\
         # Panics\n\n\
         Panics if the iterator yields a different number of items than `ExactSizeIterator::len`, \
         if the resulting layout exceeds `isize::MAX`, or if allocation fails in `no_std` mode."
    );
    let alloc_generic = allocator_generic_ident(struct_info, macro_args);
    let alloc_param = allocator_param_ident(struct_info);
    let alloc_in_tokens = alloc_in(macro_args.no_std, &alloc_param);
    let guard_in_tokens = guard_in_type(struct_info.is_packed);
    let global_path = global_path(macro_args.no_std);

    quote! {
        #[doc = #factory_doc]
        #visibility fn #factory_name <#iter_generic_param> (
            #( #header_params, )*
            #tail_param: #iter_generic_param
        ) -> #ptr_path<Self>
        where
            #iter_generic_param: ::core::iter::IntoIterator<Item = #tail_type>,
            <#iter_generic_param as ::core::iter::IntoIterator>::IntoIter: ::core::iter::ExactSizeIterator
        {
            Self::#factory_in_name(#( #header_param_idents, )* #tail_param, #global_path)
        }

        #[doc = #factory_in_doc]
        #[allow(clippy::let_unit_value, reason = "tuple assignment may bind unit values for zero-header structs")]
        #[allow(clippy::zst_offset, reason = "tail element type may be zero-sized in generic or ZST DST structs")]
        #visibility fn #factory_in_name <#iter_generic_param, #alloc_generic: ::core::alloc::Allocator> (
            #( #header_params, )*
            #tail_param: #iter_generic_param,
            #alloc_param: #alloc_generic
        ) -> #ptr_path<Self, #alloc_generic>
        where
            #iter_generic_param: ::core::iter::IntoIterator<Item = #tail_type>,
            <#iter_generic_param as ::core::iter::IntoIterator>::IntoIter: ::core::iter::ExactSizeIterator
        {
            #guard_in_tokens
            #tuple_assignment
            let iter = args.#tail_args_tuple_idx.into_iter();
            let len = iter.len();
            #layout_tokens
            #alloc_in_tokens
            let fat_ptr = ::core::ptr::slice_from_raw_parts_mut((#data_ptr_ident).cast::<#tail_type>(), len) as *mut Self;
            // SAFETY: `fat_ptr` has the exact metadata and validated layout computed above.
            ::core::debug_assert_eq!(unsafe { ::core::alloc::Layout::for_value_raw(fat_ptr) }, layout);
            // SAFETY: `fat_ptr` points to a valid allocation for `Self`.
            let tail_ptr = unsafe { (&raw mut (*fat_ptr).#tail_field).cast::<#tail_type>() };
            let mut guard = Guard { mem_ptr, tail_ptr, layout, initialized: 0, alloc: &#alloc_param };
            #fill_loop
            // SAFETY: `fat_ptr` was allocated from `#alloc_param` with `layout` and all fields are initialized.
            unsafe { #ptr_path::from_raw_in(fat_ptr, #alloc_param) }
        }
    }
}
