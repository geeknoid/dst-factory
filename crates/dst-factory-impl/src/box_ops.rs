//! `Box`-specific code generation: destructuring iterator and `Clone for Box<Self, A>`.

use proc_macro2::TokenStream;
use quote::{format_ident, quote};
use syn::{Ident, ImplGenerics, Type, TypeGenerics, WhereClause};

use crate::layout::{alloc_in, box_path, global_path, guard_in_type, slice_or_str_layout_for};
use crate::macro_args::MacroArgs;
use crate::struct_info::{StructInfo, allocator_generic_ident, allocator_param_ident};
use crate::traits::{header_bounds, merged_where_clause};

pub(crate) enum CloneTailKind<'a> {
    Slice(&'a Type),
    Str,
}

fn iterator_name(macro_args: &MacroArgs, struct_info: &StructInfo) -> Ident {
    macro_args
        .iterator_name
        .clone()
        .unwrap_or_else(|| format_ident!("{}Iter", struct_info.struct_name))
}

pub(crate) fn destructurer_iterator_type(macro_args: &MacroArgs, struct_info: &StructInfo, tail_type: &Type) -> TokenStream {
    let global_path = global_path(macro_args.no_std);
    let alloc_generic = allocator_generic_ident(struct_info, macro_args);

    let visibility = &macro_args.visibility;
    let iterator_name = iterator_name(macro_args, struct_info);

    let struct_name = &struct_info.struct_name;
    let mut iter_generics = struct_info.struct_generics.clone();
    iter_generics
        .params
        .push(syn::parse_quote!(#alloc_generic: ::core::alloc::Allocator = #global_path));
    let (impl_generics, ty_generics, where_clause) = iter_generics.split_for_impl();

    let send_where = merged_where_clause(
        struct_info,
        vec![
            quote! { #tail_type: ::core::marker::Send },
            quote! { #alloc_generic: ::core::marker::Send },
        ],
    );
    let sync_where = merged_where_clause(
        struct_info,
        vec![
            quote! { #tail_type: ::core::marker::Sync },
            quote! { #alloc_generic: ::core::marker::Sync },
        ],
    );

    let read_elem = if struct_info.is_packed {
        quote! {
            // SAFETY: `self.index < self.len`, so `self.ptr.add(self.index)` points to an
            // initialized element; `read_unaligned` handles `#[repr(packed)]` tails.
            let value = unsafe { self.ptr.add(self.index).read_unaligned() };
        }
    } else {
        quote! {
            // SAFETY: `self.index < self.len`, so `self.ptr.add(self.index)` points to a
            // properly aligned, initialized element.
            let value = unsafe { self.ptr.add(self.index).read() };
        }
    };

    let drop_impl = destructurer_iterator_drop_impl(
        &iterator_name,
        tail_type,
        &impl_generics,
        &ty_generics,
        where_clause,
        struct_info.is_packed,
    );

    let factory_doc = format!("Iterator type for a destructured `Box<{struct_name}, A>`.");

    quote! {
        #[doc = #factory_doc]
        #visibility struct #iterator_name #iter_generics #where_clause {
            ptr: *mut #tail_type,
            index: usize,
            len: usize,
            free_ptr: *mut u8,
            layout: ::core::alloc::Layout,
            alloc: #alloc_generic,
        }

        // SAFETY: `#iterator_name` uniquely owns the remaining `#tail_type` elements and
        // the backing allocation managed by `#alloc_generic`, just like `Vec::IntoIter`.
        unsafe impl #impl_generics ::core::marker::Send for #iterator_name #ty_generics #send_where {}

        // SAFETY: Shared references to `#iterator_name` do not expose interior mutability
        // over the owned `#tail_type` elements or `#alloc_generic`.
        unsafe impl #impl_generics ::core::marker::Sync for #iterator_name #ty_generics #sync_where {}

        impl #impl_generics ::core::iter::Iterator for #iterator_name #ty_generics #where_clause {
            type Item = #tail_type;

            #[allow(
                clippy::zst_offset,
                reason = "tail element type may be zero-sized in generic or ZST DST structs"
            )]
            fn next(&mut self) -> ::core::option::Option<Self::Item> {
                if self.index >= self.len {
                    return ::core::option::Option::None;
                }
                #read_elem
                self.index += 1;
                ::core::option::Option::Some(value)
            }

            fn size_hint(&self) -> (usize, ::core::option::Option<usize>) {
                let remaining = self.len - self.index;
                (remaining, ::core::option::Option::Some(remaining))
            }
        }

        impl #impl_generics ::core::iter::ExactSizeIterator for #iterator_name #ty_generics #where_clause {
            fn len(&self) -> usize {
                self.len - self.index
            }
        }

        impl #impl_generics ::core::fmt::Debug for #iterator_name #ty_generics #where_clause {
            fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
                f.debug_struct(::core::stringify!(#iterator_name))
                    .field("index", &self.index)
                    .field("len", &self.len)
                    .finish()
            }
        }

        #drop_impl
    }
}

fn destructurer_iterator_drop_impl(
    iterator_name: &Ident,
    tail_type: &Type,
    impl_generics: &ImplGenerics<'_>,
    ty_generics: &TypeGenerics<'_>,
    where_clause: Option<&WhereClause>,
    is_packed: bool,
) -> TokenStream {
    let drop_elem = if is_packed {
        quote! {
            // SAFETY: `idx < len`, so the element is initialized; `read_unaligned`
            // moves it out to drop without requiring alignment.
            let _ = unsafe { ptr.add(idx).read_unaligned() };
        }
    } else {
        quote! {
            // SAFETY: `idx < len`, so the element is properly aligned and initialized.
            unsafe { ::core::ptr::drop_in_place(ptr.add(idx)); }
        }
    };

    quote! {
        impl #impl_generics ::core::ops::Drop for #iterator_name #ty_generics #where_clause {
            #[allow(
                clippy::zst_offset,
                reason = "tail element type may be zero-sized in generic or ZST DST structs"
            )]
            fn drop(&mut self) {
                struct DeallocGuard<'a, Alloc: ::core::alloc::Allocator> {
                    free_ptr: *mut u8,
                    layout: ::core::alloc::Layout,
                    alloc: &'a Alloc,
                }

                impl<Alloc: ::core::alloc::Allocator> ::core::ops::Drop for DeallocGuard<'_, Alloc> {
                    fn drop(&mut self) {
                        if self.layout.size() != 0 {
                            // SAFETY: `self.free_ptr` was allocated from `self.alloc` with `self.layout`
                            // and came from `Box::into_raw_with_allocator`.
                            unsafe {
                                ::core::alloc::Allocator::deallocate(
                                    self.alloc,
                                    ::core::ptr::NonNull::new_unchecked(self.free_ptr),
                                    self.layout,
                                );
                            }
                        }
                    }
                }

                let _dealloc = DeallocGuard {
                    free_ptr: self.free_ptr,
                    layout: self.layout,
                    alloc: &self.alloc,
                };

                if ::core::mem::needs_drop::<#tail_type>() {
                    struct RemainingGuard<'a, T> {
                        ptr: *mut T,
                        index: &'a mut usize,
                        len: usize,
                    }

                    impl<T> ::core::ops::Drop for RemainingGuard<'_, T> {
                        #[allow(
                            clippy::zst_offset,
                            reason = "tail element type may be zero-sized in generic or ZST DST structs"
                        )]
                        fn drop(&mut self) {
                            let ptr = self.ptr;
                            while *self.index < self.len {
                                let idx = *self.index;
                                *self.index += 1;
                                #drop_elem
                            }
                        }
                    }

                    let guard = RemainingGuard {
                        ptr: self.ptr,
                        index: &mut self.index,
                        len: self.len,
                    };
                    let ptr = guard.ptr;
                    let len = guard.len;
                    while *guard.index < len {
                        let idx = *guard.index;
                        *guard.index += 1;
                        #drop_elem
                    }
                    ::core::mem::forget(guard);
                }
            }
        }
    }
}

pub(crate) fn destructurer_with_iter(macro_args: &MacroArgs, struct_info: &StructInfo) -> TokenStream {
    let box_path = box_path(macro_args.no_std);
    let alloc_generic = allocator_generic_ident(struct_info, macro_args);

    let header_fields = &struct_info.header_field_idents;
    let header_types = &struct_info.header_types;

    let visibility = &macro_args.visibility;
    let destructurer_name = &macro_args.base_destructurer_name;

    let tail_field = &struct_info.tail_field_ident;
    let struct_name = &struct_info.struct_name;
    let iterator_name = iterator_name(macro_args, struct_info);

    let mut iter_generics = struct_info.struct_generics.clone();
    iter_generics
        .params
        .push(syn::parse_quote!(#alloc_generic: ::core::alloc::Allocator));
    let (_, iter_ty_generics, _) = iter_generics.split_for_impl();

    let header_reads: Vec<TokenStream> = header_fields
        .iter()
        .map(|field| {
            if struct_info.is_packed {
                quote! {
                    // SAFETY: `this` points to an initialized `Self`; `read_unaligned` handles
                    // under-aligned fields in `#[repr(packed)]` structs.
                    unsafe { (&raw mut (*this).#field).read_unaligned() }
                }
            } else {
                quote! {
                    // SAFETY: `this` points to a properly aligned, initialized `Self`.
                    unsafe { (&raw mut (*this).#field).read() }
                }
            }
        })
        .collect();

    let factory_doc = format!(
        "Destructures an instance of `Box<{struct_name}, A>`, returning the header fields and tail slice as an iterator.\n\n\
         Note: this moves each field out directly without running `Drop::drop` on `{struct_name}` if a custom `Drop` impl exists."
    );

    quote! {
        #[doc = #factory_doc]
        #visibility fn #destructurer_name<#alloc_generic: ::core::alloc::Allocator>(
            this: #box_path<Self, #alloc_generic>,
        ) -> ( #( #header_types, )* #iterator_name #iter_ty_generics)
        {
            let layout = ::core::alloc::Layout::for_value(&*this);
            let (this, alloc) = #box_path::into_raw_with_allocator(this);
            // SAFETY: `this` is a valid pointer to `Self`, so taking a raw pointer to its
            // slice tail field and reading its length metadata is sound.
            let len = unsafe { (&raw const (*this).#tail_field).len() };
            // SAFETY: `this` is a valid pointer to `Self`; taking a raw pointer to its tail
            // field does not form an intermediate reference.
            let tail_ptr = unsafe { (&raw mut (*this).#tail_field).cast() };
            (
                #( #header_reads, )*
                #iterator_name {
                    ptr: tail_ptr,
                    index: 0,
                    len,
                    free_ptr: this.cast(),
                    layout,
                    alloc,
                }
            )
        }
    }
}

pub(crate) fn gen_clone(macro_args: &MacroArgs, struct_info: &StructInfo, clone_tail: &CloneTailKind) -> TokenStream {
    let struct_name = struct_info.struct_name;
    let box_path = box_path(macro_args.no_std);
    let alloc_generic = allocator_generic_ident(struct_info, macro_args);

    let mut clone_generics = struct_info.struct_generics.clone();
    clone_generics
        .params
        .push(syn::parse_quote!(#alloc_generic: ::core::alloc::Allocator + ::core::clone::Clone));
    let (clone_impl_generics, _, _) = clone_generics.split_for_impl();
    let (_, ty_generics, _) = struct_info.struct_generics.split_for_impl();

    let mut clone_bounds = header_bounds(struct_info, &quote! { ::core::clone::Clone });
    let clone_body = match clone_tail {
        CloneTailKind::Str => {
            let factory_in_name = format_ident!("{}_in", &macro_args.base_factory_name);
            let header_accesses: Vec<TokenStream> = struct_info
                .header_field_idents
                .iter()
                .map(|ident| quote! { self.#ident.clone() })
                .collect();
            let tail_ident = &struct_info.tail_field_ident;
            quote! {
                #struct_name::#factory_in_name(#( #header_accesses, )* &self.#tail_ident, #box_path::allocator(self).clone())
            }
        }
        CloneTailKind::Slice(elem_type) => {
            clone_bounds.push(quote! { #elem_type: ::core::clone::Clone });
            gen_direct_slice_clone_body(macro_args, struct_info, elem_type)
        }
    };

    let where_clause = merged_where_clause(struct_info, clone_bounds);

    quote! {
        impl #clone_impl_generics ::core::clone::Clone for #box_path<#struct_name #ty_generics, #alloc_generic> #where_clause {
            #[allow(
                clippy::zst_offset,
                reason = "tail element type may be zero-sized in generic or ZST DST structs"
            )]
            fn clone(&self) -> Self {
                #clone_body
            }
        }
    }
}

/// Clones a `[T]`-tailed `Box<Self, A>` directly from `&self.#tail_ident`
/// without routing through the untrusted `ExactSizeIterator` length-check loop.
fn gen_direct_slice_clone_body(macro_args: &MacroArgs, struct_info: &StructInfo, elem_type: &Type) -> TokenStream {
    let struct_name = struct_info.struct_name;
    let (_, ty_generics, _) = struct_info.struct_generics.split_for_impl();
    let target_ty = quote! { #struct_name #ty_generics };
    let box_path = box_path(macro_args.no_std);
    let alloc_param = allocator_param_ident(struct_info);
    let alloc_in_tokens = alloc_in(macro_args.no_std, &alloc_param);
    let guard_in_tokens = guard_in_type(struct_info.is_packed);
    let layout_tokens = slice_or_str_layout_for(elem_type, &target_ty);
    let tail_ident = &struct_info.tail_field_ident;

    let cloned_header_idents: Vec<Ident> = struct_info
        .header_field_idents
        .iter()
        .enumerate()
        .map(|(i, _)| format_ident!("__cloned_hdr_{i}"))
        .collect();
    let clone_headers: Vec<TokenStream> = struct_info
        .header_field_idents
        .iter()
        .zip(&cloned_header_idents)
        .map(|(field, local)| quote! { let #local = self.#field.clone(); })
        .collect();
    let write_headers: Vec<TokenStream> = struct_info
        .header_field_idents
        .iter()
        .zip(&cloned_header_idents)
        .map(|(field, local)| {
            if struct_info.is_packed {
                quote! {
                    // SAFETY: `fat_ptr` points to a valid allocation for `Self`; `write_unaligned`
                    // handles `#[repr(packed)]` fields.
                    unsafe { ::core::ptr::write_unaligned(&raw mut (*fat_ptr).#field, #local); }
                }
            } else {
                quote! {
                    // SAFETY: `fat_ptr` points to a properly aligned allocation for `Self`.
                    unsafe { ::core::ptr::write(&raw mut (*fat_ptr).#field, #local); }
                }
            }
        })
        .collect();

    let write_elem = if struct_info.is_packed {
        quote! {
            // SAFETY: `guard.initialized < len`, so `tail_ptr.add(guard.initialized)` is in bounds;
            // `write_unaligned` handles `#[repr(packed)]` tails.
            unsafe { ::core::ptr::write_unaligned(tail_ptr.add(guard.initialized), elem.clone()); }
        }
    } else {
        quote! {
            // SAFETY: `guard.initialized < len`, so `tail_ptr.add(guard.initialized)` is in bounds
            // and properly aligned.
            unsafe { ::core::ptr::write(tail_ptr.add(guard.initialized), elem.clone()); }
        }
    };

    quote! {
        #guard_in_tokens
        #( #clone_headers )*
        let #alloc_param = #box_path::allocator(self).clone();
        let src_slice: &[#elem_type] = &self.#tail_ident;
        let len = src_slice.len();
        #layout_tokens
        #alloc_in_tokens

        let fat_ptr = ::core::ptr::slice_from_raw_parts_mut(mem_ptr.cast::<#elem_type>(), len) as *mut #target_ty;
        // SAFETY: `fat_ptr` has the exact metadata and valid non-overflowing layout computed above.
        ::core::debug_assert_eq!(unsafe { ::core::alloc::Layout::for_value_raw(fat_ptr) }, layout);

        // SAFETY: `fat_ptr` points to a valid allocation for `Self`.
        let tail_ptr = unsafe { (&raw mut (*fat_ptr).#tail_ident).cast::<#elem_type>() };
        let mut guard = Guard {
            mem_ptr,
            tail_ptr,
            layout,
            initialized: 0,
            alloc: &#alloc_param,
        };

        for elem in src_slice {
            #write_elem
            guard.initialized += 1;
        }

        #( #write_headers )*
        ::core::mem::forget(guard);

        // SAFETY: `fat_ptr` was allocated from `#alloc_param` with `Layout::for_value_raw(fat_ptr)`
        // and all header and tail fields are now initialized.
        unsafe { #box_path::from_raw_in(fat_ptr, #alloc_param) }
    }
}
