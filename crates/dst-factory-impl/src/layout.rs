//! Layout calculation, allocation helpers, and panic-cleanup guards for generated code.

use proc_macro2::TokenStream;
use quote::{ToTokens, format_ident, quote};
use syn::{Ident, Index, Type};

use crate::macro_args::MacroArgs;
use crate::struct_info::{StructInfo, TraitObjectInfo};

fn dealloc_path(no_std: bool) -> TokenStream {
    if no_std {
        quote! { ::alloc::alloc::dealloc }
    } else {
        quote! { ::std::alloc::dealloc }
    }
}

pub(crate) fn global_path(no_std: bool) -> TokenStream {
    if no_std {
        quote! { ::alloc::alloc::Global }
    } else {
        quote! { ::std::alloc::Global }
    }
}

fn handle_alloc_error_tokens(no_std: bool) -> TokenStream {
    if no_std {
        quote! { panic!("out of memory") }
    } else {
        quote! { ::std::alloc::handle_alloc_error(layout) }
    }
}

pub(crate) fn box_path(no_std: bool) -> TokenStream {
    if no_std {
        quote! { ::alloc::boxed::Box }
    } else {
        quote! { ::std::boxed::Box }
    }
}

pub(crate) fn arc_path(no_std: bool) -> TokenStream {
    if no_std {
        quote! { ::alloc::sync::Arc }
    } else {
        quote! { ::std::sync::Arc }
    }
}

pub(crate) fn rc_path(no_std: bool) -> TokenStream {
    if no_std {
        quote! { ::alloc::rc::Rc }
    } else {
        quote! { ::std::rc::Rc }
    }
}

/// Computes the exact `Layout` of a slice-tailed or `str`-tailed `Self` with
/// `len` tail elements using `Layout::for_value_raw`, after guarding against
/// `isize::MAX` overflow.
pub(crate) fn slice_or_str_layout<T: ToTokens>(elem_type: &T) -> TokenStream {
    slice_or_str_layout_for(elem_type, &quote! { Self })
}

pub(crate) fn slice_or_str_layout_for<T: ToTokens>(elem_type: &T, target_ty: &TokenStream) -> TokenStream {
    quote! {
        let _ = ::core::alloc::Layout::array::<#elem_type>(len)
            .expect("Array exceeds maximum size allowed of isize::MAX");
        let base_ptr = ::core::ptr::slice_from_raw_parts(::core::ptr::null::<#elem_type>(), 0) as *const #target_ty;
        // SAFETY: With 0 tail elements, `#target_ty` has only its statically sized header,
        // whose rounded-up size is guaranteed <= `isize::MAX`.
        let base_layout = unsafe { ::core::alloc::Layout::for_value_raw(base_ptr) };
        let tail_bytes = ::core::alloc::Layout::from_size_align(
            len * ::core::mem::size_of::<#elem_type>(),
            1,
        )
        .expect("Array exceeds maximum size allowed of isize::MAX");
        let _ = base_layout
            .extend(tail_bytes)
            .expect("Struct exceeds maximum size allowed of isize::MAX");
        let dummy_ptr = ::core::ptr::slice_from_raw_parts(::core::ptr::null::<#elem_type>(), len) as *const #target_ty;
        // SAFETY: The checked `extend` above verified that the total size of `#target_ty`
        // with `len` tail elements does not exceed `isize::MAX`.
        let layout = unsafe { ::core::alloc::Layout::for_value_raw(dummy_ptr) };
    }
}

/// Computes the exact `Layout` and vtable for a `dyn Trait`-tailed `Self`,
/// checking against `isize::MAX` overflow before calling `Layout::for_value_raw`.
pub(crate) fn trait_layout_tokens(
    struct_info: &StructInfo,
    trait_info: &TraitObjectInfo,
    trait_generic: &Ident,
    tail_args_tuple_idx: &Index,
) -> TokenStream {
    let full_bounds = &trait_info.full_bounds;
    let raw_pair = raw_trait_ptr_type();
    let overflow_check = trait_layout_overflow_check(&struct_info.header_types, struct_info.explicit_align, trait_generic);

    quote! {
        #raw_pair
        #overflow_check
        let s = args.#tail_args_tuple_idx;
        let trait_object: &(dyn #full_bounds) = &s;
        // SAFETY: `trait_object` is a valid `&dyn Trait` fat pointer; transmuting to a
        // `#[repr(C)]` pair avoids `#[repr(Rust)]` tuple field reordering until
        // `core::ptr::metadata` stabilizes.
        let vtable = unsafe { ::core::mem::transmute::<&(dyn #full_bounds), __DstFactoryRawTraitPtr>(trait_object).vtable };
        // SAFETY: `vtable` is the valid vtable for `#trait_generic` implementing `dyn #full_bounds`.
        let dummy_ptr = unsafe {
            ::core::mem::transmute::<__DstFactoryRawTraitPtr, *const Self>(__DstFactoryRawTraitPtr {
                data: ::core::ptr::null_mut(),
                vtable,
            })
        };
        // SAFETY: The checked `extend` above verified that the combined size of `Self`
        // with concrete tail `#trait_generic` does not exceed `isize::MAX`.
        let layout = unsafe { ::core::alloc::Layout::for_value_raw(dummy_ptr) };
    }
}

/// Checks that the combined layout of all header fields, any explicit `#[repr(align(N))]`,
/// and a concrete `dyn Trait` tail type `G` cannot exceed `isize::MAX` before calling
/// `Layout::for_value_raw`.
fn trait_layout_overflow_check(header_types: &[Type], explicit_align: usize, trait_generic: &Ident) -> TokenStream {
    quote! {
        let __dst_check_layout = ::core::alloc::Layout::from_size_align(0, #explicit_align)
            .expect("Struct exceeds maximum size allowed of isize::MAX");
        #(
            let __dst_check_layout = __dst_check_layout
                .extend(::core::alloc::Layout::new::<#header_types>())
                .expect("Struct exceeds maximum size allowed of isize::MAX")
                .0;
        )*
        let _ = __dst_check_layout
            .extend(::core::alloc::Layout::new::<#trait_generic>())
            .expect("Struct exceeds maximum size allowed of isize::MAX")
            .0
            .pad_to_align();
    }
}

/// Emits a `#[repr(C)]` pair for extracting and reassembling `dyn Trait` wide
/// pointers without relying on `#[repr(Rust)]` tuple field ordering (until
/// `core::ptr::from_raw_parts_mut` stabilizes).
pub(crate) fn raw_trait_ptr_type() -> TokenStream {
    quote! {
        #[repr(C)]
        struct __DstFactoryRawTraitPtr {
            data: *mut u8,
            vtable: *const (),
        }
    }
}

fn drop_initialized_tail_loop(is_packed: bool) -> TokenStream {
    let drop_elem = if is_packed {
        quote! {
            // SAFETY: `self.tail_ptr.add(i)` was initialized by the factory loop;
            // `read_unaligned` handles `#[repr(packed)]` tails.
            let _ = unsafe { self.tail_ptr.add(i).read_unaligned() };
        }
    } else {
        quote! {
            // SAFETY: `self.tail_ptr.add(i)` is properly aligned and initialized.
            unsafe { ::core::ptr::drop_in_place(self.tail_ptr.add(i)); }
        }
    };

    quote! {
        if ::core::mem::needs_drop::<T>() {
            let mut i = 0;
            while i < self.initialized {
                #drop_elem
                i += 1;
            }
        }
    }
}

/// Generates a drop guard for global-allocator (`Arc`/`Rc`) iterator factories.
///
/// Uses a scope guard so the backing allocation is always deallocated even if
/// dropping a tail element panics, and short-circuits the element loop when
/// `!core::mem::needs_drop::<T>()`.
pub(crate) fn guard_type(macro_args: &MacroArgs, is_packed: bool) -> TokenStream {
    let dealloc_path = dealloc_path(macro_args.no_std);
    let drop_loop = drop_initialized_tail_loop(is_packed);

    quote! {
        struct DeallocGuard {
            mem_ptr: *mut u8,
            layout: ::core::alloc::Layout,
        }

        impl Drop for DeallocGuard {
            fn drop(&mut self) {
                if self.layout.size() != 0 {
                    // SAFETY: `self.mem_ptr` was allocated with `self.layout` from the global allocator.
                    unsafe { #dealloc_path(self.mem_ptr, self.layout); }
                }
            }
        }

        struct Guard<T> {
            mem_ptr: *mut u8,
            tail_ptr: *mut T,
            initialized: usize,
            layout: ::core::alloc::Layout,
        }

        impl<T> Drop for Guard<T> {
            fn drop(&mut self) {
                let _dealloc = DeallocGuard {
                    mem_ptr: self.mem_ptr,
                    layout: self.layout,
                };
                #drop_loop
            }
        }
    }
}

/// Generates a drop guard for custom-allocator (`Box<Self, A>`) iterator factories.
pub(crate) fn guard_in_type(is_packed: bool) -> TokenStream {
    let drop_loop = drop_initialized_tail_loop(is_packed);

    quote! {
        struct DeallocGuard<'a, A: ::core::alloc::Allocator> {
            mem_ptr: *mut u8,
            layout: ::core::alloc::Layout,
            alloc: &'a A,
        }

        impl<A: ::core::alloc::Allocator> Drop for DeallocGuard<'_, A> {
            fn drop(&mut self) {
                if self.layout.size() != 0 {
                    // SAFETY: `self.mem_ptr` was allocated from `self.alloc` with `self.layout`.
                    unsafe {
                        ::core::alloc::Allocator::deallocate(
                            self.alloc,
                            ::core::ptr::NonNull::new_unchecked(self.mem_ptr),
                            self.layout,
                        );
                    }
                }
            }
        }

        struct Guard<'a, T, A: ::core::alloc::Allocator> {
            mem_ptr: *mut u8,
            tail_ptr: *mut T,
            initialized: usize,
            layout: ::core::alloc::Layout,
            alloc: &'a A,
        }

        impl<T, A: ::core::alloc::Allocator> Drop for Guard<'_, T, A> {
            fn drop(&mut self) {
                let _dealloc = DeallocGuard {
                    mem_ptr: self.mem_ptr,
                    layout: self.layout,
                    alloc: self.alloc,
                };
                #drop_loop
            }
        }
    }
}

/// Generates the drop guard used by the arena `[T]`-tail iterator factory.
///
/// The backing storage is owned by the arena and cannot be reclaimed, so this
/// guard only drops the tail elements already written when a user iterator
/// panics partway through.
pub(crate) fn arena_iter_guard_type(is_packed: bool) -> TokenStream {
    let drop_loop = drop_initialized_tail_loop(is_packed);

    quote! {
        struct Guard<T> {
            tail_ptr: *mut T,
            initialized: usize,
        }

        impl<T> Drop for Guard<T> {
            fn drop(&mut self) {
                #drop_loop
            }
        }
    }
}

/// Emits `let mem_ptr = ...;` using `core::alloc::Allocator::allocate`, returning
/// a dangling aligned pointer for zero-sized layouts so `Box` never leaks.
pub(crate) fn alloc_in(no_std: bool, alloc_param: &Ident) -> TokenStream {
    let handle_alloc_error = handle_alloc_error_tokens(no_std);

    quote! {
        let mem_ptr = if layout.size() == 0 {
            ::core::ptr::without_provenance_mut::<u8>(layout.align())
        } else {
            match ::core::alloc::Allocator::allocate(&#alloc_param, layout) {
                ::core::result::Result::Ok(ptr) => ptr.cast::<u8>().as_ptr(),
                ::core::result::Result::Err(_) => #handle_alloc_error,
            }
        };
    }
}

/// Emits `let mem_ptr = ...;` using `core::alloc::Allocator::allocate_zeroed`,
/// returning a dangling aligned pointer for zero-sized layouts so `Box` never leaks.
pub(crate) fn alloc_zeroed_in(no_std: bool, alloc_param: &Ident) -> TokenStream {
    let handle_alloc_error = handle_alloc_error_tokens(no_std);

    quote! {
        let mem_ptr = if layout.size() == 0 {
            ::core::ptr::without_provenance_mut::<u8>(layout.align())
        } else {
            match ::core::alloc::Allocator::allocate_zeroed(&#alloc_param, layout) {
                ::core::result::Result::Ok(ptr) => ptr.cast::<u8>().as_ptr(),
                ::core::result::Result::Err(_) => #handle_alloc_error,
            }
        };
    }
}

/// Emits single-allocation `ArcInner<Self>` or `RcInner<Self>` layout, allocation
/// (optionally zeroed), and refcount initialization (`strong = 1`, `weak = 1`).
fn refcount_alloc_and_init(no_std: bool, zeroed: bool, refcount_ty: &TokenStream, layout_ident: &Ident, overflow_msg: &str) -> TokenStream {
    let alloc_path = match (no_std, zeroed) {
        (true, false) => quote! { ::alloc::alloc::alloc },
        (true, true) => quote! { ::alloc::alloc::alloc_zeroed },
        (false, false) => quote! { ::std::alloc::alloc },
        (false, true) => quote! { ::std::alloc::alloc_zeroed },
    };
    let handle_alloc_error = if no_std {
        quote! { panic!("out of memory") }
    } else {
        quote! { ::std::alloc::handle_alloc_error(#layout_ident) }
    };

    quote! {
        let header_layout = ::core::alloc::Layout::array::<#refcount_ty>(2)
            .expect(#overflow_msg);
        let (#layout_ident, data_offset) = header_layout
            .extend(layout)
            .expect("Struct exceeds maximum size allowed of isize::MAX");
        let #layout_ident = #layout_ident.pad_to_align();

        // SAFETY: `#layout_ident` has non-zero size (at least two refcount fields).
        let mem_ptr = unsafe { #alloc_path(#layout_ident) };
        if mem_ptr.is_null() {
            #handle_alloc_error
        }

        // SAFETY: `mem_ptr` is aligned to `#refcount_ty` and has room for two refcounts.
        unsafe {
            mem_ptr.cast::<#refcount_ty>().write(<#refcount_ty>::new(1));
        }
        // SAFETY: `mem_ptr.add(size_of::<#refcount_ty>())` is within `header_layout`.
        unsafe {
            mem_ptr.cast::<#refcount_ty>().add(1).write(<#refcount_ty>::new(1));
        }
        // SAFETY: `data_offset` was computed by `Layout::extend` and lies within the allocation.
        let data_ptr = unsafe { mem_ptr.add(data_offset) };
    }
}

/// Emits single-allocation `ArcInner<Self>` layout, allocation, and refcount initialization.
pub(crate) fn arc_alloc_and_init(no_std: bool, zeroed: bool) -> TokenStream {
    refcount_alloc_and_init(
        no_std,
        zeroed,
        &quote! { ::core::sync::atomic::AtomicUsize },
        &format_ident!("arc_layout"),
        "Arc refcount header layout overflow",
    )
}

/// Emits single-allocation `RcInner<Self>` layout, allocation, and refcount initialization.
pub(crate) fn rc_alloc_and_init(no_std: bool, zeroed: bool) -> TokenStream {
    refcount_alloc_and_init(
        no_std,
        zeroed,
        &quote! { ::core::cell::Cell<usize> },
        &format_ident!("rc_layout"),
        "Rc refcount header layout overflow",
    )
}
