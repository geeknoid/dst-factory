//! Struct analysis and metadata extraction for `#[make_dst_factory]`.

use proc_macro2::{Group, TokenStream};
use quote::{ToTokens, format_ident, quote};
use syn::token::Comma;
use syn::{
    Attribute, Data, DataStruct, DeriveInput, Field, Fields, Generics, Ident, Index, LitInt, Type, TypeParamBound, TypePath,
    TypeTraitObject,
    parse::{Parser, Result as SynResult},
    punctuated::Punctuated,
    token::Plus,
};

use crate::macro_args::MacroArgs;

/// Information about a `dyn Trait` tail field, preserving all trait, auto-trait,
/// and lifetime bounds so generated factories never erase lifetimes or `Send`/`Sync`.
pub(crate) struct TraitObjectInfo {
    /// All bounds from the `TypeTraitObject` (plus `+ 'static` when no explicit
    /// lifetime bound is present, matching Rust's struct-field default).
    pub(crate) full_bounds: Punctuated<TypeParamBound, Plus>,
}

/// The kind of trailing unsized field in a DST struct.
pub(crate) enum TailKind {
    Slice(Box<Type>),
    Str,
    TraitObject(TraitObjectInfo),
}

/// Field accessor for either named (`foo`) or tuple (`0`) structs.
pub(crate) enum FieldIdent {
    Named(Ident),
    Unnamed(Index),
}

impl ToTokens for FieldIdent {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        match self {
            Self::Named(ident) => ident.to_tokens(tokens),
            Self::Unnamed(index) => index.to_tokens(tokens),
        }
    }
}

/// Parsed structural information for the target DST struct.
pub(crate) struct StructInfo<'a> {
    pub(crate) struct_name: &'a Ident,
    pub(crate) struct_generics: &'a Generics,
    pub(crate) data_struct: &'a DataStruct,
    pub(crate) header_fields: Box<[&'a Field]>,
    pub(crate) header_field_idents: Box<[FieldIdent]>,
    pub(crate) header_param_idents: Box<[Ident]>,
    pub(crate) header_types: Vec<Type>,
    pub(crate) tail_field: &'a Field,
    pub(crate) tail_field_ident: FieldIdent,
    pub(crate) tail_param_ident: Ident,
    pub(crate) tail_kind: TailKind,
    pub(crate) is_packed: bool,
    pub(crate) explicit_align: usize,
}

impl<'a> StructInfo<'a> {
    pub(crate) fn new(input: &'a DeriveInput) -> SynResult<Self> {
        let Data::Struct(data_struct) = &input.data else {
            return Err(syn::Error::new_spanned(input, "Expected a struct"));
        };

        let (is_packed, explicit_align) = parse_repr_attrs(&input.attrs);

        match &data_struct.fields {
            Fields::Named(named_fields) => Self::process_fields(input, data_struct, &named_fields.named, is_packed, explicit_align),
            Fields::Unnamed(unnamed_fields) => Self::process_fields(input, data_struct, &unnamed_fields.unnamed, is_packed, explicit_align),
            Fields::Unit => Err(syn::Error::new_spanned(input, "Unit structs are not supported")),
        }
    }

    fn process_fields(
        input: &'a DeriveInput,
        data_struct: &'a DataStruct,
        fields: &'a Punctuated<Field, Comma>,
        is_packed: bool,
        explicit_align: usize,
    ) -> SynResult<Self> {
        let Some(tail_field) = fields.last() else {
            return Err(syn::Error::new_spanned(input, "Struct must have at least one field"));
        };

        let header_fields: Vec<_> = fields.iter().take(fields.len() - 1).collect();

        let tail_kind = match &tail_field.ty {
            Type::Path(TypePath { path, .. }) if path.segments.last().is_some_and(|s| s.ident == "str") => TailKind::Str,
            Type::Slice(type_slice) => TailKind::Slice(type_slice.elem.clone()),
            Type::TraitObject(type_trait_object) => TailKind::TraitObject(parse_trait_object(type_trait_object)?),
            _ => {
                return Err(syn::Error::new_spanned(
                    &tail_field.ty,
                    "Last field must be a dynamically sized type like [T], str, or dyn Trait",
                ));
            }
        };

        let header_param_idents: Vec<_> = header_fields
            .iter()
            .enumerate()
            .map(|(i, field)| field.ident.as_ref().map_or_else(|| format_ident!("f{i}"), Clone::clone))
            .collect();

        let header_field_idents: Vec<_> = header_fields
            .iter()
            .enumerate()
            .map(|(i, field)| {
                field
                    .ident
                    .as_ref()
                    .map_or_else(|| FieldIdent::Unnamed(Index::from(i)), |ident| FieldIdent::Named(ident.clone()))
            })
            .collect();

        let header_types: Vec<_> = header_fields.iter().map(|field| field.ty.clone()).collect();

        let tail_param_ident = tail_field
            .ident
            .as_ref()
            .map_or_else(|| format_ident!("f{}", header_fields.len()), Clone::clone);

        let tail_field_ident = tail_field.ident.as_ref().map_or_else(
            || FieldIdent::Unnamed(Index::from(header_fields.len())),
            |ident| FieldIdent::Named(ident.clone()),
        );

        Ok(Self {
            struct_name: &input.ident,
            struct_generics: &input.generics,
            data_struct,
            header_fields: header_fields.into_boxed_slice(),
            header_field_idents: header_field_idents.into_boxed_slice(),
            header_param_idents: header_param_idents.into_boxed_slice(),
            header_types,
            tail_field,
            tail_field_ident,
            tail_param_ident,
            tail_kind,
            is_packed,
            explicit_align,
        })
    }
}

fn parse_trait_object(type_trait_object: &TypeTraitObject) -> SynResult<TraitObjectInfo> {
    for bound in &type_trait_object.bounds {
        if let TypeParamBound::Trait(trait_bound) = bound
            && trait_bound.lifetimes.is_some()
        {
            return Err(syn::Error::new_spanned(
                trait_bound,
                "Higher-rank trait bounds (e.g., `for<'a> dyn Trait<'a>`) are not supported for the tail field.",
            ));
        }
    }

    let has_lifetime = type_trait_object
        .bounds
        .iter()
        .any(|bound| matches!(bound, TypeParamBound::Lifetime(_)));

    let mut full_bounds = type_trait_object.bounds.clone();
    if !has_lifetime {
        full_bounds.push(syn::parse_quote!('static));
    }

    Ok(TraitObjectInfo { full_bounds })
}

/// Extracts `(is_packed, explicit_align)` from any `#[repr(...)]` attributes on the struct.
fn parse_repr_attrs(attrs: &[Attribute]) -> (bool, usize) {
    let mut packed = false;
    let mut explicit_align = 1usize;
    for attr in attrs {
        if !attr.path().is_ident("repr") {
            continue;
        }
        let _ = attr.parse_nested_meta(|meta| {
            if meta.path.is_ident("packed") {
                packed = true;
            } else if meta.path.is_ident("align")
                && let Ok(content) = meta.input.parse::<Group>()
                && let Ok(lits) = Punctuated::<LitInt, Comma>::parse_terminated.parse2(content.stream())
                && let Some(lit) = lits.into_iter().next()
                && let Ok(val) = lit.base10_parse::<usize>()
            {
                explicit_align = explicit_align.max(val);
            }
            Ok(())
        });
    }
    (packed, explicit_align)
}

/// Returns a generic type parameter identifier for `Allocator` that does not
/// collide with any type or const parameter on the struct or with the macro's
/// generic parameter name.
pub(crate) fn allocator_generic_ident(struct_info: &StructInfo, macro_args: &MacroArgs) -> Ident {
    let used = |name: &str| -> bool {
        macro_args.generic_name == name
            // #[gamma::skip(relational.eq_to_ne, tag = "timeout", reason = "inverting match causes infinite fallback loop")]
            || struct_info.struct_generics.type_params().any(|tp| tp.ident == name)
            // #[gamma::skip(relational.eq_to_ne, iter.any_to_all, tag = "timeout", reason = "inverting match causes infinite fallback loop")]
            || struct_info.struct_generics.const_params().any(|cp| cp.ident == name)
    };

    for candidate in ["A", "Alloc", "__Alloc", "__DstFactoryAlloc"] {
        if !used(candidate) {
            return format_ident!("{candidate}");
        }
    }

    let mut idx = 0usize;
    loop {
        let candidate = format!("__DstFactoryAlloc{idx}");
        // #[gamma::skip(cond.always_false, tag = "timeout", reason = "never breaking out of fallback loop causes infinite loop")]
        if !used(&candidate) {
            return format_ident!("{candidate}");
        }
        // #[gamma::skip(literal.int_decrement, stmt.delete_assign, tag = "timeout", reason = "failing to advance index causes infinite loop")]
        idx += 1;
    }
}

/// Returns a function parameter identifier for the allocator argument that does
/// not collide with any struct field parameter name.
pub(crate) fn allocator_param_ident(struct_info: &StructInfo) -> Ident {
    unique_param_ident(struct_info, &["alloc", "allocator", "__alloc"], "__alloc")
}

/// Returns a function parameter identifier for the arena argument that does not
/// collide with any struct field parameter name.
pub(crate) fn arena_param_ident(struct_info: &StructInfo) -> Ident {
    unique_param_ident(struct_info, &["arena", "__arena"], "__arena")
}

fn unique_param_ident(struct_info: &StructInfo, candidates: &[&str], fallback_prefix: &str) -> Ident {
    // #[gamma::skip(relational.eq_to_ne, bool_expr.negate, iter.any_to_all, tag = "timeout", reason = "inverting match causes infinite fallback loop")]
    let used =
        |name: &str| -> bool { struct_info.tail_param_ident == name || struct_info.header_param_idents.iter().any(|ident| ident == name) };

    for candidate in candidates {
        if !used(candidate) {
            return format_ident!("{candidate}");
        }
    }

    let mut idx = 0usize;
    loop {
        let candidate = format!("{fallback_prefix}{idx}");
        // #[gamma::skip(cond.always_false, tag = "timeout", reason = "never breaking out of fallback loop causes infinite loop")]
        if !used(&candidate) {
            return format_ident!("{candidate}");
        }
        // #[gamma::skip(literal.int_decrement, stmt.delete_assign, tag = "timeout", reason = "failing to advance index causes infinite loop")]
        idx += 1;
    }
}

pub(crate) fn header_params(struct_info: &StructInfo) -> Vec<TokenStream> {
    struct_info
        .header_fields
        .iter()
        .enumerate()
        .map(|(i, field)| {
            let param_ident = &struct_info.header_param_idents[i];
            let field_ty = &field.ty;
            quote! { #param_ident: #field_ty }
        })
        .collect()
}

pub(crate) fn header_field_writes(struct_info: &StructInfo) -> Vec<TokenStream> {
    struct_info
        .header_field_idents
        .iter()
        .enumerate()
        .map(|(i, field_ident)| {
            let tuple_idx = Index::from(i);
            if struct_info.is_packed {
                quote! {
                    // SAFETY: `fat_ptr` points to a valid allocation for `Self`; `write_unaligned`
                    // handles under-aligned fields in `#[repr(packed)]` structs.
                    unsafe { ::core::ptr::write_unaligned(&raw mut ((*fat_ptr).#field_ident), args.#tuple_idx); }
                }
            } else {
                quote! {
                    // SAFETY: `fat_ptr` points to a properly aligned allocation for `Self`.
                    unsafe { ::core::ptr::write(&raw mut ((*fat_ptr).#field_ident), args.#tuple_idx); }
                }
            }
        })
        .collect()
}

pub(crate) fn args_tuple_assignment(struct_info: &StructInfo) -> TokenStream {
    let header_param_idents = &struct_info.header_param_idents;
    let tail_param = &struct_info.tail_param_ident;

    quote! {
        let args = ( #( #header_param_idents, )* #tail_param, );
    }
}
