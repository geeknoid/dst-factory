//! Attribute argument parsing for `#[make_dst_factory(...)]`.

use proc_macro2::{Span, TokenStream};
use syn::{
    Ident, Result as SynResult, Token, Visibility,
    parse::{Parse, ParseStream, discouraged::Speculative},
};

#[expect(
    clippy::struct_excessive_bools,
    reason = "macro options are naturally represented as independent feature flags"
)]
pub(crate) struct MacroArgs {
    pub(crate) base_factory_name: Ident,
    pub(crate) base_destructurer_name: Ident,
    /// When `None`, defaults to appending "Iter" to the type's name.
    pub(crate) iterator_name: Option<Ident>,
    pub(crate) visibility: Visibility,
    pub(crate) no_std: bool,
    pub(crate) deserialize: bool,
    pub(crate) clone: bool,
    pub(crate) debug: bool,
    pub(crate) eq: bool,
    pub(crate) ord: bool,
    pub(crate) hash: bool,
    pub(crate) zeroable: bool,
    pub(crate) arena: bool,
    pub(crate) generic_name: Ident,
}

impl Default for MacroArgs {
    fn default() -> Self {
        Self {
            base_factory_name: Ident::new("build", Span::call_site()),
            base_destructurer_name: Ident::new("destructure", Span::call_site()),
            iterator_name: None,
            visibility: Visibility::Inherited,
            no_std: false,
            deserialize: false,
            clone: false,
            debug: false,
            eq: false,
            ord: false,
            hash: false,
            zeroable: false,
            arena: false,
            generic_name: Ident::new("G", Span::call_site()),
        }
    }
}

/// Consume a trailing comma if the input is not empty.
fn consume_trailing_comma(input: ParseStream, after: &str) -> SynResult<()> {
    if !input.is_empty() {
        _ = input
            .parse::<Token![,]>()
            .map_err(|_ignored| input.error(format!("Expected comma after {after}")))?;
    }
    Ok(())
}

/// Parse `= <ident>` after `keyword` has already been consumed, rejecting duplicates.
fn parse_keyword_value(input: ParseStream, keyword: &str, seen: &mut bool, ident: &Ident) -> SynResult<Ident> {
    if *seen {
        return Err(syn::Error::new(ident.span(), format!("`{keyword}` specified more than once")));
    }
    _ = input.parse::<Token![=]>()?;
    let value = input
        .parse::<Ident>()
        .map_err(|_ignored| input.error(format!("Expected identifier after `{keyword}=`")))?;
    *seen = true;
    consume_trailing_comma(input, keyword)?;
    Ok(value)
}

/// The reserved identifiers that name a flag or `keyword = value` option and so
/// cannot be used as a custom factory name.
fn is_reserved_keyword(ident: &Ident) -> bool {
    matches!(
        ident.to_string().as_str(),
        "no_std"
            | "deserialize"
            | "clone"
            | "debug"
            | "eq"
            | "ord"
            | "hash"
            | "zeroable"
            | "arena"
            | "pub"
            | "generic"
            | "destructurer"
            | "iterator"
    )
}

/// Record a boolean flag keyword after it has been consumed, rejecting duplicates.
fn parse_flag(input: ParseStream, keyword: &str, slot: &mut bool, ident: &Ident) -> SynResult<()> {
    if *slot {
        return Err(syn::Error::new(ident.span(), format!("`{keyword}` specified more than once")));
    }
    *slot = true;
    consume_trailing_comma(input, keyword)?;
    Ok(())
}

impl Parse for MacroArgs {
    fn parse(input: ParseStream) -> SynResult<Self> {
        let mut result = Self::default();

        // The optional factory name is positional: when present it must be the
        // first argument. Every other option may appear in any order.
        if input.peek(Ident) {
            let ahead = input.fork();
            let ident = ahead.parse::<Ident>()?;
            if !is_reserved_keyword(&ident) {
                result.base_factory_name = ident;
                input.advance_to(&ahead);
                consume_trailing_comma(input, "factory name")?;
            }
        }

        let mut seen_visibility = false;
        let mut seen_destructurer = false;
        let mut seen_iterator = false;
        let mut seen_generic = false;

        // Remaining arguments are order-independent.
        while !input.is_empty() {
            if input.peek(Token![pub]) {
                if seen_visibility {
                    return Err(input.error("`pub` specified more than once"));
                }
                result.visibility = input.parse().map_err(|_ignored| input.error("Failed to parse visibility"))?;
                seen_visibility = true;
                consume_trailing_comma(input, "visibility")?;
                continue;
            }

            if input.peek(Ident) {
                let ident = input.parse::<Ident>()?;
                match ident.to_string().as_str() {
                    "destructurer" => {
                        result.base_destructurer_name = parse_keyword_value(input, "destructurer", &mut seen_destructurer, &ident)?;
                    }
                    "iterator" => {
                        result.iterator_name = Some(parse_keyword_value(input, "iterator", &mut seen_iterator, &ident)?);
                    }
                    "generic" => {
                        result.generic_name = parse_keyword_value(input, "generic", &mut seen_generic, &ident)?;
                    }
                    "no_std" => parse_flag(input, "no_std", &mut result.no_std, &ident)?,
                    "deserialize" => parse_flag(input, "deserialize", &mut result.deserialize, &ident)?,
                    "clone" => parse_flag(input, "clone", &mut result.clone, &ident)?,
                    "debug" => parse_flag(input, "debug", &mut result.debug, &ident)?,
                    "eq" => parse_flag(input, "eq", &mut result.eq, &ident)?,
                    "ord" => parse_flag(input, "ord", &mut result.ord, &ident)?,
                    "hash" => parse_flag(input, "hash", &mut result.hash, &ident)?,
                    "zeroable" => parse_flag(input, "zeroable", &mut result.zeroable, &ident)?,
                    "arena" => parse_flag(input, "arena", &mut result.arena, &ident)?,
                    _ => return Err(syn::Error::new(ident.span(), "Unexpected input")),
                }
                continue;
            }

            return Err(input.error("Unexpected input"));
        }

        Ok(result)
    }
}

impl MacroArgs {
    pub(crate) fn parse(attr_args: TokenStream) -> SynResult<Self> {
        if attr_args.is_empty() {
            Ok(Self::default())
        } else {
            syn::parse2(attr_args)
        }
    }
}
