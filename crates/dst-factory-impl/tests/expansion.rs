//! Direct expansion tests for `dst_factory_impl::make_dst_factory`.

use dst_factory_impl::make_dst_factory;
use proc_macro2::TokenStream;
use quote::quote;

fn expand_str(attr: TokenStream, item: TokenStream) -> String {
    make_dst_factory(attr, item).to_string()
}

fn assert_contains_all(output: &str, needles: &[&str]) {
    for needle in needles {
        assert!(
            output.contains(needle),
            "expected output to contain `{needle}`\n--- output ---\n{output}"
        );
    }
}

fn assert_contains_none(output: &str, needles: &[&str]) {
    for needle in needles {
        assert!(
            !output.contains(needle),
            "expected output NOT to contain `{needle}`\n--- output ---\n{output}"
        );
    }
}

fn fn_section<'a>(output: &'a str, signature_prefix: &str) -> &'a str {
    assert!(
        output.contains(signature_prefix),
        "expected output to contain `{signature_prefix}`\n--- output ---\n{output}"
    );
    let rest = output.split(signature_prefix).nth(1).expect("prefix verified above");
    rest.split("pub fn ").next().unwrap_or(rest)
}

#[test]
fn slice_tail_all_flags_std() {
    let out = expand_str(
        quote! { pub, clone, debug, eq, ord, hash, zeroable, deserialize, arena },
        quote! {
            pub struct Packet {
                pub id: u32,
                pub payload: [u8],
            }
        },
    );

    assert_contains_all(
        &out,
        &[
            "pub fn into_arc",
            "pub fn into_rc",
            "pub fn build <",
            "pub fn build_in <",
            "pub fn build_from_slice",
            "pub fn build_from_slice_in",
            "pub fn build_zeroed",
            "pub fn build_zeroed_in",
            "pub fn build_arc",
            "pub fn build_arc_from_slice",
            "pub fn build_arc_zeroed",
            "pub fn build_rc",
            "pub fn build_rc_from_slice",
            "pub fn build_rc_zeroed",
            "pub fn build_arena_arc <",
            "pub fn build_arena_arc_from_slice",
            "pub fn build_arena_box <",
            "pub fn build_arena_box_from_slice",
            "pub fn build_arena_rc <",
            "pub fn build_arena_rc_from_slice",
            "pub fn destructure",
            "pub struct PacketIter < A : :: core :: alloc :: Allocator = :: std :: alloc :: Global >",
            "-> (u32 , PacketIter < A >)",
            "unsafe impl < A : :: core :: alloc :: Allocator > :: core :: marker :: Send for PacketIter < A > where u8 : :: core :: marker :: Send , A : :: core :: marker :: Send",
            "unsafe impl < A : :: core :: alloc :: Allocator > :: core :: marker :: Sync for PacketIter < A > where u8 : :: core :: marker :: Sync , A : :: core :: marker :: Sync",
            "impl :: core :: fmt :: Debug for Packet where u32 : :: core :: fmt :: Debug , u8 : :: core :: fmt :: Debug",
            "impl :: core :: cmp :: PartialEq for Packet where u32 : :: core :: cmp :: PartialEq , u8 : :: core :: cmp :: PartialEq",
            "impl :: core :: cmp :: Eq for Packet",
            "impl :: core :: cmp :: PartialOrd for Packet",
            "impl :: core :: cmp :: Ord for Packet",
            "impl :: core :: hash :: Hash for Packet",
            "impl < A : :: core :: alloc :: Allocator + :: core :: clone :: Clone > :: core :: clone :: Clone for :: std :: boxed :: Box < Packet , A > where u32 : :: core :: clone :: Clone , u8 : :: core :: clone :: Clone",
            "let __cloned_hdr_0 = self . id . clone () ;",
            "unsafe impl :: multitude :: dst :: Pointee for Packet",
            "type Metadata = :: core :: primitive :: usize",
            "pub fn deserialize_arc",
            "pub fn deserialize_rc",
            "impl < 'de > :: serde :: Deserialize < 'de > for :: std :: boxed :: Box < Packet > {",
            "where __DstFactoryD : :: serde :: Deserializer < 'de > , {",
            "Packet :: build (intermediate . id , intermediate . payload)",
            "__PacketIntermediate as :: serde :: Deserialize",
            "struct __PacketIntermediate {",
            ":: std :: vec :: Vec < u8 >",
            ":: std :: sync :: Arc",
            ":: std :: rc :: Rc",
            ":: std :: alloc :: handle_alloc_error (layout)",
            ":: std :: alloc :: handle_alloc_error (arc_layout)",
            ":: std :: alloc :: dealloc",
            ":: std :: alloc :: alloc (arc_layout)",
            ":: std :: alloc :: alloc_zeroed (arc_layout)",
            ":: std :: alloc :: alloc (rc_layout)",
            ":: std :: alloc :: alloc_zeroed (rc_layout)",
            "Arc refcount header layout overflow",
            "Rc refcount header layout overflow",
            "Creates an instance of `Box<Packet>` from a slice.",
            "Creates an instance of `Arc<Packet>` from a slice.",
            "Creates an instance of `Rc<Packet>` from a slice.",
            "multitude::Arc<Packet>",
            "multitude::Box<Packet>",
            "multitude::Rc<Packet>",
            "u8 : :: core :: marker :: Copy , Self : :: core :: marker :: Send + :: core :: marker :: Sync",
            "u8 : :: bytemuck :: Zeroable",
            "debug_struct",
            ":: core :: ptr :: write (& raw mut ((* fat_ptr) . id) , args . 0)",
            ":: core :: ptr :: drop_in_place",
            ":: core :: ptr :: copy_nonoverlapping (s . as_ptr () , tail_ptr , len)",
            "alloc_dst_arc",
            "alloc_dst_box",
            "alloc_dst_rc",
        ],
    );
    assert_contains_none(
        &out,
        &[
            "write_unaligned",
            "read_unaligned",
            ":: alloc :: boxed :: Box",
            "# [serde (borrow)]",
            ", ,",
            "build_arc_in",
            "build_rc_in",
            "build_arc_from_slice_in",
            "build_rc_from_slice_in",
            "build_arc_zeroed_in",
            "build_rc_zeroed_in",
        ],
    );
    assert_slice_tail_ordering_and_bounds(&out);
}

fn between<'a>(output: &'a str, start: &str, end: &str) -> &'a str {
    let rest = output.split(start).nth(1).expect("start delimiter present");
    rest.split(end).next().expect("end delimiter present")
}

fn assert_ordered(output: &str, first: &str, second: &str) {
    let first_pos = output.find(first).expect("first needle present");
    let second_pos = output.find(second).expect("second needle present");
    assert!(first_pos < second_pos, "expected `{first}` before `{second}`");
}

fn assert_slice_tail_ordering_and_bounds(out: &str) {
    // Verify deterministic generation order of factory groups.
    assert_ordered(out, "pub fn into_arc", "pub fn into_rc");
    assert_ordered(out, "pub fn build <", "pub fn build_arc <");
    assert_ordered(out, "pub fn build_arc <", "pub fn build_rc <");
    assert_ordered(out, "pub fn build_arena_arc <", "pub fn build_arena_box <");
    assert_ordered(out, "pub fn build_arena_box <", "pub fn build_arena_rc <");

    // Verify non-packed slice copy uses typed `copy_nonoverlapping` (not byte cast).
    let std_slice_fn = fn_section(out, "pub fn build_from_slice (");
    assert!(std_slice_fn.contains(":: core :: ptr :: copy_nonoverlapping (s . as_ptr () , tail_ptr , len)"));
    assert!(!std_slice_fn.contains("s . as_ptr () . cast :: < u8 > ()"));

    let arena_box_slice_fn = fn_section(out, "pub fn build_arena_box_from_slice");
    assert!(arena_box_slice_fn.contains(":: core :: ptr :: copy_nonoverlapping (s . as_ptr () , tail_ptr , len)"));
    assert!(!arena_box_slice_fn.contains("s . as_ptr () . cast :: < u8 > ()"));
    assert!(!arena_box_slice_fn.contains("Send + :: core :: marker :: Sync"));

    // Verify Send + Sync bounds on arena factories: required for Arc, omitted for Box and Rc.
    assert!(fn_section(out, "pub fn build_arena_arc <").contains("Self : :: core :: marker :: Send + :: core :: marker :: Sync"));
    assert!(!fn_section(out, "pub fn build_arena_box <").contains("Send + :: core :: marker :: Sync"));
    assert!(!fn_section(out, "pub fn build_arena_rc <").contains("Send + :: core :: marker :: Sync"));
    assert!(!fn_section(out, "pub fn build_arena_rc_from_slice").contains("Send + :: core :: marker :: Sync"));
}

#[test]
fn slice_tail_no_std_and_packed() {
    let out = expand_str(
        quote! { no_std, zeroable, clone, deserialize, arena },
        quote! {
            #[repr(C, packed(1))]
            struct PackedSlice {
                tag: u8,
                items: [u64],
            }
        },
    );

    assert_contains_all(
        &out,
        &[
            ":: alloc :: boxed :: Box",
            ":: alloc :: sync :: Arc",
            ":: alloc :: rc :: Rc",
            ":: alloc :: alloc :: Global",
            ":: alloc :: alloc :: dealloc",
            ":: alloc :: alloc :: alloc",
            ":: alloc :: alloc :: alloc_zeroed",
            ":: alloc :: vec :: Vec < u64 >",
            "panic ! (\"out of memory\")",
            "write_unaligned",
            "read_unaligned",
            ":: core :: ptr :: write_unaligned (& raw mut ((* fat_ptr) . tag) , args . 0)",
            "(& raw mut (* this) . tag) . read_unaligned ()",
            "s . as_ptr () . cast :: < u8 > ()",
            "size_of :: < u64 > ()",
        ],
    );
    assert_contains_none(&out, &[":: std ::", "handle_alloc_error", ":: core :: ptr :: drop_in_place"]);

    // Verify packed unaligned writes/reads in every specific codegen path.
    assert!(between(&out, "fn build_from_slice (", "fn build_from_slice_in").contains("s . as_ptr () . cast :: < u8 > ()"));
    assert!(between(&out, "fn build_arena_box_from_slice", "fn build_arena_rc").contains("s . as_ptr () . cast :: < u8 > ()"));
    assert!(
        between(&out, "fn build_in <", "fn build_from_slice")
            .contains(":: core :: ptr :: write_unaligned (tail_ptr . add (guard . initialized) , element)")
    );
    assert!(
        between(&out, "fn build_arena_box <", "fn build_arena_box_from_slice")
            .contains(":: core :: ptr :: write_unaligned (tail_ptr . add (guard . initialized) , element)")
    );
    assert!(between(&out, "Iterator for PackedSliceIter", "ExactSizeIterator").contains("read_unaligned ()"));

    let clone_fn = out.split("fn clone (& self) -> Self").nth(1).expect("clone fn present");
    assert!(clone_fn.contains(":: core :: ptr :: write_unaligned (& raw mut (* fat_ptr) . tag , __cloned_hdr_0)"));
    assert!(clone_fn.contains(":: core :: ptr :: write_unaligned (tail_ptr . add (guard . initialized) , elem . clone ())"));
}

#[test]
fn custom_names_and_tuple_struct() {
    let out = expand_str(
        quote! { make, destructurer = unpack, iterator = CustomIter, generic = Elem, debug, deserialize },
        quote! {
            struct TupleDst(u16, [u32]);
        },
    );

    assert_contains_all(
        &out,
        &[
            "fn make < Elem >",
            "fn make_in < Elem",
            "fn make_from_slice",
            "fn make_arc",
            "fn make_rc",
            "fn unpack",
            "struct CustomIter",
            "debug_tuple (:: core :: stringify ! (TupleDst))",
            "f0 : u16",
            "f1 :",
            "intermediate . 0",
            "intermediate . 1",
        ],
    );
    assert_contains_none(&out, &["TupleDstIter", "zeroed", "arena"]);

    // Verify tuple structs preserve `#[repr(packed)]` and `#[repr(align(N))]`
    // even when non-repr attributes appear before `#[repr(...)]`.
    let packed_tuple = expand_str(
        quote! {},
        quote! {
            #[repr(C, packed)]
            struct PackedTuple(u8, [u64]);
        },
    );
    assert_contains_all(&packed_tuple, &["write_unaligned (& raw mut ((* fat_ptr) . 0) , args . 0)"]);

    let aligned_tuple = expand_str(
        quote! {},
        quote! {
            #[allow(dead_code)]
            #[repr(C, align(64,))]
            struct AlignedTuple(u8, dyn MyTrait);
        },
    );
    assert_contains_all(&aligned_tuple, &["Layout :: from_size_align (0 , 64usize)"]);

    // Verify raw identifier factory names preserve `r#` on bare Box factories
    // while forming valid suffixed identifiers for `_in`, `_arc`, and `_rc`.
    let raw_slice = expand_str(quote! { r#type }, quote! { struct RawSlice { data: [u8] } });
    assert_contains_all(
        &raw_slice,
        &["fn r#type <", "fn type_in <", "fn type_arc <", "fn type_rc <", "fn type_from_slice"],
    );

    let raw_str = expand_str(quote! { r#type }, quote! { struct RawStr { text: str } });
    assert_contains_all(&raw_str, &["fn r#type (", "fn type_in <", "fn type_arc (", "fn type_rc ("]);

    let raw_trait = expand_str(quote! { r#type }, quote! { struct RawTrait { inner: dyn MyTrait } });
    assert_contains_all(&raw_trait, &["fn r#type <", "fn type_in <", "fn type_arc <", "fn type_rc <"]);
}

#[test]
fn str_tail_std_and_no_std_and_qualified() {
    let std_out = expand_str(
        quote! { pub, clone, debug, eq, ord, hash, deserialize, arena },
        quote! {
            pub struct Label {
                pub id: u32,
                pub text: ::core::primitive::str,
            }
        },
    );
    assert_contains_all(
        &std_out,
        &[
            "pub fn build (",
            "pub fn build_in <",
            "pub fn build_arc (",
            "pub fn build_rc (",
            "pub fn build_arena_arc (",
            "pub fn build_arena_box (",
            "pub fn build_arena_rc (",
            "struct __LabelIntermediate < '__borrow > {",
            "__LabelIntermediate < 'de > as :: serde :: Deserialize",
            ":: std :: borrow :: Cow < '__borrow , str >",
            "# [serde (borrow)]",
            "& intermediate . text",
            "TypeId :: of :: < :: core :: primitive :: str > ()",
        ],
    );
    assert_contains_none(&std_out, &["build_arc_in", "build_rc_in"]);
    assert!(
        fn_section(&std_out, "pub fn build_arena_arc (").contains("where Self : :: core :: marker :: Send + :: core :: marker :: Sync")
    );
    assert!(!fn_section(&std_out, "pub fn build_arena_box (").contains("Send + :: core :: marker :: Sync"));
    assert!(!fn_section(&std_out, "pub fn build_arena_rc (").contains("Send + :: core :: marker :: Sync"));

    let no_std_out = expand_str(
        quote! { no_std, debug, deserialize },
        quote! {
            struct NoStdStr {
                text: str,
            }
        },
    );
    assert_contains_all(
        &no_std_out,
        &[
            "impl :: core :: fmt :: Debug for NoStdStr {",
            ":: alloc :: borrow :: Cow < '__borrow , str >",
            ":: alloc :: boxed :: Box",
            ":: alloc :: sync :: Arc",
            ":: alloc :: rc :: Rc",
        ],
    );
    assert_contains_none(&no_std_out, &[":: std ::", "build_arena_"]);
}

#[test]
fn trait_object_tail_implicit_and_explicit_bounds_and_arena() {
    let implicit = expand_str(
        quote! { pub, debug, eq, ord, hash, arena },
        quote! {
            #[repr(C, align(64))]
            pub struct StaticObj {
                pub id: u8,
                pub inner: dyn MyTrait + Send + Sync,
            }
        },
    );
    assert_contains_all(
        &implicit,
        &[
            "pub fn build <",
            "pub fn build_in <",
            "pub fn build_arc <",
            "pub fn build_rc <",
            "G : MyTrait + Send + Sync + 'static + :: core :: marker :: Sized",
            "DynMetadata < dyn MyTrait + Send + Sync + 'static >",
            "__DstFactoryRawTraitPtr",
            "Layout :: from_size_align (0 , 64usize)",
            "Layout :: for_value_raw (dummy_ptr)",
            "dyn MyTrait + Send + Sync : :: core :: fmt :: Debug",
            "dyn MyTrait + Send + Sync : :: core :: cmp :: PartialEq",
            "dyn MyTrait + Send + Sync : :: core :: cmp :: Eq",
            "dyn MyTrait + Send + Sync : :: core :: cmp :: PartialOrd",
            "dyn MyTrait + Send + Sync : :: core :: cmp :: Ord",
            "dyn MyTrait + Send + Sync : :: core :: hash :: Hash",
            "Self : :: core :: marker :: Send + :: core :: marker :: Sync",
            ":: core :: ptr :: write (tail_ptr , s)",
        ],
    );
    assert_contains_none(&implicit, &["write_unaligned", "build_arc_in", "build_rc_in"]);

    let plain = expand_str(
        quote! {},
        quote! {
            #[custom(packed, align(64))]
            struct PlainObj {
                inner: dyn MyTrait,
            }
        },
    );
    assert_contains_all(&plain, &["Layout :: from_size_align (0 , 1usize)"]);
    assert_contains_none(&plain, &["build_arena_", "write_unaligned"]);

    let explicit = expand_str(
        quote! { arena },
        quote! {
            #[repr(packed)]
            struct BorrowedObj<'a> {
                inner: dyn MyTrait + 'a,
            }
        },
    );
    assert_contains_all(
        &explicit,
        &["G : MyTrait + 'a + :: core :: marker :: Sized", "write_unaligned (tail_ptr , s)"],
    );
    assert_contains_none(&explicit, &["+ 'static", ":: core :: ptr :: write (tail_ptr , s)"]);
}

#[test]
fn allocator_generic_and_param_collision_avoidance() {
    let out = expand_str(
        quote! { generic = A },
        quote! {
            struct Collide<Alloc, __Alloc, __DstFactoryAlloc, __DstFactoryAlloc0> {
                alloc: Alloc,
                allocator: __Alloc,
                __alloc: __DstFactoryAlloc,
                __alloc0: __DstFactoryAlloc0,
                data: [u8],
            }
        },
    );
    assert_contains_all(
        &out,
        &[
            "__DstFactoryAlloc1 : :: core :: alloc :: Allocator",
            "__alloc1 : __DstFactoryAlloc1",
        ],
    );

    let collide_zero = expand_str(
        quote! { generic = A },
        quote! {
            struct Collide0<Alloc, __Alloc, __DstFactoryAlloc> {
                alloc: Alloc,
                allocator: __Alloc,
                __alloc: __DstFactoryAlloc,
                data: [u8],
            }
        },
    );
    assert_contains_all(
        &collide_zero,
        &[
            "__DstFactoryAlloc0 : :: core :: alloc :: Allocator",
            "__alloc0 : __DstFactoryAlloc0",
        ],
    );

    let const_and_arena = expand_str(
        quote! { arena },
        quote! {
            struct ConstAndArena<const A: usize> {
                arena: [u8; A],
                __arena: u8,
                text: str,
            }
        },
    );
    assert_contains_all(
        &const_and_arena,
        &["Alloc : :: core :: alloc :: Allocator", "__arena0 : & :: multitude :: Arena"],
    );

    let tail_collision = expand_str(
        quote! {},
        quote! {
            struct TailAlloc {
                alloc: [u8],
            }
        },
    );
    assert_contains_all(&tail_collision, &["allocator : A"]);
}

#[test]
fn generics_lifetimes_const_and_where_clause_in_serde() {
    let out = expand_str(
        quote! { pub, deserialize },
        quote! {
            #[serde(rename_all = "camelCase")]
            #[allow(dead_code)]
            pub struct GenericBox<'a, T, const N: usize>
            where
                T: Default,
            {
                pub tag: &'a str,
                pub fixed: [u8; N],
                pub items: [T],
            }
        },
    );
    assert_contains_all(
        &out,
        &[
            "T : Default",
            "T : :: serde :: Deserialize < 'de >",
            "'de : 'a",
            "impl < 'a , T , const N : usize , A : :: core :: alloc :: Allocator > :: core :: ops :: Drop for GenericBoxIter < 'a , T , N , A > where T : Default",
            "where T : Default , T : :: serde :: Deserialize < 'de > , 'de : 'a {",
            "where __DstFactoryD : :: serde :: Deserializer < 'de > , T : Default , T : :: serde :: Deserialize < 'de > , 'de : 'a ,",
            "__GenericBoxIntermediate < 'a , T , N >",
        ],
    );
    let shadow_part = out.split("const _ : () =").nth(1).expect("const block");
    assert!(shadow_part.contains("# [serde (rename_all = \"camelCase\")]"));
    assert!(!shadow_part.contains("allow (dead_code)"));
}

fn assert_compile_errors(cases: &[(TokenStream, TokenStream, &str)]) {
    for (attr, item, expected_msg) in cases {
        let out = expand_str(attr.clone(), item.clone());
        assert!(
            out.contains("compile_error") && out.contains(expected_msg),
            "expected compile_error containing `{expected_msg}`, got:\n{out}"
        );
    }
}

#[test]
fn error_paths_struct_validation() {
    assert_compile_errors(&[
        (quote! {}, quote! { enum NotAStruct { A } }, "Expected a struct"),
        (quote! {}, quote! { struct Unit; }, "Unit structs are not supported"),
        (quote! {}, quote! { struct Empty {} }, "Struct must have at least one field"),
        (
            quote! {},
            quote! { struct SizedTail { a: u32 } },
            "Last field must be a dynamically sized type",
        ),
        (
            quote! { zeroable },
            quote! { struct ZStr { s: str } },
            "zeroable is only supported for DSTs with slice ([T]) tails",
        ),
        (
            quote! { clone },
            quote! { struct CloneTrait { t: dyn Foo } },
            "clone is not supported for DSTs with trait object tails",
        ),
        (
            quote! { deserialize },
            quote! { struct DeTrait { t: dyn Foo } },
            "deserialize is not supported for DSTs with trait object tails",
        ),
        (
            quote! {},
            quote! { struct Hrtb { t: dyn for<'a> Foo<'a> } },
            "Higher-rank trait bounds",
        ),
        (
            quote! {},
            quote! { struct LifetimeOnly { t: dyn 'static } },
            "at least one trait is required for an object type",
        ),
    ]);
}

#[test]
fn error_paths_macro_args() {
    assert_compile_errors(&[
        (
            quote! { pub(in 123) },
            quote! { struct BadVis { s: [u8] } },
            "Failed to parse visibility",
        ),
        (
            quote! { clone, clone },
            quote! { struct Dup { s: [u8] } },
            "`clone` specified more than once",
        ),
        (
            quote! { no_std, no_std },
            quote! { struct Dup { s: [u8] } },
            "`no_std` specified more than once",
        ),
        (
            quote! { deserialize, deserialize },
            quote! { struct Dup { s: [u8] } },
            "`deserialize` specified more than once",
        ),
        (
            quote! { debug, debug },
            quote! { struct Dup { s: [u8] } },
            "`debug` specified more than once",
        ),
        (
            quote! { eq, eq },
            quote! { struct Dup { s: [u8] } },
            "`eq` specified more than once",
        ),
        (
            quote! { ord, ord },
            quote! { struct Dup { s: [u8] } },
            "`ord` specified more than once",
        ),
        (
            quote! { hash, hash },
            quote! { struct Dup { s: [u8] } },
            "`hash` specified more than once",
        ),
        (
            quote! { zeroable, zeroable },
            quote! { struct Dup { s: [u8] } },
            "`zeroable` specified more than once",
        ),
        (
            quote! { pub, pub },
            quote! { struct Dup { s: [u8] } },
            "`pub` specified more than once",
        ),
        (
            quote! { destructurer = a, destructurer = b },
            quote! { struct Dup { s: [u8] } },
            "`destructurer` specified more than once",
        ),
        (
            quote! { iterator = a, iterator = b },
            quote! { struct Dup { s: [u8] } },
            "`iterator` specified more than once",
        ),
        (
            quote! { generic = A, generic = B },
            quote! { struct Dup { s: [u8] } },
            "`generic` specified more than once",
        ),
    ]);
}

#[test]
fn error_paths_macro_arg_syntax() {
    assert_compile_errors(&[
        (
            quote! { my_build clone },
            quote! { struct Bad { s: [u8] } },
            "Expected comma after factory name",
        ),
        (
            quote! { pub clone },
            quote! { struct Bad { s: [u8] } },
            "Expected comma after visibility",
        ),
        (
            quote! { generic = T clone },
            quote! { struct Bad { s: [u8] } },
            "Expected comma after generic",
        ),
        (
            quote! { generic = 123 },
            quote! { struct Bad { s: [u8] } },
            "Expected identifier after `generic=`",
        ),
        (
            quote! { destructurer = 123 },
            quote! { struct Bad { s: [u8] } },
            "Expected identifier after `destructurer=`",
        ),
        (
            quote! { iterator = 123 },
            quote! { struct Bad { s: [u8] } },
            "Expected identifier after `iterator=`",
        ),
        (quote! { generic 123 }, quote! { struct Bad { s: [u8] } }, "expected `=`"),
        (
            quote! { arena clone },
            quote! { struct Bad { s: [u8] } },
            "Expected comma after arena",
        ),
        (quote! { pub, bogus }, quote! { struct Bad { s: [u8] } }, "Unexpected input"),
        (quote! { 123 }, quote! { struct Bad { s: [u8] } }, "Unexpected input"),
    ]);
}
