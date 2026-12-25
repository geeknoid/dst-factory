use core::fmt::Debug;
use core::ptr::read_unaligned;
use dst_factory::make_dst_factory;

fn hash_value<T: core::hash::Hash + ?Sized>(value: &T) -> u64 {
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    core::hash::Hash::hash(value, &mut hasher);
    core::hash::Hasher::finish(&hasher)
}

#[make_dst_factory(basic_str_builder)]
struct BasicStrStruct {
    id: usize,
    text_data: str,
}

#[test]
fn basic_str_usage() {
    for i in 0..64 {
        let s = ".".repeat(i);

        let instance: Box<BasicStrStruct> = BasicStrStruct::basic_str_builder(i, s.as_str());

        assert_eq!(instance.id, i);
        assert_eq!(&instance.text_data, s.as_str());
    }
}

#[make_dst_factory]
struct BasicTupleStruct(usize, str);

#[test]
fn basic_tuple_usage() {
    for i in 0..64 {
        let s = ".".repeat(i);

        let instance: Box<BasicTupleStruct> = BasicTupleStruct::build(i, s.as_str());

        assert_eq!(instance.0, i);
        assert_eq!(&instance.1, s.as_str());
    }
}

#[make_dst_factory]
struct LongFormStrStruct {
    id: usize,
    text_data: str,
}

#[test]
fn long_form_str_usage() {
    for i in 0..64 {
        let s = ".".repeat(i);

        let instance: Box<LongFormStrStruct> = LongFormStrStruct::build(i, s.as_str());

        assert_eq!(instance.id, i);
        assert_eq!(&instance.text_data, s.as_str());
    }
}

mod qualified_str_test {
    #![expect(unused_qualifications, reason = "testing fully-qualified str path")]

    use dst_factory::make_dst_factory;

    #[make_dst_factory]
    struct QualifiedStrStruct {
        id: usize,
        text_data: core::primitive::str,
    }

    #[test]
    fn qualified_str_usage() {
        let instance: Box<QualifiedStrStruct> = QualifiedStrStruct::build(42, "qualified");
        assert_eq!(instance.id, 42);
        assert_eq!(&instance.text_data, "qualified");
    }
}

#[make_dst_factory(basic_slice_builder, destructurer = basic_slice_destructure, iterator = IterForBasicSlice, generic = M)]
struct BasicSliceStruct<T> {
    id: usize,
    elements: [T],
}

#[test]
fn basic_slice_usage() {
    for i in 0..64 {
        let v = vec!['*'; i];

        let instance: Box<BasicSliceStruct<char>> = BasicSliceStruct::basic_slice_builder_from_slice(i, v.as_slice());

        assert_eq!(instance.id, i);
        assert_eq!(&instance.elements, v.as_slice());

        let (id, elements_iter): (usize, IterForBasicSlice<char>) = BasicSliceStruct::basic_slice_destructure(instance);
        assert_eq!(id, i);
        assert!(elements_iter.eq(v));
    }
}

#[make_dst_factory(create_publicly, pub)]
struct PublicBuilderStruct {
    code: u16,
    message: str,
}

#[test]
fn public_builder() {
    let instance: Box<PublicBuilderStruct> = PublicBuilderStruct::create_publicly(404, "Not Found");
    assert_eq!(instance.code, 404);
    assert_eq!(&instance.message, "Not Found");
}

#[make_dst_factory(create_for_crate, pub(crate))]
struct CrateBuilderStruct {
    level: u8,
    description: str,
}

#[test]
fn crate_builder() {
    let instance: Box<CrateBuilderStruct> = CrateBuilderStruct::create_for_crate(3, "Admin Level");
    assert_eq!(instance.level, 3);
    assert_eq!(&instance.description, "Admin Level");
}

#[make_dst_factory]
struct DefaultBuilderNameStruct {
    value: i64,
    name_tag: str,
}

#[test]
fn default_builder_name() {
    let instance: Box<DefaultBuilderNameStruct> = DefaultBuilderNameStruct::build(1_234_567_890, "default_tag");
    assert_eq!(instance.value, 1_234_567_890);
    assert_eq!(&instance.name_tag, "default_tag");
}

#[make_dst_factory(build_only_str)]
struct OnlyStrField {
    content: str,
}

#[test]
fn only_str_dst_field() {
    let instance: Box<OnlyStrField> = OnlyStrField::build_only_str("This is the only content.");
    assert_eq!(&instance.content, "This is the only content.");
}

#[make_dst_factory(build_only_slice)]
struct OnlySliceField<T: Clone> {
    items_data: [T],
}

#[test]
fn only_slice_dst_field() {
    let char_data: &[char] = &['x', 'y', 'z'];
    let instance: Box<OnlySliceField<char>> = OnlySliceField::build_only_slice_from_slice(char_data);
    assert_eq!(&instance.items_data, char_data);
    // notice that this is not a tuple in this case when the slice is the only field
    let items_iter: OnlySliceFieldIter<char> = OnlySliceField::destructure(instance);
    assert!(items_iter.eq(char_data.iter().copied()));
}

#[make_dst_factory]
struct OnlyTraitField {
    producer: dyn NumberProducer,
}

#[test]
fn only_trait_dst_field() {
    let instance: Box<OnlyTraitField> = OnlyTraitField::build(TenProducer {});
    assert_eq!(instance.producer.get_number(), 10);
}

#[make_dst_factory(build_generic_lifetime_str)]
struct GenericLifetimeStrStruct<'a, K: Default> {
    key_ref: &'a K,
    id: usize,
    payload: str,
}

#[test]
fn generic_lifetime_str_dst() {
    let my_key = String::from("key_data");
    let default_key: String = String::default();
    let instance: Box<GenericLifetimeStrStruct<String>> =
        GenericLifetimeStrStruct::build_generic_lifetime_str(&my_key, 77, "dynamic payload part");
    assert_eq!(*instance.key_ref, "key_data");
    assert_eq!(instance.id, 77);
    assert_eq!(&instance.payload, "dynamic payload part");

    let instance2: Box<GenericLifetimeStrStruct<String>> =
        GenericLifetimeStrStruct::build_generic_lifetime_str(&default_key, 78, "another payload");
    assert_eq!(*instance2.key_ref, "");
    assert_eq!(&instance2.payload, "another payload");
}

const SOME_CONST: usize = 2;

#[make_dst_factory]
struct GenericConstStruct<const SZ: usize> {
    id: usize,
    array_data: [u8; SZ],
    more: [u8; SOME_CONST],
    payload: str,
}

#[test]
fn generic_const_dst() {
    let instance: Box<GenericConstStruct<2>> = GenericConstStruct::build(42, [0, 1], [3, 4], "dynamic payload part");
    assert_eq!(instance.id, 42);
    assert_eq!(&instance.payload, "dynamic payload part");
}

#[make_dst_factory(build_complex_fields)]
struct ComplexFieldsStruct<T>
where
    T: Debug,
{
    coordinates: (f32, f32, f32),
    tags: Option<Vec<String>>,
    dbg: T,
    raw_log: str,
}

#[test]
fn complex_fields_before_dst() {
    let instance: Box<ComplexFieldsStruct<u8>> = ComplexFieldsStruct::build_complex_fields(
        (1.0, -2.5, 3.0),
        Some(vec!["tag1".to_string(), "tag2".to_string()]),
        0,
        "Log entry data here",
    );
    assert_eq!(instance.coordinates, (1.0, -2.5, 3.0));
    assert_eq!(instance.tags, Some(vec!["tag1".to_string(), "tag2".to_string()]));
    assert_eq!(&instance.raw_log, "Log entry data here");
}

#[make_dst_factory(build_where_clause)]
struct WhereClauseStruct<T>
where
    T: Copy + Default + PartialEq + Debug,
{
    fixed_item: T,
    variable_items: [T],
}

#[test]
fn struct_from_iter_where_clause() {
    let u8_items: &[u8] = &[11, 22, 33];
    let instance: Box<WhereClauseStruct<u8>> = WhereClauseStruct::build_where_clause_from_slice(5u8, u8_items);
    assert_eq!(instance.fixed_item, 5u8);
    assert_eq!(&instance.variable_items, u8_items);

    let (fixed_item, variable_items_iter) = WhereClauseStruct::destructure(instance);
    assert_eq!(fixed_item, 5u8);
    assert!(variable_items_iter.eq(u8_items.iter().copied()));
}

#[derive(Debug)]
#[make_dst_factory(build_derived)]
struct DerivedExampleStruct {
    id_val: i32,
    name_val: str,
}

#[test]
fn interaction_from_iter_derives() {
    let instance: Box<DerivedExampleStruct> = DerivedExampleStruct::build_derived(99, "derived_name");
    assert_eq!(instance.id_val, 99);
    assert_eq!(&instance.name_val, "derived_name");
    assert_ne!(format!("{instance:?}"), "");
}

#[test]
fn empty_dst_slice_data() {
    let empty_u16_data: &[u16] = &[];
    let instance: Box<BasicSliceStruct<u16>> = BasicSliceStruct::basic_slice_builder_from_slice(empty_u16_data.len(), empty_u16_data);
    assert_eq!(instance.id, 0);
    assert_eq!(instance.elements, [0u16; 0]);
    assert_eq!(&instance.elements, empty_u16_data);
    let (_, mut elements_iter) = BasicSliceStruct::basic_slice_destructure(instance);
    assert_eq!(elements_iter.next(), None);
}

#[test]
fn empty_dst_str_data() {
    let instance: Box<BasicStrStruct> = BasicStrStruct::basic_str_builder(0, "");
    assert_eq!(instance.id, 0);
    assert_eq!(&instance.text_data, "");
    assert_eq!(&instance.text_data, "");
}

#[make_dst_factory(build_zst_slice)]
struct ZstSliceStruct {
    a: u64,
    unit_slice: [()],
}

#[test]
fn zst_slice_dst() {
    let zst_data_slice: &[()] = &[(), (), (), ()];
    let instance: Box<ZstSliceStruct> = ZstSliceStruct::build_zst_slice_from_slice(0xAB_CDEF, zst_data_slice);
    assert_eq!(instance.a, 0xAB_CDEF);
    assert_eq!(instance.unit_slice.len(), 4);
    let (a, mut unit_iter) = ZstSliceStruct::destructure(instance);
    assert_eq!(a, 0xAB_CDEF);
    assert_eq!(unit_iter.next(), Some(()));
    assert_eq!(unit_iter.next(), Some(()));
    assert_eq!(unit_iter.next(), Some(()));
    assert_eq!(unit_iter.next(), Some(()));
    assert_eq!(unit_iter.next(), None);
}

// Iterator that incorrectly reports its length via ExactSizeIterator
struct FaultyIter {
    items_to_yield: usize,
    len_to_return: usize,
}

impl Iterator for FaultyIter {
    type Item = u8;

    fn next(&mut self) -> Option<Self::Item> {
        (self.items_to_yield > 0).then(|| {
            self.items_to_yield -= 1;
            42u8
        })
    }
}

impl ExactSizeIterator for FaultyIter {
    fn len(&self) -> usize {
        self.len_to_return
    }
}

#[test]
#[should_panic(expected = "Mismatch between iterator-reported length and the number of items produced by the iterator")]
fn build_with_too_many_items() {
    let iterator_with_wrong_len = FaultyIter {
        items_to_yield: 20,
        len_to_return: 10,
    };

    // This call is expected to panic because the iterator's `len()` is misleading.
    let _ = BasicSliceStruct::<u8>::basic_slice_builder(42, iterator_with_wrong_len);
}

#[test]
#[should_panic(expected = "Mismatch between iterator-reported length and the number of items produced by the iterator")]
fn build_with_too_few_items() {
    let iterator_with_wrong_len = FaultyIter {
        items_to_yield: 10,
        len_to_return: 20,
    };

    // This call is expected to panic because the iterator's `len()` is misleading.
    let _ = BasicSliceStruct::<u8>::basic_slice_builder(42, iterator_with_wrong_len);
}

// a trait we'll use in our DST
trait NumberProducer {
    fn get_number(&self) -> u32;
}

// an implementation of the trait we're going to use
struct FortyTwoProducer;
impl NumberProducer for FortyTwoProducer {
    fn get_number(&self) -> u32 {
        42
    }
}

// another implementation of the trait we're going to use
struct TenProducer;
impl NumberProducer for TenProducer {
    fn get_number(&self) -> u32 {
        10
    }
}

#[make_dst_factory]
struct Node {
    count: u32,
    producer: dyn NumberProducer,
}

#[test]
fn dst_with_trait_object() {
    // allocate an instance with one implementation of the trait
    let a = Node::build(33, FortyTwoProducer {});
    assert_eq!(a.producer.get_number(), 42);

    // allocate an instance with another implementation of the trait
    let b = Node::build(33, TenProducer {});
    assert_eq!(b.producer.get_number(), 10);
}

#[make_dst_factory]
struct LifetimeBoundNode {
    count: u32,
    producer: dyn 'static + NumberProducer,
}

#[test]
fn dst_with_lifetime_bound_trait_object() {
    let a = LifetimeBoundNode::build(5, FortyTwoProducer {});
    assert_eq!(a.producer.get_number(), 42);
    assert_eq!(a.count, 5);
}

#[make_dst_factory]
#[repr(Rust, packed(1))]
struct PackedStruct {
    data: u32,
    tail: str,
}

#[test]
fn packed_struct() {
    let instance: Box<PackedStruct> = PackedStruct::build(0xDEAD_BEEF, "packed data");

    // SAFETY: `read_unaligned` has no alignment requirement; the pointer is valid and points to an initialized `u32`.
    #[expect(unsafe_code, reason = "reading unaligned field from #[repr(packed)] struct in test")]
    let data = unsafe { read_unaligned(&raw const instance.data) };

    assert_eq!(data, 0xDEAD_BEEF);
    assert_eq!(&instance.tail, "packed data");
}

#[make_dst_factory]
struct AlignedSliceStruct<T> {
    data: u32,
    tail: [T],
}

#[repr(align(32))]
#[derive(Debug, Eq, PartialEq)]
struct Align32 {
    payload: u32,
}

#[test]
fn aligned_slice_struct() {
    let instance: Box<AlignedSliceStruct<Align32>> = AlignedSliceStruct::build(42, [Align32 { payload: 0xDEAD_BEEF }]);

    assert_eq!(instance.data, 42);
    assert_eq!(instance.tail[0], Align32 { payload: 0xDEA_DBEEF });

    let (data, mut tail_iter) = AlignedSliceStruct::destructure(instance);
    assert_eq!(data, 42);
    assert_eq!(tail_iter.next(), Some(Align32 { payload: 0xDEA_DBEEF }));
}

#[make_dst_factory]
struct AlignedTraitStruct {
    data: u32,
    tail: dyn NumberProducer,
}

#[repr(align(32))]
struct HundredProducer {
    payload: u32,
}

impl NumberProducer for HundredProducer {
    fn get_number(&self) -> u32 {
        self.payload
    }
}

#[test]
fn aligned_trait_struct() {
    let instance: Box<AlignedTraitStruct> = AlignedTraitStruct::build(42, HundredProducer { payload: 100 });

    assert_eq!(instance.data, 42);
    assert_eq!(instance.tail.get_number(), 100);
}

#[make_dst_factory(destructurer = custom_destructure)]
struct CustomDestructureStruct<T> {
    id: usize,
    elements: [T],
}

#[test]
fn custom_destructure_usage() {
    for i in 0..64 {
        let v = vec!['*'; i];

        let instance: Box<CustomDestructureStruct<char>> = CustomDestructureStruct::build_from_slice(i, v.as_slice());

        let (id, elements_iter): (usize, CustomDestructureStructIter<char>) = CustomDestructureStruct::custom_destructure(instance);
        assert_eq!(id, i);
        assert!(elements_iter.eq(v));
    }
}

#[make_dst_factory(iterator = MyIter)]
struct CustomIteratorStruct<T> {
    id: usize,
    elements: [T],
}

#[test]
fn custom_iterator_usage() {
    for i in 0..64 {
        let v = vec!['*'; i];

        let instance: Box<CustomIteratorStruct<char>> = CustomIteratorStruct::build_from_slice(i, v.as_slice());

        let (id, elements_iter): (usize, MyIter<char>) = CustomIteratorStruct::destructure(instance);
        assert_eq!(id, i);
        assert!(elements_iter.eq(v));
    }
}

#[test]
#[cfg_attr(miri, ignore)]
fn no_std() {
    let t = trybuild::TestCases::new();
    t.pass("tests/ui/no_std.rs");
    t.pass("tests/ui/no_std_serde.rs");
    t.pass("tests/ui/no_std_zeroable.rs");
}

#[test]
#[cfg_attr(miri, ignore)]
fn error_paths() {
    let t = trybuild::TestCases::new();
    t.compile_fail("tests/ui/string_in_attribute.rs");
    t.compile_fail("tests/ui/struct_with_no_fields.rs");
    t.compile_fail("tests/ui/last_field_not_slice_or_str.rs");
    t.compile_fail("tests/ui/macro_not_on_struct.rs");
    t.compile_fail("tests/ui/dst_field_not_last.rs");
    t.compile_fail("tests/ui/too_many_tokens.rs");
    t.compile_fail("tests/ui/bad_visibility.rs");
    t.compile_fail("tests/ui/no_comma_after_visibility.rs");
    t.compile_fail("tests/ui/need_no_std.rs");
    t.compile_fail("tests/ui/bad_str.rs");
    t.compile_fail("tests/ui/higher_rank_trait.rs");
    t.compile_fail("tests/ui/unit_struct.rs");
    t.compile_fail("tests/ui/deserialize_trait_object.rs");
    t.compile_fail("tests/ui/no_comma_after_deserialize.rs");
    t.compile_fail("tests/ui/no_comma_after_no_std.rs");
    t.compile_fail("tests/ui/no_comma_after_factory_name.rs");
    t.compile_fail("tests/ui/no_comma_after_destructurer.rs");
    t.compile_fail("tests/ui/no_comma_after_iterator.rs");
    t.compile_fail("tests/ui/clone_trait_object.rs");
    t.compile_fail("tests/ui/no_comma_after_clone.rs");
    t.compile_fail("tests/ui/no_comma_after_debug.rs");
    t.compile_fail("tests/ui/no_comma_after_eq.rs");
    t.compile_fail("tests/ui/no_comma_after_ord.rs");
    t.compile_fail("tests/ui/no_comma_after_hash.rs");
    t.compile_fail("tests/ui/zeroable_str.rs");
    t.compile_fail("tests/ui/no_comma_after_zeroable.rs");
    t.compile_fail("tests/ui/trait_lifetime_erasure.rs");
    t.compile_fail("tests/ui/trait_non_send.rs");
}

// --- Clone tests ---

#[make_dst_factory(clone)]
struct CloneableStr {
    id: u32,
    text: str,
}

#[test]
fn clone_str_dst() {
    let original: Box<CloneableStr> = CloneableStr::build(42, "hello clone");
    let cloned = original.clone();

    assert_eq!(original.id, cloned.id);
    assert_eq!(&original.text, &cloned.text);
}

#[make_dst_factory(clone)]
struct CloneableSlice {
    tag: u16,
    values: [f32],
}

#[test]
fn clone_slice_dst() {
    let original: Box<CloneableSlice> = CloneableSlice::build_from_slice(7, &[1.0, 2.5, 3.7]);
    let cloned = original.clone();

    assert_eq!(original.tag, cloned.tag);
    assert_eq!(&original.values, &cloned.values);
}

#[make_dst_factory(clone)]
struct CloneableSliceGeneric<T> {
    id: usize,
    items: [T],
}

#[test]
fn clone_generic_slice_dst() {
    let original: Box<CloneableSliceGeneric<String>> = CloneableSliceGeneric::build(1, vec!["a".to_string(), "b".to_string()]);
    let cloned = original.clone();

    assert_eq!(original.id, cloned.id);
    assert_eq!(&original.items, &cloned.items);
}

#[make_dst_factory(clone)]
struct CloneableOnlyStr {
    content: str,
}

#[test]
fn clone_only_str_field() {
    let original: Box<CloneableOnlyStr> = CloneableOnlyStr::build("only");
    let cloned = original.clone();
    assert_eq!(&original.content, &cloned.content);
}

#[make_dst_factory(clone)]
struct CloneableOnlySlice {
    items: [u32],
}

#[test]
fn clone_only_slice_field() {
    let original: Box<CloneableOnlySlice> = CloneableOnlySlice::build_from_slice(&[10, 20, 30]);
    let cloned = original.clone();
    assert_eq!(&original.items, &cloned.items);
}

#[make_dst_factory(clone, debug, eq, ord, hash)]
struct DebugEqHashStr {
    id: u32,
    text: str,
}

#[make_dst_factory(debug, eq, ord, hash)]
struct DebugEqHashSliceTuple<T>(u8, [T])
where
    T: Debug + Eq + Ord + core::hash::Hash;

#[test]
fn debug_impl_for_named_str_dst() {
    let instance: Box<DebugEqHashStr> = DebugEqHashStr::build(7, "hello debug");
    assert_eq!(format!("{:?}", &*instance), "DebugEqHashStr { id: 7, text: \"hello debug\" }");
}

#[test]
fn debug_impl_for_tuple_slice_dst() {
    let instance: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(3, &[10, 20, 30]);
    assert_eq!(format!("{:?}", &*instance), "DebugEqHashSliceTuple(3, [10, 20, 30])");
}

#[test]
fn eq_impl_for_dsts() {
    let original: Box<DebugEqHashStr> = DebugEqHashStr::build(9, "same");
    let cloned = original.clone();
    let different_tail: Box<DebugEqHashStr> = DebugEqHashStr::build(9, "different");
    let different_header: Box<DebugEqHashStr> = DebugEqHashStr::build(10, "same");
    assert_eq!(original, cloned);
    assert_ne!(original, different_tail);
    assert_ne!(original, different_header);

    let left: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(1, &[1, 2, 3]);
    let right: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(1, &[1, 2, 3]);
    let other_tail: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(1, &[1, 2, 4]);
    let other_header: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(2, &[1, 2, 3]);
    assert_eq!(left, right);
    assert_ne!(left, other_tail);
    assert_ne!(left, other_header);
}

#[test]
fn hash_impl_for_dsts() {
    let first_str: Box<DebugEqHashStr> = DebugEqHashStr::build(5, "hash me");
    let same_str: Box<DebugEqHashStr> = DebugEqHashStr::build(5, "hash me");
    let different_str: Box<DebugEqHashStr> = DebugEqHashStr::build(5, "hash someone else");
    let different_header_str: Box<DebugEqHashStr> = DebugEqHashStr::build(6, "hash me");
    assert_eq!(hash_value(&*first_str), hash_value(&*same_str));
    assert_ne!(hash_value(&*first_str), hash_value(&*different_str));
    assert_ne!(hash_value(&*first_str), hash_value(&*different_header_str));

    let first_slice: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(8, &[4, 5, 6]);
    let same_slice: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(8, &[4, 5, 6]);
    let different_slice: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(8, &[4, 5, 7]);
    let different_header_slice: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(9, &[4, 5, 6]);
    assert_eq!(hash_value(&*first_slice), hash_value(&*same_slice));
    assert_ne!(hash_value(&*first_slice), hash_value(&*different_slice));
    assert_ne!(hash_value(&*first_slice), hash_value(&*different_header_slice));
}

#[test]
fn ord_impl_for_dsts() {
    use core::cmp::Ordering as CmpOrdering;

    let apple: Box<DebugEqHashStr> = DebugEqHashStr::build(1, "apple");
    let apple2: Box<DebugEqHashStr> = DebugEqHashStr::build(1, "apple");
    let banana: Box<DebugEqHashStr> = DebugEqHashStr::build(1, "banana");
    let higher_id: Box<DebugEqHashStr> = DebugEqHashStr::build(2, "apple");
    assert!(apple < banana);
    assert!(apple < higher_id);
    assert!(banana < higher_id);
    assert_eq!(Ord::cmp(&*apple, &*apple2), CmpOrdering::Equal);
    assert_eq!(Ord::cmp(&*apple, &*banana), CmpOrdering::Less);
    assert_eq!(Ord::cmp(&*banana, &*apple), CmpOrdering::Greater);
    assert_eq!(Ord::cmp(&*apple, &*higher_id), CmpOrdering::Less);
    assert_eq!(Ord::cmp(&*higher_id, &*apple), CmpOrdering::Greater);

    let small: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(1, &[1, 2, 3]);
    let small2: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(1, &[1, 2, 3]);
    let larger_tail: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(1, &[1, 2, 4]);
    let larger_header: Box<DebugEqHashSliceTuple<u32>> = DebugEqHashSliceTuple::build_from_slice(2, &[1, 2, 3]);
    assert!(small < larger_tail);
    assert!(small < larger_header);
    assert_eq!(Ord::cmp(&*small, &*small2), CmpOrdering::Equal);
    assert_eq!(Ord::cmp(&*small, &*larger_tail), CmpOrdering::Less);
    assert_eq!(Ord::cmp(&*larger_tail, &*small), CmpOrdering::Greater);
    assert_eq!(Ord::cmp(&*small, &*larger_header), CmpOrdering::Less);
    assert_eq!(Ord::cmp(&*larger_header, &*small), CmpOrdering::Greater);
}

// Trait object with Debug — exercises tail_bound's TraitObject arm
#[expect(dead_code, reason = "exists to test Debug on trait object DSTs")]
trait DebugProducer: Debug {
    fn get_value(&self) -> u32;
}

#[derive(Debug)]
struct DebugFortyTwo;
impl DebugProducer for DebugFortyTwo {
    fn get_value(&self) -> u32 {
        42
    }
}

#[make_dst_factory(debug)]
struct DebugTraitNode {
    id: u32,
    producer: dyn DebugProducer,
}

#[test]
fn debug_impl_for_trait_object_dst() {
    let instance: Box<DebugTraitNode> = DebugTraitNode::build(7, DebugFortyTwo);
    let debug_str = format!("{:?}", &*instance);
    assert!(debug_str.contains("DebugTraitNode"));
    assert!(debug_str.contains("id"));
    assert!(debug_str.contains("DebugFortyTwo"));
}

#[test]
fn into_arc_from_box_str() {
    let boxed: Box<BasicStrStruct> = BasicStrStruct::basic_str_builder(11, "shared box");
    let shared: Arc<BasicStrStruct> = BasicStrStruct::into_arc(boxed);
    assert_eq!(shared.id, 11);
    assert_eq!(&shared.text_data, "shared box");
    assert_eq!(Arc::strong_count(&shared), 1);
}

#[test]
fn into_rc_from_box_slice() {
    let boxed: Box<BasicSliceStruct<u32>> = BasicSliceStruct::basic_slice_builder(12, [1, 2, 3, 4]);
    let local: Rc<BasicSliceStruct<u32>> = BasicSliceStruct::into_rc(boxed);
    assert_eq!(local.id, 12);
    assert_eq!(&local.elements, &[1, 2, 3, 4]);
    assert_eq!(Rc::strong_count(&local), 1);
}

#[test]
fn into_arc_handles_zero_sized_box_allocation() {
    let boxed: Box<OnlyStrField> = OnlyStrField::build_only_str("");
    let shared: Arc<OnlyStrField> = OnlyStrField::into_arc(boxed);
    assert_eq!(&shared.content, "");
    assert_eq!(Arc::strong_count(&shared), 1);
}

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn into_arc_trait_object_preserves_drop_semantics() {
    let drops = Arc::new(AtomicUsize::new(0));

    {
        let boxed: Box<GreeterNode> = GreeterNode::build(
            2,
            HelloGreeter {
                _data: "converted".to_string(),
                drops: Arc::clone(&drops),
            },
        );
        let shared: Arc<GreeterNode> = GreeterNode::into_arc(boxed);
        assert_eq!(shared.id, 2);
        assert_eq!(shared.greeter.greet(), "hello");
    }

    assert_eq!(drops.load(Ordering::Relaxed), 1);
}

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn into_rc_trait_object_preserves_behavior() {
    let boxed: Box<Node> = Node::build(6, FortyTwoProducer {});
    let local: Rc<Node> = Node::into_rc(boxed);
    assert_eq!(local.count, 6);
    assert_eq!(local.producer.get_number(), 42);
}

// --- Zeroable tests ---
// NOTE: ZeroableBuffer with [u8] tail is in test_zeroable.rs due to trybuild interaction

#[make_dst_factory(zeroable)]
struct ZeroableGeneric<T> {
    id: u32,
    data: [T],
}

#[test]
fn zeroed_generic_u32() {
    let instance: Box<ZeroableGeneric<u32>> = ZeroableGeneric::build_zeroed(7, 100);
    assert_eq!(instance.id, 7);
    assert_eq!(instance.data.len(), 100);
    assert!(instance.data.iter().all(|&v| v == 0));
}

#[test]
fn zeroed_zst_element() {
    let instance: Box<ZeroableGeneric<()>> = ZeroableGeneric::build_zeroed(42, 1000);
    assert_eq!(instance.id, 42);
    assert_eq!(instance.data.len(), 1000);
}

// --- ExactSizeIterator and Debug tests ---

#[test]
fn destructurer_exact_size_iterator() {
    let instance: Box<BasicSliceStruct<char>> = BasicSliceStruct::basic_slice_builder_from_slice(0, &['a', 'b', 'c']);
    let (_, iter): (usize, IterForBasicSlice<char>) = BasicSliceStruct::basic_slice_destructure(instance);

    assert_eq!(iter.len(), 3);
}

#[test]
fn destructurer_exact_size_iterator_decrements() {
    let instance: Box<BasicSliceStruct<char>> = BasicSliceStruct::basic_slice_builder_from_slice(0, &['a', 'b', 'c']);
    let (_, mut iter): (usize, IterForBasicSlice<char>) = BasicSliceStruct::basic_slice_destructure(instance);

    assert_eq!(iter.len(), 3);
    let _ = iter.next();
    assert_eq!(iter.len(), 2);
    let _ = iter.next();
    assert_eq!(iter.len(), 1);
    let _ = iter.next();
    assert_eq!(iter.len(), 0);
}

#[test]
fn destructurer_debug_impl() {
    let instance: Box<BasicSliceStruct<char>> = BasicSliceStruct::basic_slice_builder_from_slice(0, &['a', 'b']);
    let (_, iter): (usize, IterForBasicSlice<char>) = BasicSliceStruct::basic_slice_destructure(instance);

    let debug_str = format!("{iter:?}");
    assert!(debug_str.contains("IterForBasicSlice"));
    assert!(debug_str.contains("index"));
    assert!(debug_str.contains("len"));
}

// --- Iterator drop safety test ---
// NOTE: DropSliceStruct lives in test_drop_iter.rs to avoid
// trybuild interaction with non-Copy slice tails.

// --- Trait object with Drop impl (verifies mem::forget fix) ---

use core::sync::atomic::{AtomicUsize, Ordering};

trait Greeter {
    fn greet(&self) -> &'static str;
}

struct HelloGreeter {
    _data: String,
    drops: Arc<AtomicUsize>,
}

impl Greeter for HelloGreeter {
    fn greet(&self) -> &'static str {
        "hello"
    }
}

impl Drop for HelloGreeter {
    fn drop(&mut self) {
        let _ = self.drops.fetch_add(1, Ordering::Relaxed);
    }
}

#[make_dst_factory]
struct GreeterNode {
    id: u32,
    greeter: dyn Greeter,
}

#[test]
fn trait_object_with_drop_impl() {
    let drops = Arc::new(AtomicUsize::new(0));

    {
        let instance: Box<GreeterNode> = GreeterNode::build(
            1,
            HelloGreeter {
                _data: "heap data".to_string(),
                drops: Arc::clone(&drops),
            },
        );
        assert_eq!(instance.greeter.greet(), "hello");
        // instance drops here — should drop exactly once
    }

    assert_eq!(drops.load(Ordering::Relaxed), 1);
}

// --- Serde tests ---

mod serde_tests {
    use dst_factory::make_dst_factory;
    use serde::Serialize;

    #[derive(Serialize)]
    #[make_dst_factory(deserialize)]
    struct SerdeStr {
        id: u32,
        message: str,
    }

    #[derive(Serialize)]
    #[make_dst_factory(deserialize)]
    struct SerdeSlice {
        tag: u16,
        values: [f32],
    }

    #[derive(Serialize)]
    #[make_dst_factory(build_serde, deserialize)]
    struct SerdeTuple(u32, str);

    #[test]
    fn serde_str_round_trip() {
        let original: Box<SerdeStr> = SerdeStr::build(42, "hello world");
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeStr> = serde_json::from_str(&json).unwrap();

        assert_eq!(original.id, deserialized.id);
        assert_eq!(&original.message, &deserialized.message);
    }

    #[test]
    fn serde_slice_round_trip() {
        let original: Box<SerdeSlice> = SerdeSlice::build_from_slice(7, &[1.0, 2.5, 3.7, 4.0]);
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeSlice> = serde_json::from_str(&json).unwrap();

        assert_eq!(original.tag, deserialized.tag);
        assert_eq!(&original.values, &deserialized.values);
    }

    #[test]
    fn serde_empty_str() {
        let original: Box<SerdeStr> = SerdeStr::build(0, "");
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeStr> = serde_json::from_str(&json).unwrap();

        assert_eq!(original.id, deserialized.id);
        assert_eq!(&original.message, &deserialized.message);
    }

    #[test]
    fn serde_empty_slice() {
        let original: Box<SerdeSlice> = SerdeSlice::build_from_slice(0, &[]);
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeSlice> = serde_json::from_str(&json).unwrap();

        assert_eq!(original.tag, deserialized.tag);
        assert_eq!(deserialized.values, [0.0f32; 0]);
    }

    #[test]
    fn serde_tuple_round_trip() {
        let original: Box<SerdeTuple> = SerdeTuple::build_serde(99, "abc");
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeTuple> = serde_json::from_str(&json).unwrap();

        assert_eq!(original.0, deserialized.0);
        assert_eq!(&original.1, &deserialized.1);
    }

    #[test]
    fn serde_json_structure() {
        let instance: Box<SerdeStr> = SerdeStr::build(123, "test");
        let json = serde_json::to_string(&*instance).unwrap();
        let v: serde_json::Value = serde_json::from_str(&json).unwrap();

        assert_eq!(v["id"], 123);
        assert_eq!(v["message"], "test");
    }

    // --- Field attribute preservation tests ---

    #[derive(Serialize)]
    #[make_dst_factory(deserialize)]
    struct SerdeRenamedFields {
        #[serde(rename = "identifier")]
        id: u32,
        #[serde(rename = "msg")]
        message: str,
    }

    #[test]
    fn serde_rename_fields() {
        let original: Box<SerdeRenamedFields> = SerdeRenamedFields::build(10, "renamed");
        let json = serde_json::to_string(&*original).unwrap();

        // Verify serialization uses renamed keys
        let v: serde_json::Value = serde_json::from_str(&json).unwrap();
        assert_eq!(v["identifier"], 10);
        assert_eq!(v["msg"], "renamed");

        // Verify deserialization works with renamed keys
        let deserialized: Box<SerdeRenamedFields> = serde_json::from_str(&json).unwrap();
        assert_eq!(deserialized.id, 10);
        assert_eq!(&deserialized.message, "renamed");
    }

    #[test]
    fn serde_rename_from_raw_json() {
        let json = r#"{"identifier": 55, "msg": "from_raw"}"#;
        let deserialized: Box<SerdeRenamedFields> = serde_json::from_str(json).unwrap();
        assert_eq!(deserialized.id, 55);
        assert_eq!(&deserialized.message, "from_raw");
    }

    #[derive(Serialize)]
    #[make_dst_factory(deserialize)]
    struct SerdeDefaultField {
        #[serde(default)]
        priority: u32,
        content: str,
    }

    #[test]
    fn serde_default_field() {
        // Deserialize JSON missing the `priority` field — should use default (0)
        let json = r#"{"content": "no priority"}"#;
        let deserialized: Box<SerdeDefaultField> = serde_json::from_str(json).unwrap();
        assert_eq!(deserialized.priority, 0);
        assert_eq!(&deserialized.content, "no priority");
    }

    #[test]
    fn serde_default_field_with_value() {
        let json = r#"{"priority": 5, "content": "has priority"}"#;
        let deserialized: Box<SerdeDefaultField> = serde_json::from_str(json).unwrap();
        assert_eq!(deserialized.priority, 5);
        assert_eq!(&deserialized.content, "has priority");
    }

    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    #[make_dst_factory(deserialize)]
    struct SerdeRenameAll {
        user_name: String,
        display_text: str,
    }

    #[test]
    fn serde_rename_all() {
        let original: Box<SerdeRenameAll> = SerdeRenameAll::build("Alice".to_string(), "Hello");
        let json = serde_json::to_string(&*original).unwrap();

        let v: serde_json::Value = serde_json::from_str(&json).unwrap();
        assert_eq!(v["userName"], "Alice");
        assert_eq!(v["displayText"], "Hello");

        let deserialized: Box<SerdeRenameAll> = serde_json::from_str(&json).unwrap();
        assert_eq!(deserialized.user_name, "Alice");
        assert_eq!(&deserialized.display_text, "Hello");
    }

    // --- Only-DST-field tests ---

    #[derive(Serialize)]
    #[make_dst_factory(deserialize)]
    struct SerdeOnlyStr {
        content: str,
    }

    #[test]
    fn serde_only_str_field() {
        let original: Box<SerdeOnlyStr> = SerdeOnlyStr::build("only field");
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeOnlyStr> = serde_json::from_str(&json).unwrap();
        assert_eq!(&original.content, &deserialized.content);
    }

    #[test]
    fn serde_only_str_field_empty() {
        let original: Box<SerdeOnlyStr> = SerdeOnlyStr::build("");
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeOnlyStr> = serde_json::from_str(&json).unwrap();
        assert_eq!(&deserialized.content, "");
    }

    #[derive(Serialize)]
    #[make_dst_factory(deserialize)]
    struct SerdeOnlySlice {
        items: [u16],
    }

    #[test]
    fn serde_only_slice_field() {
        let original: Box<SerdeOnlySlice> = SerdeOnlySlice::build_from_slice(&[100, 200, 300]);
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeOnlySlice> = serde_json::from_str(&json).unwrap();
        assert_eq!(&original.items, &deserialized.items);
    }

    #[test]
    fn serde_only_slice_field_empty() {
        let original: Box<SerdeOnlySlice> = SerdeOnlySlice::build_from_slice(&[]);
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeOnlySlice> = serde_json::from_str(&json).unwrap();
        assert_eq!(deserialized.items, [0u16; 0]);
    }

    #[derive(Serialize)]
    #[make_dst_factory(build_only_tuple, deserialize)]
    struct SerdeOnlyTupleStr(str);

    #[test]
    fn serde_only_tuple_str_field() {
        let original: Box<SerdeOnlyTupleStr> = SerdeOnlyTupleStr::build_only_tuple("tuple only");
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeOnlyTupleStr> = serde_json::from_str(&json).unwrap();
        assert_eq!(&original.0, &deserialized.0);
    }

    #[derive(Serialize)]
    #[make_dst_factory(build_only_tuple_slice, deserialize)]
    struct SerdeOnlyTupleSlice([i32]);

    #[test]
    fn serde_only_tuple_slice_field() {
        let original: Box<SerdeOnlyTupleSlice> = SerdeOnlyTupleSlice::build_only_tuple_slice_from_slice(&[1, -2, 3]);
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeOnlyTupleSlice> = serde_json::from_str(&json).unwrap();
        assert_eq!(&original.0, &deserialized.0);
    }

    // --- Slice with renamed fields ---

    #[derive(Serialize)]
    #[make_dst_factory(deserialize)]
    struct SerdeSliceRenamed {
        #[serde(rename = "count")]
        tag: u16,
        #[serde(rename = "data")]
        values: [f32],
    }

    #[test]
    fn serde_slice_renamed() {
        let json = r#"{"count": 3, "data": [1.0, 2.0]}"#;
        let deserialized: Box<SerdeSliceRenamed> = serde_json::from_str(json).unwrap();
        assert_eq!(deserialized.tag, 3);
        assert_eq!(&deserialized.values, &[1.0, 2.0]);
    }

    // --- Tuple slice with serde ---

    #[derive(Serialize)]
    #[make_dst_factory(build_tuple_slice, deserialize)]
    struct SerdeTupleSlice(u32, [f64]);

    #[test]
    fn serde_tuple_slice_round_trip() {
        let original: Box<SerdeTupleSlice> = SerdeTupleSlice::build_tuple_slice_from_slice(77, &[1.1, 2.2, 3.3]);
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeTupleSlice> = serde_json::from_str(&json).unwrap();
        assert_eq!(original.0, deserialized.0);
        assert_eq!(&original.1, &deserialized.1);
    }

    // --- Deserialize with custom factory name ---

    #[derive(Serialize)]
    #[make_dst_factory(create, deserialize)]
    struct SerdeCustomFactory {
        id: u32,
        name: str,
    }

    #[test]
    fn serde_custom_factory_name() {
        let original: Box<SerdeCustomFactory> = SerdeCustomFactory::create(1, "custom");
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeCustomFactory> = serde_json::from_str(&json).unwrap();
        assert_eq!(original.id, deserialized.id);
        assert_eq!(&original.name, &deserialized.name);
    }

    // --- Deserialize with custom factory name for slice ---

    #[derive(Serialize)]
    #[make_dst_factory(make, deserialize)]
    struct SerdeCustomSliceFactory {
        tag: u8,
        data: [u32],
    }

    #[test]
    fn serde_custom_slice_factory_name() {
        let original: Box<SerdeCustomSliceFactory> = SerdeCustomSliceFactory::make_from_slice(5, &[10, 20, 30]);
        let json = serde_json::to_string(&*original).unwrap();
        let deserialized: Box<SerdeCustomSliceFactory> = serde_json::from_str(&json).unwrap();
        assert_eq!(original.tag, deserialized.tag);
        assert_eq!(&original.data, &deserialized.data);
    }

    // --- Arc / Rc deserialize_with tests ---

    use std::rc::Rc;
    use std::sync::Arc;

    #[derive(Serialize, serde::Deserialize)]
    struct WrapperArcStr {
        #[serde(deserialize_with = "SerdeStr::deserialize_arc")]
        inner: Arc<SerdeStr>,
    }

    #[test]
    fn serde_arc_str_deserialize_with() {
        let original: Box<SerdeStr> = SerdeStr::build(42, "hello arc");
        let json = serde_json::to_string(&*original).unwrap();
        // Wrap in an outer struct for the deserialize_with path
        let wrapped_json = format!(r#"{{"inner":{json}}}"#);
        let wrapper: WrapperArcStr = serde_json::from_str(&wrapped_json).unwrap();
        assert_eq!(wrapper.inner.id, 42);
        assert_eq!(&wrapper.inner.message, "hello arc");
    }

    #[derive(Serialize, serde::Deserialize)]
    struct WrapperRcStr {
        #[serde(deserialize_with = "SerdeStr::deserialize_rc")]
        inner: Rc<SerdeStr>,
    }

    #[test]
    fn serde_rc_str_deserialize_with() {
        let original: Box<SerdeStr> = SerdeStr::build(7, "hello rc");
        let json = serde_json::to_string(&*original).unwrap();
        let wrapped_json = format!(r#"{{"inner":{json}}}"#);
        let wrapper: WrapperRcStr = serde_json::from_str(&wrapped_json).unwrap();
        assert_eq!(wrapper.inner.id, 7);
        assert_eq!(&wrapper.inner.message, "hello rc");
    }

    #[derive(Serialize, serde::Deserialize)]
    struct WrapperArcSlice {
        #[serde(deserialize_with = "SerdeSlice::deserialize_arc")]
        inner: Arc<SerdeSlice>,
    }

    #[test]
    fn serde_arc_slice_deserialize_with() {
        let original: Box<SerdeSlice> = SerdeSlice::build_from_slice(3, &[1.0, 2.0, 3.0]);
        let json = serde_json::to_string(&*original).unwrap();
        let wrapped_json = format!(r#"{{"inner":{json}}}"#);
        let wrapper: WrapperArcSlice = serde_json::from_str(&wrapped_json).unwrap();
        assert_eq!(wrapper.inner.tag, 3);
        assert_eq!(&wrapper.inner.values, &[1.0, 2.0, 3.0]);
    }

    #[derive(Serialize, serde::Deserialize)]
    struct WrapperRcSlice {
        #[serde(deserialize_with = "SerdeSlice::deserialize_rc")]
        inner: Rc<SerdeSlice>,
    }

    #[test]
    fn serde_rc_slice_deserialize_with() {
        let original: Box<SerdeSlice> = SerdeSlice::build_from_slice(5, &[4.0, 5.0]);
        let json = serde_json::to_string(&*original).unwrap();
        let wrapped_json = format!(r#"{{"inner":{json}}}"#);
        let wrapper: WrapperRcSlice = serde_json::from_str(&wrapped_json).unwrap();
        assert_eq!(wrapper.inner.tag, 5);
        assert_eq!(&wrapper.inner.values, &[4.0, 5.0]);
    }

    #[test]
    fn serde_arc_shared_after_deserialize() {
        let json = r#"{"inner":{"id":99,"message":"shared"}}"#;
        let wrapper: WrapperArcStr = serde_json::from_str(json).unwrap();
        let clone = Arc::clone(&wrapper.inner);
        assert_eq!(Arc::strong_count(&wrapper.inner), 2);
        assert_eq!(&clone.message, "shared");
    }

    #[test]
    fn serde_escaped_and_utf8_strings() {
        let json = r#"{"id":7,"message":"line1\n\"quoted\"\t\u00e9 \u{1f600} café"}"#;
        // JSON does not support \u{...} syntax; use standard JSON \u00e9 and literal UTF-8.
        let _ = json;
        let valid_json = r#"{"id":7,"message":"line1\n\"quoted\"\t\u00e9 café 🚀"}"#;
        let expected = "line1\n\"quoted\"\té café 🚀";

        let boxed: Box<SerdeStr> = serde_json::from_str(valid_json).unwrap();
        assert_eq!(boxed.id, 7);
        assert_eq!(&boxed.message, expected);

        let wrapped = format!(r#"{{"inner":{valid_json}}}"#);
        let arc_wrap: WrapperArcStr = serde_json::from_str(&wrapped).unwrap();
        assert_eq!(&arc_wrap.inner.message, expected);

        let rc_wrap: WrapperRcStr = serde_json::from_str(&wrapped).unwrap();
        assert_eq!(&rc_wrap.inner.message, expected);
    }

    #[test]
    fn serde_error_paths() {
        // Malformed JSON
        assert!(serde_json::from_str::<Box<SerdeStr>>("{not json").is_err());
        assert!(serde_json::from_str::<WrapperArcStr>(r#"{"inner":{not json}"#).is_err());
        assert!(serde_json::from_str::<WrapperRcStr>(r#"{"inner":{not json}"#).is_err());

        // Missing required fields
        assert!(serde_json::from_str::<Box<SerdeStr>>(r#"{"id":1}"#).is_err());
        assert!(serde_json::from_str::<Box<SerdeStr>>(r#"{"message":"hi"}"#).is_err());

        // Wrong field types
        assert!(serde_json::from_str::<Box<SerdeStr>>(r#"{"id":"bad","message":"hi"}"#).is_err());
        assert!(serde_json::from_str::<Box<SerdeSlice>>(r#"{"tag":1,"values":["nope"]}"#).is_err());
    }
}

// --- Arc tests ---

use std::sync::Arc;

// Arc + str

#[test]
fn arc_basic_str_usage() {
    for i in 0..64 {
        let s = ".".repeat(i);

        let instance: Arc<BasicStrStruct> = BasicStrStruct::basic_str_builder_arc(i, s.as_str());

        assert_eq!(instance.id, i);
        assert_eq!(&instance.text_data, s.as_str());
    }
}

#[test]
fn arc_basic_tuple_usage() {
    for i in 0..64 {
        let s = ".".repeat(i);

        let instance: Arc<BasicTupleStruct> = BasicTupleStruct::build_arc(i, s.as_str());

        assert_eq!(instance.0, i);
        assert_eq!(&instance.1, s.as_str());
    }
}

#[test]
fn arc_long_form_str_usage() {
    for i in 0..64 {
        let s = ".".repeat(i);

        let instance: Arc<LongFormStrStruct> = LongFormStrStruct::build_arc(i, s.as_str());

        assert_eq!(instance.id, i);
        assert_eq!(&instance.text_data, s.as_str());
    }
}

#[test]
fn arc_only_str_dst_field() {
    let instance: Arc<OnlyStrField> = OnlyStrField::build_only_str_arc("This is the only content.");
    assert_eq!(&instance.content, "This is the only content.");
}

#[test]
fn arc_empty_dst_str_data() {
    let instance: Arc<BasicStrStruct> = BasicStrStruct::basic_str_builder_arc(0, "");
    assert_eq!(instance.id, 0);
    assert_eq!(&instance.text_data, "");
    assert_eq!(&instance.text_data, "");
}

// Arc + slice (from_slice)

#[test]
fn arc_basic_slice_from_slice() {
    for i in 0..64 {
        let v = vec!['*'; i];

        let instance: Arc<BasicSliceStruct<char>> = BasicSliceStruct::basic_slice_builder_arc_from_slice(i, v.as_slice());

        assert_eq!(instance.id, i);
        assert_eq!(&instance.elements, v.as_slice());
    }
}

#[test]
fn arc_only_slice_dst_field() {
    let char_data: &[char] = &['x', 'y', 'z'];
    let instance: Arc<OnlySliceField<char>> = OnlySliceField::build_only_slice_arc_from_slice(char_data);
    assert_eq!(&instance.items_data, char_data);
}

#[test]
fn arc_empty_dst_slice_data() {
    let empty_u16_data: &[u16] = &[];
    let instance: Arc<BasicSliceStruct<u16>> = BasicSliceStruct::basic_slice_builder_arc_from_slice(empty_u16_data.len(), empty_u16_data);
    assert_eq!(instance.id, 0);
    assert_eq!(instance.elements, [0u16; 0]);
    assert_eq!(&instance.elements, empty_u16_data);
}

// Arc + slice (from iterator)

#[test]
fn arc_basic_slice_from_iter() {
    for i in 0..64 {
        let v = vec!['*'; i];

        let instance: Arc<BasicSliceStruct<char>> = BasicSliceStruct::basic_slice_builder_arc(i, v.iter().copied());

        assert_eq!(instance.id, i);
        assert_eq!(&instance.elements, v.as_slice());
    }
}

#[test]
fn arc_basic_slice_from_vec() {
    let v = vec![1u32, 2, 3, 4, 5];
    let instance: Arc<BasicSliceStruct<u32>> = BasicSliceStruct::basic_slice_builder_arc(99, v.clone());
    assert_eq!(instance.id, 99);
    assert_eq!(&instance.elements, v.as_slice());
}

#[test]
fn arc_only_slice_from_iter() {
    let instance: Arc<OnlySliceField<char>> = OnlySliceField::build_only_slice_arc(['a', 'b', 'c']);
    assert_eq!(&instance.items_data, &['a', 'b', 'c']);
}

#[test]
#[should_panic(expected = "Mismatch between iterator-reported length and the number of items produced by the iterator")]
fn arc_build_with_too_many_items() {
    let iterator_with_wrong_len = FaultyIter {
        items_to_yield: 20,
        len_to_return: 10,
    };

    let _ = BasicSliceStruct::<u8>::basic_slice_builder_arc(42, iterator_with_wrong_len);
}

#[test]
#[should_panic(expected = "Mismatch between iterator-reported length and the number of items produced by the iterator")]
fn arc_build_with_too_few_items() {
    let iterator_with_wrong_len = FaultyIter {
        items_to_yield: 10,
        len_to_return: 20,
    };

    let _ = BasicSliceStruct::<u8>::basic_slice_builder_arc(42, iterator_with_wrong_len);
}

// Arc + trait object

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn arc_with_trait_object() {
    let a: Arc<Node> = Node::build_arc(33, FortyTwoProducer {});
    assert_eq!(a.producer.get_number(), 42);

    let b: Arc<Node> = Node::build_arc(33, TenProducer {});
    assert_eq!(b.producer.get_number(), 10);
}

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn arc_only_trait_dst_field() {
    let instance: Arc<OnlyTraitField> = OnlyTraitField::build_arc(TenProducer {});
    assert_eq!(instance.producer.get_number(), 10);
}

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn arc_with_lifetime_bound_trait_object() {
    let a: Arc<LifetimeBoundNode> = LifetimeBoundNode::build_arc(5, FortyTwoProducer {});
    assert_eq!(a.producer.get_number(), 42);
    assert_eq!(a.count, 5);
}

// Arc + trait object with Drop (verifies mem::forget fix)

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn arc_trait_object_with_drop_impl() {
    let drops = Arc::new(AtomicUsize::new(0));

    {
        let instance: Arc<GreeterNode> = GreeterNode::build_arc(
            1,
            HelloGreeter {
                _data: "heap data".to_string(),
                drops: Arc::clone(&drops),
            },
        );
        assert_eq!(instance.greeter.greet(), "hello");
        // instance drops here — should drop exactly once
    }

    assert_eq!(drops.load(Ordering::Relaxed), 1);
}

// Arc shared ownership (Clone is free)

#[test]
fn arc_shared_ownership() {
    let a: Arc<BasicStrStruct> = BasicStrStruct::basic_str_builder_arc(42, "shared");
    let b = Arc::clone(&a);

    assert_eq!(a.id, b.id);
    assert_eq!(&a.text_data, &b.text_data);
    assert_eq!(Arc::strong_count(&a), 2);
}

#[test]
fn arc_shared_ownership_slice() {
    let a: Arc<BasicSliceStruct<u32>> = BasicSliceStruct::basic_slice_builder_arc_from_slice(1, &[10, 20, 30]);
    let b = Arc::clone(&a);

    assert_eq!(a.id, b.id);
    assert_eq!(&a.elements, &b.elements);
    assert_eq!(Arc::strong_count(&a), 2);
    drop(b);
    assert_eq!(Arc::strong_count(&a), 1);
}

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn arc_shared_ownership_trait() {
    let a: Arc<Node> = Node::build_arc(5, FortyTwoProducer {});
    let b = Arc::clone(&a);

    assert_eq!(a.producer.get_number(), 42);
    assert_eq!(b.producer.get_number(), 42);
    assert_eq!(Arc::strong_count(&a), 2);
}

// Arc + generics / where clauses / alignment

#[test]
fn arc_generic_lifetime_str_dst() {
    let my_key = String::from("key_data");
    let instance: Arc<GenericLifetimeStrStruct<String>> =
        GenericLifetimeStrStruct::build_generic_lifetime_str_arc(&my_key, 77, "dynamic payload part");
    assert_eq!(*instance.key_ref, "key_data");
    assert_eq!(instance.id, 77);
    assert_eq!(&instance.payload, "dynamic payload part");
}

#[test]
fn arc_generic_const_dst() {
    let instance: Arc<GenericConstStruct<2>> = GenericConstStruct::build_arc(42, [0, 1], [3, 4], "dynamic payload part");
    assert_eq!(instance.id, 42);
    assert_eq!(&instance.payload, "dynamic payload part");
}

#[test]
fn arc_complex_fields_before_dst() {
    let instance: Arc<ComplexFieldsStruct<u8>> = ComplexFieldsStruct::build_complex_fields_arc(
        (1.0, -2.5, 3.0),
        Some(vec!["tag1".to_string(), "tag2".to_string()]),
        0,
        "Log entry data here",
    );
    assert_eq!(instance.coordinates, (1.0, -2.5, 3.0));
    assert_eq!(instance.tags, Some(vec!["tag1".to_string(), "tag2".to_string()]));
    assert_eq!(&instance.raw_log, "Log entry data here");
}

#[test]
fn arc_struct_from_iter_where_clause() {
    let u8_items: &[u8] = &[11, 22, 33];
    let instance: Arc<WhereClauseStruct<u8>> = WhereClauseStruct::build_where_clause_arc_from_slice(5u8, u8_items);
    assert_eq!(instance.fixed_item, 5u8);
    assert_eq!(&instance.variable_items, u8_items);
}

#[test]
fn arc_packed_struct() {
    let instance: Arc<PackedStruct> = PackedStruct::build_arc(0xDEAD_BEEF, "packed data");

    // SAFETY: `read_unaligned` has no alignment requirement; the pointer is valid and points to an initialized `u32`.
    #[expect(unsafe_code, reason = "reading unaligned field from #[repr(packed)] struct in test")]
    let data = unsafe { read_unaligned(&raw const instance.data) };

    assert_eq!(data, 0xDEAD_BEEF);
    assert_eq!(&instance.tail, "packed data");
}

#[test]
fn arc_aligned_slice_struct() {
    let instance: Arc<AlignedSliceStruct<Align32>> = AlignedSliceStruct::build_arc(42, [Align32 { payload: 0xDEAD_BEEF }]);

    assert_eq!(instance.data, 42);
    assert_eq!(instance.tail[0], Align32 { payload: 0xDEA_DBEEF });
}

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn arc_aligned_trait_struct() {
    let instance: Arc<AlignedTraitStruct> = AlignedTraitStruct::build_arc(42, HundredProducer { payload: 100 });

    assert_eq!(instance.data, 42);
    assert_eq!(instance.tail.get_number(), 100);
}

// Arc + ZST slice

#[test]
fn arc_zst_slice_dst() {
    let zst_data_slice: &[()] = &[(), (), (), ()];
    let instance: Arc<ZstSliceStruct> = ZstSliceStruct::build_zst_slice_arc_from_slice(0xAB_CDEF, zst_data_slice);
    assert_eq!(instance.a, 0xAB_CDEF);
    assert_eq!(instance.unit_slice.len(), 4);
}

// Arc + custom factory names

#[test]
fn arc_public_builder() {
    let instance: Arc<PublicBuilderStruct> = PublicBuilderStruct::create_publicly_arc(404, "Not Found");
    assert_eq!(instance.code, 404);
    assert_eq!(&instance.message, "Not Found");
}

#[test]
fn arc_custom_destructure_from_slice() {
    let v = vec!['a', 'b', 'c'];
    let instance: Arc<CustomDestructureStruct<char>> = CustomDestructureStruct::build_arc_from_slice(3, v.as_slice());
    assert_eq!(instance.id, 3);
    assert_eq!(&instance.elements, v.as_slice());
}

// Arc + thread safety (the main reason to use Arc)

#[test]
fn arc_send_across_threads() {
    let instance: Arc<BasicStrStruct> = BasicStrStruct::basic_str_builder_arc(42, "thread-safe");
    let clone = Arc::clone(&instance);

    let handle = std::thread::spawn(move || {
        assert_eq!(clone.id, 42);
        assert_eq!(&clone.text_data, "thread-safe");
    });

    handle.join().unwrap();
    assert_eq!(instance.id, 42);
}

#[test]
fn arc_slice_send_across_threads() {
    let instance: Arc<BasicSliceStruct<u32>> = BasicSliceStruct::basic_slice_builder_arc_from_slice(1, &[10, 20, 30]);
    let clone = Arc::clone(&instance);

    let handle = std::thread::spawn(move || {
        assert_eq!(clone.id, 1);
        assert_eq!(&clone.elements, &[10, 20, 30]);
    });

    handle.join().unwrap();
}

// --- Rc tests ---

use std::rc::Rc;

// Rc + str

#[test]
fn rc_basic_str_usage() {
    for i in 0..64 {
        let s = ".".repeat(i);

        let instance: Rc<BasicStrStruct> = BasicStrStruct::basic_str_builder_rc(i, s.as_str());

        assert_eq!(instance.id, i);
        assert_eq!(&instance.text_data, s.as_str());
    }
}

#[test]
fn rc_basic_tuple_usage() {
    for i in 0..64 {
        let s = ".".repeat(i);

        let instance: Rc<BasicTupleStruct> = BasicTupleStruct::build_rc(i, s.as_str());

        assert_eq!(instance.0, i);
        assert_eq!(&instance.1, s.as_str());
    }
}

#[test]
fn rc_only_str_dst_field() {
    let instance: Rc<OnlyStrField> = OnlyStrField::build_only_str_rc("This is the only content.");
    assert_eq!(&instance.content, "This is the only content.");
}

#[test]
fn rc_empty_dst_str_data() {
    let instance: Rc<BasicStrStruct> = BasicStrStruct::basic_str_builder_rc(0, "");
    assert_eq!(instance.id, 0);
    assert_eq!(&instance.text_data, "");
}

// Rc + slice (from_slice)

#[test]
fn rc_basic_slice_from_slice() {
    for i in 0..64 {
        let v = vec!['*'; i];

        let instance: Rc<BasicSliceStruct<char>> = BasicSliceStruct::basic_slice_builder_rc_from_slice(i, v.as_slice());

        assert_eq!(instance.id, i);
        assert_eq!(&instance.elements, v.as_slice());
    }
}

#[test]
fn rc_only_slice_dst_field() {
    let char_data: &[char] = &['x', 'y', 'z'];
    let instance: Rc<OnlySliceField<char>> = OnlySliceField::build_only_slice_rc_from_slice(char_data);
    assert_eq!(&instance.items_data, char_data);
}

#[test]
fn rc_empty_dst_slice_data() {
    let empty_u16_data: &[u16] = &[];
    let instance: Rc<BasicSliceStruct<u16>> = BasicSliceStruct::basic_slice_builder_rc_from_slice(empty_u16_data.len(), empty_u16_data);
    assert_eq!(instance.id, 0);
    assert_eq!(instance.elements, [0u16; 0]);
}

// Rc + slice (from iterator)

#[test]
fn rc_basic_slice_from_iter() {
    for i in 0..64 {
        let v = vec!['*'; i];

        let instance: Rc<BasicSliceStruct<char>> = BasicSliceStruct::basic_slice_builder_rc(i, v.iter().copied());

        assert_eq!(instance.id, i);
        assert_eq!(&instance.elements, v.as_slice());
    }
}

#[test]
fn rc_basic_slice_from_vec() {
    let v = vec![1u32, 2, 3, 4, 5];
    let instance: Rc<BasicSliceStruct<u32>> = BasicSliceStruct::basic_slice_builder_rc(99, v.clone());
    assert_eq!(instance.id, 99);
    assert_eq!(&instance.elements, v.as_slice());
}

#[test]
#[should_panic(expected = "Mismatch between iterator-reported length and the number of items produced by the iterator")]
fn rc_build_with_too_many_items() {
    let iterator_with_wrong_len = FaultyIter {
        items_to_yield: 20,
        len_to_return: 10,
    };

    let _ = BasicSliceStruct::<u8>::basic_slice_builder_rc(42, iterator_with_wrong_len);
}

#[test]
#[should_panic(expected = "Mismatch between iterator-reported length and the number of items produced by the iterator")]
fn rc_build_with_too_few_items() {
    let iterator_with_wrong_len = FaultyIter {
        items_to_yield: 10,
        len_to_return: 20,
    };

    let _ = BasicSliceStruct::<u8>::basic_slice_builder_rc(42, iterator_with_wrong_len);
}

// Rc + trait object

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn rc_with_trait_object() {
    let a: Rc<Node> = Node::build_rc(33, FortyTwoProducer {});
    assert_eq!(a.producer.get_number(), 42);

    let b: Rc<Node> = Node::build_rc(33, TenProducer {});
    assert_eq!(b.producer.get_number(), 10);
}

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn rc_only_trait_dst_field() {
    let instance: Rc<OnlyTraitField> = OnlyTraitField::build_rc(TenProducer {});
    assert_eq!(instance.producer.get_number(), 10);
}

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn rc_with_lifetime_bound_trait_object() {
    let a: Rc<LifetimeBoundNode> = LifetimeBoundNode::build_rc(5, FortyTwoProducer {});
    assert_eq!(a.producer.get_number(), 42);
    assert_eq!(a.count, 5);
}

// Rc + trait object with Drop (verifies mem::forget fix)

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn rc_trait_object_with_drop_impl() {
    let drops = Arc::new(AtomicUsize::new(0));

    {
        let instance: Rc<GreeterNode> = GreeterNode::build_rc(
            1,
            HelloGreeter {
                _data: "heap data".to_string(),
                drops: Arc::clone(&drops),
            },
        );
        assert_eq!(instance.greeter.greet(), "hello");
    }

    assert_eq!(drops.load(Ordering::Relaxed), 1);
}

// Rc shared ownership (Clone is free)

#[test]
fn rc_shared_ownership() {
    let a: Rc<BasicStrStruct> = BasicStrStruct::basic_str_builder_rc(42, "shared");
    let b = Rc::clone(&a);

    assert_eq!(a.id, b.id);
    assert_eq!(&a.text_data, &b.text_data);
    assert_eq!(Rc::strong_count(&a), 2);
}

#[test]
fn rc_shared_ownership_slice() {
    let a: Rc<BasicSliceStruct<u32>> = BasicSliceStruct::basic_slice_builder_rc_from_slice(1, &[10, 20, 30]);
    let b = Rc::clone(&a);

    assert_eq!(a.id, b.id);
    assert_eq!(&a.elements, &b.elements);
    assert_eq!(Rc::strong_count(&a), 2);
    drop(b);
    assert_eq!(Rc::strong_count(&a), 1);
}

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn rc_shared_ownership_trait() {
    let a: Rc<Node> = Node::build_rc(5, FortyTwoProducer {});
    let b = Rc::clone(&a);

    assert_eq!(a.producer.get_number(), 42);
    assert_eq!(b.producer.get_number(), 42);
    assert_eq!(Rc::strong_count(&a), 2);
}

// Rc + generics / where clauses / alignment

#[test]
fn rc_generic_lifetime_str_dst() {
    let my_key = String::from("key_data");
    let instance: Rc<GenericLifetimeStrStruct<String>> =
        GenericLifetimeStrStruct::build_generic_lifetime_str_rc(&my_key, 77, "dynamic payload part");
    assert_eq!(*instance.key_ref, "key_data");
    assert_eq!(instance.id, 77);
    assert_eq!(&instance.payload, "dynamic payload part");
}

#[test]
fn rc_complex_fields_before_dst() {
    let instance: Rc<ComplexFieldsStruct<u8>> = ComplexFieldsStruct::build_complex_fields_rc(
        (1.0, -2.5, 3.0),
        Some(vec!["tag1".to_string(), "tag2".to_string()]),
        0,
        "Log entry data here",
    );
    assert_eq!(instance.coordinates, (1.0, -2.5, 3.0));
    assert_eq!(&instance.raw_log, "Log entry data here");
}

#[test]
fn rc_struct_from_iter_where_clause() {
    let u8_items: &[u8] = &[11, 22, 33];
    let instance: Rc<WhereClauseStruct<u8>> = WhereClauseStruct::build_where_clause_rc_from_slice(5u8, u8_items);
    assert_eq!(instance.fixed_item, 5u8);
    assert_eq!(&instance.variable_items, u8_items);
}

#[test]
fn rc_packed_struct() {
    let instance: Rc<PackedStruct> = PackedStruct::build_rc(0xDEAD_BEEF, "packed data");

    // SAFETY: `read_unaligned` has no alignment requirement; the pointer is valid and points to an initialized `u32`.
    #[expect(unsafe_code, reason = "reading unaligned field from #[repr(packed)] struct in test")]
    let data = unsafe { read_unaligned(&raw const instance.data) };

    assert_eq!(data, 0xDEAD_BEEF);
    assert_eq!(&instance.tail, "packed data");
}

#[test]
fn rc_aligned_slice_struct() {
    let instance: Rc<AlignedSliceStruct<Align32>> = AlignedSliceStruct::build_rc(42, [Align32 { payload: 0xDEAD_BEEF }]);

    assert_eq!(instance.data, 42);
    assert_eq!(instance.tail[0], Align32 { payload: 0xDEA_DBEEF });
}

#[test]
#[cfg_attr(
    miri,
    ignore = "upstream rustc/Miri ICE: layout mismatch for result of PtrMetadata on dyn Trait Arc/Rc::from_raw"
)]
fn rc_aligned_trait_struct() {
    let instance: Rc<AlignedTraitStruct> = AlignedTraitStruct::build_rc(42, HundredProducer { payload: 100 });

    assert_eq!(instance.data, 42);
    assert_eq!(instance.tail.get_number(), 100);
}

// Rc + ZST slice

#[test]
fn rc_zst_slice_dst() {
    let zst_data_slice: &[()] = &[(), (), (), ()];
    let instance: Rc<ZstSliceStruct> = ZstSliceStruct::build_zst_slice_rc_from_slice(0xAB_CDEF, zst_data_slice);
    assert_eq!(instance.a, 0xAB_CDEF);
    assert_eq!(instance.unit_slice.len(), 4);
}

// Rc + custom factory names

#[test]
fn rc_public_builder() {
    let instance: Rc<PublicBuilderStruct> = PublicBuilderStruct::create_publicly_rc(404, "Not Found");
    assert_eq!(instance.code, 404);
    assert_eq!(&instance.message, "Not Found");
}

#[test]
fn rc_custom_destructure_from_slice() {
    let v = vec!['a', 'b', 'c'];
    let instance: Rc<CustomDestructureStruct<char>> = CustomDestructureStruct::build_rc_from_slice(3, v.as_slice());
    assert_eq!(instance.id, 3);
    assert_eq!(&instance.elements, v.as_slice());
}
