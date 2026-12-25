//! Soundness, layout, panic-cleanup, serde, and lint regression tests.

use core::alloc::{AllocError, Allocator, Layout};
use core::cell::Cell;
use core::num::NonZeroU32;
use core::ptr::NonNull;
use core::sync::atomic::{AtomicUsize, Ordering};
use dst_factory::make_dst_factory;
use std::alloc::Global;
use std::rc::Rc;
use std::sync::Arc;

#[derive(Default)]
struct Stats {
    live_bytes: Cell<usize>,
}

#[derive(Clone, Default)]
struct TrackAlloc {
    stats: Rc<Stats>,
}

#[expect(unsafe_code, reason = "custom Allocator test impl for leak detection")]
// SAFETY: Delegates directly to `std::alloc::Global` and tracks live byte count.
unsafe impl Allocator for TrackAlloc {
    fn allocate(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
        let ptr = Global.allocate(layout)?;
        self.stats.live_bytes.set(self.stats.live_bytes.get() + layout.size());
        Ok(ptr)
    }

    unsafe fn deallocate(&self, ptr: NonNull<u8>, layout: Layout) {
        self.stats.live_bytes.set(self.stats.live_bytes.get() - layout.size());
        // SAFETY: Caller upholds `Allocator::deallocate` preconditions.
        unsafe { Global.deallocate(ptr, layout) };
    }
}

// ── #[repr(C)] and #[repr(align(64))] structs ───────────────────────

#[make_dst_factory(clone, debug, eq)]
#[repr(C)]
struct ReprCDst {
    a: u8,
    b: u64,
    c: u8,
    tail: [u8],
}

#[make_dst_factory]
#[repr(align(64))]
struct Align64WithHeader {
    a: u8,
    tail: [u8],
}

#[make_dst_factory]
#[repr(align(64))]
struct Align64NoHeader {
    tail: [u8],
}

#[test]
fn repr_c_and_over_aligned_structs_are_sound() {
    let c_box = ReprCDst::build_from_slice(1, 0x0102_0304_0506_0708, 2, &[9, 10, 11]);
    assert_eq!(c_box.a, 1);
    assert_eq!(c_box.b, 0x0102_0304_0506_0708);
    assert_eq!(c_box.c, 2);
    assert_eq!(&c_box.tail, &[9, 10, 11]);
    let c_clone = c_box.clone();
    assert_eq!(c_box, c_clone);

    let a1 = Align64WithHeader::build_from_slice(7, &[1, 2, 3]);
    assert_eq!(core::ptr::from_ref(&*a1).cast::<u8>() as usize % 64, 0);
    assert_eq!(a1.a, 7);
    assert_eq!(&a1.tail, &[1, 2, 3]);

    let a2 = Align64NoHeader::build_from_slice(&[4, 5]);
    assert_eq!(core::ptr::from_ref(&*a2).cast::<u8>() as usize % 64, 0);
    assert_eq!(&a2.tail, &[4, 5]);
}

// ── #[repr(C, packed(1))] with over-aligned slice tail ──────────────

#[make_dst_factory]
#[repr(C, packed(1))]
struct PackedSliceDst {
    tag: u8,
    values: [u64],
}

#[test]
fn packed_over_aligned_slice_build_and_destructure() {
    let b = PackedSliceDst::build_from_slice(5, &[10, 20, 30]);
    assert_eq!(b.tag, 5);
    let (tag, iter) = PackedSliceDst::destructure(b);
    assert_eq!(tag, 5);
    assert_eq!(iter.collect::<Vec<_>>(), vec![10, 20, 30]);
}

// ── NonZeroU32 niche header with zeroable & slice ───────────────────

#[make_dst_factory(zeroable)]
struct NicheHeaderDst {
    id: NonZeroU32,
    data: [u16],
}

#[test]
fn niche_header_build_and_zeroed() {
    let nz = NonZeroU32::new(42).expect("42 is non-zero");
    let a = NicheHeaderDst::build_from_slice(nz, &[1, 2, 3]);
    assert_eq!(a.id, nz);
    assert_eq!(&a.data, &[1, 2, 3]);

    let b = NicheHeaderDst::build_zeroed(nz, 4);
    assert_eq!(b.id, nz);
    assert_eq!(&b.data, &[0, 0, 0, 0]);
}

// ── destructure Drop-panic cleanup, size_hint, Send+Sync ────────────

struct PanicOnDrop {
    should_panic: bool,
    drops: Arc<AtomicUsize>,
}

impl Drop for PanicOnDrop {
    fn drop(&mut self) {
        let _ = self.drops.fetch_add(1, Ordering::Relaxed);
        assert!(!self.should_panic, "element drop boom");
    }
}

#[make_dst_factory]
struct DestructurePanicDst<T> {
    tag: u32,
    items: [T],
}

#[test]
fn destructure_iterator_deallocates_even_when_element_drop_panics() {
    let alloc = TrackAlloc::default();
    let drops = Arc::new(AtomicUsize::new(0));
    let boxed = DestructurePanicDst::build_in(
        1,
        vec![
            PanicOnDrop {
                should_panic: false,
                drops: Arc::clone(&drops),
            },
            PanicOnDrop {
                should_panic: true,
                drops: Arc::clone(&drops),
            },
            PanicOnDrop {
                should_panic: false,
                drops: Arc::clone(&drops),
            },
        ],
        alloc.clone(),
    );
    let (tag, iter) = DestructurePanicDst::destructure(boxed);
    assert_eq!(tag, 1);
    assert_eq!(iter.size_hint(), (3, Some(3)));

    let res = std::panic::catch_unwind(core::panic::AssertUnwindSafe(move || {
        drop(iter);
    }));
    assert!(res.is_err());
    assert_eq!(drops.load(Ordering::Relaxed), 3);
    assert_eq!(alloc.stats.live_bytes.get(), 0);
}

// ── User tail type parameter named `RemainingGuard` must not be shadowed

#[make_dst_factory]
struct ShadowGuardDst<RemainingGuard> {
    items: [RemainingGuard],
}

#[test]
fn user_tail_type_named_remaining_guard_compiles_and_drops() {
    let drops = Arc::new(AtomicUsize::new(0));
    let boxed = ShadowGuardDst::build([DropFlag(Arc::clone(&drops)), DropFlag(Arc::clone(&drops))]);
    let iter = ShadowGuardDst::destructure(boxed);
    drop(iter);
    assert_eq!(drops.load(Ordering::Relaxed), 2);
}

#[test]
fn destructure_iterator_is_send_and_sync() {
    fn assert_send_sync<T: Send + Sync>() {}
    assert_send_sync::<DestructurePanicDstIter<u32>>();
}

// ── Generic DST and non-Copy slice tail serde deserialization ───────

#[derive(serde::Serialize)]
#[make_dst_factory(deserialize)]
struct GenericSerdeDst<T> {
    id: u32,
    items: [T],
}

#[derive(serde::Serialize, serde::Deserialize)]
struct GenericSerdeArcWrap<T> {
    #[serde(
        bound(deserialize = "T: serde::Deserialize<'de>"),
        deserialize_with = "GenericSerdeDst::<T>::deserialize_arc"
    )]
    inner: Arc<GenericSerdeDst<T>>,
}

#[test]
fn generic_and_non_copy_serde_round_trip() {
    let original: Box<GenericSerdeDst<String>> = GenericSerdeDst::build(9, vec!["alpha".to_string(), "beta".to_string()]);
    let json = serde_json::to_string(&*original).expect("serialize");

    let restored: Box<GenericSerdeDst<String>> = serde_json::from_str(&json).expect("deserialize");
    assert_eq!(restored.id, 9);
    assert_eq!(&restored.items, &["alpha".to_string(), "beta".to_string()]);

    let wrapped_json = format!(r#"{{"inner":{json}}}"#);
    let arc_wrap: GenericSerdeArcWrap<String> = serde_json::from_str(&wrapped_json).expect("deserialize arc");
    assert_eq!(arc_wrap.inner.id, 9);
    assert_eq!(&arc_wrap.inner.items, &["alpha".to_string(), "beta".to_string()]);
}

// ── Strict clippy and visibility lints on generated public items ────

pub mod strict_lints {
    #![deny(
        private_bounds,
        clippy::undocumented_unsafe_blocks,
        clippy::multiple_unsafe_ops_per_block,
        clippy::missing_panics_doc,
        clippy::missing_errors_doc
    )]

    use dst_factory::make_dst_factory;

    #[make_dst_factory(pub, clone, debug, eq, ord, hash, zeroable, deserialize, arena)]
    pub struct StrictSlice {
        pub id: u32,
        pub data: [u8],
    }

    #[make_dst_factory(pub, clone, debug, eq, ord, hash, deserialize, arena)]
    pub struct StrictStr {
        pub id: u32,
        pub text: str,
    }

    #[make_dst_factory(pub, debug, arena)]
    pub struct StrictTraitDst {
        pub id: u32,
        pub inner: dyn core::any::Any + Send + Sync,
    }
}

#[test]
fn strict_lint_module_compiles_and_runs() {
    let s = strict_lints::StrictSlice::build_from_slice(1, &[2, 3]);
    assert_eq!(s.id, 1);
    let t = strict_lints::StrictStr::build(2, "ok");
    assert_eq!(&t.text, "ok");
}

// ── ExactSizeIterator isize::MAX overflow drops header ──────────────

struct FakeMaxLenIter;

impl Iterator for FakeMaxLenIter {
    type Item = u64;
    fn next(&mut self) -> Option<u64> {
        None
    }
}

impl ExactSizeIterator for FakeMaxLenIter {
    fn len(&self) -> usize {
        usize::MAX
    }
}

struct DropFlag(Arc<AtomicUsize>);
impl Drop for DropFlag {
    fn drop(&mut self) {
        let _ = self.0.fetch_add(1, Ordering::Relaxed);
    }
}

#[make_dst_factory]
struct OverflowIterDst {
    hdr: DropFlag,
    items: [u64],
}

#[test]
fn iter_layout_overflow_panics_and_drops_header() {
    let drops = Arc::new(AtomicUsize::new(0));
    for mode in 0..3 {
        let d = Arc::clone(&drops);
        let res = std::panic::catch_unwind(move || match mode {
            0 => {
                let _ = OverflowIterDst::build(DropFlag(d), FakeMaxLenIter);
            }
            1 => {
                let _ = OverflowIterDst::build_arc(DropFlag(d), FakeMaxLenIter);
            }
            _ => {
                let _ = OverflowIterDst::build_rc(DropFlag(d), FakeMaxLenIter);
            }
        });
        assert!(res.is_err());
    }
    assert_eq!(drops.load(Ordering::Relaxed), 3);
}
