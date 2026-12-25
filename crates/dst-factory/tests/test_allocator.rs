//! Integration tests for `core::alloc::Allocator` support on `Box<T, A>`.

use core::alloc::{AllocError, Allocator, Layout};
use core::cell::Cell;
use core::ptr::NonNull;
use core::sync::atomic::{AtomicUsize, Ordering};
use dst_factory::make_dst_factory;
use std::alloc::Global;
use std::rc::Rc;
use std::sync::Arc;

#[derive(Default)]
struct AllocStats {
    allocs: Cell<usize>,
    zeroed_allocs: Cell<usize>,
    deallocs: Cell<usize>,
    live_bytes: Cell<usize>,
}

#[derive(Clone, Default)]
struct TrackingAllocator {
    stats: Rc<AllocStats>,
}

impl TrackingAllocator {
    fn allocs(&self) -> usize {
        self.stats.allocs.get()
    }

    fn zeroed_allocs(&self) -> usize {
        self.stats.zeroed_allocs.get()
    }

    fn deallocs(&self) -> usize {
        self.stats.deallocs.get()
    }

    fn live_bytes(&self) -> usize {
        self.stats.live_bytes.get()
    }
}

#[expect(unsafe_code, reason = "custom Allocator implementation for allocator tests")]
// SAFETY: Delegates directly to `std::alloc::Global` and only records counts.
unsafe impl Allocator for TrackingAllocator {
    fn allocate(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
        let ptr = Global.allocate(layout)?;
        if layout.size() != 0 {
            self.stats.allocs.set(self.stats.allocs.get() + 1);
            self.stats.live_bytes.set(self.stats.live_bytes.get() + layout.size());
        }
        Ok(ptr)
    }

    fn allocate_zeroed(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
        let ptr = Global.allocate_zeroed(layout)?;
        if layout.size() != 0 {
            self.stats.zeroed_allocs.set(self.stats.zeroed_allocs.get() + 1);
            self.stats.live_bytes.set(self.stats.live_bytes.get() + layout.size());
        }
        Ok(ptr)
    }

    unsafe fn deallocate(&self, ptr: NonNull<u8>, layout: Layout) {
        if layout.size() != 0 {
            self.stats.deallocs.set(self.stats.deallocs.get() + 1);
            self.stats.live_bytes.set(self.stats.live_bytes.get() - layout.size());
        }
        // SAFETY: Caller upholds `Allocator::deallocate` preconditions for `ptr` and `layout`.
        unsafe { Global.deallocate(ptr, layout) };
    }
}

// ── str tail ────────────────────────────────────────────────────────

#[make_dst_factory(clone, debug, eq)]
struct NamedStr {
    id: u32,
    text: str,
}

#[test]
fn str_build_in_and_clone() {
    let alloc = TrackingAllocator::default();

    {
        let a: Box<NamedStr, TrackingAllocator> = NamedStr::build_in(1, "hello world", alloc.clone());
        assert_eq!(alloc.allocs(), 1);
        assert_eq!(a.id, 1);
        assert_eq!(&a.text, "hello world");

        let b: Box<NamedStr, TrackingAllocator> = a.clone();
        assert_eq!(alloc.allocs(), 2);
        assert_eq!(*a, *b);
    }

    assert_eq!(alloc.deallocs(), 2);
    assert_eq!(alloc.live_bytes(), 0);
}

// ── slice tail: build_in, build_from_slice_in, destroy, clone ───────

#[make_dst_factory(clone, debug, eq)]
struct SliceStruct {
    tag: u16,
    items: [u32],
}

#[test]
fn slice_build_in_from_slice_in_and_clone() {
    let alloc = TrackingAllocator::default();

    {
        let a: Box<SliceStruct, TrackingAllocator> = SliceStruct::build_in(7, vec![10, 20, 30], alloc.clone());
        let b: Box<SliceStruct, TrackingAllocator> = SliceStruct::build_from_slice_in(7, &[10, 20, 30], alloc.clone());
        let c: Box<SliceStruct, TrackingAllocator> = a.clone();

        assert_eq!(alloc.allocs(), 3);
        assert_eq!(*a, *b);
        assert_eq!(*a, *c);
    }

    assert_eq!(alloc.deallocs(), 3);
    assert_eq!(alloc.live_bytes(), 0);
}

#[test]
fn slice_destroy_with_custom_allocator_full_and_partial() {
    let alloc = TrackingAllocator::default();

    // Full consumption
    {
        let boxed = SliceStruct::build_from_slice_in(42, &[1, 2, 3, 4], alloc.clone());
        assert_eq!(alloc.allocs(), 1);

        let (tag, iter) = SliceStruct::destructure(boxed);
        assert_eq!(tag, 42);
        assert_eq!(iter.len(), 4);
        assert_eq!(alloc.deallocs(), 0);

        let collected: Vec<u32> = iter.collect();
        assert_eq!(collected, vec![1, 2, 3, 4]);
    }
    assert_eq!(alloc.deallocs(), 1);
    assert_eq!(alloc.live_bytes(), 0);

    // Partial consumption (iterator dropped early)
    {
        let boxed = SliceStruct::build_from_slice_in(99, &[5, 6, 7], alloc.clone());
        let (tag, mut iter) = SliceStruct::destructure(boxed);
        assert_eq!(tag, 99);
        assert_eq!(iter.next(), Some(5));
        drop(iter);
    }
    assert_eq!(alloc.deallocs(), 2);
    assert_eq!(alloc.live_bytes(), 0);

    // Default allocator type parameter on `*Iter` remains backwards-compatible
    let global_boxed = SliceStruct::build_from_slice(1, &[8, 9]);
    let (_, iter): (u16, SliceStructIter) = SliceStruct::destructure(global_boxed);
    assert_eq!(iter.collect::<Vec<_>>(), vec![8, 9]);
}

// ── trait object tail ───────────────────────────────────────────────

trait Greeter {
    fn greet(&self) -> &'static str;
}

struct DropGreeter {
    msg: &'static str,
    drops: Rc<Cell<usize>>,
}

impl Greeter for DropGreeter {
    fn greet(&self) -> &'static str {
        self.msg
    }
}

impl Drop for DropGreeter {
    fn drop(&mut self) {
        self.drops.set(self.drops.get() + 1);
    }
}

#[make_dst_factory]
struct TraitStruct {
    code: u8,
    greeter: dyn Greeter,
}

#[test]
fn trait_object_build_in_drops_and_deallocates() {
    let alloc = TrackingAllocator::default();
    let drops = Rc::new(Cell::new(0));

    {
        let boxed: Box<TraitStruct, TrackingAllocator> = TraitStruct::build_in(
            5,
            DropGreeter {
                msg: "hi",
                drops: Rc::clone(&drops),
            },
            alloc.clone(),
        );
        assert_eq!(alloc.allocs(), 1);
        assert_eq!(boxed.code, 5);
        assert_eq!(boxed.greeter.greet(), "hi");
        assert_eq!(drops.get(), 0);
    }

    assert_eq!(drops.get(), 1);
    assert_eq!(alloc.deallocs(), 1);
    assert_eq!(alloc.live_bytes(), 0);
}

// ── zeroable tail ───────────────────────────────────────────────────

#[make_dst_factory(zeroable)]
struct ZeroedStruct {
    header: u64,
    payload: [u32],
}

#[test]
fn zeroed_build_in_uses_allocate_zeroed() {
    let alloc = TrackingAllocator::default();

    {
        let boxed: Box<ZeroedStruct, TrackingAllocator> = ZeroedStruct::build_zeroed_in(0xDEAD_BEEF, 8, alloc.clone());
        assert_eq!(alloc.zeroed_allocs(), 1);
        assert_eq!(alloc.allocs(), 0);
        assert_eq!(boxed.header, 0xDEAD_BEEF);
        assert_eq!(&boxed.payload, &[0u32; 8]);
    }

    assert_eq!(alloc.deallocs(), 1);
    assert_eq!(alloc.live_bytes(), 0);
}

// ── into_arc / into_rc from custom-allocator Box ────────────────────

#[test]
fn into_arc_and_into_rc_deallocate_custom_box() {
    let alloc = TrackingAllocator::default();

    let boxed_for_arc = NamedStr::build_in(11, "to-arc", alloc.clone());
    assert_eq!(alloc.allocs(), 1);
    let arc = NamedStr::into_arc(boxed_for_arc);
    assert_eq!(alloc.deallocs(), 1);
    assert_eq!(alloc.live_bytes(), 0);
    assert_eq!(arc.id, 11);
    assert_eq!(&arc.text, "to-arc");

    let rc_source = NamedStr::build_in(22, "to-rc", alloc.clone());
    assert_eq!(alloc.allocs(), 2);
    let rc = NamedStr::into_rc(rc_source);
    assert_eq!(alloc.deallocs(), 2);
    assert_eq!(alloc.live_bytes(), 0);
    assert_eq!(rc.id, 22);
    assert_eq!(&rc.text, "to-rc");
}

#[derive(Clone)]
struct PanicOnDeallocAllocator(TrackingAllocator);

#[expect(unsafe_code, reason = "custom Allocator implementation for unwind tests")]
// SAFETY: Delegates directly to `TrackingAllocator` and panics after freeing.
unsafe impl Allocator for PanicOnDeallocAllocator {
    fn allocate(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
        self.0.allocate(layout)
    }

    #[expect(clippy::panic, reason = "intentionally simulates a panicking custom allocator deallocate")]
    unsafe fn deallocate(&self, ptr: NonNull<u8>, layout: Layout) {
        // SAFETY: Forwarded from the `Allocator::deallocate` contract.
        unsafe { self.0.deallocate(ptr, layout) };
        panic!("source deallocate boom");
    }
}

struct TrackedDrop(Arc<AtomicUsize>);

impl Drop for TrackedDrop {
    fn drop(&mut self) {
        let _ = self.0.fetch_add(1, Ordering::Relaxed);
    }
}

#[make_dst_factory]
struct UnwindTransferDst<T> {
    header: TrackedDrop,
    items: [T],
}

#[test]
fn into_arc_and_into_rc_drop_destination_when_source_deallocate_panics() {
    for to_arc in [true, false] {
        let inner = TrackingAllocator::default();
        let alloc = PanicOnDeallocAllocator(inner.clone());
        let header_drops = Arc::new(AtomicUsize::new(0));
        let tail_drops = Arc::new(AtomicUsize::new(0));

        let boxed = UnwindTransferDst::<TrackedDrop>::build_in(
            TrackedDrop(Arc::clone(&header_drops)),
            [TrackedDrop(Arc::clone(&tail_drops)), TrackedDrop(Arc::clone(&tail_drops))],
            alloc,
        );

        let res = std::panic::catch_unwind(core::panic::AssertUnwindSafe(move || {
            if to_arc {
                let _ = UnwindTransferDst::into_arc(boxed);
            } else {
                let _ = UnwindTransferDst::into_rc(boxed);
            }
        }));

        assert!(res.is_err());
        assert_eq!(header_drops.load(Ordering::Relaxed), 1);
        assert_eq!(tail_drops.load(Ordering::Relaxed), 2);
        assert_eq!(inner.deallocs(), 1);
        assert_eq!(inner.live_bytes(), 0);
    }
}

// ── iterator panic cleanup with custom allocator ────────────────────

static PANIC_ELEM_DROPS: AtomicUsize = AtomicUsize::new(0);

struct PanicDropElem;

impl Drop for PanicDropElem {
    fn drop(&mut self) {
        let _ = PANIC_ELEM_DROPS.fetch_add(1, Ordering::Relaxed);
    }
}

struct PanicAfterTwo {
    produced: usize,
}

impl Iterator for PanicAfterTwo {
    type Item = PanicDropElem;
    fn next(&mut self) -> Option<PanicDropElem> {
        assert!(self.produced != 2, "iterator boom");
        self.produced += 1;
        Some(PanicDropElem)
    }
}

impl ExactSizeIterator for PanicAfterTwo {
    fn len(&self) -> usize {
        5
    }
}

#[make_dst_factory]
struct DropSliceStruct<T> {
    id: u32,
    elems: [T],
}

#[test]
fn iter_panic_deallocates_from_custom_allocator() {
    PANIC_ELEM_DROPS.store(0, Ordering::Relaxed);
    let alloc = TrackingAllocator::default();
    let alloc_for_panic = alloc.clone();

    let result = std::panic::catch_unwind(core::panic::AssertUnwindSafe(move || {
        let _ = DropSliceStruct::<PanicDropElem>::build_in(1, PanicAfterTwo { produced: 0 }, alloc_for_panic);
    }));

    assert!(result.is_err());
    assert_eq!(PANIC_ELEM_DROPS.load(Ordering::Relaxed), 2);
    assert_eq!(alloc.allocs(), 1);
    assert_eq!(alloc.deallocs(), 1);
    assert_eq!(alloc.live_bytes(), 0);
}

// ── zero-sized DST with custom allocator ────────────────────────────

#[make_dst_factory(zeroable, clone)]
struct ZstDst {
    data: [()],
}

#[test]
fn zst_dst_with_custom_allocator() {
    let alloc = TrackingAllocator::default();

    let a = ZstDst::build_in([(), (), ()], alloc.clone());
    assert_eq!(a.data.len(), 3);
    let b = a.clone();
    assert_eq!(a.data.len(), 3);
    assert_eq!(b.data.len(), 3);
    let c = ZstDst::build_from_slice_in(&[(), ()], alloc.clone());
    assert_eq!(c.data.len(), 2);
    let d = ZstDst::build_zeroed_in(4, alloc.clone());
    assert_eq!(d.data.len(), 4);

    let iter = ZstDst::destructure(d);
    assert_eq!(iter.len(), 4);
    assert_eq!(iter.count(), 4);

    assert_eq!(alloc.allocs(), 0);
    assert_eq!(alloc.zeroed_allocs(), 0);
    assert_eq!(alloc.live_bytes(), 0);
}

#[make_dst_factory]
struct ConstGenericCollision<const A: usize> {
    header: [u8; A],
    tail: [u8],
}

#[test]
fn const_generic_a_does_not_collide() {
    let alloc = TrackingAllocator::default();
    let boxed = ConstGenericCollision::<4>::build_from_slice_in([1, 2, 3, 4], &[5, 6], alloc.clone());
    assert_eq!(boxed.header, [1, 2, 3, 4]);
    assert_eq!(&boxed.tail, &[5, 6]);
    drop(boxed);
    assert_eq!(alloc.live_bytes(), 0);
}

// ── name collision resistance (generic `A` and field `alloc`) ───────

#[make_dst_factory(clone, zeroable)]
struct CollisionTest<A> {
    alloc: u32,
    data: [A],
}

#[test]
fn generic_a_and_alloc_field_do_not_collide() {
    let allocator = TrackingAllocator::default();

    {
        let a = CollisionTest::<u8>::build_in(123, vec![1, 2, 3], allocator.clone());
        let b = CollisionTest::<u8>::build_from_slice_in(456, &[4, 5], allocator.clone());
        let c = CollisionTest::<u8>::build_zeroed_in(789, 3, allocator.clone());
        let d = a.clone();

        assert_eq!(a.alloc, 123);
        assert_eq!(b.alloc, 456);
        assert_eq!(c.alloc, 789);
        assert_eq!(&c.data, &[0, 0, 0]);
        assert_eq!(d.alloc, 123);

        let (hdr, iter) = CollisionTest::destructure(b);
        assert_eq!(hdr, 456);
        assert_eq!(iter.collect::<Vec<_>>(), vec![4, 5]);
    }

    assert_eq!(allocator.live_bytes(), 0);
}
