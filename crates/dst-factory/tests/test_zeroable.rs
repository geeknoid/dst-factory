use core::sync::atomic::{AtomicUsize, Ordering};
use std::alloc::Global;
use std::rc::Rc;
use std::sync::Arc;

use dst_factory::make_dst_factory;

#[make_dst_factory(zeroable)]
struct ZeroableBuffer {
    current_index: usize,
    payload: [u8],
}

#[test]
fn zeroed_box_basic() {
    let buf: Box<ZeroableBuffer> = ZeroableBuffer::build_zeroed(0, 1024);
    assert_eq!(buf.current_index, 0);
    assert_eq!(buf.payload.len(), 1024);
    assert!(buf.payload.iter().all(|&b| b == 0));
}

#[test]
fn zeroed_box_empty() {
    let buf: Box<ZeroableBuffer> = ZeroableBuffer::build_zeroed(42, 0);
    assert_eq!(buf.current_index, 42);
    assert_eq!(buf.payload, []);
}

#[test]
fn zeroed_arc() {
    let buf: Arc<ZeroableBuffer> = ZeroableBuffer::build_arc_zeroed(0, 512);
    assert_eq!(buf.payload.len(), 512);
    assert!(buf.payload.iter().all(|&b| b == 0));
    assert_eq!(Arc::strong_count(&buf), 1);
}

#[test]
fn zeroed_rc() {
    let buf: Rc<ZeroableBuffer> = ZeroableBuffer::build_rc_zeroed(0, 256);
    assert_eq!(buf.payload.len(), 256);
    assert!(buf.payload.iter().all(|&b| b == 0));
    assert_eq!(Rc::strong_count(&buf), 1);
}

// ── isize::MAX overflow panics and header cleanup ──

struct OverflowHeader {
    drops: Arc<AtomicUsize>,
}

impl Drop for OverflowHeader {
    fn drop(&mut self) {
        let _ = self.drops.fetch_add(1, Ordering::Relaxed);
    }
}

#[expect(dead_code, reason = "only constructed in overflow panic tests")]
#[make_dst_factory(zeroable)]
struct OverflowZeroable {
    header: OverflowHeader,
    payload: [u64],
}

#[test]
fn zeroed_layout_overflow_panics_and_drops_header() {
    let drops = Arc::new(AtomicUsize::new(0));

    for mode in 0..4 {
        let d = Arc::clone(&drops);
        let result = std::panic::catch_unwind(move || {
            let hdr = OverflowHeader { drops: d };
            match mode {
                0 => {
                    let _ = OverflowZeroable::build_zeroed(hdr, usize::MAX);
                }
                1 => {
                    let _ = OverflowZeroable::build_zeroed_in(hdr, usize::MAX, Global);
                }
                2 => {
                    let _ = OverflowZeroable::build_arc_zeroed(hdr, usize::MAX);
                }
                _ => {
                    let _ = OverflowZeroable::build_rc_zeroed(hdr, usize::MAX);
                }
            }
        });
        assert!(result.is_err());
    }

    assert_eq!(drops.load(Ordering::Relaxed), 4);
}
