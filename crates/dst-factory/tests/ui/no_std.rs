#![no_std]
#![expect(dead_code, reason = "compile-pass test for genuine no_std macro expansion")]

// Link std under a different name solely for trybuild's binary panic handler and
// global allocator; `::std::...` remains unresolved, so any accidental `::std::`
// path emitted by `#[make_dst_factory(no_std)]` fails compilation.
extern crate alloc;
extern crate std as _std;

use alloc::boxed::Box;
use alloc::rc::Rc;
use alloc::sync::Arc;
use dst_factory::make_dst_factory;

#[make_dst_factory(no_std, clone, debug, eq, ord, hash)]
struct NoStdStr {
    id: i32,
    data: str,
}

#[make_dst_factory(no_std, clone, debug, eq, ord, hash)]
struct NoStdArray {
    id: i32,
    data: [u32],
}

trait NoStdTrait {
    fn value(&self) -> u32;
}

struct Impl(u32);
impl NoStdTrait for Impl {
    fn value(&self) -> u32 {
        self.0
    }
}

#[make_dst_factory(no_std)]
struct NoStdDyn {
    id: u8,
    inner: dyn NoStdTrait,
}

pub fn exercise_no_std() {
    let s: Box<NoStdStr> = NoStdStr::build(1, "hello");
    let _ = s.clone();
    let _: Arc<NoStdStr> = NoStdStr::into_arc(s);
    let _: Rc<NoStdStr> = NoStdStr::build_rc(2, "world");

    let a: Box<NoStdArray> = NoStdArray::build_from_slice(3, &[1, 2, 3]);
    let _ = a.clone();
    let _: Rc<NoStdArray> = NoStdArray::into_rc(a);

    let _: Box<NoStdDyn> = NoStdDyn::build(4, Impl(9));
}

fn main() {
    exercise_no_std();
}
