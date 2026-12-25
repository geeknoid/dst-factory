# Changelog

## 0.9.1 - 2026-12-24

- Established `Arc`/`Rc` ownership before freeing the source `Box` in `into_arc`/`into_rc` so destination values are dropped if a custom allocator panics in `deallocate`
- Hardened destructurer iterator `Drop` to drop remaining elements via a local guard if an element's `Drop::drop` panics, without shadowing user tail types
- Included explicit `#[repr(align(N))]` (including trailing commas) in `dyn Trait` layout overflow checks
- Preserved raw identifiers (such as `r#type`) as custom `Box` factory names
- Enforced 100% `cargo-gamma` mutation score in CI and switched release publishing to `cargo publish --workspace --locked`

## 0.9.0 - 2026-12-24

- Added `core::alloc::Allocator` support for `Box<T, A>` (`*_in` factories, allocator-generic `destructure`/`*Iter`, `Clone`, and `into_arc`/`into_rc`)
- Fixed soundness bugs in generated code: preserved `dyn Trait` lifetime and `Send`/`Sync` bounds, replaced `header_layout` with `Layout::for_value_raw` for `#[repr(C)]`/`#[repr(align)]`/`#[repr(packed)]` structs, eliminated slice/str wide-pointer `transmute`s, and made `Drop` cleanup and `into_arc`/`into_rc` panic-safe
- Improved `serde` support: forwarded struct generics, supported non-`Copy` slice tails, enabled borrowed `Cow<str>` in `no_std`, and consolidated generated shadow structs
- Improved runtime and compile-time performance: added `Iterator::size_hint` and `Send`/`Sync` on destructurer iterators, used `alloc_zeroed` for zeroed `Arc`/`Rc` buffers, cloned `[T]` tails directly, switched `syn` to the `derive` feature, and emitted aligned pointer operations for non-packed structs
- Split macro code generation into `dst-factory-impl` so the workspace supports direct unit/expansion tests and `cargo-gamma` mutation testing
- Bumped MSRV to Rust 1.100.0, updated dependencies, expanded test and doc coverage, and upgraded CI tooling (`cargo-gamma`, `cargo-spellotron`, `cargo-unused-deps`, hardened `deny.toml`, `--locked` builds, and SHA-pinned GitHub Actions)

## 0.8.0 - 2026-06-30

- Add support for arena-based allocations.

## 0.7.0 - 2026-03-15

- Add support for zero-initialized slices

## 0.6.0 - 2026-03-14

- Add support for factories that return Arc<T> and Rc<T>, in addition to the existing Box<T>.

- Add support to implement the Debug, Eq, PartialEq, and Hash traits for the DST.

- Fix serde use in no_std.

- Speed up deserialization for string tails by often avoiding an intermediate alloc during deserialization.

## 0.5.0 - 2026-02-18

- Fixed soundness bug: trait object factory now correctly `mem::forget`s the source value after copying into the DST, preventing double-free when the concrete type owns heap data
- Fixed destructurer iterator `Drop` to drop remaining un-yielded elements before deallocating, preventing resource leaks when the iterator is not fully consumed
- Fixed `std::mem::forget` to `core::mem::forget` for `no_std` compatibility
- Replaced `addr_of_mut!` macro with `&raw mut` syntax for consistency with Rust 2024 edition
- Added `ExactSizeIterator` implementation for the destructurer iterator
- Added `Debug` implementation for the destructurer iterator
- Added opt-in `clone` flag that generates a `Clone` implementation for `Box<T>` (supported for `str` and `[T]` tails, not `dyn Trait`)

## 0.4.0 - 2026-02-17

- Added support for serde deserialization
- Update MSRV and use latest dependencies
- Revamp CI stuff to be more thorough

## 0.3.0 - 2025-09-14

- Add dst slice destructurer

## 0.2.0 - 2025-06-06

- Added change log - ([9320c80](https://github.com/geeknoid/dst-factory/commit/9320c80ba0059e7522e18ba220947ff4d285bfd3))
- Simplify MacroArgs code a bit - ([04203f2](https://github.com/geeknoid/dst-factory/commit/04203f22b76bd14247ca1dfc287cd57b82c306c3))
- Improve some error diagnostics - ([2ef5d34](https://github.com/geeknoid/dst-factory/commit/2ef5d3449fd6d156fe870f708c9d6413f1577704))
- Add support for tuple structs - ([0683ef3](https://github.com/geeknoid/dst-factory/commit/0683ef38152b36c70510380e8ab6dce481cf5897))
- Enable and fix more lints - ([20c3fbf](https://github.com/geeknoid/dst-factory/commit/20c3fbfb169628e6bb32f71f8ff5998f1f7311ea))

## 0.1.0 - 2025-06-03

Initial release
