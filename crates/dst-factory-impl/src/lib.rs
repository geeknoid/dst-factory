//! Implementation of the `#[make_dst_factory]` procedural macro for `dst-factory`.
//!
//! This crate contains the parsing and code-generation logic behind `dst-factory`
//! as a regular library crate so it can be directly unit-tested and mutation-tested.

mod arena;
mod box_ops;
mod expand;
mod factory;
mod layout;
mod macro_args;
mod serde;
mod struct_info;
mod traits;

pub use expand::make_dst_factory;
