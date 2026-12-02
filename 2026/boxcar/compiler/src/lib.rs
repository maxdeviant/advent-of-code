//! Boxcar: A programming language for Advent of Code 2026.

// `Value` contains closures whose scopes use `RefCell`, but functions hash by
// identity only, so values are safe to use as keys.
#![allow(clippy::mutable_key_type)]

pub mod builtins;
pub mod error;
pub mod eval;
pub mod program;
pub mod reader;
pub mod value;

pub use error::Error;
pub use program::Program;
