//! Containers that know nothing about Duck.

mod hash;
#[macro_use]
mod index_vec;

pub use hash::{FxHashMap, FxHashSet, FxHasher};
pub use index_vec::{IndexVec, TypedIndex};
