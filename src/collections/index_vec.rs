//! Vectors with typed indices, so a `FileId` cannot index expressions.

use std::fmt;
use std::marker::PhantomData;
use std::ops::{Index, IndexMut};

/// Implement it with `define_index!`.
pub trait TypedIndex: Copy + Eq {
    fn from_index(index: usize) -> Self;
    fn index(self) -> usize;
}

/// Defines a `u32` index type.
macro_rules! define_index {
    ($(#[$meta:meta])* $visibility:vis struct $name:ident;) => {
        $(#[$meta])*
        #[derive(Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Debug)]
        $visibility struct $name(u32);

        impl $crate::collections::TypedIndex for $name {
            fn from_index(index: usize) -> Self {
                match u32::try_from(index) {
                    Ok(raw) => Self(raw),
                    Err(_) => bug!("too many {} values: {index}", stringify!($name)),
                }
            }

            fn index(self) -> usize {
                self.0 as usize
            }
        }
    };
}

pub struct IndexVec<I: TypedIndex, T> {
    raw: Vec<T>,
    index_type: PhantomData<fn(I) -> I>,
}

impl<I: TypedIndex, T> IndexVec<I, T> {
    pub fn new() -> Self {
        Self {
            raw: Vec::new(),
            index_type: PhantomData,
        }
    }

    pub fn push(&mut self, value: T) -> I {
        let new_id = I::from_index(self.raw.len());
        self.raw.push(value);
        new_id
    }

    pub fn iter_enumerated(&self) -> impl Iterator<Item = (I, &T)> {
        self.raw
            .iter()
            .enumerate()
            .map(|(position, value)| (I::from_index(position), value))
    }
}

impl<I: TypedIndex, T> Default for IndexVec<I, T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<I: TypedIndex, T: Clone> Clone for IndexVec<I, T> {
    fn clone(&self) -> Self {
        Self {
            raw: self.raw.clone(),
            index_type: PhantomData,
        }
    }
}

impl<I: TypedIndex, T: fmt::Debug> fmt::Debug for IndexVec<I, T> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.debug_list().entries(&self.raw).finish()
    }
}

impl<I: TypedIndex, T> Index<I> for IndexVec<I, T> {
    type Output = T;

    fn index(&self, id: I) -> &T {
        match self.raw.get(id.index()) {
            Some(value) => value,
            None => bug!(
                "ID {} out of bounds (length {})",
                id.index(),
                self.raw.len()
            ),
        }
    }
}

impl<I: TypedIndex, T> IndexMut<I> for IndexVec<I, T> {
    fn index_mut(&mut self, id: I) -> &mut T {
        let length = self.raw.len();
        match self.raw.get_mut(id.index()) {
            Some(value) => value,
            None => bug!("ID {} out of bounds (length {length})", id.index()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    define_index! {
        struct ExampleId;
    }

    #[test]
    fn push_returns_ids_that_index_the_pushed_values() {
        let mut names: IndexVec<ExampleId, &str> = IndexVec::new();
        let first = names.push("first");
        let second = names.push("second");

        assert_eq!(names[first], "first");
        assert_eq!(names[second], "second");

        assert_eq!(
            names.iter_enumerated().collect::<Vec<_>>(),
            vec![(first, &"first"), (second, &"second")]
        );
    }

    #[test]
    #[should_panic(expected = "internal compiler error")]
    fn indexing_with_a_foreign_id_is_a_compiler_bug() {
        let names: IndexVec<ExampleId, &str> = IndexVec::new();
        let _ = names[ExampleId::from_index(3)];
    }
}
