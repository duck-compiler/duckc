//! Byte ranges in source files.

use std::ops::Range;

use super::FileId;

/// A byte range in one source file.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Span {
    pub file: FileId,
    /// Inclusive.
    pub start: u32,
    /// Exclusive.
    pub end: u32,
}

impl Span {
    pub fn new(file: FileId, start: u32, end: u32) -> Self {
        if start > end {
            bug!("span start {start} lies after its end {end}");
        }

        Self { file, start, end }
    }

    /// A zero-width span, for messages like "expected `;` here".
    pub fn empty_at(file: FileId, offset: u32) -> Self {
        Self::new(file, offset, offset)
    }

    /// The smallest span that contains both.
    pub fn cover(self, other: Span) -> Span {
        if self.file != other.file {
            bug!("cannot cover spans from different files: {self:?} and {other:?}");
        }

        Span::new(
            self.file,
            self.start.min(other.start),
            self.end.max(other.end),
        )
    }

    /// Whether a cursor at `offset` touches this span. The end is inclusive, because a cursor right after an identifier still refers to it.
    pub fn touches_offset(self, offset: u32) -> bool {
        self.start <= offset && offset <= self.end
    }

    pub fn contains(self, other: Span) -> bool {
        self.file == other.file && self.start <= other.start && other.end <= self.end
    }

    pub fn byte_range(self) -> Range<usize> {
        self.start as usize..self.end as usize
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::collections::TypedIndex;

    fn file() -> FileId {
        FileId::from_index(0)
    }

    #[test]
    fn cover_spans_both_inputs_in_any_order() {
        let left = Span::new(file(), 2, 5);
        let right = Span::new(file(), 8, 10);

        assert_eq!(left.cover(right), Span::new(file(), 2, 10));
        assert_eq!(right.cover(left), Span::new(file(), 2, 10));
    }

    #[test]
    fn touches_offset_includes_the_end() {
        let span = Span::new(file(), 4, 7);

        assert!(!span.touches_offset(3));
        assert!(span.touches_offset(4));
        assert!(span.touches_offset(7));
        assert!(!span.touches_offset(8));
    }

    #[test]
    #[should_panic(expected = "internal compiler error")]
    fn inverted_span_is_a_compiler_bug() {
        Span::new(file(), 5, 4);
    }
}
