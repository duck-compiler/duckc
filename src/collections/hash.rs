//! Hash maps for small keys such as IDs and short names.
//! The hasher of the standard library protects against chosen keys, which costs time and is not needed here.

use std::collections::{HashMap, HashSet};
use std::hash::{BuildHasherDefault, Hasher};

pub type FxHashMap<K, V> = HashMap<K, V, BuildHasherDefault<FxHasher>>;
pub type FxHashSet<T> = HashSet<T, BuildHasherDefault<FxHasher>>;

/// Multiply and rotate, as in Firefox and rustc, with the factor of Fibonacci hashing.
#[derive(Clone, Copy, Debug, Default)]
pub struct FxHasher {
    state: u64,
}

/// 2^64 divided by the golden ratio, rounded to an odd number (Knuth, The Art of Computer Programming, vol. 3, section 6.4).
/// Spreads consecutive keys such as `DefId` and `Symbol` evenly.
const GOLDEN_RATIO_64_FACTOR: u64 = 0x9e37_79b9_7f4a_7c15;

impl FxHasher {
    /// The rotation moves the bits of earlier words to other positions.
    fn add(&mut self, word: u64) {
        self.state = (self.state.rotate_left(5) ^ word).wrapping_mul(GOLDEN_RATIO_64_FACTOR);
    }
}

impl Hasher for FxHasher {
    fn write(&mut self, bytes: &[u8]) {
        for chunk in bytes.chunks(8) {
            let mut word = [0; 8];
            word[..chunk.len()].copy_from_slice(chunk);
            self.add(u64::from_le_bytes(word));
        }
    }

    fn write_u8(&mut self, value: u8) {
        self.add(value.into());
    }

    fn write_u32(&mut self, value: u32) {
        self.add(value.into());
    }

    fn write_u64(&mut self, value: u64) {
        self.add(value);
    }

    fn write_usize(&mut self, value: usize) {
        self.add(value as u64);
    }

    // The table uses the highest and lowest bits, but the multiplication only mixes the high ones well.
    fn finish(&self) -> u64 {
        self.state.rotate_left(26)
    }
}
