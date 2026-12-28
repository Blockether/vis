//! The search for repeated bytes of the encoder, with buffers that the next frame uses again.
//!
//! The matcher of `ruzstd` asks for 128 KiB and a table of 8 bytes for each input byte, also for a
//! payload of 1 KiB. This one asks for what a payload needs and finds the same matches, so a frame
//! has the same bytes.

use ruzstd::encoding::{CompressionLevel, Matcher, Sequence};

/// The largest block of a frame, which is also the window: a block has matches only in itself.
pub(super) const BLOCK: usize = 128 * 1024;
const MIN_MATCH: usize = 5;
const MIN_SLOTS: usize = 1024;
/// No position: a block is shorter.
const EMPTY: u32 = u32::MAX;

type Key = [u8; MIN_MATCH];

#[derive(Default)]
pub(super) struct Blocks {
    /// The bytes that the encoder has not asked for.
    left: usize,
    /// How many blocks of this frame were searched.
    searched: usize,
    /// The last block. The encoder has written it when it asks for the next one.
    block: Vec<u8>,
    /// The first position of each hash.
    slots: Vec<u32>,
}

impl Blocks {
    /// Start a frame of `size` bytes.
    pub(super) fn start(&mut self, size: usize) {
        self.left = size;
        self.searched = 0;
    }
}

/// The slot of 5 bytes in a table with `1 << bits` slots.
fn slot(key: Key, bits: u32) -> usize {
    const FACTOR: u64 = 0x00CF_3BCC_DCAB;
    let hash = key.iter().zip([24, 32, 40, 48, 56]);
    let hash = hash.fold(0, |hash, (byte, shift)| {
        hash ^ (u64::from(*byte) << shift).wrapping_mul(FACTOR)
    });
    hash.unbounded_shr(u64::BITS.saturating_sub(bits)) as usize
}

fn same_start(a: &[u8], b: &[u8]) -> usize {
    let words = a.as_chunks::<8>().0.iter().zip(b.as_chunks::<8>().0);
    let same = words.take_while(|(a, b)| a == b).count().saturating_mul(8);
    let rest = a.iter().skip(same).zip(b.iter().skip(same));
    same.saturating_add(rest.take_while(|(a, b)| a == b).count())
}

impl Matcher for Blocks {
    /// One byte more than the rest of the frame: the encoder ends a frame at a block that is not full.
    fn get_next_space(&mut self) -> Vec<u8> {
        let mut space = std::mem::take(&mut self.block);
        space.resize(BLOCK.min(self.left.saturating_add(1)), 0);
        self.left = self.left.saturating_sub(space.len());
        space
    }

    fn get_last_space(&mut self) -> &[u8] {
        &self.block
    }

    fn commit_space(&mut self, space: Vec<u8>) {
        self.block = space;
    }

    /// No later block looks into this one.
    fn skip_matching(&mut self) {
        self.searched = self.searched.saturating_add(1);
    }

    fn start_matching(&mut self, mut found: impl for<'a> FnMut(Sequence<'a>)) {
        let text = &self.block[..];
        // The size of the table decides which matches it loses, so it is part of the frame bytes.
        let size = match self.searched {
            0 | 1 => text.len().next_power_of_two().max(MIN_SLOTS),
            _ => BLOCK,
        };
        self.searched = self.searched.saturating_add(1);
        if self.slots.len() < size {
            self.slots.resize(size, EMPTY);
        }
        let slots = self.slots.get_mut(..size).unwrap_or_default();
        slots.fill(EMPTY);
        let (mut at, mut literals) = (0_usize, 0);
        while let Some(rest) = text.get(at..)
            && let Some(key) = rest.first_chunk()
            && let Some(first) = slots.get_mut(slot(*key, size.ilog2()))
        {
            let from = *first as usize;
            if *first == EMPTY {
                *first = at as u32;
            }
            let length = text.get(from..at).map_or(0, |seen| same_start(seen, rest));
            if length < MIN_MATCH {
                at = at.saturating_add(1);
                continue;
            }
            let inside = length.saturating_sub(MIN_MATCH - 1);
            for (key, position) in rest.windows(MIN_MATCH).take(inside).zip(at as u32..) {
                if let Some(key) = key.first_chunk()
                    && let Some(first) = slots.get_mut(slot(*key, size.ilog2()))
                    && *first == EMPTY
                {
                    *first = position;
                }
            }
            found(Sequence::Triple {
                literals: text.get(literals..at).unwrap_or_default(),
                offset: at.saturating_sub(from),
                match_len: length,
            });
            at = at.saturating_add(length);
            literals = at;
        }
        let rest = text.get(literals..).unwrap_or_default();
        if !rest.is_empty() {
            found(Sequence::Literals { literals: rest });
        }
    }

    fn reset(&mut self, _: CompressionLevel) {}

    fn window_size(&self) -> u64 {
        BLOCK as u64
    }
}
