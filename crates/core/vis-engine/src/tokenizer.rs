//! Portable o200k_base tokenizer. Load the verified vocabulary only when needed.

use std::{
    cmp::Reverse,
    collections::{BinaryHeap, HashMap},
};
use vis_codec::{etag::sha256_hex, storage::base64_decode};
use vis_providers::ports::TokenizerPort;

pub const VOCABULARY_LIMIT: usize = 4_000_000;
pub const CATEGORY_LIMIT: usize = 32_768;
const SHA256: &str = "446a9538cb6c348e3516120d7c08b09f57c36495e2acfffe59a5bf8b0cfb1a2d";
const CATEGORY_SHA256: &str = "62c7cf10b74d997863ce6f4373390aa40e854b13f7f024ab30eb0c99c0d885cc";

struct Categories(Vec<u32>);

impl Categories {
    fn parse(text: &str) -> Option<Self> {
        let values = text
            .lines()
            .map(|line| u32::from_str_radix(line, 16))
            .collect::<Result<Vec<_>, _>>()
            .ok()?;
        (values.first() == Some(&0)).then_some(Self(values))
    }

    fn flags(&self, ch: char) -> u32 {
        if ch.is_ascii() {
            return match ch {
                'A'..='Z' => 5,
                'a'..='z' => 9,
                '0'..='9' => 2,
                _ => 0,
            };
        }
        let i = self
            .0
            .partition_point(|boundary| boundary >> 4 <= ch as u32);
        i.checked_sub(1)
            .and_then(|i| self.0.get(i))
            .map_or(0, |boundary| boundary & 15)
    }
}

pub struct O200k {
    ranks: HashMap<Vec<u8>, u32>,
    categories: Categories,
}

impl std::fmt::Debug for O200k {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("O200k").finish_non_exhaustive()
    }
}

impl O200k {
    /// Verify the two pinned assets before parsing either one.
    pub fn from_bytes(vocabulary: &[u8], table: &[u8]) -> Option<Self> {
        if vocabulary.len() > VOCABULARY_LIMIT
            || table.len() > CATEGORY_LIMIT
            || sha256_hex(vocabulary) != SHA256
            || sha256_hex(table) != CATEGORY_SHA256
        {
            return None;
        }
        let mut ranks = HashMap::with_capacity(200_000);
        for (i, line) in std::str::from_utf8(vocabulary).ok()?.lines().enumerate() {
            let (base64, rank) = line.split_once(' ')?;
            if rank.parse::<usize>().ok() != Some(i)
                || ranks.insert(base64_decode(base64)?, i as u32).is_some()
            {
                return None;
            }
        }
        let categories = Categories::parse(std::str::from_utf8(table).ok()?)?;
        Some(Self { ranks, categories })
    }

    #[expect(
        clippy::indexing_slicing,
        reason = "each index is at most piece.len(); next has piece.len() slots and previous one more"
    )]
    fn piece_count(&self, piece: &[u8]) -> u64 {
        if self.ranks.contains_key(piece) {
            return 1;
        }
        let end = piece.len();
        let mut next: Vec<_> = (1..=end).collect();
        let mut previous: Vec<_> = (0..=end).map(|i: usize| i.wrapping_sub(1)).collect();
        // Rank first, then leftmost pair for equal ranks. Old joins stay in the
        // heap until popped, but only current neighbors can form a token.
        let mut heap = BinaryHeap::new();
        let enqueue = |heap: &mut BinaryHeap<_>, left, next: &[usize]| {
            let middle = next[left];
            if middle < end {
                let right = next[middle];
                if let Some(&rank) = self.ranks.get(&piece[left..right]) {
                    heap.push(Reverse((rank, left, middle, right)));
                }
            }
        };
        for i in 0..end {
            enqueue(&mut heap, i, &next);
        }
        let mut count = end as u64;
        while let Some(Reverse((_, left, middle, right))) = heap.pop() {
            if next[left] != middle || next[middle] != right {
                continue;
            }
            next[left] = right;
            next[middle] = end;
            previous[right] = left;
            count -= 1;
            if left != 0 {
                enqueue(&mut heap, previous[left], &next);
            }
            enqueue(&mut heap, left, &next);
        }
        count
    }
}

impl TokenizerPort for O200k {
    fn count(&self, encoding: &str, text: &str) -> Option<u64> {
        if encoding != "o200k_base" {
            return None;
        }
        let units: Vec<_> = text
            .char_indices()
            .map(|(byte, ch)| Unit::new(byte, ch, self.categories.flags(ch)))
            .collect();
        let mut i = 0;
        let mut count = 0;
        while i < units.len() {
            let next = piece_end(&units, i);
            let end = units.get(next).map_or(text.len(), |unit| unit.byte);
            count += self.piece_count(
                units
                    .get(i)
                    .and_then(|unit| text.as_bytes().get(unit.byte..end))
                    .unwrap_or_default(),
            );
            i = next;
        }
        Some(count)
    }
}

struct Unit {
    byte: usize,
    ch: char,
    letter: bool,
    number: bool,
    upper_group: bool,
    lower_group: bool,
}

impl Unit {
    fn new(byte: usize, ch: char, flags: u32) -> Self {
        Self {
            byte,
            ch,
            letter: flags & 1 != 0,
            number: flags & 2 != 0,
            upper_group: flags & 4 != 0,
            lower_group: flags & 8 != 0,
        }
    }

    fn prefix(&self) -> bool {
        !self.letter && !self.number && !self.newline()
    }

    fn newline(&self) -> bool {
        matches!(self.ch, '\r' | '\n')
    }

    fn punctuation(&self) -> bool {
        !self.letter && !self.number && !self.ch.is_whitespace()
    }
}

fn run(s: &[Unit], mut i: usize, keep: impl Fn(&Unit) -> bool) -> usize {
    while s.get(i).is_some_and(&keep) {
        i += 1;
    }
    i
}

fn lower_word(s: &[Unit], start: usize) -> Option<usize> {
    let mut i = start;
    let mut last_lower = None;
    while let Some(unit) = s.get(i).filter(|u| u.upper_group) {
        if unit.lower_group {
            last_lower = Some(i);
        }
        i += 1;
    }
    if !s.get(i).is_some_and(|u| u.lower_group) {
        i = last_lower?;
    }
    Some(run(s, i, |u| u.lower_group))
}

fn upper_word(s: &[Unit], start: usize) -> Option<usize> {
    let i = run(s, start, |u| u.upper_group);
    (i > start).then(|| run(s, i, |u| u.lower_group))
}

fn contraction(s: &[Unit], i: usize) -> usize {
    if !s.get(i).is_some_and(|u| u.ch == '\'') {
        return i;
    }
    for suffix in ["s", "t", "re", "ve", "m", "ll", "d"] {
        if s.get(i + 1..i + 1 + suffix.len()).is_some_and(|units| {
            units
                .iter()
                .zip(suffix.chars())
                .all(|(u, c)| u.ch.eq_ignore_ascii_case(&c) || (c == 's' && u.ch == 'ſ'))
        }) {
            return i + 1 + suffix.len();
        }
    }
    i
}

// The o200k_base pattern, in alternative order. Its optional prefix binds to
// the word patterns, not the number pattern. The two letter groups overlap.
fn piece_end(s: &[Unit], i: usize) -> usize {
    let Some(unit) = s.get(i) else {
        return i + 1;
    };
    let prefix = i + usize::from(unit.prefix());
    for word in [lower_word, upper_word] {
        if let Some(end) = word(s, prefix).or_else(|| (prefix != i).then(|| word(s, i)).flatten()) {
            return contraction(s, end);
        }
    }
    if unit.number {
        return run(s.get(..s.len().min(i + 3)).unwrap_or(s), i, |u| u.number);
    }
    let punctuation = i + usize::from(unit.ch == ' ');
    let end = run(s, punctuation, Unit::punctuation);
    if end > punctuation {
        return run(s, end, |u| u.newline() || u.ch == '/');
    }
    let end = run(s, i, |u| u.ch.is_whitespace());
    if let Some(last) = s
        .get(i..end)
        .and_then(|units| units.iter().rposition(Unit::newline))
    {
        return i + last + 1;
    }
    if end < s.len() && end >= i + 2 {
        return end - 1;
    }
    end.max(i + 1)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn categories() -> Categories {
        Categories::parse(include_str!(
            "../../../host/vis-gateway/assets/tokenizer/categories.txt"
        ))
        .unwrap()
    }

    #[test]
    fn split_follows_the_o200k_alternatives() {
        let categories = categories();
        for (text, expected) in [
            ("one TWO's three", vec!["one", " TWO's", " three"]),
            ("A国B!a猫C", vec!["A国", "B", "!a猫", "C"]),
            (
                "tEsT 12345Ⅶ 猫",
                vec!["t", "Es", "T", " ", "123", "45Ⅶ", " 猫"],
            ),
            (
                "a  \tb !?\r\n/ cat",
                vec!["a", "  ", "\tb", " !?\r\n/", " cat"],
            ),
        ] {
            let units: Vec<_> = text
                .char_indices()
                .map(|(i, c)| Unit::new(i, c, categories.flags(c)))
                .collect();
            let mut pieces = Vec::new();
            let mut i = 0;
            while i < units.len() {
                let end = piece_end(&units, i);
                pieces.push(
                    &text[units[i].byte..units.get(end).map_or(text.len(), |unit| unit.byte)],
                );
                i = end;
            }
            assert_eq!(pieces, expected, "{text:?}");
        }
    }

    #[test]
    fn merges_skip_stale_pairs_and_keep_leftmost_ties() {
        let tokenizer = O200k {
            categories: categories(),
            ranks: HashMap::from([
                (b"aa".to_vec(), 0),
                (b"aaa".to_vec(), 1),
                (b"aaaa".to_vec(), 2),
            ]),
        };
        assert_eq!(tokenizer.count("o200k_base", "aaaaa"), Some(2));
        assert_eq!(tokenizer.count("o200k_base", "aaaaaaa"), Some(2));
        assert_eq!(tokenizer.count("cl100k_base", "aaaaa"), None);
    }
}
