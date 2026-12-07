//! Compatibility cache hash. This hash is not a security primitive.
use crate::canonical::{CanonicalRequest, Content, Message, Role};
use core::fmt::Write;

fn prefix_sha1(text: &str, bytes: usize) -> String {
    // Cut on UTF-16 code units. A cut surrogate encodes as `?`.
    let input: String = char::decode_utf16(text.encode_utf16().take(4096))
        .map(|c| c.unwrap_or('?'))
        .collect();
    let mut buffer = input.into_bytes();
    let bits = buffer.len() as u64 * 8;
    buffer.push(0x80);
    buffer.resize((buffer.len() + 8).next_multiple_of(64) - 8, 0);
    buffer.extend(bits.to_be_bytes());
    let mut hash = [
        0x67452301_u32,
        0xefcdab89,
        0x98badcfe,
        0x10325476,
        0xc3d2e1f0,
    ];
    for block in buffer.as_chunks::<64>().0 {
        let mut words = [0_u32; 80];
        for (word, chunk) in words.iter_mut().zip(block.as_chunks::<4>().0) {
            *word = u32::from_be_bytes(*chunk);
        }
        #[expect(
            clippy::indexing_slicing,
            reason = "i runs from 16 to 79, and words has 80 slots"
        )]
        for i in 16..80 {
            words[i] = (words[i - 3] ^ words[i - 8] ^ words[i - 14] ^ words[i - 16]).rotate_left(1);
        }
        let [mut a, mut b, mut c, mut d, mut e] = hash;
        for (i, word) in words.into_iter().enumerate() {
            let (f, k) = match i {
                0..=19 => ((b & c) | (!b & d), 0x5a827999),
                20..=39 => (b ^ c ^ d, 0x6ed9eba1),
                40..=59 => ((b & c) | (b & d) | (c & d), 0x8f1bbcdc),
                _ => (b ^ c ^ d, 0xca62c1d6),
            };
            (a, b, c, d, e) = (
                a.rotate_left(5)
                    .wrapping_add(f)
                    .wrapping_add(e)
                    .wrapping_add(k)
                    .wrapping_add(word),
                a,
                b.rotate_left(30),
                c,
                d,
            );
        }
        for (word, added) in hash.iter_mut().zip([a, b, c, d, e]) {
            *word = word.wrapping_add(added);
        }
    }
    let mut hex = String::new();
    for byte in hash.into_iter().flat_map(u32::to_be_bytes).take(bytes) {
        let _ = write!(hex, "{byte:02x}");
    }
    hex
}

fn message_text(m: &Message) -> Option<String> {
    let text = m
        .parts
        .iter()
        .filter_map(|p| {
            if let Content::Text { text } = &p.content {
                Some(text.as_str())
            } else {
                None
            }
        })
        .collect::<Vec<_>>()
        .join("\n");
    (!text.is_empty()).then_some(text)
}

pub(super) fn cache_key(r: &CanonicalRequest) -> Option<String> {
    if let Some(key) = &r.cache_key {
        return Some(key.clone());
    }
    let system = r
        .messages
        .iter()
        .filter(|m| m.role == Role::System)
        .filter_map(message_text)
        .collect::<Vec<_>>()
        .join("\n");
    if system.is_empty() {
        return None;
    }
    let mut key = format!("svar-auto-{}", prefix_sha1(&system, 16));
    if let Some(head) = r
        .messages
        .iter()
        .filter(|m| m.role != Role::System)
        .find_map(message_text)
    {
        key.push('-');
        key.push_str(&prefix_sha1(&head, 8));
    }
    Some(key)
}
