// The registry order is the order of a hash trie with unqualified keyword keys.
// The trie visits the low five bits of the hash first, then the next five bits.
pub(super) fn keyword_key(id: &str) -> u64 {
    const SEED: u32 = 0x9e37_79b9;
    fn mix(k: u32) -> u32 {
        k.wrapping_mul(0xcc9e_2d51)
            .rotate_left(15)
            .wrapping_mul(0x1b87_3593)
    }
    let mut chars = id.encode_utf16();
    let (mut h, mut len) = (0u32, 0u32);
    while let Some(low) = chars.next() {
        len += 2;
        let Some(high) = chars.next() else {
            h ^= mix(low.into());
            break;
        };
        len += 2;
        let pair = u32::from(low) | (u32::from(high) << 16);
        h = (h ^ mix(pair))
            .rotate_left(13)
            .wrapping_mul(5)
            .wrapping_add(0xe654_6b64);
    }
    h ^= len;
    h = (h ^ (h >> 16)).wrapping_mul(0x85eb_ca6b);
    h = (h ^ (h >> 13)).wrapping_mul(0xc2b2_ae35);
    h ^= h >> 16;
    // Symbol.hasheq combines the Murmur3 name hash with a null namespace.
    let symbol = h ^ SEED
        .wrapping_add(h << 6)
        .wrapping_add(((h as i32) >> 2) as u32);
    let keyword = symbol.wrapping_add(SEED);
    (0..32).step_by(5).fold(0, |key, shift| {
        (key << 5) | u64::from((keyword >> shift) & 31)
    })
}
