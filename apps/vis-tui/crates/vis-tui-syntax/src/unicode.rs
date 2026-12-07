//! The Unicode predicates used by the source lexers use JDK rules.

#[path = "unicode_ranges.rs"]
mod tables;

fn flag(c: u32, bit: u8) -> bool {
    let i = tables::RANGES.partition_point(|&(_, end, _)| end < c);
    tables::RANGES
        .get(i)
        .is_some_and(|&(start, _, flags)| c >= start && flags & bit != 0)
}

#[inline]
pub(super) fn id_start(c: u32) -> bool {
    if c < 128 {
        c == 95 || (c as u8).is_ascii_alphabetic()
    } else {
        flag(c, 1)
    }
}

#[inline]
pub(super) fn id_part(c: u32) -> bool {
    if c < 128 {
        c == 95 || (c as u8).is_ascii_alphanumeric()
    } else {
        flag(c, 2)
    }
}

#[inline]
pub(super) fn letter(c: u32) -> bool {
    if c < 128 {
        (c as u8).is_ascii_alphabetic()
    } else {
        flag(c, 4)
    }
}

#[inline]
pub(super) fn digit(c: u32) -> bool {
    if c < 128 {
        (c as u8).is_ascii_digit()
    } else {
        flag(c, 8)
    }
}

#[inline]
pub(super) fn upper(c: u32) -> bool {
    if c < 128 {
        (c as u8).is_ascii_uppercase()
    } else {
        flag(c, 16)
    }
}

#[inline]
pub(super) fn lower(c: u32) -> bool {
    if c < 128 {
        (c as u8).is_ascii_lowercase()
    } else {
        flag(c, 32)
    }
}

#[inline]
pub(super) fn whitespace(c: u32) -> bool {
    if c < 128 {
        matches!(c, 9..=13 | 28..=32)
    } else {
        flag(c, 64)
    }
}

#[inline]
pub(super) fn hex_digit(c: u32) -> bool {
    if c < 128 {
        (c as u8).is_ascii_hexdigit()
    } else {
        flag(c, 128)
    }
}
