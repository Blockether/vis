use std::borrow::Cow;

// Packed range starts: the code point, the IDN derived property, the bidi
// class, the joining type and the mark flag. See the table generator.
const PROPS: &[u32] = include!("idn_props.rs");
const VIRAMA: &[u32] = &[
    0x094D, 0x09CD, 0x0A4D, 0x0ACD, 0x0B4D, 0x0BCD, 0x0C4D, 0x0CCD, 0x0D3B, 0x0D3C, 0x0D4D, 0x0DCA,
    0x0E3A, 0x0EBA, 0x0F84, 0x1039, 0x103A, 0x1714, 0x1734, 0x17D2, 0x1A60, 0x1B44, 0x1BAA, 0x1BAB,
    0x1BF2, 0x1BF3, 0x2D7F, 0xA806, 0xA8C4, 0xA953, 0xA9C0, 0xAAF6, 0xABED, 0x10A3F, 0x11046,
    0x1107F, 0x110B9, 0x11133, 0x11134, 0x111C0, 0x11235, 0x112EA, 0x1134D, 0x11442, 0x114C2,
    0x115BF, 0x1163F, 0x116B6, 0x1172B, 0x11839, 0x119E0, 0x11A34, 0x11A47, 0x11A99, 0x11C3F,
    0x11D44, 0x11D45, 0x11D97,
];

fn prop(cp: char) -> u32 {
    PROPS[PROPS.partition_point(|start| start >> 10 <= cp as u32) - 1] & 1023
}

fn mapped(s: &str) -> Cow<'_, str> {
    if s.bytes().all(|c| c.is_ascii() && !c.is_ascii_uppercase()) {
        return Cow::Borrowed(s);
    }
    let mut out = String::new();
    for c in s.chars() {
        let c = match c as u32 {
            0xAD
            | 0x34F
            | 0x1806
            | 0x200B
            | 0x2060
            | 0xFEFF
            | 0x180B..=0x180D
            | 0xFE00..=0xFE0F => continue,
            0x3002 | 0xFF0E | 0xFF61 => '.',
            v @ (0xFF01..=0xFF5E) => char::from_u32(v - 0xFEE0).unwrap(),
            _ => c,
        };
        out.extend(c.to_lowercase());
    }
    Cow::Owned(out)
}

pub(crate) fn hostname(s: &str, idn: bool) -> bool {
    if !idn && !s.is_ascii() {
        return false;
    }
    let s = mapped(s);
    let mut points = Vec::new();
    let mut total = 0;
    let mut rtl = false;
    for label in s.split('.') {
        if label.is_empty() || label.starts_with('-') || label.ends_with('-') {
            return false;
        }
        let decoded = if let Some(body) = label.strip_prefix("xn--") {
            if body.starts_with('-') || label.len() > 63 {
                return false;
            }
            let Some(name) = punycode(body) else {
                return false;
            };
            if name.is_ascii() {
                return false;
            }
            Cow::Owned(name)
        } else {
            Cow::Borrowed(label)
        };
        let cp: Vec<_> = decoded.chars().collect();
        let flags: Vec<_> = cp.iter().map(|c| prop(*c)).collect();
        let label_len = if decoded.is_ascii() {
            if !decoded
                .bytes()
                .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == b'-')
            {
                return false;
            }
            decoded.len()
        } else {
            if flags.is_empty()
                || flags[0] & 512 != 0
                || cp[0] == '-'
                || cp[cp.len() - 1] == '-'
                || cp.get(2..4) == Some(&['-', '-'])
            {
                return false;
            }
            for (i, flag) in flags.iter().enumerate() {
                match flag & 3 {
                    0 => (),
                    3 => return false,
                    _ if !contextual(&cp, &flags, i) => return false,
                    _ => (),
                }
            }
            let len = encoded_len(&cp);
            4 + len
        };
        if label_len > 63 {
            return false;
        }
        total += label_len + 1;
        if total > 254 {
            return false;
        }
        rtl |= flags.iter().any(|f| matches!(bidi(*f), 2 | 3 | 7));
        points.push(flags);
    }
    !rtl || points.iter().all(|f| bidi_label(f))
}

fn contextual(cps: &[char], flags: &[u32], i: usize) -> bool {
    let left = i
        .checked_sub(1)
        .and_then(|i| cps.get(i))
        .copied()
        .unwrap_or('\0') as u32;
    let right = cps.get(i + 1).copied().unwrap_or('\0') as u32;
    let any = |test: fn(u32) -> bool| cps.iter().any(|c| test(*c as u32));
    match cps[i] as u32 {
        0xB7 => left == 'l' as u32 && right == 'l' as u32,
        0x375 => matches!(right, 0x370..=0x3FF | 0x1F00..=0x1FFF),
        0x5F3 | 0x5F4 => matches!(left, 0x590..=0x5FF | 0xFB1D..=0xFB4F),
        0x30FB => any(
            |v| matches!(v, 0x3041..=0x3096 | 0x30A1..=0x30FA | 0x30FD..=0x30FF | 0x31F0..=0x31FF | 0x3400..=0x4DBF | 0x4E00..=0x9FFF | 0x20000..=0x323AF),
        ),
        0x660..=0x669 => !any(|v| matches!(v, 0x6F0..=0x6F9)),
        0x6F0..=0x6F9 => !any(|v| matches!(v, 0x660..=0x669)),
        cp @ (0x200C | 0x200D) => {
            let joining = |f: &u32| (f >> 7) & 3;
            VIRAMA.binary_search(&left).is_ok()
                || cp == 0x200C
                    && flags[..i].iter().rev().map(joining).find(|j| *j != 1) == Some(3)
                    && flags[i + 1..]
                        .iter()
                        .map(joining)
                        .find(|j| *j != 1)
                        .is_some_and(|j| j >= 2)
        }
        _ => false,
    }
}

fn bidi(flags: u32) -> u32 {
    (flags >> 2) & 31
}
fn bidi_label(flags: &[u32]) -> bool {
    let first = bidi(flags[0]);
    let last = flags
        .iter()
        .rev()
        .map(|f| bidi(*f))
        .find(|b| *b != 9)
        .unwrap_or(0);
    let mask = flags.iter().fold(0u32, |m, f| m | 1 << bidi(*f));
    // Directionality values are JDK constants plus one. Only the classes
    // listed by RFC 5893 may occur in the corresponding kind of label.
    const NEUTRAL: u32 = (1 << 5) | (1 << 6) | (1 << 8) | (1 << 9) | (1 << 10) | (1 << 14);
    if first == 2 || first == 3 {
        mask & !(NEUTRAL | (1 << 2) | (1 << 3) | (1 << 4) | (1 << 7)) == 0
            && mask & ((1 << 4) | (1 << 7)) != ((1 << 4) | (1 << 7))
            && matches!(last, 2 | 3 | 4 | 7)
    } else {
        first == 1 && mask & !(NEUTRAL | (1 << 1) | (1 << 4)) == 0 && matches!(last, 1 | 4)
    }
}

fn adapt(mut delta: u32, size: u32, first: bool) -> u32 {
    delta /= if first { 700 } else { 2 };
    delta += delta / size;
    let mut bias = 0;
    while delta > 455 {
        delta /= 35;
        bias += 36;
    }
    bias + 36 * delta / (delta + 38)
}

fn encoded_len(label: &[char]) -> usize {
    if label.len() > 63 {
        return 64;
    }
    let basic = label.iter().filter(|c| c.is_ascii()).count();
    let mut len = basic + usize::from(basic > 0);
    let mut h = basic;
    let (mut n, mut delta, mut bias) = (128u32, 0u32, 72u32);
    while h < label.len() {
        let next = label
            .iter()
            .map(|c| *c as u32)
            .filter(|c| *c >= n)
            .min()
            .unwrap();
        delta += (next - n) * (h as u32 + 1);
        n = next;
        for &c in label {
            let c = c as u32;
            if c < n {
                delta += 1;
            }
            if c == n {
                let (mut q, mut k) = (delta, 36u32);
                loop {
                    len += 1;
                    let t = k.saturating_sub(bias).clamp(1, 26);
                    if q < t {
                        break;
                    }
                    q = (q - t) / (36 - t);
                    k += 36;
                }
                bias = adapt(delta, h as u32 + 1, h == basic);
                delta = 0;
                h += 1;
            }
        }
        n += 1;
        delta += 1;
    }
    len
}

// RFC 3492. Decode before checking the label, so invalid A-labels do not
// pass merely because they contain ASCII DNS characters.
fn punycode(s: &str) -> Option<String> {
    let (ascii, mut bytes) = s.rsplit_once('-').unwrap_or(("", s));
    if bytes.is_empty() || !ascii.is_ascii() {
        return None;
    }
    let mut out: Vec<_> = ascii.chars().collect();
    let (mut n, mut i, mut bias) = (128u32, 0u32, 72u32);
    while !bytes.is_empty() {
        let old = i;
        let (mut weight, mut k) = (1u32, 36u32);
        loop {
            let (&b, _) = bytes.as_bytes().split_first()?;
            let digit = u32::from(match b {
                b'a'..=b'z' => b - b'a',
                b'A'..=b'Z' => b - b'A',
                b'0'..=b'9' => b - b'0' + 26,
                _ => return None,
            });
            bytes = &bytes[1..];
            i = i.checked_add(digit.checked_mul(weight)?)?;
            let limit = k.saturating_sub(bias).clamp(1, 26);
            if digit < limit {
                break;
            }
            weight = weight.checked_mul(36 - limit)?;
            k += 36;
        }
        let size = out.len() as u32 + 1;
        let mut delta = (i - old) / if old == 0 { 700 } else { 2 };
        delta += delta / size;
        bias = 0;
        while delta > 455 {
            delta /= 35;
            bias += 36;
        }
        bias += 36 * delta / (delta + 38);
        n = n.checked_add(i / size)?;
        i %= size;
        out.insert(i as usize, char::from_u32(n)?);
        i += 1;
    }
    Some(out.into_iter().collect())
}
