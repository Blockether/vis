//! Personal data: emails, phone numbers, payment cards, IBANs, Polish PESEL, NIP and
//! REGON numbers, and US social security numbers.
//!
//! Off by default; [`crate::Policy`] turns it on. [`scan`] is one linear pass. A number
//! counts only with a checksum, a fixed layout or a keyword just before it, so versions,
//! timestamps, hashes, UUIDs and order numbers stay visible. IP addresses are not
//! personal data here. Free text, such as a diagnosis, needs a language model and is not
//! covered.

#![expect(
    clippy::arithmetic_side_effects,
    reason = "offsets are bounded by the text length and checksums by small digit sums, so nothing overflows"
)]

use crate::Finding;

/// Most digits in one number; longer runs are not personal data.
const MAX_DIGITS: usize = 30;
/// Most digit groups in one number.
const MAX_GROUPS: usize = 8;
/// Bytes before a number searched for a keyword.
const LOOKBACK: usize = 40;

// Separator kinds between digit groups.
const SPACE: u8 = 1;
const DASH: u8 = 2;
const DOT: u8 = 4;
const PAREN: u8 = 8;

const PHONE_WORDS: &[&[u8]] = &[
    b"tel:",
    b"tel.",
    b"tel ",
    b"telefon",
    b"phone",
    b"mobile",
    b"cell",
    b"fax",
    b"kom.",
    "komórk".as_bytes(),
    b"whatsapp",
    b"sms",
];
const NIP_WORDS: &[&[u8]] = &[b"nip", b"vat"];
const REGON_WORDS: &[&[u8]] = &[b"regon"];
const SSN_WORDS: &[&[u8]] = &[b"ssn", b"social security"];

/// Top-level domains that are more often file extensions, as in `icon@2x.png`.
const FILE_TLDS: &[&[u8]] = &[
    b"png", b"jpg", b"jpeg", b"gif", b"svg", b"webp", b"ico", b"js", b"mjs", b"ts", b"tsx", b"jsx",
    b"css", b"scss", b"html", b"json", b"yaml", b"yml", b"toml", b"lock", b"txt", b"md", b"rs",
    b"py", b"rb", b"go", b"java", b"kt", b"swift", b"c", b"h", b"cpp", b"wasm", b"map", b"zip",
    b"gz", b"tar", b"pdf", b"mp4", b"mp3", b"wav", b"woff", b"woff2", b"ttf",
];

/// IBAN length by country code.
const IBAN_LENGTHS: &[(&[u8; 2], usize)] = &[
    (b"AD", 24),
    (b"AE", 23),
    (b"AL", 28),
    (b"AT", 20),
    (b"AZ", 28),
    (b"BA", 20),
    (b"BE", 16),
    (b"BG", 22),
    (b"BH", 22),
    (b"BR", 29),
    (b"CH", 21),
    (b"CR", 22),
    (b"CY", 28),
    (b"CZ", 24),
    (b"DE", 22),
    (b"DK", 18),
    (b"DO", 28),
    (b"EE", 20),
    (b"EG", 29),
    (b"ES", 24),
    (b"FI", 18),
    (b"FO", 18),
    (b"FR", 27),
    (b"GB", 22),
    (b"GE", 22),
    (b"GI", 23),
    (b"GL", 18),
    (b"GR", 27),
    (b"GT", 28),
    (b"HR", 21),
    (b"HU", 28),
    (b"IE", 22),
    (b"IL", 23),
    (b"IQ", 23),
    (b"IS", 26),
    (b"IT", 27),
    (b"JO", 30),
    (b"KW", 30),
    (b"KZ", 20),
    (b"LB", 28),
    (b"LI", 21),
    (b"LT", 20),
    (b"LU", 20),
    (b"LV", 21),
    (b"MC", 27),
    (b"MD", 24),
    (b"ME", 22),
    (b"MK", 19),
    (b"MR", 27),
    (b"MT", 31),
    (b"MU", 30),
    (b"NL", 18),
    (b"NO", 15),
    (b"PK", 24),
    (b"PL", 28),
    (b"PS", 29),
    (b"PT", 25),
    (b"QA", 29),
    (b"RO", 24),
    (b"RS", 22),
    (b"SA", 24),
    (b"SC", 31),
    (b"SE", 24),
    (b"SI", 19),
    (b"SK", 24),
    (b"SM", 27),
    (b"TN", 24),
    (b"TR", 26),
    (b"UA", 29),
    (b"VG", 24),
    (b"XK", 20),
];

/// Find the personal data in `text`, sorted by start, without overlaps.
pub fn scan(text: &str) -> Vec<Finding> {
    let b = text.as_bytes();
    let mut out = Vec::new();
    let mut i = 0;
    while i < b.len() {
        let c = at(b, i);
        let next = if c == b'@' {
            email(b, i, &mut out)
        } else if starts_number(b, i) {
            number(b, i, &mut out)
        } else if c.is_ascii_uppercase() && (i == 0 || !word(at(b, i - 1))) {
            letters(b, i, &mut out)
        } else {
            i + 1
        };
        i = next.max(i + 1);
    }
    out
}

/// The byte at `i`, or 0 past the end.
fn at(b: &[u8], i: usize) -> u8 {
    b.get(i).copied().unwrap_or(0)
}

fn word(c: u8) -> bool {
    c.is_ascii_alphanumeric() || c == b'_'
}

fn push(out: &mut Vec<Finding>, start: usize, end: usize, kind: &'static str) {
    if out.last().is_none_or(|f| f.end <= start) {
        out.push(Finding {
            start,
            end,
            kind,
            score: 1.0,
        });
    }
}

/// One of `words` ends within [`LOOKBACK`] bytes before `start`, in any ASCII case.
fn keyword(b: &[u8], start: usize, words: &[&[u8]]) -> bool {
    let window = b
        .get(start.saturating_sub(LOOKBACK)..start)
        .unwrap_or_default();
    words
        .iter()
        .any(|w| window.windows(w.len()).any(|x| x.eq_ignore_ascii_case(w)))
}

// ---- email ----

fn local_byte(c: u8) -> bool {
    c.is_ascii_alphanumeric() || matches!(c, b'.' | b'_' | b'%' | b'+' | b'-')
}

fn domain_byte(c: u8) -> bool {
    c.is_ascii_alphanumeric() || matches!(c, b'.' | b'-')
}

/// An email around the `@` at `i`; returns where scanning goes on.
fn email(b: &[u8], i: usize, out: &mut Vec<Finding>) -> usize {
    let mut s = i;
    while s > 0 && i - s < 64 && local_byte(at(b, s - 1)) {
        s -= 1;
    }
    while s < i && at(b, s) == b'.' {
        s += 1;
    }
    let mut e = i + 1;
    while e - i <= 253 && domain_byte(at(b, e)) {
        e += 1;
    }
    while e > i + 1 && matches!(at(b, e - 1), b'.' | b'-') {
        e -= 1;
    }
    let (Some(local), Some(domain)) = (b.get(s..i), b.get(i + 1..e)) else {
        return i + 1;
    };
    // `user:pass@host` and `//user@host` are URL credentials, not addresses.
    let url = s > 0 && matches!(at(b, s - 1), b':' | b'/');
    if local.is_empty() || url || !domain_ok(domain) || service_address(local, domain) {
        return i + 1;
    }
    push(out, s, e, "email");
    e
}

fn domain_ok(d: &[u8]) -> bool {
    let Some(dot) = d.iter().rposition(|&c| c == b'.') else {
        return false;
    };
    let tld = d.get(dot + 1..).unwrap_or_default();
    tld.len() >= 2
        && tld.iter().all(u8::is_ascii_alphabetic)
        && !FILE_TLDS.iter().any(|x| tld.eq_ignore_ascii_case(x))
        && !d.starts_with(b".")
        && !d.starts_with(b"-")
        && !d.windows(2).any(|w| w == b"..")
}

/// SSH remotes (`git@github.com`) and no-reply senders name no person.
fn service_address(local: &[u8], domain: &[u8]) -> bool {
    let lower = |s: &[u8]| s.to_ascii_lowercase();
    let (l, d) = (lower(local), lower(domain));
    l == b"git"
        || l.starts_with(b"noreply")
        || l.starts_with(b"no-reply")
        || l.starts_with(b"no_reply")
        || d.windows(7).any(|w| w == b"noreply")
}

// ---- numbers ----

/// A number may start at `i`: a digit, `+` or `(` before a digit, not inside a word,
/// path, version or other number.
fn starts_number(b: &[u8], i: usize) -> bool {
    let c = at(b, i);
    let first = if matches!(c, b'+' | b'(') {
        at(b, i + 1)
    } else {
        c
    };
    if !first.is_ascii_digit() {
        return false;
    }
    if i == 0 {
        return true;
    }
    let p = at(b, i - 1);
    let before = if i >= 2 { at(b, i - 2) } else { 0 };
    !(word(p)
        || matches!(
            p,
            b'.' | b'/' | b'\\' | b'@' | b'$' | b'+' | b'#' | b'%' | b'&'
        )
        || (p == b'-' && word(before)))
}

/// Digits and groups of one number, such as `+48 600 123 456`.
#[derive(Debug)]
struct Run {
    plus: bool,
    seps: u8,
    digits: [u8; MAX_DIGITS],
    n: usize,
    /// Start byte and digit count of each group.
    groups: [(usize, usize); MAX_GROUPS],
    g: usize,
    over: bool,
}

impl Run {
    fn digits(&self) -> &[u8] {
        self.digits.get(..self.n).unwrap_or_default()
    }

    fn shape(&self, lens: &[usize]) -> bool {
        self.g == lens.len() && self.groups.iter().zip(lens).all(|(g, l)| g.1 == *l)
    }

    fn lens(&self) -> impl Iterator<Item = usize> + '_ {
        self.groups.iter().take(self.g).map(|g| g.1)
    }
}

/// Read the digit groups of the number at `i`; returns them and their end.
fn read_run(b: &[u8], i: usize) -> (Run, usize) {
    let plus = at(b, i) == b'+';
    let mut r = Run {
        plus,
        seps: 0,
        digits: [0; MAX_DIGITS],
        n: 0,
        groups: [(0, 0); MAX_GROUPS],
        g: 0,
        over: false,
    };
    let mut j = i + usize::from(plus);
    if at(b, j) == b'(' {
        r.seps |= PAREN;
        j += 1;
    }
    loop {
        let g = j;
        while at(b, j).is_ascii_digit() {
            if let Some(slot) = r.digits.get_mut(r.n) {
                *slot = at(b, j) - b'0';
                r.n += 1;
            } else {
                r.over = true;
            }
            j += 1;
        }
        if let Some(slot) = r.groups.get_mut(r.g) {
            *slot = (g, j - g);
            r.g += 1;
        } else {
            r.over = true;
        }
        let (mut k, mut seps) = (j, 0);
        while k < j + 3 {
            seps |= match at(b, k) {
                b' ' => SPACE,
                b'-' => DASH,
                b'.' => DOT,
                b'(' | b')' => PAREN,
                _ => break,
            };
            k += 1;
        }
        if k == j || !at(b, k).is_ascii_digit() {
            break;
        }
        r.seps |= seps;
        j = k;
    }
    (r, j)
}

/// Read the number at `i`, push what it is, and return its end.
fn number(b: &[u8], i: usize, out: &mut Vec<Finding>) -> usize {
    let (r, j) = read_run(b, i);
    // `(555) 123-4567` ends after its digits; a lone `)` closes nothing here.
    let end = j;
    let next = at(b, end);
    let glued =
        word(next) || (matches!(next, b'.' | b'-' | b'/' | b':' | b'@') && word(at(b, end + 1)));
    if r.over || glued || r.n < 9 {
        return end;
    }
    let start = i;
    if let Some(kind) = classify(b, start, &r) {
        push(out, start, end, kind);
    } else if r.seps == SPACE {
        // `id 12 44051401458`: one group can still be a number of its own.
        for &(gs, len) in r.groups.iter().take(r.g) {
            let one = group(&r, gs, len);
            if let Some(kind) = one.as_ref().and_then(|g| classify(b, gs, g)) {
                push(out, gs, gs + len, kind);
            }
        }
    }
    end
}

/// The group at byte `gs` of `len` digits as a number of its own.
fn group(r: &Run, gs: usize, len: usize) -> Option<Run> {
    if len < 9 {
        return None;
    }
    let before: usize = r
        .groups
        .iter()
        .take(r.g)
        .take_while(|g| g.0 < gs)
        .map(|g| g.1)
        .sum();
    let mut one = Run {
        plus: false,
        seps: 0,
        digits: [0; MAX_DIGITS],
        n: len,
        groups: [(0, 0); MAX_GROUPS],
        g: 1,
        over: false,
    };
    one.digits
        .get_mut(..len)?
        .copy_from_slice(r.digits.get(before..before + len)?);
    *one.groups.get_mut(0)? = (gs, len);
    Some(one)
}

fn classify(b: &[u8], start: usize, r: &Run) -> Option<&'static str> {
    let d = r.digits();
    if r.plus {
        return phone(b, start, r).then_some("phone");
    }
    if ssn(b, start, r) {
        return Some("ssn");
    }
    if d.len() == 26 && (r.seps == 0 || r.shape(&[2, 4, 4, 4, 4, 4, 4])) && nrb(d) {
        return Some("iban");
    }
    if card(r) {
        return Some("card");
    }
    if r.seps == 0 && d.len() == 11 && pesel(d) {
        return Some("pesel");
    }
    if d.len() == 10 && nip_layout(b, start, r) && nip(d) {
        return Some("nip");
    }
    if r.seps == 0 && keyword(b, start, REGON_WORDS) && regon(d) {
        return Some("regon");
    }
    phone(b, start, r).then_some("phone")
}

fn phone(b: &[u8], start: usize, r: &Run) -> bool {
    let d = r.digits();
    if !(9..=15).contains(&d.len()) {
        return false;
    }
    if r.plus {
        return d.first().is_some_and(|&x| x != 0) && (r.seps != 0 || d.len() >= 10);
    }
    if keyword(b, start, PHONE_WORDS) {
        return true;
    }
    // North American layout: (415) 555-2671 or 415-555-2671.
    let nanp_seps = r.seps == DASH || (r.seps & PAREN != 0 && r.seps & DOT == 0);
    nanp_seps
        && r.shape(&[3, 3, 4])
        && d.first().is_some_and(|&x| x >= 2)
        && d.get(3).is_some_and(|&x| x >= 2)
}

/// AAA-GG-SSSS, or nine digits after an SSN keyword, outside the never-issued ranges.
fn ssn(b: &[u8], start: usize, r: &Run) -> bool {
    let layout = (r.seps == DASH && r.shape(&[3, 2, 4]))
        || (r.seps == 0 && r.n == 9 && keyword(b, start, SSN_WORDS));
    let d = r.digits();
    let area = value(d.get(..3).unwrap_or_default());
    let grp = value(d.get(3..5).unwrap_or_default());
    let serial = value(d.get(5..).unwrap_or_default());
    layout && area != 0 && area != 666 && area < 900 && grp != 0 && serial != 0
}

fn value(d: &[u8]) -> u64 {
    d.iter().fold(0, |v, &x| v * 10 + u64::from(x))
}

/// 13 to 19 digits, plain or in groups of four (Amex 4-6-5), a known issuer and Luhn.
fn card(r: &Run) -> bool {
    let d = r.digits();
    let n = d.len();
    if !(13..=19).contains(&n) {
        return false;
    }
    let fours = r.lens().take(r.g.saturating_sub(1)).all(|l| l == 4)
        && r.lens().last().is_some_and(|l| (1..=4).contains(&l));
    let layout = r.seps == 0
        || ((r.seps == SPACE || r.seps == DASH)
            && (fours || r.shape(&[4, 6, 5]) || r.shape(&[4, 6, 4])));
    layout && issuer(d, n) && luhn(d)
}

fn issuer(d: &[u8], n: usize) -> bool {
    let p = |k: usize| value(d.get(..k).unwrap_or_default());
    let (p2, p3, p4) = (p(2), p(3), p(4));
    let long = (16..=19).contains(&n);
    match d.first() {
        Some(4) => matches!(n, 13 | 16 | 19),
        Some(5) => (51..=55).contains(&p2) && n == 16,
        Some(2) => (2221..=2720).contains(&p4) && n == 16,
        Some(3) => {
            ((p2 == 34 || p2 == 37) && n == 15)
                || ((3528..=3589).contains(&p4) && long)
                || (((300..=305).contains(&p3) || matches!(p2, 36 | 38 | 39)) && n >= 14)
        }
        Some(6) => (p4 == 6011 || p2 == 65 || (644..=649).contains(&p3) || p2 == 62) && long,
        _ => false,
    }
}

fn luhn(d: &[u8]) -> bool {
    let sum: u32 = d
        .iter()
        .rev()
        .enumerate()
        .map(|(i, &x)| {
            let x = u32::from(x);
            match (i % 2 == 1, x * 2) {
                (false, _) => x,
                (true, y) if y > 9 => y - 9,
                (true, y) => y,
            }
        })
        .sum();
    sum.is_multiple_of(10)
}

fn weighted(d: &[u8], weights: &[u32]) -> u32 {
    d.iter().zip(weights).map(|(&x, w)| u32::from(x) * w).sum()
}

fn pesel(d: &[u8]) -> bool {
    let check = (10 - weighted(d, &[1, 3, 7, 9, 1, 3, 7, 9, 1, 3]) % 10) % 10;
    let num = |k: usize| u32::try_from(value(d.get(k..k + 2).unwrap_or_default())).unwrap_or(0);
    let (yy, mm, dd) = (num(0), num(2), num(4));
    let century = match mm / 20 {
        0 => 1900,
        1 => 2000,
        2 => 2100,
        3 => 2200,
        _ => 1800,
    };
    let month = mm % 20;
    d.get(10).is_some_and(|&c| u32::from(c) == check)
        && (1..=12).contains(&month)
        && (1..=days_in(month, century + yy)).contains(&dd)
}

fn days_in(month: u32, year: u32) -> u32 {
    match month {
        2 if year.is_multiple_of(4) && (!year.is_multiple_of(100) || year.is_multiple_of(400)) => {
            29
        }
        2 => 28,
        4 | 6 | 9 | 11 => 30,
        _ => 31,
    }
}

/// `123-456-78-90`, `123-45-67-890`, or ten digits after a NIP keyword.
fn nip_layout(b: &[u8], start: usize, r: &Run) -> bool {
    (r.seps == DASH && (r.shape(&[3, 3, 2, 2]) || r.shape(&[3, 2, 2, 3])))
        || keyword(b, start, NIP_WORDS)
}

fn nip(d: &[u8]) -> bool {
    let s = weighted(d, &[6, 5, 7, 2, 3, 4, 5, 6, 7]) % 11;
    d.first().is_some_and(|&x| x != 0) && s != 10 && d.get(9).is_some_and(|&c| u32::from(c) == s)
}

fn regon(d: &[u8]) -> bool {
    let weights: &[u32] = match d.len() {
        9 => &[8, 9, 2, 3, 4, 5, 6, 7],
        14 => &[2, 4, 8, 5, 0, 9, 7, 3, 6, 1, 2, 4, 8],
        _ => return false,
    };
    let check = weighted(d, weights) % 11 % 10;
    d.last().is_some_and(|&c| u32::from(c) == check)
}

/// A Polish account number (NRB): an IBAN without its `PL`.
fn nrb(d: &[u8]) -> bool {
    let (check, bban) = d.split_at(2);
    mod97(bban.iter().chain(&[2, 5, 2, 1]).chain(check).copied()) == 1
}

/// The remainder mod 97 of a number given as digits; letters come in as 10..=35.
fn mod97(values: impl Iterator<Item = u8>) -> u32 {
    values.fold(0, |r, v| {
        let v = u32::from(v);
        if v >= 10 {
            (r * 100 + v) % 97
        } else {
            (r * 10 + v) % 97
        }
    })
}

// ---- IBAN and VAT numbers ----

/// An IBAN or a `PL` VAT number at the uppercase word start `i`.
fn letters(b: &[u8], i: usize, out: &mut Vec<Finding>) -> usize {
    if !at(b, i + 1).is_ascii_uppercase() || !at(b, i + 2).is_ascii_digit() {
        return i + 1;
    }
    if let Some(end) = iban(b, i) {
        push(out, i, end, "iban");
        return end;
    }
    let end = i + 12;
    let vat = b.get(i + 2..end).unwrap_or_default();
    if b.get(i..i + 2) == Some(b"PL")
        && vat.len() == 10
        && vat.iter().all(u8::is_ascii_digit)
        && !word(at(b, end))
    {
        let d: Vec<u8> = vat.iter().map(|c| c - b'0').collect();
        if nip(&d) {
            push(out, i, end, "nip");
            return end;
        }
    }
    i + 1
}

/// The end of a valid IBAN at `i`, plain or in groups of four.
fn iban(b: &[u8], i: usize) -> Option<usize> {
    let cc = b.get(i..i + 2)?;
    let len = IBAN_LENGTHS.iter().find(|(c, _)| c.as_slice() == cc)?.1;
    let mut chars = [0u8; 34];
    let (mut n, mut j) = (0, i);
    while n < len {
        let c = at(b, j);
        if c == b' ' && n % 4 == 0 && n > 0 && at(b, j + 1).is_ascii_alphanumeric() {
            j += 1;
            continue;
        }
        let ok = c.is_ascii_digit() || (n >= 4 && c.is_ascii_uppercase()) || n < 2;
        if !ok {
            return None;
        }
        *chars.get_mut(n)? = c;
        n += 1;
        j += 1;
    }
    if word(at(b, j)) || !chars.get(2..4)?.iter().all(u8::is_ascii_digit) {
        return None;
    }
    let digit = |c: &u8| {
        if c.is_ascii_digit() {
            c - b'0'
        } else {
            c - b'A' + 10
        }
    };
    let rearranged = chars.get(4..len)?.iter().chain(chars.get(..4)?).map(digit);
    (mod97(rearranged) == 1).then_some(j)
}
