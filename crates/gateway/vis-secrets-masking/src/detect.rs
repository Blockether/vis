//! Candidate rules. Fixed formats are findings; the model scores the uncertain ones.
//!
//! [`scan`] runs three linear passes: private key blocks, credentials in URLs, and one
//! byte loop driven by a 256-entry class table. The byte loop tries the provider rules
//! at token starts, reads `name = value` pairs at each `=` and `:`, and looks at each
//! run of token bytes for flags, prose, seed phrases and random tokens near a keyword.

#![expect(
    clippy::arithmetic_side_effects,
    reason = "offsets and counts are bounded by the text length, which fits in isize, so their sums and differences cannot overflow"
)]
#![expect(
    clippy::excessive_nesting,
    reason = "the byte loops branch on one byte class per level; splitting them costs a call per byte on the hot path"
)]
#![expect(
    clippy::indexing_slicing,
    reason = "byte offsets come from loops bounded by the slice length or from searches inside that slice, so each index is below its length"
)]

use std::sync::OnceLock;

use crate::Finding;
use crate::model::{self, Context, Family, Features};
use crate::pattern::{Pattern, Set};
use crate::rules;

/// Model score at and above which a candidate is a secret.
pub const THRESHOLD: f32 = 0.5;

/// One scored candidate, for training and for `--candidates`.
#[derive(Clone, Debug)]
pub struct Candidate {
    /// First byte of the value.
    pub start: usize,
    /// Byte after the value.
    pub end: usize,
    /// Kind the finding would get.
    pub kind: &'static str,
    /// Rule family.
    pub family: Family,
    /// Model input.
    pub features: Features,
    /// Model output.
    pub score: f32,
}

/// Find the secrets in `text`, sorted by start, without overlaps.
pub fn scan(text: &str) -> Vec<Finding> {
    Scanner::new(text.as_bytes(), false).run()
}

/// Find the secrets in `text` and return every candidate the model scored as well.
pub fn candidates(text: &str) -> (Vec<Finding>, Vec<Candidate>) {
    Scanner::new(text.as_bytes(), true).run_keep()
}

// ---- byte classes ----

const WORD: u8 = 1;
const TOKEN: u8 = 2;
const SEP: u8 = 4;

/// Bytes that end a token: the stop set of [`TokenRule::solid`].
#[inline]
fn is_stop(c: u8) -> bool {
    matches!(
        c,
        b' ' | b'\t'
            | b'\r'
            | b'\n'
            | b'"'
            | b'\''
            | b'`'
            | b','
            | b';'
            | b'<'
            | b'>'
            | b'('
            | b')'
            | b'{'
            | b'}'
            | b'['
            | b']'
    )
}

/// Cap on the run length that [`Scanner::token_at`] measures: short words skip every rule.
const SOLID_CAP: usize = 256;

/// A `u32` as an index; `usize` is at least 32 bits on every target the crate builds for.
#[inline]
fn to_usize(n: u32) -> usize {
    usize::try_from(n).unwrap_or(usize::MAX)
}

const CLASS: [u8; 256] = {
    let mut t = [0u8; 256];
    let mut b = 0;
    let mut c = 0u8;
    while b < 256 {
        if c.is_ascii_alphanumeric() || c == b'_' {
            t[b] = WORD | TOKEN;
        }
        if matches!(c, b'-' | b'+' | b'/' | b'=' | b'.' | b'~') {
            t[b] = TOKEN;
        }
        if c == b'=' {
            t[b] |= SEP;
        }
        if c == b':' {
            t[b] = SEP;
        }
        b += 1;
        c = c.wrapping_add(1);
    }
    t
};

#[inline]
fn is_word(b: u8) -> bool {
    CLASS[usize::from(b)] & WORD != 0
}

// ---- compiled tables ----

struct TokenRule {
    kind: &'static str,
    pat: Pattern,
    entropy: f32,
    probe: Option<(usize, Set)>,
    /// Shortest run of non-delimiter bytes that can hold a match.
    solid: usize,
}

struct KeyedRule {
    kind: &'static str,
    pat: Pattern,
    entropy: f32,
}

/// Rules that start with a broad class, found by an inner literal instead: the kind,
/// the literal, and its offset from the match start.
const ANCHORED: &[(&str, &[u8], usize)] = &[
    ("azure-ad-client-secret", b"Q~", 4),
    ("hashicorp-tf-api-token", b".atlasv1.", 14),
    ("maxmind-license-key", b"_mmk", 36),
];

struct Tables {
    tokens: Vec<TokenRule>,
    /// Rules of [`ANCHORED`]: the rule, the literal and its offset.
    anchored: Vec<(usize, &'static [u8], usize)>,
    /// Rules by their first two bytes: `pair_rules[pair_start[k]..pair_start[k + 1]]`.
    pair_start: Vec<u32>,
    pair_rules: Vec<u16>,
    /// Smallest solid length of the rules of each pair, so that short words skip them.
    pair_solid: Vec<u16>,
    starts: Set,
    /// One bit per byte pair that has rules: 8 KB, so that the common miss stays in L1.
    pair_any: Vec<u64>,
    min_solid: usize,
    keyed: Vec<KeyedRule>,
    seeds: Vec<u64>,
    /// One bit per hash of a seed word: most other words miss here with one load.
    seed_bits: Vec<u64>,
    dict: Dict,
}

fn tables() -> &'static Tables {
    static T: OnceLock<Tables> = OnceLock::new();
    T.get_or_init(build)
}

/// A built-in rule. One that does not compile matches nothing; the unit test
/// `every_rule_compiles_and_seeds_load` keeps that from shipping.
fn compile(src: &str) -> Pattern {
    Pattern::new(src).unwrap_or_else(|_| Pattern::never())
}

/// Bytes that end a token for [`TokenRule::solid`].
fn stop_set() -> Set {
    let mut s = Set::default();
    for b in *b" \t\r\n\"'`,;<>(){}[]" {
        s.add(b);
    }
    s
}

/// The provider token rules, compiled.
fn token_rules() -> Vec<TokenRule> {
    let stop = stop_set();
    rules::OWN
        .iter()
        .chain(rules::TOKENS)
        .map(|&(kind, src, entropy)| {
            let pat = compile(src);
            let probe = if pat.first_set().count() > 4 {
                pat.probe()
            } else {
                None
            };
            let solid = pat.solid_len(stop);
            TokenRule {
                kind,
                pat,
                entropy,
                probe,
                solid,
            }
        })
        .collect()
}

/// Rule ids by their first two bytes, the anchored rules apart, and the set of first
/// bytes: a rule is only tried where its first two bytes fit.
type PairLists = (Vec<Vec<u16>>, Vec<(usize, &'static [u8], usize)>, Set);

fn pair_lists(tokens: &[TokenRule]) -> PairLists {
    let mut lists = vec![Vec::new(); 1 << 16];
    let mut starts = Set::default();
    let mut anchored = Vec::new();
    for (i, r) in tokens.iter().enumerate() {
        if let Some(&(_, lit, off)) = ANCHORED.iter().find(|a| a.0 == r.kind) {
            anchored.push((i, lit, off));
            continue;
        }
        let id = u16::try_from(i).unwrap_or(u16::MAX);
        for (first, second) in r.pat.head_pairs() {
            for b0 in (0..=255u8).filter(|&b0| first.has(b0)) {
                starts.add(b0);
                for b1 in 0..=255u8 {
                    let l = &mut lists[usize::from(b0) << 8 | usize::from(b1)];
                    if second.has(b1) && l.last() != Some(&id) {
                        l.push(id);
                    }
                }
            }
        }
    }
    (lists, anchored, starts)
}

/// The keyed rules, and the dictionary words of names: keyed needles and tag lists.
fn keyed_rules() -> (Vec<KeyedRule>, Vec<(&'static [u8], Tag)>) {
    let mut words: Vec<(&'static [u8], Tag)> = Vec::new();
    let mut keyed = Vec::new();
    for (i, &(kind, needles, src, entropy)) in
        rules::OWN_KEYED.iter().chain(rules::KEYED).enumerate()
    {
        keyed.push(KeyedRule {
            kind,
            pat: compile(src),
            entropy,
        });
        let tag = Tag::Keyed(u16::try_from(i).unwrap_or(u16::MAX));
        words.extend(needles.iter().map(|n| (n.as_bytes(), tag)));
    }
    for (list, tag) in [
        (STRONG_SUB, Tag::Strong),
        (STRONG_SEG, Tag::StrongSeg),
        (WEAK_SEG, Tag::WeakSeg),
        (KEY_OWNERS, Tag::Owner),
        (NEGATIVE_SUB, Tag::Negative),
        (PASS_SUB, Tag::Pass),
        (PASS_SEG, Tag::PassSeg),
    ] {
        words.extend(list.iter().map(|w| (w.as_bytes(), tag)));
    }
    (keyed, words)
}

/// The BIP-39 word table and its one-bit-per-hash filter.
fn seed_tables() -> (Vec<u64>, Vec<u64>) {
    let mut seeds = vec![0u64; SEED_SLOTS];
    for w in include_str!("bip39_english.txt").lines() {
        let key = pack(w.as_bytes());
        let mut at = seed_hash(key);
        while seeds[at] != 0 {
            at = (at + 1) % SEED_SLOTS;
        }
        seeds[at] = key;
    }
    let mut seed_bits = vec![0u64; 1 << 10];
    for &k in seeds.iter().filter(|&&k| k != 0) {
        let h = seed_bit(k);
        seed_bits[h >> 6] |= 1 << (h & 63);
    }
    (seeds, seed_bits)
}

fn build() -> Tables {
    let tokens = token_rules();
    let (lists, anchored, starts) = pair_lists(&tokens);
    let mut pair_start = Vec::with_capacity(lists.len() + 1);
    let mut pair_rules = Vec::new();
    let pair_solid = lists
        .iter()
        .map(|l| {
            l.iter()
                .map(|&r| tokens[usize::from(r)].solid)
                .min()
                .map_or(u16::MAX, |s| u16::try_from(s).unwrap_or(u16::MAX))
        })
        .collect();
    for l in &lists {
        pair_start.push(u32::try_from(pair_rules.len()).unwrap_or(u32::MAX));
        pair_rules.extend_from_slice(l);
    }
    pair_start.push(u32::try_from(pair_rules.len()).unwrap_or(u32::MAX));
    let min_solid = tokens
        .iter()
        .filter(|r| !ANCHORED.iter().any(|a| a.0 == r.kind))
        .map(|r| r.solid)
        .min()
        .unwrap_or(0)
        .max(1);
    let (keyed, words) = keyed_rules();
    let (seeds, seed_bits) = seed_tables();
    let mut pair_any = vec![0u64; 1 << 10];
    for (k, l) in lists.iter().enumerate() {
        if !l.is_empty() {
            pair_any[k >> 6] |= 1 << (k & 63);
        }
    }
    Tables {
        tokens,
        anchored,
        pair_any,
        pair_start,
        pair_rules,
        pair_solid,
        starts,
        min_solid,
        keyed,
        seeds,
        seed_bits,
        dict: Dict::new(words),
    }
}

impl Tables {
    #[inline]
    fn pair_has(&self, b0: u8, b1: u8) -> bool {
        let k = usize::from(b0) << 8 | usize::from(b1);
        self.pair_any[k >> 6] & (1 << (k & 63)) != 0
    }

    fn pair(&self, b0: u8, b1: u8) -> &[u16] {
        let k = usize::from(b0) << 8 | usize::from(b1);
        let (s, e) = (
            to_usize(self.pair_start[k]),
            to_usize(self.pair_start[k + 1]),
        );
        &self.pair_rules[s..e]
    }
}

// ---- keyword dictionary ----

#[derive(Clone, Copy, PartialEq, Eq)]
enum Tag {
    /// Anywhere in a name: a strong secret word.
    Strong,
    /// A whole name segment: a strong secret word.
    StrongSeg,
    /// A whole name segment: a weak secret word.
    WeakSeg,
    /// A segment that turns a following `key` segment strong: `api`, `client`.
    Owner,
    /// Anywhere: the name describes something about the secret, not the secret.
    Negative,
    /// Anywhere: a password word.
    Pass,
    /// A whole segment: a password word.
    PassSeg,
    /// A provider keyword of [`rules::KEYED`].
    Keyed(u16),
}

/// Lowercase words looked up by their first two bytes.
struct Dict {
    /// One bit per bigram that starts a word.
    any: Vec<u64>,
    /// Words of bigram `k`: `words[start[k]..start[k + 1]]`.
    start: Vec<u16>,
    words: Vec<(u16, &'static [u8], Tag)>,
}

impl Dict {
    fn new(list: Vec<(&'static [u8], Tag)>) -> Self {
        let mut words: Vec<(u16, &'static [u8], Tag)> = list
            .into_iter()
            .filter(|(w, _)| w.len() >= 2)
            .map(|(w, t)| (u16::from(w[0]) << 8 | u16::from(w[1]), w, t))
            .collect();
        words.sort_by_key(|e| e.0);
        let mut start = Vec::with_capacity((1 << 16) + 1);
        let mut at = 0;
        for k in 0..=(1u32 << 16) {
            while at < words.len() && u32::from(words[at].0) < k {
                at += 1;
            }
            start.push(u16::try_from(at).unwrap_or(u16::MAX));
        }
        let mut any = vec![0u64; 1 << 10];
        for w in &words {
            let k = usize::from(w.0);
            any[k >> 6] |= 1 << (k & 63);
        }
        Self { any, start, words }
    }

    #[inline]
    fn bucket(&self, a: u8, b: u8) -> &[(u16, &'static [u8], Tag)] {
        let k = usize::from(a) << 8 | usize::from(b);
        if self.any[k >> 6] & (1 << (k & 63)) == 0 {
            return &[];
        }
        &self.words[usize::from(self.start[k])..usize::from(self.start[k + 1])]
    }
}

// ---- BIP-39 seed words (MIT, bitcoin/bips bip-0039/english.txt) ----

const SEED_SLOTS: usize = 4096;

fn pack(w: &[u8]) -> u64 {
    w.iter()
        .take(8)
        .fold(0u64, |acc, &b| (acc << 8) | u64::from(b))
}

fn seed_hash(key: u64) -> usize {
    usize::try_from(key.wrapping_mul(0x9E37_79B9_7F4A_7C15) >> 52).unwrap_or(0) % SEED_SLOTS
}

fn seed_bit(key: u64) -> usize {
    usize::try_from(key.wrapping_mul(0xD6E8_FEB8_6659_FD93) >> 48).unwrap_or(0)
}

/// Whether the last segment of `name` sets a value: `setPassword`, `with_password`.
fn is_setter(name: &[u8]) -> bool {
    let last = name
        .iter()
        .rposition(|&c| matches!(c, b'.' | b'$' | b'-'))
        .map_or(name, |p| &name[p + 1..]);
    [&b"set"[..], b"with"]
        .iter()
        .any(|w| last.len() > w.len() && last[..w.len()].eq_ignore_ascii_case(w))
}

fn is_name_byte(c: u8) -> bool {
    c.is_ascii_alphanumeric() || matches!(c, b'_' | b'.' | b'-' | b'$')
}

/// The name that a quoted value at `q` belongs to, when no `=` or `:` rule reads it:
/// `name(`, `name ==`, `name ===`, `name !=`, `['name'] =`, SQL `PASSWORD` and
/// `IDENTIFIED BY`. Returns the name span and whether it is a call.
fn quoted_name_before(b: &[u8], q: usize) -> Option<(usize, usize, bool)> {
    let mut k = q;
    while k > 0 && q - k < 8 && matches!(b[k - 1], b' ' | b'\t') {
        k -= 1;
    }
    let spaced = k < q;
    let prev = *b.get(k.checked_sub(1)?)?;
    let name_end = |mut e: usize| {
        while e > 0 && matches!(b[e - 1], b' ' | b'\t') {
            e -= 1;
        }
        e
    };
    let name_at = |e: usize| {
        let mut s = e;
        while s > 0 && e - s < 64 && is_name_byte(b[s - 1]) {
            s -= 1;
        }
        (s < e).then_some((s, e))
    };
    match prev {
        b'(' if !spaced => {
            let (s, e) = name_at(k - 1)?;
            Some((s, e, true))
        }
        b'=' => {
            let mut e = k - 1;
            while e > 0 && k - e < 3 && b[e - 1] == b'=' {
                e -= 1;
            }
            if e > 0 && b[e - 1] == b'!' {
                e -= 1;
            }
            let eqs = k - e;
            let e = name_end(e);
            if eqs >= 2 {
                let (s, e) = name_at(e)?;
                return Some((s, e, false));
            }
            // `['NAME'] =` and `["NAME"] =`.
            if e < 3 || b[e - 1] != b']' || !matches!(b[e - 2], b'\'' | b'"') {
                return None;
            }
            let close = e - 2;
            let (s, ne) = name_at(close)?;
            (s >= 2 && b[s - 1] == b[close] && b[s - 2] == b'[').then_some((s, ne, false))
        }
        c if spaced && c.is_ascii_alphabetic() => {
            let (s, e) = name_at(k)?;
            let word = &b[s..e];
            if word.eq_ignore_ascii_case(b"password") {
                return Some((s, e, false));
            }
            let by = word.eq_ignore_ascii_case(b"by")
                && s >= 11
                && b[s - 11..s - 1].eq_ignore_ascii_case(b"identified");
            by.then_some((s, e, false))
        }
        _ => None,
    }
}

/// Whether lowercase `w` is a common English or filler word: a BIP-39 word or a
/// filler such as `null`, `test` or `value`.
pub(crate) fn is_common_word(w: &[u8]) -> bool {
    (3..=8).contains(&w.len()) && is_seed_word(tables(), w) || FILLER_WORDS.contains(&w)
}

fn is_seed_word(t: &Tables, w: &[u8]) -> bool {
    let key = pack(w);
    let h = seed_bit(key);
    if t.seed_bits[h >> 6] & (1 << (h & 63)) == 0 {
        return false;
    }
    let mut at = seed_hash(key);
    loop {
        match t.seeds[at] {
            0 => return false,
            k if k == key => return true,
            _ => at = (at + 1) % SEED_SLOTS,
        }
    }
}

// ---- names ----

/// Whether a name is an HTTP header, and which one.
#[derive(Clone, Copy, Default, PartialEq, Eq)]
enum Field {
    /// Any other name.
    #[default]
    Plain,
    /// A header that carries a key, such as `X-Api-Key`.
    Header,
    /// `Authorization` or `Proxy-Authorization`: a scheme, then the value.
    Authorization,
}

/// What a name says about its value.
#[derive(Clone, Copy, Default)]
struct Name {
    strength: f32,
    negative: bool,
    password: bool,
    field: Field,
    keyed: [u16; 6],
    nkeyed: usize,
}

const STRONG_SUB: &[&str] = &[
    "password",
    "passwd",
    "passwort",
    "passphrase",
    "passcode",
    "secret",
    "token",
    "apikey",
    "api_key",
    "api-key",
    "privatekey",
    "private_key",
    "private-key",
    "accesskey",
    "access_key",
    "access-key",
    "credential",
    "kennwort",
    "contrasena",
    "haslo",
    "senha",
    "authorization",
    "auth_key",
    "authkey",
    "signingkey",
    "signing_key",
    "masterkey",
    "master_key",
];
const STRONG_SEG: &[&str] = &[
    "pass", "pwd", "pw", "psk", "creds", "sas", "mnemonic", "bearer", "pat",
];
const WEAK_SEG: &[&str] = &[
    "key",
    "auth",
    "cookie",
    "session",
    "sessionid",
    "sid",
    "dsn",
    "salt",
    "pin",
    "otp",
    "jwt",
    "cred",
    "signature",
    "sig",
    "hmac",
    "seed",
    "connectionstring",
    "license",
    "webhook",
];
const KEY_OWNERS: &[&str] = &[
    "api",
    "access",
    "private",
    "secret",
    "signing",
    "encryption",
    "master",
    "app",
    "client",
    "service",
    "account",
    "license",
    "consumer",
    "deploy",
    "shared",
    "storage",
    "subscription",
];
const PASS_SUB: &[&str] = &["pass", "pwd", "kennwort", "contrasena", "haslo", "senha"];
const PASS_SEG: &[&str] = &["pw", "psk"];
const NEGATIVE_SUB: &[&str] = &[
    "tokeniz",
    "max_token",
    "maxtoken",
    "tokens_used",
    "token_count",
    "num_token",
    "csrf",
    "xsrf",
    "token_type",
    "tokentype",
    "passwordless",
    "keyboard",
    "keycode",
    "keyword",
    "length",
    "policy",
    "reset",
    "_hash",
    "hashed",
    "file",
    "path",
    "_url",
    "-url",
    "_uri",
    "_name",
    "-name",
    "username",
    "_type",
    "_id",
    "count",
    "expir",
    "ttl",
    "timeout",
    "field",
    "label",
    "enable",
    "required",
    "header",
    "prefix",
    "format",
    "rotation",
    "version",
    "endpoint",
    "location",
    "_dir",
    "mode",
    "method",
    "provider",
    "kind",
    "size",
    "limit",
    "regex",
    "pattern",
    "valid",
    "strength",
    "hint",
    "placeholder",
    "message",
    "error",
    "input",
    "form",
    "_min",
    "_max",
    "min_",
    "max_",
    "public",
    "pubkey",
    "cert",
    "store",
    "sock",
    "_ids",
    "issuer",
    "audience",
    "algorithm",
    "region",
    "_host",
    "_port",
    "_user",
];

fn lower_into<'a>(src: &[u8], buf: &'a mut [u8; 64]) -> &'a [u8] {
    let n = src.len().min(64);
    for (d, s) in buf.iter_mut().zip(&src[..n]) {
        *d = s.to_ascii_lowercase();
    }
    &buf[..n]
}

fn has(hay: &[u8], needle: &str) -> bool {
    model::contains(hay, needle.as_bytes())
}

/// Whether a name segment can start or end at `q`: punctuation, a case change from
/// lower to upper, or a change between letters and digits.
fn boundary(raw: &[u8], q: usize) -> bool {
    if q == 0 || q >= raw.len() {
        return true;
    }
    let (a, b) = (raw[q - 1], raw[q]);
    !a.is_ascii_alphanumeric()
        || !b.is_ascii_alphanumeric()
        || (a.is_ascii_lowercase() && b.is_ascii_uppercase())
        || (a.is_ascii_digit() != b.is_ascii_digit())
}

fn classify(t: &Tables, raw: &[u8]) -> Name {
    let raw = &raw[..raw.len().min(64)];
    let mut buf = [0u8; 64];
    let low = lower_into(raw, &mut buf);
    let mut name = Name::default();
    let (mut owner, mut key_seg) = (false, false);
    for p in 0..low.len().saturating_sub(1) {
        for &(_, w, tag) in t.dict.bucket(low[p], low[p + 1]) {
            if !model::starts(&low[p..], w) {
                continue;
            }
            let seg = boundary(raw, p) && boundary(raw, p + w.len());
            match tag {
                Tag::Strong => name.strength = 1.0,
                Tag::StrongSeg if seg => name.strength = 1.0,
                Tag::WeakSeg if seg => {
                    name.strength = name.strength.max(0.5);
                    key_seg |= w == b"key";
                }
                Tag::Owner if seg => owner = true,
                Tag::Negative => name.negative = true,
                Tag::Pass => name.password = true,
                Tag::PassSeg if seg => name.password = true,
                Tag::Keyed(i) if name.nkeyed < name.keyed.len() => {
                    name.keyed[name.nkeyed] = i;
                    name.nkeyed += 1;
                }
                Tag::StrongSeg | Tag::WeakSeg | Tag::Owner | Tag::PassSeg | Tag::Keyed(_) => {}
            }
        }
    }
    if owner && key_seg {
        name.strength = 1.0;
    }
    if name.password {
        name.strength = name.strength.max(1.0);
    }
    name.field = if low == b"authorization" || low == b"proxy-authorization" {
        Field::Authorization
    } else if matches!(
        low,
        b"x-api-key"
            | b"api-key"
            | b"x-auth-token"
            | b"cookie"
            | b"set-cookie"
            | b"x-goog-api-key"
            | b"private-token"
            | b"x-access-token"
    ) {
        Field::Header
    } else {
        Field::Plain
    };
    name
}

/// Keys published in provider documentation. The Stripe keys are split so that push
/// protection does not take them for leaked keys.
const KNOWN_EXAMPLES: &[&[u8]] = &[
    concat!("sk_", "test_4eC39HqLyjWDarjtT1zdp7dc").as_bytes(),
    concat!("pk_", "test_TYooMQauvdEDq54NiTphI7jx").as_bytes(),
    concat!("sk_", "test_BQokikJOvBiI2HlWgH4olfQ2").as_bytes(),
    "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY".as_bytes(),
    "ghp_xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx".as_bytes(),
];

/// Whether a rule value is a published example or a placeholder.
fn is_example(v: &[u8]) -> bool {
    let mut buf = [0u8; 64];
    let low = lower_into(v, &mut buf);
    has(low, "example")
        || has(low, "xxxxxx")
        || model::is_repetitive(v)
        || KNOWN_EXAMPLES.contains(&v)
}

/// Whether base64 text that starts a PEM block (`-----BEGIN ...`) holds a private key,
/// not a certificate or a public key.
fn b64_pem_is_private(v: &[u8]) -> bool {
    let mut out = [0u8; 48];
    let (mut acc, mut bits, mut n) = (0u32, 0, 0);
    for &c in v.iter().take(64) {
        let d = match c {
            b'A'..=b'Z' => c - b'A',
            b'a'..=b'z' => c - b'a' + 26,
            b'0'..=b'9' => c - b'0' + 52,
            b'+' => 62,
            b'/' => 63,
            _ => break,
        };
        acc = (acc << 6) | u32::from(d);
        bits += 6;
        if bits >= 8 {
            bits -= 8;
            out[n] = u8::try_from((acc >> bits) & 0xff).unwrap_or(0);
            n += 1;
        }
    }
    let head = &out[..n];
    head.windows(7).any(|w| w == b"PRIVATE") || head.windows(7).any(|w| w == b"OPENSSH")
}

/// Match `rule` at `i` and check its value; returns the match end and the value span.
fn rule_match(b: &[u8], rule: &TokenRule, i: usize) -> Option<(usize, (usize, usize))> {
    let (end, (s, e)) = rule.pat.match_at(b, i)?;
    let v = &b[s..e];
    if model::entropy(v) < rule.entropy
        || is_example(v)
        || (v.starts_with(b"LS0tLS1") && !b64_pem_is_private(v))
    {
        return None;
    }
    Some((end, (s, e)))
}

// ---- scanner ----

struct Scanner<'a> {
    b: &'a [u8],
    found: Vec<Finding>,
    keep: Option<Vec<Candidate>>,
    /// Run of short lowercase words: `(start, count, end)`.
    words: (usize, usize, usize),
    /// Position of the next stop byte after the last token start, for [`Self::token_at`].
    next_stop: usize,
    /// The name of the value that [`Self::assignment`] judges.
    name: Option<(usize, usize)>,
    /// Names classified lately: keys repeat in logs and config files.
    names: Box<[NameSlot]>,
    /// Values judged lately, for [`Self::judge`].
    judged: Box<[Option<JudgeSlot>; JUDGE_SLOTS]>,
    /// The command segment of the last `-p` flag.
    cmd: Option<Cmd>,
    /// The last [`window`] that held no line break, for [`Self::judge`].
    cut: Option<(usize, usize)>,
    /// The last line that [`Self::judge`] classified: start, end, code, markup.
    line: (usize, usize, bool, bool),
}

const NAME_SLOTS: usize = 256;

/// A judged value and what its score depends on, so that a value seen again in the same
/// setting is not scored twice: logs repeat tokens.
#[derive(Clone, Copy)]
struct JudgeSlot {
    value: (usize, usize),
    name: (usize, usize),
    ctx: Context,
    line: (bool, bool),
    kind: &'static str,
    score: f32,
}

/// Number of judged values remembered.
const JUDGE_SLOTS: usize = 64;

/// Slot of a value: its length and its first and last bytes.
fn judge_slot(v: &[u8]) -> usize {
    let n = v.len();
    let h = u32::try_from(n)
        .unwrap_or(u32::MAX)
        .wrapping_mul(0x9E37_79B1)
        ^ u32::from(v[0]).wrapping_mul(0x85EB_CA6B)
        ^ u32::from(v[n - 1]).wrapping_mul(0xC2B2_AE35)
        ^ u32::from(v[n / 2]).wrapping_mul(0x27D4_EB2F);
    to_usize(h >> 26) & (JUDGE_SLOTS - 1)
}

/// A cached [`classify`] result for a name of at most 32 bytes.
#[derive(Clone, Copy, Default)]
struct NameSlot {
    len: u8,
    key: [u8; 32],
    name: Name,
}

impl<'a> Scanner<'a> {
    fn new(b: &'a [u8], keep: bool) -> Self {
        Self {
            b,
            found: Vec::new(),
            keep: keep.then(Vec::new),
            words: (0, 0, 0),
            next_stop: 0,
            name: None,
            names: vec![NameSlot::default(); NAME_SLOTS].into_boxed_slice(),
            judged: Box::new([None; JUDGE_SLOTS]),
            cmd: None,
            cut: None,
            line: (usize::MAX, 0, false, false),
        }
    }

    fn run(self) -> Vec<Finding> {
        self.run_keep().0
    }

    fn run_keep(mut self) -> (Vec<Finding>, Vec<Candidate>) {
        self.private_keys();
        self.urls();
        self.anchored(tables());
        self.bytes();
        self.quoted_names(tables());
        crate::formats::scan(self.b, &mut self.found);
        let mut found = std::mem::take(&mut self.found);
        // At one start, a fixed format (score 1) wins over a scored value; then the longer.
        found.sort_by(|a, b| {
            a.start
                .cmp(&b.start)
                .then(b.score.total_cmp(&a.score))
                .then(b.end.cmp(&a.end))
        });
        // Overlapping spans merge into their union, so no part of either leaks; the
        // longer finding names the kind.
        let mut out: Vec<Finding> = Vec::with_capacity(found.len());
        for f in found {
            match out.last_mut() {
                Some(last) if f.start < last.end => {
                    if f.end > last.end {
                        // A fixed format names the kind; else the longer finding.
                        if (f.score >= 1.0 && last.score < 1.0)
                            || ((f.score >= 1.0) == (last.score >= 1.0)
                                && f.end - f.start > last.end - last.start)
                        {
                            last.kind = f.kind;
                            last.score = f.score;
                        }
                        last.end = f.end;
                    }
                }
                _ => out.push(f),
            }
        }
        (out, self.keep.unwrap_or_default())
    }

    fn push(&mut self, start: usize, end: usize, kind: &'static str, score: f32) {
        if end > start {
            self.found.push(Finding {
                start,
                end,
                kind,
                score,
            });
        }
    }

    /// Whether the line around `start..end` is code, and whether it is markup. The last
    /// line is kept, so values on one line classify it once.
    #[inline]
    fn line_kind(&mut self, start: usize, end: usize) -> (bool, bool) {
        let b = self.b;
        // A window without a line break stays one when the value moves inside it, as long
        // as the earlier value held no break byte either: long one-line inputs.
        let w = window(b.len(), start, end);
        let (ls, le) = if self.cut == Some(w) {
            w
        } else {
            let (ls, le) = line_around(b, start, end);
            self.cut = ((ls, le) == w && !b[start..end].iter().any(|&c| c == b'\n' || c == b'\\'))
                .then_some(w);
            (ls, le)
        };
        if self.line.0 != ls || self.line.1 != le {
            let l = &b[ls..le];
            self.line = (ls, le, model::is_code_line(l), model::is_markup_line(l));
        }
        (self.line.2, self.line.3)
    }

    /// Score a value with the model and keep it when it passes.
    fn judge(&mut self, start: usize, end: usize, kind: &'static str, ctx: Context) {
        if end <= start || end - start > 1024 || model::is_reference(&self.b[start..end]) {
            return;
        }
        let b = self.b;
        let line = self.line_kind(start, end);
        let name = self.name.map_or(&b[..0], |(s, e)| &b[s..e]);
        let slot = judge_slot(&b[start..end]);
        if self.keep.is_none()
            && let Some(j) = self.judged[slot]
            && j.kind == kind
            && j.line == line
            && j.ctx == ctx
            && b[j.value.0..j.value.1] == b[start..end]
            && b[j.name.0..j.name.1] == *name
        {
            if j.score >= THRESHOLD {
                self.push(start, end, kind, j.score);
            }
            return;
        }
        let features = model::features_in(&b[start..end], &ctx, name, line.0, line.1);
        let mut score = if self.keep.is_some() {
            model::score(&features)
        } else {
            model::decide(&features)
        };
        if score < THRESHOLD
            && (kind == "password" && model::password_floor(&b[start..end], &features, &ctx)
                || model::token_floor(&features, &ctx))
        {
            score = THRESHOLD;
        }
        if let Some(keep) = &mut self.keep {
            keep.push(Candidate {
                start,
                end,
                kind,
                family: ctx.family,
                features,
                score,
            });
        }
        self.judged[slot] = Some(JudgeSlot {
            value: (start, end),
            name: self.name.unwrap_or((0, 0)),
            ctx,
            line,
            kind,
            score,
        });
        if score >= THRESHOLD {
            self.push(start, end, kind, score);
        }
    }

    // ---- private keys ----

    fn private_keys(&mut self) {
        let b = self.b;
        let begins: Vec<usize> = find_all(b, b"-----BEGIN").collect();
        let mut end_cache: Option<usize> = None;
        let mut searched = false;
        let mut covered = 0;
        for (n, &start) in begins.iter().enumerate() {
            if start < covered {
                continue;
            }
            let head_end = match find(&b[start + 10..b.len().min(start + 120)], b"-----") {
                Some(j) => start + 10 + j + 5,
                None => continue,
            };
            if find(&b[start..head_end], b"PRIVATE KEY").is_none() {
                continue;
            }
            // The next END line, searched once per region, so that many BEGIN lines
            // without an END stay linear.
            if end_cache.is_some_and(|e| e < head_end) || (end_cache.is_none() && !searched) {
                end_cache = find(&b[head_end..], b"-----END").map(|j| head_end + j);
                searched = true;
            }
            let next_begin = begins.get(n + 1).copied().unwrap_or(b.len());
            let end = match end_cache {
                Some(e) if e < next_begin => {
                    let tail = &b[e + 8..b.len().min(e + 120)];
                    find(tail, b"-----").map_or(e + 8, |k| e + 8 + k + 5)
                }
                _ => unterminated_end(b, head_end, next_begin),
            };
            // A header without a body is a label or a placeholder, not a key.
            let body = b[head_end..end]
                .iter()
                .filter(|c| c.is_ascii_alphanumeric())
                .take(40)
                .count();
            if body < 40 {
                continue;
            }
            self.push(start, end, "private-key", 1.0);
            covered = end;
        }
    }

    // ---- URLs ----

    fn urls(&mut self) {
        let b = self.b;
        let marks: Vec<usize> = find_all(b, b"://").collect();
        for p in marks {
            let mut s = p;
            while s > 0
                && p - s < 32
                && (b[s - 1].is_ascii_alphanumeric() || matches!(b[s - 1], b'+' | b'.' | b'-'))
            {
                s -= 1;
            }
            if p - s < 2 {
                continue;
            }
            let from = p + 3;
            let mut stop = from;
            let mut at = None;
            while stop < b.len() && stop - from < 512 {
                match b[stop] {
                    b' ' | b'\t' | b'\n' | b'\r' | b'"' | b'\'' | b'<' | b'>' | b'`' | b'/' => {
                        break;
                    }
                    b'@' => at = Some(stop),
                    _ => {}
                }
                stop += 1;
            }
            let Some(at) = at else { continue };
            let info = &b[from..at];
            let ctx = Context {
                family: Family::Url,
                key_strength: 1.0,
                key_negative: false,
                quoted: false,
            };
            match info.iter().position(|&c| c == b':') {
                Some(c) => self.judge(from + c + 1, at, "url-password", ctx),
                None if info.len() >= 16 => {
                    let ctx = Context {
                        key_strength: 0.5,
                        ..ctx
                    };
                    self.judge(from, at, "url-token", ctx);
                }
                None => {}
            }
        }
    }

    // ---- the byte loop ----

    fn bytes(&mut self) {
        let t = tables();
        let b = self.b;
        let n = b.len();
        let mut i = 0;
        let mut run = usize::MAX;
        while i < n {
            let c = b[i];
            let k = CLASS[usize::from(c)];
            if k & TOKEN != 0 {
                if run == usize::MAX {
                    run = i;
                }
                if k & WORD != 0 {
                    // Word bytes after the first cannot start a token, so skip them; a
                    // short word that a stop byte ends is shorter than every rule.
                    let mut j = i + 1;
                    while j < n && CLASS[usize::from(b[j])] == WORD | TOKEN {
                        j += 1;
                    }
                    if let Some(end) = self.word_token(t, i, j) {
                        if run < i {
                            self.on_run(t, run, i);
                        }
                        run = usize::MAX;
                        i = end.max(i + 1);
                        continue;
                    }
                    i = j;
                    continue;
                }
                if t.starts.has(c)
                    && (i == 0 || !is_word(b[i - 1]))
                    && let Some(end) = self.token_at(t, i, true)
                {
                    if run < i {
                        self.on_run(t, run, i);
                    }
                    run = usize::MAX;
                    i = end.max(i + 1);
                    continue;
                }
            } else if run != usize::MAX {
                self.on_run(t, run, i);
                run = usize::MAX;
            }
            if k & SEP != 0
                && let Some(end) = self.assignment(t, i)
            {
                if run != usize::MAX {
                    self.on_run(t, run, i);
                    run = usize::MAX;
                }
                i = end.max(i + 1);
                continue;
            }
            i += 1;
        }
        if run != usize::MAX {
            self.on_run(t, run, n);
        }
        self.words_flush();
    }

    /// A provider token in the word `i..j`: after a JSON escape (`\\n`, `\\u0027`) at its
    /// start, or at the word start when the word is long enough for a rule there.
    #[inline]
    fn word_token(&mut self, t: &Tables, i: usize, j: usize) -> Option<usize> {
        let b = self.b;
        let n = b.len();
        if i > 0
            && b[i - 1] == b'\\'
            && let Some(k) = escape_len(b, i)
            && i + k + 1 < j
            && t.pair_has(b[i + k], b[i + k + 1])
            && let Some(end) = self.token_at(t, i + k, true)
        {
            return Some(end);
        }
        let c = b[i];
        let c1 = b.get(i + 1).copied().unwrap_or(0);
        let start = t.pair_has(c, c1) && (i == 0 || !is_word(b[i - 1]));
        if start
            && !(j - i < usize::from(t.pair_solid[usize::from(c) << 8 | usize::from(c1)])
                && (j == n || is_stop(b[j])))
        {
            return self.token_at(t, i, true);
        }
        None
    }

    /// Try the provider rules at `i`; returns the end of a match.
    fn token_at(&mut self, t: &Tables, i: usize, push: bool) -> Option<usize> {
        let b = self.b;
        let rules = t.pair(b[i], b.get(i + 1).copied().unwrap_or(0));
        if rules.is_empty() {
            return None;
        }
        // Length of the run of non-delimiter bytes, capped: short words skip every rule.
        // The next stop byte is cached: stops only move forward, so this stays linear.
        if self.next_stop <= i && self.next_stop != b.len() || self.next_stop < i {
            let mut e = i;
            while e < b.len() && !is_stop(b[e]) {
                e += 1;
            }
            self.next_stop = e;
        }
        let solid = (self.next_stop - i).min(SOLID_CAP);
        if solid < t.min_solid {
            return None;
        }
        let solid = if solid == SOLID_CAP {
            usize::MAX
        } else {
            solid
        };
        for &r in rules {
            let rule = &t.tokens[usize::from(r)];
            if rule.solid > solid || !rule.pat.prefix_at(b, i) {
                continue;
            }
            if let Some((off, set)) = rule.probe
                && b.get(i + off).is_none_or(|&x| !set.has(x))
            {
                continue;
            }
            // After an escape the token starts a new word: match on the slice, so that
            // `\\b` sees no word byte before it.
            let base = if i > 0 && is_word(b[i - 1]) { i } else { 0 };
            let Some((end, (s, e))) = rule_match(&b[base..], rule, i - base) else {
                continue;
            };
            let (end, s, e) = (end + base, s + base, e + base);
            if push {
                self.push(s, e, rule.kind, 1.0);
            }
            return Some(end.max(e));
        }
        None
    }

    /// The rules of [`ANCHORED`], found by their inner literal.
    fn anchored(&mut self, t: &Tables) {
        let b = self.b;
        for &(r, lit, off) in &t.anchored {
            let rule = &t.tokens[r];
            for p in find_all(b, lit) {
                if p < off {
                    continue;
                }
                if let Some((_, (s, e))) = rule_match(b, rule, p - off) {
                    self.push(s, e, rule.kind, 1.0);
                }
            }
        }
    }

    // ---- name = value ----

    /// Read `name = value` at the separator `sep`; returns the end of a value that was
    /// read, so that the byte loop goes on after it.
    fn assignment(&mut self, t: &Tables, sep: usize) -> Option<usize> {
        let b = self.b;
        let n = b.len();
        let c = b[sep];
        let prev = if sep > 0 { b[sep - 1] } else { b'\n' };
        let next = b.get(sep + 1).copied().unwrap_or(b'\n');
        if c == b':'
            && let Some(end) = self.pgpass_at(sep)
        {
            return Some(end);
        }
        let vstart = value_start(c, prev, next, sep)?;
        let (j, kend) = name_span(b, sep);
        let key = &b[j..kend];
        if key.len() < 2 || !key.iter().any(u8::is_ascii_alphabetic) {
            return None;
        }
        if c == b'=' && (key.eq_ignore_ascii_case(b"key") || key.eq_ignore_ascii_case(b"name")) {
            return self.key_value_pair(t, sep);
        }
        let name = self.classify_cached(t, key);
        if name.strength == 0.0 && name.nkeyed == 0 {
            return None;
        }
        // The value.
        let v = vstart
            + b[vstart..n.min(vstart + 8)]
                .iter()
                .take_while(|&&x| matches!(x, b' ' | b'\t'))
                .count();
        let (mut vs, mut ve, quoted) = value_at(b, v)?;
        // `NAME=a&b` on its own line (`.env`, shell): `&` is part of the value, not a
        // query separator.
        if !quoted && b.get(ve) == Some(&b'&') && line_start_name(b, j) {
            ve = amp_value_end(b, ve);
        }
        if name.field == Field::Authorization {
            (vs, ve) = match auth_value(b, vs, ve, quoted) {
                Ok(span) => span,
                Err(end) => return Some(end),
            };
        }
        if !plain_value(b, vs, ve) {
            return None;
        }
        if let Some(end) = self.token_at(t, vs, true) {
            return Some(end);
        }
        if let Some(end) = self.keyed_at(t, &name, vs) {
            return Some(ve.max(end));
        }
        if name.strength == 0.0 {
            return None;
        }
        // A passphrase of several words after a password name: quoted, or `NAME=` to the
        // end of the line.
        if name.password && !name.negative && name.strength >= 1.0 && ends_with_password_word(key) {
            // Unquoted, only `NAME=value ...` with nothing between `=` and the value.
            let bare = c == b'=' && vstart == sep + 1 && v == vstart;
            if let Some(pe) = passphrase_end(b, vs, ve, quoted, bare) {
                self.push(vs, pe, "password", 0.9);
                return Some(pe);
            }
        }
        Some(self.judge_assigned(&name, (j, kend), (v, vs, ve), quoted))
    }

    /// Judge the value `vs..ve` of the name `key`; `v..vs` holds an authorization scheme.
    /// Returns where the byte loop goes on.
    fn judge_assigned(
        &mut self,
        name: &Name,
        key: (usize, usize),
        (v, vs, ve): (usize, usize, usize),
        quoted: bool,
    ) -> usize {
        let (kind, family) = assign_kind(self.b, name, v, vs);
        let ctx = Context {
            family,
            key_strength: name.strength,
            key_negative: name.negative,
            quoted,
        };
        self.name = Some(key);
        self.judge(vs, ve, kind, ctx);
        self.name = None;
        // A lowercase word may start a seed phrase: let the byte loop read it.
        if self.b[vs..ve].iter().all(u8::is_ascii_lowercase) {
            return vs;
        }
        ve
    }

    /// Quoted values that no `=` or `:` rule reads: `PASSWORD 'x'` and `IDENTIFIED BY 'x'`
    /// in SQL, `setPassword("x")`, `env['PGPASSWORD'] = 'x'` and `password === 'x'`.
    fn quoted_names(&mut self, t: &Tables) {
        let b = self.b;
        let mut i = 0;
        while let Some(q) = b[i..].iter().position(|&c| c == b'\'' || c == b'"') {
            let q = i + q;
            i = q + 1;
            let Some(close) = b[q + 1..b.len().min(q + 130)]
                .iter()
                .position(|&c| c == b[q] || c == b'\n')
                .map(|k| q + 1 + k)
            else {
                continue;
            };
            if b[close] != b[q] || close == q + 1 {
                continue;
            }
            // A literal without a name may hold quoted values (`psql -c "... PASSWORD 'x'"`),
            // so the loop goes on inside it.
            if let Some((ns, ne, setter)) = quoted_name_before(b, q) {
                i = close + 1;
                let key = &b[ns..ne];
                let mut name = self.classify_cached(t, key);
                // SQL `IDENTIFIED BY 'x'`: the keyword names a password.
                if key.eq_ignore_ascii_case(b"by") {
                    name.strength = 1.0;
                    name.password = true;
                }
                let ok = !name.negative
                    && if setter {
                        name.password && ends_with_password_word(key) && is_setter(key)
                    } else {
                        name.strength >= 1.0
                    };
                if ok {
                    let ctx = Context {
                        family: Family::Assign,
                        key_strength: name.strength,
                        key_negative: false,
                        quoted: true,
                    };
                    let kind = if name.password {
                        "password"
                    } else {
                        "generic-secret"
                    };
                    self.name = Some((ns, ne));
                    self.judge(q + 1, close, kind, ctx);
                    self.name = None;
                }
            }
        }
    }

    /// A `.pgpass` line `host:port:db:user:password` around the `:` at `sep`.
    fn pgpass_at(&mut self, sep: usize) -> Option<usize> {
        let (s, e) = pgpass(self.b, sep)?;
        let ctx = Context {
            family: Family::Url,
            key_strength: 1.0,
            key_negative: false,
            quoted: false,
        };
        self.judge(s, e, "password", ctx);
        Some(e)
    }

    /// A keyed provider rule of `name` that matches at `vs`; returns the match end.
    fn keyed_at(&mut self, t: &Tables, name: &Name, vs: usize) -> Option<usize> {
        for &r in &name.keyed[..name.nkeyed] {
            let rule = &t.keyed[usize::from(r)];
            if let Some((_, (s, e))) = rule.pat.match_at(self.b, vs) {
                let val = &self.b[s..e];
                if model::entropy(val) >= rule.entropy && !is_example(val) {
                    self.push(s, e, rule.kind, 1.0);
                    return Some(e);
                }
            }
        }
        None
    }

    /// [`classify`] through a small cache keyed by the name bytes.
    fn classify_cached(&mut self, t: &Tables, key: &[u8]) -> Name {
        if key.len() > 32 {
            return classify(t, key);
        }
        let h = key.iter().fold(0x811c_9dc5u32, |h, &c| {
            (h ^ u32::from(c)).wrapping_mul(0x0100_0193)
        });
        let slot = &mut self.names[to_usize(h >> 24) % NAME_SLOTS];
        if usize::from(slot.len) == key.len() && &slot.key[..key.len()] == key && slot.len > 0 {
            return slot.name;
        }
        let name = classify(t, key);
        slot.len = u8::try_from(key.len()).unwrap_or(0);
        slot.key[..key.len()].copy_from_slice(key);
        slot.name = name;
        name
    }

    /// `<add key="ApiKey" value="..."/>`, `{name: "TOKEN", value: "..."}`: the secret
    /// name is the value of `key` or `name`, and the secret follows in `value`.
    fn key_value_pair(&mut self, t: &Tables, sep: usize) -> Option<usize> {
        let b = self.b;
        let (ns, ne, quoted) = value_at(b, sep + 1)?;
        if !quoted {
            return None;
        }
        let name = classify(t, &b[ns..ne]);
        let mut v = ne + 1;
        while v < b.len() && v - ne < 8 && matches!(b[v], b' ' | b'\t' | b',') {
            v += 1;
        }
        let rest = &b[v..b.len().min(v + 6)];
        if name.strength == 0.0 || !rest.eq_ignore_ascii_case(b"value=") {
            return Some(ne);
        }
        let (vs, ve, quoted) = value_at(b, v + 6)?;
        let kind = if name.password {
            "password"
        } else {
            "generic-secret"
        };
        let ctx = Context {
            family: Family::Assign,
            key_strength: name.strength,
            key_negative: name.negative,
            quoted,
        };
        self.name = Some((ns, ne));
        self.judge(vs, ve, kind, ctx);
        self.name = None;
        Some(ve)
    }

    // ---- runs of token bytes ----

    fn on_run(&mut self, t: &Tables, rs: usize, re: usize) {
        let b = self.b;
        // `\nNAME` in a JSON string: the run starts after the escape letter.
        let rs = if rs > 0 && b[rs - 1] == b'\\' && matches!(b[rs], b'n' | b'r' | b't') {
            rs + 1
        } else {
            rs
        };
        if rs >= re {
            return;
        }
        let w = &b[rs..re];
        let word = trim_end(w, b".");
        if (3..=8).contains(&word.len()) && word.iter().all(u8::is_ascii_lowercase) {
            self.word(rs, rs + word.len());
            if word.len() < w.len() {
                self.words_flush();
            }
        } else if self.words.1 > 0 {
            self.words_flush();
        }
        match w[0] {
            b'-' if rs == 0 || matches!(b[rs - 1], b' ' | b'\t' | b'\n') => self.flag(t, rs, re),
            // The prose words start with one of these pairs: `password`, `pw`, `kennwort`,
            // `haslo`, `secret`, `senha`, `credential`, `token`.
            _ if w.len() >= 2
                && matches!(
                    [w[0] | 0x20, w[1] | 0x20],
                    [b'p', b'a' | b'w']
                        | [b'k' | b's', b'e']
                        | [b'h', b'a']
                        | [b'c', b'r']
                        | [b't', b'o']
                ) =>
            {
                self.prose(rs, re)
            }
            _ => {}
        }
        if re - rs >= 16 {
            self.generic(t, rs, re);
        }
    }

    /// Track the run of BIP-39 words that ends at the last word; a run of twelve or more
    /// is a seed phrase.
    fn word(&mut self, s: usize, e: usize) {
        let (start, count, last) = self.words;
        if !is_seed_word(tables(), &self.b[s..e]) {
            self.words_flush();
            return;
        }
        let joined = count > 0
            && s >= last
            && s - last <= 3
            && self.b[last..s]
                .iter()
                .all(|&c| matches!(c, b' ' | b',' | b'\n' | b'\r' | b'\t'));
        if joined {
            self.words = (start, count + 1, e);
        } else {
            self.words_flush();
            self.words = (s, 1, e);
        }
    }

    fn words_flush(&mut self) {
        let (start, count, last) = self.words;
        self.words = (0, 0, 0);
        if count >= 12 {
            self.push(start, last, "seed-phrase", 1.0);
        }
    }
    fn generic(&mut self, t: &Tables, rs: usize, re: usize) {
        let b = self.b;
        let mut s = rs;
        let mut e = re;
        // `NAME=value` inside one run: the value starts after the last inner `=`.
        if let Some(p) = b[s..e].iter().rposition(|&c| c == b'=')
            && s + p + 1 < e
            && b[s + p + 1] != b'='
        {
            s += p + 1;
        }
        while s < e && matches!(b[s], b'-' | b'.' | b'~' | b'/' | b'=' | b'+') {
            s += 1;
        }
        while e > s && matches!(b[e - 1], b'-' | b'.' | b'~' | b'/' | b'+') {
            e -= 1;
        }
        let v = &b[s..e];
        if v.len() < 16 || v.len() > 1024 {
            return;
        }
        let digits = v.iter().any(u8::is_ascii_digit);
        let mixed = v.iter().any(u8::is_ascii_uppercase) && v.iter().any(u8::is_ascii_lowercase);
        if !(digits || mixed) || model::entropy(v) < 3.0 {
            return;
        }
        // Context: a secret word earlier on the same line, at most 64 bytes back.
        let mut from = s.saturating_sub(64);
        if let Some(nl) = b[from..s].iter().rposition(|&c| c == b'\n') {
            from += nl + 1;
        }
        // The strongest name-like word in the window decides.
        let mut name = Name::default();
        for part in b[from..s].split(|c| !(is_word(*c) || *c == b'-' || *c == b'.')) {
            if part.len() >= 2 {
                let n = self.classify_cached(t, part);
                if n.strength > name.strength {
                    name = n;
                }
            }
        }
        if name.strength == 0.0 {
            return;
        }
        let quoted = s > 0 && matches!(b[s - 1], b'"' | b'\'' | b'`');
        let ctx = Context {
            family: Family::Generic,
            key_strength: name.strength,
            key_negative: name.negative,
            quoted,
        };
        self.judge(
            s,
            e,
            if name.password {
                "password"
            } else {
                "generic-secret"
            },
            ctx,
        );
    }

    /// `--password x`, `--token=x` (left to [`Self::assignment`]), `mysql -px`, `curl -u a:b`.
    fn flag(&mut self, t: &Tables, rs: usize, re: usize) {
        let b = self.b;
        let w = &b[rs..re];
        if w.contains(&b'=') {
            return;
        }
        let ctx = Context {
            family: Family::Cli,
            key_strength: 1.0,
            key_negative: false,
            quoted: false,
        };
        let next = |at: usize| flag_value(b, at);
        // `-p<token>`: a provider token glued to the flag.
        if w.len() > 2 && w[1] == b'p' && self.token_at(t, rs + 2, true).is_some() {
            return;
        }
        let is_p = w == b"-p" || w.starts_with(b"-p") && w.len() > 2;
        if is_p || w == b"-a" {
            if !(if is_p {
                self.p_is_password(rs, PASSWORD_TOOLS)
            } else {
                self.p_is_password(rs, AUTH_TOOLS)
            }) {
                return;
            }
            if w.len() > 2 {
                self.judge(rs + 2, re, "password", ctx);
            } else if matches!(b.get(re), Some(b'\'' | b'"')) {
                if let Some((s, e, quoted)) = value_at(b, re) {
                    self.judge(s, e, "password", Context { quoted, ..ctx });
                }
            } else if let Some((s, e, quoted)) = next(re) {
                self.judge(s, e, "password", Context { quoted, ..ctx });
            }
            return;
        }
        if w == b"-u" || w == b"--user" {
            if let Some((s, e, _)) = next(re)
                && let Some(c) = b[s..e].iter().position(|&x| x == b':')
            {
                self.judge(s + c + 1, e, "password", ctx);
            }
            return;
        }
        if w.starts_with(b"--") {
            self.long_flag(t, &w[2..], re, ctx);
        }
    }

    /// `--name value` with a secret-like name.
    fn long_flag(&mut self, t: &Tables, flag: &[u8], re: usize, ctx: Context) {
        let b = self.b;
        let name = classify(t, flag);
        if name.strength < 1.0 || name.negative {
            return;
        }
        if let Some((s, e, quoted)) = flag_value(b, re)
            && b[s] != b'-'
        {
            let ctx = Context {
                quoted,
                key_negative: name.negative,
                ..ctx
            };
            self.judge(
                s,
                e,
                if name.password {
                    "password"
                } else {
                    "generic-secret"
                },
                ctx,
            );
        }
    }

    /// "the password is hunter2", "Passwort lautet ...".
    fn prose(&mut self, rs: usize, re: usize) {
        let b = self.b;
        if re - rs > 12 || re - rs < 2 {
            return;
        }
        let mut buf = [0u8; 64];
        let w = lower_into(&b[rs..re], &mut buf);
        let ctx = Context {
            family: Family::Prose,
            key_strength: 1.0,
            key_negative: false,
            quoted: false,
        };
        // `.netrc`: `machine h login u password X`, one per line or on one line.
        if matches!(w, b"password" | b"passwd") && b.get(re) == Some(&b' ') && netrc_line(b, rs) {
            if let Some((s, e, quoted)) = value_at(b, re + 1) {
                self.judge(
                    s,
                    e,
                    "password",
                    Context {
                        family: Family::Assign,
                        quoted,
                        ..ctx
                    },
                );
            }
            return;
        }
        // "use pass X", "use password X".
        if matches!(w, b"pass" | b"password" | b"pw")
            && rs >= 4
            && b[rs - 4..rs].eq_ignore_ascii_case(b"use ")
            && b.get(re) == Some(&b' ')
        {
            if let Some((s, e, quoted)) = value_at(b, re + 1) {
                let e = s + trim_end(&b[s..e], b".,;!?").len();
                if (4..=64).contains(&(e - s)) {
                    self.judge(s, e, "password", Context { quoted, ..ctx });
                }
            }
            return;
        }
        let Some(kind) = prose_kind(trim_end(w, b"s")) else {
            return;
        };
        if let Some((s, e, quoted)) = prose_value(b, re) {
            let ctx = Context {
                family: Family::Prose,
                key_strength: 1.0,
                key_negative: false,
                quoted,
            };
            if (4..=64).contains(&(e - s)) {
                self.judge(s, e, kind, ctx);
            }
        }
    }
}

/// The widest window that [`line_around`] reads around `start..end`.
fn window(n: usize, start: usize, end: usize) -> (usize, usize) {
    (
        start.saturating_sub(160) & !63,
        n.min((end + 160 + 63) & !63),
    )
}

/// The line around `start..end`, 160 to 223 bytes each way at most; a JSON-escaped `\n`
/// also ends a line.
fn line_around(b: &[u8], start: usize, end: usize) -> (usize, usize) {
    // Both ends are a newline or an escaped `\n`; only `\n` and `\\` bytes can end a line,
    // and both are rare, so the search skips eight bytes at a time. A cut end lies on a
    // multiple of 64, so that the values of one long line share a window, and with it
    // the cached line features.
    let (from, to) = window(b.len(), start, end);
    // An escape whose `\\` lies just before the window still ends the line.
    let mut s = if from >= 1 && from < start && b[from - 1] == b'\\' && b[from] == b'n' {
        from + 1
    } else {
        from
    };
    let mut k = start;
    while let Some(p) = rfind_break(&b[from..k]) {
        let p = from + p;
        if b[p] == b'\n' {
            s = p + 1;
            break;
        }
        // `\n` escape: the line starts after the `n`, which must lie before `start`.
        if p + 1 < start && b[p + 1] == b'n' {
            s = p + 2;
            break;
        }
        k = p;
    }
    let mut e = to;
    let mut k = end;
    while let Some(p) = find_break(&b[k..to]) {
        let p = k + p;
        if b[p] == b'\n' || b.get(p + 1) == Some(&b'n') {
            e = p;
            break;
        }
        k = p + 1;
    }
    (s, e)
}

const LO8: u64 = 0x0101_0101_0101_0101;
const HI8: u64 = 0x8080_8080_8080_8080;

/// High bit set in each byte of `w` that is `\n` or `\\`.
#[inline]
fn break_mask(w: u64) -> u64 {
    let zero = |x: u64| !((((x & !HI8) + !HI8) | x) | !HI8);
    zero(w ^ (LO8 * u64::from(b'\n'))) | zero(w ^ (LO8 * u64::from(b'\\')))
}

/// First `\n` or `\\` in `h`.
fn find_break(h: &[u8]) -> Option<usize> {
    let mut at = 0;
    while at + 8 <= h.len() {
        let w = u64::from_le_bytes(h[at..at + 8].try_into().unwrap_or([0; 8]));
        let m = break_mask(w);
        if m != 0 {
            return Some(at + to_usize(m.trailing_zeros() / 8));
        }
        at += 8;
    }
    h[at..]
        .iter()
        .position(|&c| c == b'\n' || c == b'\\')
        .map(|p| at + p)
}

/// Last `\n` or `\\` in `h`.
fn rfind_break(h: &[u8]) -> Option<usize> {
    let mut end = h.len();
    while end >= 8 {
        let w = u64::from_le_bytes(h[end - 8..end].try_into().unwrap_or([0; 8]));
        let m = break_mask(w);
        if m != 0 {
            return Some(end - 8 + to_usize(m.ilog2()) / 8);
        }
        end -= 8;
    }
    h[..end].iter().rposition(|&c| c == b'\n' || c == b'\\')
}

/// Whether the `password` word at `at` belongs to a `.netrc` entry: alone at the start
/// of an indented line, or after `login <user>` on the same line.
fn netrc_line(b: &[u8], at: usize) -> bool {
    let from = at.saturating_sub(128);
    let ls = b[from..at]
        .iter()
        .rposition(|&c| c == b'\n')
        .map_or(from, |k| from + k + 1);
    let before = &b[ls..at];
    before.iter().all(|c| matches!(c, b' ' | b'\t'))
        || model::contains(before, b"login ")
        || model::contains(before, b"machine ")
}

fn trim_end<'s>(w: &'s [u8], chars: &[u8]) -> &'s [u8] {
    let mut e = w.len();
    while e > 0 && chars.contains(&w[e - 1]) {
        e -= 1;
    }
    &w[..e]
}

/// Words that a filler or instruction has, and a passphrase rarely does.
const FILLER_WORDS: &[&[u8]] = &[
    b"the",
    b"your",
    b"from",
    b"here",
    b"with",
    b"and",
    b"for",
    b"this",
    b"that",
    b"not",
    b"set",
    b"get",
    b"use",
    b"put",
    b"enter",
    b"change",
    b"please",
    b"password",
    b"passwd",
    b"secret",
    b"token",
    b"value",
    b"key",
    b"now",
    b"you",
    b"our",
    b"are",
    b"was",
    b"has",
    b"have",
    b"will",
    b"into",
    b"xxx",
    b"foo",
    b"bar",
    b"baz",
    b"example",
    b"sample",
    b"dummy",
    b"test",
    b"todo",
    b"replace",
    b"real",
    b"some",
    b"any",
    b"must",
    b"should",
    b"none",
    b"null",
    b"empty",
    b"required",
    b"optional",
    b"default",
    b"string",
    b"see",
    b"via",
];

/// Four to eight lowercase words of three to twelve letters, none of them filler:
/// `correct horse battery staple`.
fn is_passphrase(v: &[u8]) -> bool {
    if v.len() > 100 {
        return false;
    }
    let mut words = 0;
    for w in v.split(|&c| c == b' ') {
        if !(3..=12).contains(&w.len())
            || !w.iter().all(u8::is_ascii_lowercase)
            || FILLER_WORDS.contains(&w)
        {
            return false;
        }
        words += 1;
    }
    (4..=8).contains(&words)
}

/// The name ends in a password word: `DB_PASSWORD`, `pass`, not `passwordSetRemotely`.
fn ends_with_password_word(key: &[u8]) -> bool {
    let k = trim_end(key, b"]\"'");
    [&b"password"[..], b"passwd", b"pass", b"passphrase", b"pwd"]
        .iter()
        .any(|w| k.len() >= w.len() && k[k.len() - w.len()..].eq_ignore_ascii_case(w))
}

/// Length of the JSON escape whose letter is at `i` (after a backslash): 1 for `n`, `t`,
/// `r`, `b`, `f`; 5 for `uXXXX`.
fn escape_len(b: &[u8], i: usize) -> Option<usize> {
    match b[i] {
        b'n' | b't' | b'r' | b'b' | b'f' => Some(1),
        b'u' if b
            .get(i + 1..i + 5)
            .is_some_and(|h| h.iter().all(u8::is_ascii_hexdigit)) =>
        {
            Some(5)
        }
        _ => None,
    }
}

/// The value starting at `v`: quoted to its closing quote on the same line, or a bare
/// word. Returns `(start, end, quoted)`.
fn value_at(b: &[u8], v: usize) -> Option<(usize, usize, bool)> {
    let n = b.len();
    if v >= n {
        return None;
    }
    let (q, open) = match b[v] {
        b'"' | b'\'' | b'`' => (b[v], 1),
        b'\\' if b.get(v + 1) == Some(&b'"') => (b'"', 2),
        _ => (0, 0),
    };
    if q != 0 {
        let s = v + open;
        let mut e = s;
        while e < n && e - s < 1024 && b[e] != b'\n' {
            if b[e] == b'\\' && open == 1 {
                e += 2;
                continue;
            }
            if b[e] == q {
                let mut e = if open == 2 && e > s && b[e - 1] == b'\\' {
                    e - 1
                } else {
                    e
                };
                // Trailing escaped line breaks are not part of the value.
                while e >= s + 2 && b[e - 2] == b'\\' && matches!(b[e - 1], b'n' | b'r') {
                    e -= 2;
                }
                return Some((s, e, true));
            }
            e += 1;
        }
        return None;
    }
    let mut e = v;
    while e < n && e - v < 1024 {
        match b[e] {
            b' ' | b'\t' | b'\n' | b'\r' | b',' | b';' | b'"' | b'\'' | b'`' | b')' | b']'
            | b'}' | b'<' | b'>' | b'&' => break,
            b'\\' if matches!(b.get(e + 1), Some(b'n' | b'r' | b't' | b'"')) => break,
            _ => e += 1,
        }
    }
    (e > v).then_some((v, e, false))
}

const PASSWORD_TOOLS: &[&[u8]] = &[
    b"mysql",
    b"mysqldump",
    b"mysqladmin",
    b"mysqlimport",
    b"mysqlcheck",
    b"mysqlpump",
    b"mysqlsh",
    b"mariadb",
    b"mariadb-dump",
    b"mariadb-admin",
    b"sshpass",
    b"7z",
    b"7za",
    b"7zr",
    b"rar",
    b"unrar",
    b"zip",
    b"unzip",
];
const AUTH_TOOLS: &[&[u8]] = &[b"redis-cli", b"keydb-cli", b"valkey-cli"];
const LOGIN_TOOLS: &[&[u8]] = &[
    b"docker", b"podman", b"helm", b"nerdctl", b"buildah", b"skopeo", b"oras", b"oc", b"crane",
    b"regctl",
];

/// Whether the `-p` flag at `at` belongs to a command where it means a password.
/// A `.pgpass` line `host:port:database:user:password` whose first colon is `sep`;
/// returns the password span.
fn pgpass(b: &[u8], sep: usize) -> Option<(usize, usize)> {
    let at_line_start = |i: usize| {
        i == 0
            || matches!(b[i - 1], b'\n' | b'"')
            || (i >= 2 && b[i - 2] == b'\\' && b[i - 1] == b'n')
    };
    let mut ls = sep;
    while ls > 0 && sep - ls < 128 && !at_line_start(ls) {
        if matches!(b[ls - 1], b' ' | b'\t' | b':' | b'"' | b'=' | b'/') {
            return None;
        }
        ls -= 1;
    }
    if !at_line_start(ls) || ls == sep {
        return None;
    }
    let mut cuts = [sep, 0, 0, 0];
    let mut k = 1;
    let mut i = sep + 1;
    while i < b.len() && i - sep < 256 {
        match b[i] {
            b'\n' | b'\r' | b' ' | b'\t' | b'"' | b'<' => break,
            b'\\' if matches!(b.get(i + 1), Some(b'n' | b'r' | b'"')) => break,
            b':' if k < 4 => {
                cuts[k] = i;
                k += 1;
            }
            b':' => return None,
            _ => {}
        }
        i += 1;
    }
    if k < 4 {
        return None;
    }
    let host = &b[ls..sep];
    if !(host == b"*" || host.iter().any(u8::is_ascii_alphabetic)) || i < cuts[3] + 5 {
        return None;
    }
    let port = &b[sep + 1..cuts[1]];
    let port_ok = port == b"*"
        || (!port.is_empty() && port.len() <= 5 && port.iter().all(u8::is_ascii_digit));
    let fields_ok = cuts.windows(2).all(|w| w[1] > w[0] + 1);
    (port_ok && fields_ok && i > cuts[3] + 1).then_some((cuts[3] + 1, i))
}

/// What the words of a command segment decide for a `-p` flag: still reading, the word
/// after a login tool (true when it is `login`), or the command word itself.
#[derive(Clone, Copy, PartialEq)]
enum CmdWord {
    Reading(Option<&'static [u8]>),
    Login(bool),
    Command(usize, usize),
}

/// A command segment read up to `to`, so that the next flag of the same segment reads only
/// the bytes after it.
#[derive(Clone, Copy)]
struct Cmd {
    start: usize,
    to: usize,
    word: CmdWord,
}

/// Read the words of `b[from..to]` on from `state`.
fn cmd_words(b: &[u8], from: usize, to: usize, mut state: CmdWord) -> CmdWord {
    for w in b[from..to]
        .split(|c| c.is_ascii_whitespace())
        .filter(|w| !w.is_empty())
    {
        let CmdWord::Reading(prev) = state else {
            return state;
        };
        if w.contains(&b'=') && !w.starts_with(b"-") {
            continue;
        }
        let base = w.rsplit(|&c| c == b'/').next().unwrap_or(w);
        let base = trim_end(base, b"\"'");
        if base.iter().all(u8::is_ascii_digit)
            || base.starts_with(b"$")
            || base.ends_with(b"$")
            || base.ends_with(b"#")
        {
            continue;
        }
        if matches!(
            base,
            b"sudo" | b"env" | b"exec" | b"time" | b"nice" | b"command"
        ) || (base.starts_with(b"-") && prev.is_none())
        {
            continue;
        }
        if prev.is_some() {
            return CmdWord::Login(base == b"login");
        }
        if let Some(t) = LOGIN_TOOLS.iter().find(|t| **t == base) {
            state = CmdWord::Reading(Some(t));
            continue;
        }
        let at = base.as_ptr().addr() - b.as_ptr().addr();
        return CmdWord::Command(at, at + base.len());
    }
    state
}

impl Scanner<'_> {
    /// Whether the command of the segment before `at` is one of `tools`.
    fn p_is_password(&mut self, at: usize, tools: &[&[u8]]) -> bool {
        let b = self.b;
        let is_sep = |c: &u8| matches!(c, b'\n' | b';' | b'|' | b'&' | b'(' | b'`');
        let word = match self.cmd {
            Some(c) if c.to <= at && at - c.start <= 4096 && !b[c.to..at].iter().any(is_sep) => {
                let word = cmd_words(b, c.to, at, c.word);
                self.cmd = Some(Cmd { to: at, word, ..c });
                word
            }
            _ => {
                let from = at.saturating_sub(300);
                let mut s = at;
                while s > from && !is_sep(&b[s - 1]) {
                    s -= 1;
                }
                let word = cmd_words(b, s, at, CmdWord::Reading(None));
                self.cmd = Some(Cmd {
                    start: s,
                    to: at,
                    word,
                });
                word
            }
        };
        match word {
            CmdWord::Login(x) => x,
            CmdWord::Command(s, e) => tools.contains(&&b[s..e]),
            CmdWord::Reading(_) => false,
        }
    }
}

fn unterminated_end(b: &[u8], from: usize, limit: usize) -> usize {
    // JSON-escaped body: base64 and `\n` up to the first other byte.
    if b[from..].starts_with(b"\\n") || b[from..].starts_with(b"\\r") {
        let mut e = from;
        while e < limit {
            match b[e] {
                c if c.is_ascii_alphanumeric() || matches!(c, b'+' | b'/' | b'=') => e += 1,
                b'\\' if matches!(b.get(e + 1), Some(b'n' | b'r')) => e += 2,
                _ => break,
            }
        }
        return e;
    }
    // Plain body: lines of base64 or `Header: value` lines.
    let mut e = from;
    let mut line = from;
    while line < limit {
        let stop = find(&b[line..limit], b"\n").map_or(limit, |j| line + j);
        let l = trim_end(&b[line..stop], b"\r \t");
        let base64 = !l.is_empty()
            && l.iter()
                .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'+' | b'/' | b'='));
        let header = l.contains(&b':') && l.len() < 120;
        if !(l.is_empty() && line == from + 1 || base64 || header || line == from) {
            break;
        }
        e = line + l.len();
        line = stop + 1;
    }
    e.max(from)
}

/// Start of the value after the separator at `sep`, or `None` for an operator such as
/// `==`, `!=`, `+=`, `::` or a URL scheme.
fn value_start(c: u8, prev: u8, next: u8, sep: usize) -> Option<usize> {
    let mut vstart = sep + 1;
    if c == b'=' {
        if next == b'='
            || matches!(
                prev,
                b'=' | b'!'
                    | b'<'
                    | b'>'
                    | b'+'
                    | b'-'
                    | b'*'
                    | b'/'
                    | b'|'
                    | b'&'
                    | b'^'
                    | b'%'
                    | b'~'
            )
        {
            return None;
        }
        if next == b'>' {
            vstart += 1;
        }
    } else {
        if next == b':' || prev == b':' || next == b'/' {
            return None;
        }
        if next == b'=' {
            vstart += 1;
        }
    }
    Some(vstart)
}

/// The name before the separator at `sep`: skip blanks and one closing quote, then name
/// bytes. Returns its start and end.
fn name_span(b: &[u8], sep: usize) -> (usize, usize) {
    let mut j = sep;
    while j > 0 && sep - j < 8 && matches!(b[j - 1], b' ' | b'\t') {
        j -= 1;
    }
    if j > 0 && matches!(b[j - 1], b'"' | b'\'') {
        j -= 1;
        if j > 0 && b[j - 1] == b'\\' {
            j -= 1;
        }
    }
    let kend = j;
    while j > 0
        && kend - j < 64
        && (is_word(b[j - 1]) || matches!(b[j - 1], b'.' | b'-' | b'[' | b']' | b'$'))
    {
        j -= 1;
    }
    if j > 0 && b[j - 1] == b'\\' && j < kend && matches!(b[j], b'n' | b'r' | b't') {
        j += 1;
    }
    (j, kend)
}

/// Whether a name at `j` starts its line, a quoted string or a JSON escape: there `&`
/// is part of a value (`.env`, shell), not a query separator.
fn line_start_name(b: &[u8], j: usize) -> bool {
    j == 0
        || matches!(b[j - 1], b'\n' | b' ' | b'\t' | b'"' | b'\'')
        || (j > 1 && b[j - 2] == b'\\' && matches!(b[j - 1], b'n' | b't' | b'r'))
}

/// End of a value that goes on past `&` at `ve`: up to a blank, a quote or an escape.
fn amp_value_end(b: &[u8], mut ve: usize) -> usize {
    while ve < b.len()
        && !matches!(b[ve], b' ' | b'\t' | b'\n' | b'\r' | b'"' | b'\'')
        && !(b[ve] == b'\\' && matches!(b.get(ve + 1), Some(b'n' | b'r' | b't' | b'"')))
    {
        ve += 1;
    }
    ve
}

/// Whether `vs..ve` is a plain value: not empty, not a list or object, not a YAML
/// block marker (`|`, `>`).
fn plain_value(b: &[u8], vs: usize, ve: usize) -> bool {
    !(vs >= ve || b[vs] == b'[' || b[vs] == b'{' || (ve - vs == 1 && matches!(b[vs], b'|' | b'>')))
}

/// `Authorization: Bearer x`: the value follows the scheme. `Err(end)` when a quoted
/// value holds only the scheme.
fn auth_value(
    b: &[u8],
    mut vs: usize,
    mut ve: usize,
    quoted: bool,
) -> Result<(usize, usize), usize> {
    let w = &b[vs..ve];
    if w.len() <= 16 && w.iter().all(|x| x.is_ascii_alphanumeric() || *x == b'-') {
        let mut s2 = ve;
        while s2 < b.len() && b[s2] == b' ' {
            s2 += 1;
        }
        if s2 > ve {
            if let Some((a, z, _)) = value_at(b, s2) {
                (vs, ve) = (a, z);
            }
        } else if quoted {
            return Err(ve);
        }
    } else if let Some(sp) = w.iter().position(|&x| x == b' ') {
        vs += sp + 1;
    }
    Ok((vs, ve))
}

/// End of a passphrase of several words at `vs`: the quoted value, or for a `bare`
/// `NAME=` value the rest of the line.
fn passphrase_end(b: &[u8], vs: usize, ve: usize, quoted: bool, bare: bool) -> Option<usize> {
    let n = b.len();
    let pe = if quoted {
        ve
    } else if bare && b.get(ve) == Some(&b' ') {
        let le = find(&b[ve..n.min(ve + 128)], b"\n").map_or(n.min(ve + 128), |k| ve + k);
        vs + trim_end(&b[vs..le], b"\r \t").len()
    } else {
        ve
    };
    ((pe > ve || quoted) && is_passphrase(&b[vs..pe])).then_some(pe)
}

/// Kind and family of an assigned value; `v..vs` holds an authorization scheme.
fn assign_kind(b: &[u8], name: &Name, v: usize, vs: usize) -> (&'static str, Family) {
    let kind = if name.field == Field::Authorization {
        let mut buf = [0u8; 64];
        let scheme = lower_into(&b[v..vs.min(v + 64)], &mut buf);
        if scheme.starts_with(b"basic") {
            "basic-auth"
        } else {
            "bearer-token"
        }
    } else if name.password {
        "password"
    } else {
        "generic-secret"
    };
    let family = if name.field == Field::Plain {
        Family::Assign
    } else {
        Family::Header
    };
    (kind, family)
}

/// A flag value after blanks at `at`. A bare value runs to the next blank: the shell
/// splits words there, so `&` and `;` inside a password stay in it.
fn flag_value(b: &[u8], at: usize) -> Option<(usize, usize, bool)> {
    let mut v = at;
    while v < b.len() && v - at < 4 && b[v] == b' ' {
        v += 1;
    }
    if v == at {
        return None;
    }
    let (s, mut e, quoted) = value_at(b, v)?;
    if !quoted {
        while e < b.len() && e - s < 1024 && !matches!(b[e], b' ' | b'\t' | b'\n' | b'\r') {
            e += 1;
        }
    }
    Some((s, e, quoted))
}

/// The kind of a secret word that prose names ("the token is ..."), or `None`.
fn prose_kind(w: &[u8]) -> Option<&'static str> {
    let hit = matches!(
        w,
        b"password"
            | b"passwort"
            | b"passwd"
            | b"pw"
            | b"pwd"
            | b"passphrase"
            | b"passcode"
            | b"kennwort"
            | b"haslo"
            | b"senha"
            | b"credential"
            | b"cred"
            | b"secret"
            | b"token"
    );
    if !hit {
        return None;
    }
    Some(if w == b"token" || w == b"secret" {
        "generic-secret"
    } else {
        "password"
    })
}

/// The value after a connector word ("is", "lautet", "to") within 48 bytes of `re` on
/// the same line, without trailing punctuation.
fn prose_value(b: &[u8], re: usize) -> Option<(usize, usize, bool)> {
    let limit = b.len().min(re + 48);
    let mut i = re;
    while i < limit && b[i] != b'\n' {
        if i > 0 && !b[i - 1].is_ascii_alphanumeric() {
            for conn in [
                &b"is "[..],
                b"was ",
                b"ist ",
                b"lautet ",
                b"est ",
                b"es ",
                b"to ",
                b"wynosi ",
                b"now ",
                b"jetzt ",
                b"war ",
            ] {
                if b[i..].len() >= conn.len() && b[i..i + conn.len()].eq_ignore_ascii_case(conn) {
                    let mut v = i + conn.len();
                    while v < b.len() && matches!(b[v], b' ' | b':') {
                        v += 1;
                    }
                    let (s, e, quoted) = value_at(b, v)?;
                    return Some((s, s + trim_end(&b[s..e], b".,;!?").len(), quoted));
                }
            }
        }
        i += 1;
    }
    None
}

fn find(hay: &[u8], needle: &[u8]) -> Option<usize> {
    if needle.is_empty() || needle.len() > hay.len() {
        return None;
    }
    if needle.len() < 2 {
        return hay.iter().position(|&c| c == needle[0]);
    }
    // Eight positions at a time: a lane is a candidate when both of the first two needle
    // bytes match; the rare candidates are then compared in full.
    let (b0, b1) = (LO8 * u64::from(needle[0]), LO8 * u64::from(needle[1]));
    let last = hay.len().saturating_sub(needle.len());
    let mut at = 0;
    while at + 9 <= hay.len() && at <= last {
        let w0 = u64::from_le_bytes(hay[at..at + 8].try_into().unwrap_or([0; 8]));
        let w1 = u64::from_le_bytes(hay[at + 1..at + 9].try_into().unwrap_or([0; 8]));
        let x = (w0 ^ b0) | (w1 ^ b1);
        // Exact zero-byte test: no false positives from borrows.
        let mut z = !((((x & !HI8) + !HI8) | x) | !HI8);
        while z != 0 {
            let k = at + to_usize(z.trailing_zeros() / 8);
            if k <= last && &hay[k..k + needle.len()] == needle {
                return Some(k);
            }
            z &= z - 1;
        }
        at += 8;
    }
    find_slow(hay, needle, at)
}

fn find_slow(hay: &[u8], needle: &[u8], from: usize) -> Option<usize> {
    let first = needle[0];
    let mut at = from;
    while at + needle.len() <= hay.len() {
        let j = hay[at..=hay.len() - needle.len()]
            .iter()
            .position(|&c| c == first)?;
        let p = at + j;
        if &hay[p..p + needle.len()] == needle {
            return Some(p);
        }
        at = p + 1;
    }
    None
}

fn find_all<'h>(hay: &'h [u8], needle: &'h [u8]) -> impl Iterator<Item = usize> + 'h {
    let mut at = 0;
    std::iter::from_fn(move || {
        let p = at + find(hay.get(at..)?, needle)?;
        at = p + needle.len();
        Some(p)
    })
}

#[cfg(test)]
mod tests {
    #[test]
    fn every_rule_compiles_and_seeds_load() {
        let sources = super::rules::OWN
            .iter()
            .chain(super::rules::TOKENS)
            .map(|r| r.1)
            .chain(
                super::rules::OWN_KEYED
                    .iter()
                    .chain(super::rules::KEYED)
                    .map(|r| r.2),
            );
        for src in sources {
            if let Err(e) = super::Pattern::new(src) {
                panic!("built-in rule does not compile: {e}");
            }
        }
        let t = super::tables();
        assert!(t.tokens.len() > 130);
        assert!(t.keyed.len() > 100);
        assert!(super::is_seed_word(t, b"abandon"));
        assert!(super::is_seed_word(t, b"zoo"));
        assert!(!super::is_seed_word(t, b"qwerty"));
    }

    /// Every byte literal of this file and every rule prefix.
    fn literals() -> Vec<Vec<u8>> {
        let t = super::tables();
        let mut out: Vec<Vec<u8>> = Vec::new();
        for part in include_str!("detect.rs").split("b\"").skip(1) {
            if let Some(end) = part.find('"') {
                out.push(
                    part[..end]
                        .replace("\\\\", "\\")
                        .replace("\\n", "\n")
                        .into_bytes(),
                );
            }
        }
        out.extend(t.tokens.iter().map(|r| r.pat.prefix.clone()));
        out.extend(t.keyed.iter().map(|r| r.pat.prefix.clone()));
        for &(_, lit, _) in &t.anchored {
            out.push(lit.to_vec());
        }
        for x in [
            "-----BEGIN PRIVATE KEY-----\n",
            "-----END PRIVATE KEY-----",
            "://u:p@",
            "\\n",
            "\\u0027",
            "-p",
            "PASSWORD=",
        ] {
            out.push(x.as_bytes().to_vec());
        }
        out
    }

    fn find_naive(hay: &[u8], needle: &[u8]) -> Option<usize> {
        if needle.is_empty() {
            return None;
        }
        hay.windows(needle.len()).position(|w| w == needle)
    }

    /// Inputs of length 0 to 64 built from the prefixes of each literal never panic, and
    /// `find` agrees with a naive search on them.
    #[test]
    fn short_inputs_never_panic() {
        let lits = literals();
        let all: Vec<u8> = lits.concat();
        let mut inputs: Vec<Vec<u8>> = (0..=64).map(|n| all[..n.min(all.len())].to_vec()).collect();
        for l in &lits {
            for k in 0..=l.len().min(64) {
                let p = &l[..k];
                inputs.push(p.to_vec());
                inputs.push([b"x", p].concat());
                inputs.push([p, b"="].concat());
                inputs.push([b" ", p, b" "].concat());
                inputs.push(p.iter().copied().cycle().take(64).collect());
            }
        }
        // Many literals share their first bytes. Look for each needle once.
        inputs.sort_unstable();
        inputs.dedup();
        let needles: std::collections::BTreeSet<&[u8]> = lits
            .iter()
            .flat_map(|l| [1, 2, l.len()].map(|k| &l[..k.min(l.len())]))
            .collect();
        for s in &inputs {
            let text = String::from_utf8_lossy(s);
            let _ = super::Scanner::new(text.as_bytes(), true).run_keep();
            for needle in &needles {
                let found = super::find(s, needle);
                assert_eq!(found, find_naive(s, needle), "{s:?} {needle:?}");
            }
        }
    }
}
