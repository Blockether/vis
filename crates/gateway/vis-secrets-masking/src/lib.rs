//! Find secrets in text and mask them before a model sees them.
//!
//! [`scan`] returns the byte spans of secrets. A [`Vault`] replaces each span with a
//! named marker such as `[secret:DATABASE_URL]` and keeps the value, so a tool can
//! still use it locally through [`Vault::restore`] or [`Vault::value`].
//!
//! Detection has two stages. Rules find candidates: known token formats, private key
//! blocks, credentials in URLs and values assigned to secret-like names. A small
//! linear model ([`model`]) then scores each candidate from its shape and context, so
//! hashes, UUIDs, paths, placeholders and documentation examples stay visible.
//!
//! Personal data ([`pii`]: emails, phone numbers, cards, IBANs, PESEL, NIP, REGON, SSN)
//! is masked only when a [`Policy`] turns it on.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

mod detect;
mod formats;
pub mod model;
mod pattern;
pub mod pii;
mod rules;

pub use detect::{Candidate, THRESHOLD, candidates, scan};

use std::{
    collections::HashMap,
    num::NonZeroU64,
    sync::atomic::{AtomicU64, Ordering},
};

/// One secret in the scanned text.
#[derive(Clone, Debug, PartialEq)]
pub struct Finding {
    /// First byte of the secret value.
    pub start: usize,
    /// Byte after the secret value.
    pub end: usize,
    /// Short kebab-case class, such as `aws-access-key` or `private-key`.
    pub kind: &'static str,
    /// Model score in 0..=1; rules with a fixed format score 1.
    pub score: f32,
}

/// What a [`Vault`] masks besides secrets. Everything is off by default.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Policy {
    /// Also mask personal data found by [`pii::scan`].
    pub pii: bool,
}

/// Secrets, plus personal data when `policy` asks for it, sorted by start and without
/// overlaps. Where a secret and personal data overlap, the longer span stays; on a tie,
/// the secret.
pub fn scan_with(text: &str, policy: Policy) -> Vec<Finding> {
    let secrets = scan(text);
    if !policy.pii {
        return secrets;
    }
    let mut all: Vec<(Finding, bool)> = secrets.into_iter().map(|f| (f, true)).collect();
    all.extend(pii::scan(text).into_iter().map(|f| (f, false)));
    all.sort_by_key(|(f, secret)| (f.start, !secret));
    let mut out: Vec<Finding> = Vec::with_capacity(all.len());
    for (f, _) in all {
        match out.last_mut() {
            Some(last) if f.start < last.end => {
                if f.end.saturating_sub(f.start) > last.end.saturating_sub(last.start) {
                    *last = f;
                }
            }
            _ => out.push(f),
        }
    }
    out
}

/// Shortest value that [`Vault::mask`] also hides where no rule fires, and shortest
/// encoded form it looks for. Shorter values are too often plain words.
pub const MIN_REPEAT: usize = 8;

/// Start of every marker. A marker is `[secret:NAME]`.
pub const MARKER_PREFIX: &str = "[secret:";
/// What text shows for a value that has no name.
pub const HIDDEN: &str = "[secret hidden]";

/// What [`Vault::mask`] writes for a literal `[secret:` in its input, so text from a
/// file or a web page cannot pass for a marker.
pub const ESCAPED_PREFIX: &str = "[secret\\:";

/// Longest secret name.
pub const MAX_NAME: usize = 64;

/// Whether `name` can name a secret: 1 to [`MAX_NAME`] ASCII letters, digits and `_`,
/// with at least one letter.
pub fn is_name(name: &str) -> bool {
    (1..=MAX_NAME).contains(&name.len())
        && name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
        && name.bytes().any(|b| b.is_ascii_alphabetic())
}

/// The marker of the secret `name`.
pub fn marker(name: &str) -> String {
    format!("{MARKER_PREFIX}{name}]")
}

/// The names of the well-formed markers in `text`, in order, with repeats.
pub fn marker_names(text: &str) -> Vec<&str> {
    text.match_indices(MARKER_PREFIX)
        .filter_map(|(start, _)| {
            let tail = text.get(start.saturating_add(MARKER_PREFIX.len())..)?;
            let (name, _) = tail.split_once(']')?;
            is_name(name).then_some(name)
        })
        .collect()
}

/// Why [`Vault::insert`] refused a secret.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum InsertError {
    /// The name fails [`is_name`].
    Name,
    /// The value is empty.
    Empty,
}

impl std::fmt::Display for InsertError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Self::Name => "a secret name is 1 to 64 ASCII letters, digits and _, with a letter",
            Self::Empty => "a secret value is not empty",
        })
    }
}

impl std::error::Error for InsertError {}

/// The number of [`Vault::stamp`]. Each one is given once in a process.
struct Stamp(NonZeroU64);

impl Stamp {
    fn new() -> Self {
        static LAST: AtomicU64 = AtomicU64::new(0);
        let last = LAST.fetch_add(1, Ordering::Relaxed);
        Self(NonZeroU64::MIN.saturating_add(last))
    }
}

impl Default for Stamp {
    fn default() -> Self {
        Self::new()
    }
}

/// Masks secrets and remembers them by name, so markers map back to values.
///
/// A secret found in text is named after the key it is assigned to (`DB_PASSWORD=...`
/// gives `DB_PASSWORD`), else after its kind and a number (`github_pat_1`). A value
/// seen once is masked wherever it appears again, also where no rule fires, and so
/// are its JSON-escaped, percent-encoded and base64 forms.
#[derive(Default)]
pub struct Vault {
    policy: Policy,
    /// Name -> value.
    values: HashMap<String, String>,
    /// Value, or one of its encoded forms -> name.
    names: HashMap<String, String>,
    /// Values and forms of at least [`MIN_REPEAT`] bytes by their first [`MIN_REPEAT`]
    /// bytes, longest first.
    repeats: HashMap<[u8; MIN_REPEAT], Vec<String>>,
    /// Next number to try for a name base such as `github_pat`.
    counters: HashMap<String, u32>,
    /// Lengths of the values and forms shorter than [`MIN_REPEAT`], with their counts.
    /// Such a value is masked where it stands as a whole word.
    shorts: std::collections::BTreeMap<usize, usize>,
    /// Values without a name. They are hidden, and nothing can put them back.
    hidden: std::collections::BTreeSet<String>,
    /// Secrets that masking found since the last [`Vault::take_found`].
    found: Vec<Found>,
    stamp: Stamp,
    anonymous: bool,
}

/// A short-lived mask. New findings get no name and cannot be restored.
#[derive(Debug)]
pub struct TransientMask(Vault);

impl TransientMask {
    /// Mask raw text, escaping literal markers.
    pub fn mask(&mut self, text: &str) -> String {
        self.0.mask(text)
    }

    /// Mask again, leaving markers intact.
    pub fn guard(&mut self, text: &str) -> String {
        self.0.guard(text)
    }

    /// Cover repetitions of any secret seen so far without finding new ones.
    pub fn cover_known(&mut self, text: &str) -> String {
        self.0.cover_known(text)
    }
}

/// A secret that [`Vault::mask`] or [`Vault::guard`] found and named.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Found {
    /// Its name, as in its marker.
    pub name: String,
    /// The class of the finding, such as `github-pat` or `password`.
    pub kind: &'static str,
}

impl std::fmt::Debug for Vault {
    // Never print the values: a debug line can reach a log or a model.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Vault")
            .field("secrets", &self.values.len())
            .finish_non_exhaustive()
    }
}

impl Vault {
    /// An empty vault that masks secrets only.
    pub fn new() -> Self {
        Self::default()
    }

    /// Copy the masking rules and their known values, without modifying this vault.
    pub fn transient(&self) -> TransientMask {
        TransientMask(Self {
            policy: self.policy,
            values: self.values.clone(),
            names: self.names.clone(),
            repeats: self.repeats.clone(),
            shorts: self.shorts.clone(),
            anonymous: true,
            ..Self::default()
        })
    }

    /// An isolated secret mask without any known values.
    pub fn transient_empty() -> TransientMask {
        TransientMask(Self {
            anonymous: true,
            ..Self::default()
        })
    }

    /// This vault with `policy`, for example `Policy { pii: true }` to mask personal data.
    #[must_use]
    pub fn with_policy(mut self, policy: Policy) -> Self {
        self.set_policy(policy);
        self
    }

    /// Names what this vault hides now. No other vault and no later state of this one has
    /// the same number, so text that [`Vault::guard`] kept needs no second pass under it.
    pub fn stamp(&self) -> NonZeroU64 {
        self.stamp.0
    }

    /// Change what later calls to [`Vault::mask`] hide. Values already remembered stay masked.
    pub fn set_policy(&mut self, policy: Policy) {
        self.policy = policy;
        self.stamp = Stamp::new();
    }

    /// Keep `value` as the secret `name`, replacing what that name held. Two names can
    /// hold one value; text then shows the later name. A value shorter than [`MIN_REPEAT`] is masked
    /// where it stands as a whole word, so `pin` does not hide `spinner`.
    pub fn insert(&mut self, name: &str, value: &str) -> Result<(), InsertError> {
        if !is_name(name) {
            return Err(InsertError::Name);
        }
        if value.is_empty() {
            return Err(InsertError::Empty);
        }
        self.remove(name);
        self.keep(name.to_owned(), value);
        Ok(())
    }

    /// Hide `value` as [`HIDDEN`], unless a name holds it too.
    pub fn hide(&mut self, value: &str) {
        if !value.is_empty() && self.hidden.insert(value.to_owned()) {
            self.cover("", value);
        }
    }

    /// Forget the secret `name` and return its value.
    pub fn remove(&mut self, name: &str) -> Option<String> {
        let value = self.values.remove(name)?;
        self.stamp = Stamp::new();
        self.found.retain(|f| f.name != name);
        let mut lost = Vec::new();
        for form in forms(&value) {
            if self.names.get(&form).is_some_and(|n| n == name) {
                self.names.remove(&form);
                self.forget_form(&form);
                lost.push(form);
            }
        }
        // A form that another secret has too stays masked.
        let mut shared: Vec<(String, String)> = self
            .values
            .iter()
            .filter(|(_, held)| forms(held).iter().any(|form| lost.contains(form)))
            .map(|(name, held)| (name.clone(), held.clone()))
            .collect();
        shared.sort_unstable();
        for (name, held) in shared {
            self.keep(name, &held);
        }
        let still_hidden: Vec<String> = self
            .hidden
            .iter()
            .filter(|held| forms(held).iter().any(|form| lost.contains(form)))
            .cloned()
            .collect();
        for held in still_hidden {
            self.cover("", &held);
        }
        Some(value)
    }

    /// The value of the secret `name`, for local use only. Never send it to a model.
    pub fn value(&self, name: &str) -> Option<&str> {
        self.values.get(name).map(String::as_str)
    }

    /// The secrets that masking found since the last call, oldest first. The caller
    /// stores them and tells the person.
    pub fn take_found(&mut self) -> Vec<Found> {
        std::mem::take(&mut self.found)
    }

    /// The names of the secrets, sorted.
    pub fn names(&self) -> Vec<&str> {
        let mut names: Vec<&str> = self.values.keys().map(String::as_str).collect();
        names.sort_unstable();
        names
    }

    /// Replace each secret in `text` with its marker, and escape each literal `[secret:`
    /// as [`ESCAPED_PREFIX`]. Mask raw text once: a second pass escapes the markers.
    pub fn mask(&mut self, text: &str) -> String {
        self.mask_with(text, true)
    }

    /// Like [`Vault::mask`], but markers stay as they are. For text that was masked
    /// before, such as a request just before it leaves for the provider.
    pub fn guard(&mut self, text: &str) -> String {
        self.mask_with(text, false)
    }

    /// Like [`Vault::guard`], but only for the values that the vault knows. It looks for
    /// no new secret.
    pub fn cover_known(&mut self, text: &str) -> String {
        self.render(text, &[], false)
    }

    /// The length of the marker of this vault that starts at `at`.
    fn marker_at(&self, text: &str, at: usize) -> Option<usize> {
        let rest = text.get(at..)?;
        if rest.starts_with(HIDDEN) {
            return Some(HIDDEN.len());
        }
        let rest = rest.strip_prefix(MARKER_PREFIX)?;
        // A name is short, so an open marker does not read the whole text.
        let end = rest.bytes().take(MAX_NAME + 1).position(|b| b == b']')?;
        let name = rest.get(..end)?;
        let len = MARKER_PREFIX.len().saturating_add(name.len());
        self.values
            .contains_key(name)
            .then(|| len.saturating_add(1))
    }

    fn mask_with(&mut self, text: &str, escape: bool) -> String {
        let findings = scan_with(text, self.policy);
        let before = self.stamp();
        let out = self.render(text, &findings, escape);
        if self.stamp() == before {
            return out;
        }
        // A new secret can also appear before the place where a rule found it.
        self.render(text, &findings, escape)
    }

    /// One masking pass. Known values win over findings that overlap them; a finding
    /// with an unknown value becomes a new secret.
    fn render(&mut self, text: &str, findings: &[Finding], escape: bool) -> String {
        let bytes = text.as_bytes();
        let mut out = String::with_capacity(text.len());
        let (mut copied, mut i, mut next) = (0, 0, 0);
        while i < bytes.len() {
            while findings.get(next).is_some_and(|f| f.start < i) {
                next = next.saturating_add(1);
            }
            if let Some(value) = self
                .repeat_at(bytes, i, bytes.len())
                .or_else(|| self.short_at(text, i))
            {
                let marker = self.marker_of(value);
                out.push_str(part(text, copied, i));
                out.push_str(&marker);
                i = i.saturating_add(value.len());
                copied = i;
                continue;
            }
            // Masked text has markers. A value that looks like a part of one stays.
            if let Some(len) = (!escape).then(|| self.marker_at(text, i)).flatten() {
                i = i.saturating_add(len);
                continue;
            }
            if let Some(f) = findings.get(next).filter(|f| f.start == i) {
                let value = part(text, f.start, f.end);
                self.found_new(text, f, value);
                out.push_str(part(text, copied, i));
                out.push_str(&self.marker_of(value));
                (i, copied) = (f.end, f.end);
                continue;
            }
            if escape
                && bytes
                    .get(i..)
                    .is_some_and(|t| t.starts_with(MARKER_PREFIX.as_bytes()))
            {
                out.push_str(part(text, copied, i));
                out.push_str(ESCAPED_PREFIX);
                i = i.saturating_add(MARKER_PREFIX.len());
                copied = i;
                continue;
            }
            i = i.saturating_add(1);
        }
        out.push_str(part(text, copied, text.len()));
        out
    }

    /// Replace each marker of this vault in `text` with its value, for a local tool
    /// call. Text a model wrote can name any secret: the caller decides which names
    /// may go where ([`marker_names`]) before it restores.
    pub fn restore(&self, text: &str) -> String {
        let mut out = String::with_capacity(text.len());
        let mut rest = text;
        while let Some((before, after)) = rest.split_once(MARKER_PREFIX) {
            out.push_str(before);
            let value = after
                .split_once(']')
                .and_then(|(name, tail)| Some((self.value(name)?, tail)));
            if let Some((value, tail)) = value {
                out.push_str(value);
                rest = tail;
            } else {
                out.push_str(MARKER_PREFIX);
                rest = after;
            }
        }
        out.push_str(rest);
        out
    }

    /// A free name for a secret: `field` made a name, else `kind` with a number.
    fn new_name(&mut self, field: Option<&str>, kind: &str) -> String {
        let base: String = field
            .unwrap_or(kind)
            .chars()
            .map(|c| if c.is_ascii_alphanumeric() { c } else { '_' })
            .take(MAX_NAME.saturating_sub(4))
            .collect();
        let base = if is_name(&base) {
            base
        } else {
            String::from("secret")
        };
        if field.is_some() && !self.values.contains_key(&base) {
            return base;
        }
        let counter = self.counters.entry(base.clone()).or_insert(1);
        loop {
            let name = format!("{base}_{counter}");
            *counter = counter.saturating_add(1);
            if !self.values.contains_key(&name) {
                return name;
            }
        }
    }

    /// Drop one form from the lookup tables of repeated values.
    fn forget_form(&mut self, form: &str) {
        if let Some(k) = head(form.as_bytes()) {
            if let Some(list) = self.repeats.get_mut(&k) {
                list.retain(|v| v != form);
            }
            return;
        }
        let Some(count) = self.shorts.get_mut(&form.len()) else {
            return;
        };
        *count = count.saturating_sub(1);
        if *count == 0 {
            self.shorts.remove(&form.len());
        }
    }

    /// Name and keep `value`, which `finding` found in `text`, unless it is known.
    fn found_new(&mut self, text: &str, finding: &Finding, value: &str) {
        if self.names.contains_key(value) {
            return;
        }
        if self.anonymous {
            self.hide(value);
            return;
        }
        let name = self.new_name(field_before(text, finding.start), finding.kind);
        self.found.push(Found {
            name: name.clone(),
            kind: finding.kind,
        });
        self.keep(name, value);
    }

    /// Store `value` under `name` with its encoded forms.
    fn keep(&mut self, name: String, value: &str) {
        self.cover(&name, value);
        self.values.insert(name, value.to_owned());
    }

    /// Give a known `form` of `value` its best name. Returns whether the form is known.
    fn rename_known(&mut self, form: &str, name: &str, value: &str) -> bool {
        let Some(holder) = self.names.get_mut(form) else {
            return false;
        };
        // The value itself wins over an encoded form of another secret, and a
        // name wins over a hidden value.
        if !name.is_empty() && (form == value || holder.is_empty()) {
            name.clone_into(holder);
        }
        true
    }

    /// Mask `value` and its encoded forms as `name`. An empty name is a hidden value.
    fn cover(&mut self, name: &str, value: &str) {
        self.stamp = Stamp::new();
        for form in forms(value) {
            if self.rename_known(&form, name, value) {
                continue;
            }
            if let Some(k) = head(form.as_bytes()) {
                let list = self.repeats.entry(k).or_default();
                let at = list.partition_point(|v| v.len() >= form.len());
                list.insert(at, form.clone());
            } else {
                let count = self.shorts.entry(form.len()).or_default();
                *count = count.saturating_add(1);
            }
            self.names.insert(form, name.to_owned());
        }
    }

    /// The marker of a remembered value or form.
    fn marker_of(&self, value: &str) -> String {
        self.names.get(value).map_or_else(
            || marker("secret"),
            |name| {
                if name.is_empty() {
                    HIDDEN.to_owned()
                } else {
                    marker(name)
                }
            },
        )
    }

    /// The longest remembered value or form that starts at `i` and ends by `limit`.
    /// The longest remembered value or form under [`MIN_REPEAT`] bytes that stands as a
    /// whole word at `i`: no letter, digit or `_` touches it on either side.
    fn short_at(&self, text: &str, i: usize) -> Option<&str> {
        let bytes = text.as_bytes();
        let word = |b: &u8| b.is_ascii_alphanumeric() || *b == b'_';
        if self.shorts.is_empty()
            || i.checked_sub(1)
                .and_then(|p| bytes.get(p))
                .is_some_and(word)
        {
            return None;
        }
        self.shorts.keys().rev().find_map(|&len| {
            let end = i.checked_add(len)?;
            if bytes.get(end).is_some_and(word) {
                return None;
            }
            let (key, _) = self.names.get_key_value(text.get(i..end)?)?;
            Some(key.as_str())
        })
    }

    fn repeat_at(&self, bytes: &[u8], i: usize, limit: usize) -> Option<&str> {
        if self.repeats.is_empty() || i.saturating_add(MIN_REPEAT) > limit {
            return None;
        }
        let tail = bytes.get(i..)?;
        self.repeats
            .get(&head(tail)?)?
            .iter()
            .find(|v| i.saturating_add(v.len()) <= limit && tail.starts_with(v.as_bytes()))
            .map(String::as_str)
    }
}

/// The first [`MIN_REPEAT`] bytes, the key of [`Vault::repeats`].
fn head(bytes: &[u8]) -> Option<[u8; MIN_REPEAT]> {
    bytes.get(..MIN_REPEAT)?.try_into().ok()
}

/// `value` and the encoded forms a tool may print it in: JSON-escaped, percent-encoded
/// and base64. Forms equal to the value are left out.
fn forms(value: &str) -> Vec<String> {
    let mut out = vec![value.to_owned()];
    for form in [
        json_escaped(value),
        percent_encoded(value),
        base64(value.as_bytes()),
    ] {
        if !out.contains(&form) {
            out.push(form);
        }
    }
    out
}

fn json_escaped(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if u32::from(c) < 0x20 => out.push_str(&format!("\\u{:04x}", u32::from(c))),
            c => out.push(c),
        }
    }
    out
}

fn percent_encoded(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    for b in s.bytes() {
        if b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_' | b'.' | b'~') {
            out.push(char::from(b));
        } else {
            out.push_str(&format!("%{b:02X}"));
        }
    }
    out
}

fn base64(bytes: &[u8]) -> String {
    const ABC: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let sym = |n: u32| {
        char::from(
            ABC.get(usize::try_from(n & 63).unwrap_or(0))
                .copied()
                .unwrap_or(b'A'),
        )
    };
    let mut out = String::with_capacity(bytes.len().div_ceil(3).saturating_mul(4));
    for chunk in bytes.chunks(3) {
        let [a, b, c] = [0, 1, 2].map(|k| chunk.get(k).copied().map_or(0, u32::from));
        let n = (a << 16) | (b << 8) | c;
        out.push(sym(n >> 18));
        out.push(sym(n >> 12));
        out.push(if chunk.len() > 1 { sym(n >> 6) } else { '=' });
        out.push(if chunk.len() > 2 { sym(n) } else { '=' });
    }
    out
}

/// The key that the value at `start` is assigned to, as in `KEY=value`, `"key": "value"`
/// or `key => 'value'`. Credentials in a URL (`//user:pass@`) have no key.
fn field_before(text: &str, start: usize) -> Option<&str> {
    let bytes = text.as_bytes();
    let mut i = start;
    let at = |i: usize| i.checked_sub(1).and_then(|k| bytes.get(k).copied());
    if matches!(at(i), Some(b'"' | b'\'' | b'`')) {
        i = i.saturating_sub(1);
    }
    while matches!(at(i), Some(b' ' | b'\t')) {
        i = i.saturating_sub(1);
    }
    if at(i) == Some(b'>') {
        i = i.saturating_sub(1);
    }
    match at(i) {
        Some(b'=') => {
            i = i.saturating_sub(1);
            if at(i) == Some(b':') {
                i = i.saturating_sub(1);
            }
        }
        Some(b':') => i = i.saturating_sub(1),
        _ => return None,
    }
    while matches!(at(i), Some(b' ' | b'\t')) {
        i = i.saturating_sub(1);
    }
    if matches!(at(i), Some(b'"' | b'\'')) {
        i = i.saturating_sub(1);
    }
    let end = i;
    while at(i).is_some_and(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'.' | b'-')) {
        i = i.saturating_sub(1);
    }
    if i == end || at(i) == Some(b'/') {
        return None;
    }
    let key = part(text, i, end);
    key.bytes().any(|b| b.is_ascii_alphabetic()).then_some(key)
}

/// `text[start..end]`; spans come from [`scan`] and the vault, so they fall on char
/// boundaries, and an empty string stands in if one did not.
fn part(text: &str, start: usize, end: usize) -> &str {
    text.get(start..end).unwrap_or_default()
}

/// Mask `text` with a fresh vault. Use a [`Vault`] to restore values.
pub fn mask(text: &str) -> String {
    Vault::new().mask(text)
}
