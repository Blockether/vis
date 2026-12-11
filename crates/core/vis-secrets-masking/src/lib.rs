//! Find secrets in text and mask them before a model sees them.
//!
//! [`scan`] returns the byte spans of secrets. A [`Vault`] replaces each span with a
//! stable marker such as `[REDACTED:github-token:3fa9c1]` and keeps the value, so a
//! tool can still use it locally through [`Vault::restore`] or [`Vault::reveal`].
//!
//! Detection has two stages. Rules find candidates: known token formats, private key
//! blocks, credentials in URLs and values assigned to secret-like names. A small
//! linear model ([`model`]) then scores each candidate from its shape and context, so
//! hashes, UUIDs, paths, placeholders and documentation examples stay visible.
//!
//! Personal data ([`pii`]: emails, phone numbers, cards, IBANs, PESEL, NIP, REGON, SSN)
//! is masked only when a [`Policy`] turns it on.

mod detect;
mod formats;
pub mod model;
mod pattern;
pub mod pii;
mod rules;

pub use detect::{Candidate, THRESHOLD, candidates, scan};

use std::collections::{HashMap, HashSet};
use std::hash::BuildHasher as _;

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
    /// Also mask ids that are rarely secret but sometimes are: UUIDs, AWS unique ids
    /// (`AROA…`) and hex salts or nonces. Agents lose request and session ids.
    pub strict: bool,
}

/// Secrets, plus personal data when `policy` asks for it, sorted by start and without
/// overlaps. Where a secret and personal data overlap, the longer span stays; on a tie,
/// the secret.
pub fn scan_with(text: &str, policy: Policy) -> Vec<Finding> {
    let secrets = scan(text);
    if !policy.pii && !policy.strict {
        return secrets;
    }
    let mut all: Vec<(Finding, bool)> = secrets.into_iter().map(|f| (f, true)).collect();
    if policy.pii {
        all.extend(pii::scan(text).into_iter().map(|f| (f, false)));
    }
    if policy.strict {
        let mut ids = Vec::new();
        formats::identifiers(text.as_bytes(), &mut ids);
        all.extend(ids.into_iter().map(|f| (f, false)));
    }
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

/// Shortest remembered value that [`Vault::mask`] also hides where no rule fires.
/// Shorter values are too often plain words.
const MIN_REPEAT: usize = 8;

/// Masks secrets and remembers them, so that markers map back to values.
///
/// A marker is a keyed hash of the kind and the value. The key is random per vault,
/// unless [`Vault::new`] gets one, so a marker tells nothing about a short value.
/// A value seen once is masked wherever it appears again, also where no rule fires,
/// for example a password that a later command prints without its name.
pub struct Vault {
    key: u64,
    policy: Policy,
    /// Marker -> value.
    values: HashMap<String, String>,
    /// Value -> marker.
    markers: HashMap<String, String>,
    /// Values of at least [`MIN_REPEAT`] bytes by their first two bytes, longest first.
    repeats: HashMap<[u8; 2], Vec<String>>,
}

impl Default for Vault {
    fn default() -> Self {
        Self::new(std::hash::RandomState::new().hash_one(0u64))
    }
}

impl std::fmt::Debug for Vault {
    // Never print the values: a debug line can reach a log or a model.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Vault")
            .field("values", &self.values.len())
            .finish_non_exhaustive()
    }
}

impl Vault {
    /// A vault whose markers depend on `key`. Keep the key private: with it, a short
    /// value can be guessed from its marker. [`Vault::default`] picks a random key.
    pub fn new(key: u64) -> Self {
        Self {
            key,
            policy: Policy::default(),
            values: HashMap::new(),
            markers: HashMap::new(),
            repeats: HashMap::new(),
        }
    }

    /// This vault with `policy`, for example `Policy { pii: true, ..Policy::default() }` to mask personal data.
    #[must_use]
    pub fn with_policy(mut self, policy: Policy) -> Self {
        self.policy = policy;
        self
    }

    /// Change what later calls to [`Vault::mask`] hide. Values already remembered stay masked.
    pub fn set_policy(&mut self, policy: Policy) {
        self.policy = policy;
    }

    /// Replace each secret in `text` with its marker. The same value gets the same
    /// marker, and values this vault saw before are masked wherever they appear.
    pub fn mask(&mut self, text: &str) -> String {
        let findings = scan_with(text, self.policy);
        let literal = literal_markers(text);
        for f in &findings {
            self.remember(f.kind, part(text, f.start, f.end), &literal);
        }
        let bytes = text.as_bytes();
        let mut out = String::with_capacity(text.len());
        let (mut copied, mut i, mut next) = (0, 0, 0);
        while i < bytes.len() {
            let finding = findings.get(next);
            if let Some(f) = finding.filter(|f| f.start == i) {
                out.push_str(part(text, copied, i));
                out.push_str(self.marker_of(part(text, f.start, f.end)));
                (i, copied, next) = (f.end, f.end, next.saturating_add(1));
                continue;
            }
            let limit = finding.map_or(bytes.len(), |f| f.start);
            if let Some(value) = self.repeat_at(bytes, i, limit) {
                out.push_str(part(text, copied, i));
                out.push_str(self.marker_of(value));
                i = i.saturating_add(value.len());
                copied = i;
                continue;
            }
            i = i.saturating_add(1);
        }
        out.push_str(part(text, copied, text.len()));
        out
    }

    /// The value behind `marker`, for local use only. Never send it to a model.
    pub fn reveal(&self, marker: &str) -> Option<&str> {
        self.values.get(marker).map(String::as_str)
    }

    /// Replace each marker of this vault in `text` with its value, for a local tool
    /// call. Text a model wrote can name any marker it saw: restore only what goes to
    /// a trusted local tool, never what leaves the machine.
    pub fn restore(&self, text: &str) -> String {
        let mut out = String::with_capacity(text.len());
        let mut rest = text;
        while let Some((before, after)) = rest.split_once("[REDACTED:") {
            out.push_str(before);
            let value = after
                .split_once(']')
                .and_then(|(body, tail)| Some((self.reveal(&format!("[REDACTED:{body}]"))?, tail)));
            if let Some((value, tail)) = value {
                out.push_str(value);
                rest = tail;
            } else {
                out.push_str("[REDACTED:");
                rest = after;
            }
        }
        out.push_str(rest);
        out
    }

    /// Give `value` a marker unless it has one. A marker that another value holds, or
    /// that the text already contains (`literal`), is skipped, so restore never swaps values.
    fn remember(&mut self, kind: &str, value: &str, literal: &HashSet<&str>) {
        if self.markers.contains_key(value) {
            return;
        }
        let mut attempt = 0u32;
        let marker = loop {
            let h = Keyed(self.key).hash_one((kind, value, attempt));
            let marker = format!("[REDACTED:{kind}:{:06x}]", h & 0x00ff_ffff);
            if !self.values.contains_key(&marker) && !literal.contains(marker.as_str()) {
                break marker;
            }
            attempt = attempt.wrapping_add(1);
        };
        self.values.insert(marker.clone(), value.to_owned());
        self.markers.insert(value.to_owned(), marker);
        if let [a, b, ..] = *value.as_bytes()
            && value.len() >= MIN_REPEAT
        {
            let list = self.repeats.entry([a, b]).or_default();
            list.push(value.to_owned());
            list.sort_by_key(|v| std::cmp::Reverse(v.len()));
        }
    }

    /// The marker of a remembered value.
    fn marker_of(&self, value: &str) -> &str {
        self.markers.get(value).map_or("[REDACTED]", String::as_str)
    }

    /// The longest remembered value that starts at `i` and ends by `limit`.
    fn repeat_at(&self, bytes: &[u8], i: usize, limit: usize) -> Option<&str> {
        if self.repeats.is_empty() || i.saturating_add(MIN_REPEAT) > limit {
            return None;
        }
        let tail = bytes.get(i..)?;
        let [a, b, ..] = *tail else { return None };
        self.repeats
            .get(&[a, b])?
            .iter()
            .find(|v| i.saturating_add(v.len()) <= limit && tail.starts_with(v.as_bytes()))
            .map(String::as_str)
    }
}

/// `text[start..end]`; spans come from [`scan`] and the vault, so they fall on char
/// boundaries, and an empty string stands in if one did not.
fn part(text: &str, start: usize, end: usize) -> &str {
    text.get(start..end).unwrap_or_default()
}

/// Every `[REDACTED:...]` text in `text`, so new markers can avoid them.
fn literal_markers(text: &str) -> HashSet<&str> {
    text.match_indices("[REDACTED:")
        .filter_map(|(start, _)| {
            let tail = text.get(start..)?;
            // A marker is short; a ']' far away does not close one.
            let j = tail.bytes().take(96).position(|b| b == b']')?;
            tail.get(..=j)
        })
        .collect()
}

/// SipHash keyed by the vault key: markers only need to be stable within one process.
struct Keyed(u64);

impl std::hash::BuildHasher for Keyed {
    type Hasher = std::hash::DefaultHasher;
    fn build_hasher(&self) -> Self::Hasher {
        let mut h = std::hash::DefaultHasher::new();
        std::hash::Hasher::write_u64(&mut h, self.0);
        h
    }
}

/// Mask `text` with a fresh vault with a random key. Use a [`Vault`] to restore values.
pub fn mask(text: &str) -> String {
    Vault::default().mask(text)
}
