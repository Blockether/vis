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

mod detect;
pub mod model;

pub use detect::scan;

use std::collections::HashMap;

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

/// Masks secrets and remembers them, so that markers map back to values.
#[derive(Default)]
pub struct Vault {
    seed: u64,
    values: HashMap<String, String>,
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
    /// A vault whose markers depend on `seed`, so that another vault gives other markers.
    pub fn new(seed: u64) -> Self {
        Self {
            seed,
            values: HashMap::new(),
        }
    }

    /// Replace each secret in `text` with its marker. The same value gets the same marker.
    pub fn mask(&mut self, text: &str) -> String {
        let findings = scan(text);
        let mut out = String::with_capacity(text.len());
        let mut at = 0;
        for f in findings {
            out.push_str(&text[at..f.start]);
            let value = &text[f.start..f.end];
            let marker = self.marker(f.kind, value);
            out.push_str(&marker);
            self.values
                .entry(marker)
                .or_insert_with(|| value.to_owned());
            at = f.end;
        }
        out.push_str(&text[at..]);
        out
    }

    /// The value behind `marker`, for local use only. Never send it to a model.
    pub fn reveal(&self, marker: &str) -> Option<&str> {
        self.values.get(marker).map(String::as_str)
    }

    /// Replace each known marker in `text` with its value, for a local tool call.
    pub fn restore(&self, text: &str) -> String {
        let mut out = String::with_capacity(text.len());
        let mut rest = text;
        while let Some(i) = rest.find("[REDACTED:") {
            out.push_str(&rest[..i]);
            let tail = &rest[i..];
            match tail.find(']').map(|j| &tail[..=j]) {
                Some(marker) if self.values.contains_key(marker) => {
                    out.push_str(&self.values[marker]);
                    rest = &tail[marker.len()..];
                }
                _ => {
                    out.push_str("[REDACTED:");
                    rest = &tail["[REDACTED:".len()..];
                }
            }
        }
        out.push_str(rest);
        out
    }

    fn marker(&self, kind: &str, value: &str) -> String {
        // FNV-1a over the seed and the value; 24 bits tell values apart in one session.
        let mut h: u64 = 0xcbf2_9ce4_8422_2325 ^ self.seed;
        for b in value.bytes() {
            h ^= u64::from(b);
            h = h.wrapping_mul(0x0100_0000_01b3);
        }
        format!("[REDACTED:{kind}:{:06x}]", h & 0x00ff_ffff)
    }
}

/// Mask `text` with a fresh vault. Use a [`Vault`] to restore values later.
pub fn mask(text: &str) -> String {
    Vault::new(0).mask(text)
}
