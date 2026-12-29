//! HTTP validators and storage digests.

use crate::json;
use ring::digest::{Context, SHA256};
use serde::Serialize;
use std::io::Write;

/// SHA-256 for an input that arrives in parts. `ring` finds the CPU
/// instructions at run time on each host, Windows on Arm included.
#[derive(Clone)]
pub struct Sha256(Context);

impl Default for Sha256 {
    fn default() -> Self {
        Self(Context::new(&SHA256))
    }
}

impl std::fmt::Debug for Sha256 {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Sha256").finish_non_exhaustive()
    }
}

impl Sha256 {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn update(&mut self, bytes: impl AsRef<[u8]>) {
        self.0.update(bytes.as_ref());
    }

    #[must_use]
    pub fn chain_update(mut self, bytes: impl AsRef<[u8]>) -> Self {
        self.update(bytes);
        self
    }

    pub fn finalize(self) -> [u8; 32] {
        let mut out = [0; 32];
        out.copy_from_slice(self.0.finish().as_ref());
        out
    }

    pub fn digest(bytes: impl AsRef<[u8]>) -> [u8; 32] {
        Self::new().chain_update(bytes).finalize()
    }
}

/// [`Sha256`] with a lowercase hex result.
#[derive(Debug, Default)]
pub struct Sha256Hex(Sha256);

impl Sha256Hex {
    pub fn update(&mut self, bytes: &[u8]) {
        self.0.update(bytes);
    }

    pub fn finish(self) -> String {
        hex(&self.0.finalize())
    }
}

/// Lowercase hex, two digits per byte.
pub fn hex(bytes: &[u8]) -> String {
    bytes
        .iter()
        .flat_map(|byte| [byte >> 4, byte & 15])
        .filter_map(|digit| char::from_digit(digit.into(), 16))
        .collect()
}

pub fn sha256(bytes: &[u8]) -> [u8; 32] {
    Sha256::digest(bytes)
}

pub fn sha256_hex(bytes: &[u8]) -> String {
    hex(&sha256(bytes))
}

/// The SHA-256 of the JSON text of `value`, without the text itself. A value that JSON cannot
/// hold gives the digest of its first part.
pub fn json_sha256(value: &(impl Serialize + ?Sized)) -> [u8; 32] {
    let Digest(hash) = json_into(value, Digest(Sha256::new()));
    hash.finalize()
}

/// Give the JSON text of `value` to `out` in large pieces. `out` must take all bytes.
pub fn json_into<W: Write>(value: &(impl Serialize + ?Sized), out: W) -> W {
    let mut pieces = Pieces {
        held: [0; 4096],
        len: 0,
        out,
    };
    drop(json::in_pieces(value, &mut |bytes| {
        drop(pieces.write_all(bytes));
    }));
    drop(pieces.flush());
    pieces.out
}

/// The encoder writes many texts of one byte, and each call of a hash has a fixed cost. This
/// writer collects them without the heap: most values that get a hash are short.
struct Pieces<W> {
    held: [u8; 4096],
    len: usize,
    out: W,
}

impl<W: Write> Pieces<W> {
    #[cold]
    fn pass(&mut self, bytes: &[u8]) -> std::io::Result<()> {
        self.flush()?;
        if bytes.len() < self.held.len() {
            return self.write_all(bytes);
        }
        self.out.write_all(bytes)
    }
}

impl<W: Write> Write for Pieces<W> {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        self.write_all(bytes).map(|()| bytes.len())
    }

    #[inline]
    fn write_all(&mut self, bytes: &[u8]) -> std::io::Result<()> {
        let end = self.len.saturating_add(bytes.len());
        let Some(room) = self.held.get_mut(self.len..end) else {
            return self.pass(bytes);
        };
        room.copy_from_slice(bytes);
        self.len = end;
        Ok(())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        let held = self.held.get(..self.len).unwrap_or_default();
        self.len = 0;
        self.out.write_all(held)
    }
}

struct Digest(Sha256);

impl Write for Digest {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        self.0.update(bytes);
        Ok(bytes.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

/// HMAC-SHA-256 (RFC 2104) for a message that arrives in parts.
pub fn hmac_sha256(key: &[u8], parts: &[&[u8]]) -> [u8; 32] {
    let mut pad = [0; 64];
    if key.len() > pad.len() {
        pad[..32].copy_from_slice(&Sha256::digest(key));
    } else {
        pad[..key.len()].copy_from_slice(key);
    }
    pad.iter_mut().for_each(|byte| *byte ^= 0x36);
    let mut inner = Sha256::new().chain_update(pad);
    for part in parts {
        inner.update(part);
    }
    pad.iter_mut().for_each(|byte| *byte ^= 0x36 ^ 0x5c);
    Sha256::new()
        .chain_update(pad)
        .chain_update(inner.finalize())
        .finalize()
}

pub fn hmac_sha256_hex(key: &[u8], parts: &[&[u8]]) -> String {
    hex(&hmac_sha256(key, parts))
}

pub fn strong_etag(body: &[u8]) -> String {
    format!("\"{:.32}\"", sha256_hex(body))
}

/// A weak validator for bytes already written in the required JSON dialect.
pub fn weak_etag_bytes(body: &[u8]) -> String {
    format!("W/{}", strong_etag(body))
}

pub fn weak_file_etag(length: u64, mtime: i64) -> String {
    format!("W/\"{length}-{mtime}\"")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sha256_fips_180_vectors_whole_and_in_parts() {
        let long = vec![b'a'; 1_000_000];
        for (input, hex) in [
            (
                &b""[..],
                "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855",
            ),
            (
                b"abc",
                "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",
            ),
            (
                &long,
                "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0",
            ),
        ] {
            assert_eq!(sha256_hex(input), hex);
            let mut parts = Sha256Hex::default();
            input.chunks(63).for_each(|part| parts.update(part));
            assert_eq!(parts.finish(), hex);
        }
    }

    #[test]
    fn the_digest_of_a_value_is_the_digest_of_its_text() {
        let long = "ż\"\n".repeat(5_000);
        let rows: Vec<_> = (0..3000).map(|n| "x".repeat(n)).collect();
        for value in [
            serde_json::json!({"b": [1.50, null, long], "a": {}}),
            serde_json::json!(rows),
            "x".into(),
        ] {
            let text = value.to_string();
            assert_eq!(json_sha256(&value), sha256(text.as_bytes()));
        }
    }

    #[test]
    fn hmac_rfc_4231_case_one() {
        assert_eq!(
            hmac_sha256(&[0x0b; 20], &[b"Hi ", b"There"]),
            [
                0xb0, 0x34, 0x4c, 0x61, 0xd8, 0xdb, 0x38, 0x53, 0x5c, 0xa8, 0xaf, 0xce, 0xaf, 0x0b,
                0xf1, 0x2b, 0x88, 0x1d, 0xc2, 0x00, 0xc9, 0x83, 0x3d, 0xa7, 0x26, 0xe9, 0x37, 0x6c,
                0x2e, 0x32, 0xcf, 0xf7
            ]
        );
    }
}
