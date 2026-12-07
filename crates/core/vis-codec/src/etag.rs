//! HTTP validators and storage digests.

use crate::wire::{EngineValue, Error, json_str};
use sha2::{Digest, Sha256};
use std::fmt::Write;

/// SHA-256 for an input that arrives in parts.
#[derive(Debug, Default)]
pub struct Sha256Hex(Sha256);

impl Sha256Hex {
    pub fn update(&mut self, bytes: &[u8]) {
        self.0.update(bytes);
    }

    pub fn finish(self) -> String {
        let mut hex = String::with_capacity(64);
        for byte in self.0.finalize() {
            write!(hex, "{byte:02x}").expect("String cannot fail to write");
        }
        hex
    }
}

pub fn sha256(bytes: &[u8]) -> [u8; 32] {
    Sha256::digest(bytes).into()
}

pub fn sha256_hex(bytes: &[u8]) -> String {
    let mut digest = Sha256Hex::default();
    digest.update(bytes);
    digest.finish()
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
        .into()
}

pub fn strong_etag(body: &[u8]) -> String {
    format!("\"{}\"", &sha256_hex(body)[..32])
}

/// A weak validator for bytes already written in the required JSON dialect.
pub fn weak_etag_bytes(body: &[u8]) -> String {
    format!("W/{}", strong_etag(body))
}

/// A weak validator over normalized content, not the response body. Omit
/// transient samples such as `server_time_ms` before calling this function.
pub fn weak_etag(parts: &EngineValue) -> Result<String, Error> {
    Ok(weak_etag_bytes(json_str(parts)?.as_bytes()))
}

pub fn weak_file_etag(length: u64, mtime: i64) -> String {
    format!("W/\"{length}-{mtime}\"")
}

#[cfg(test)]
mod tests {
    use super::*;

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
