//! Pinned model data and verification. The host owns storage and downloads.

use serde_json::Value;
use vis_codec::etag::Sha256Hex;

#[expect(
    clippy::expect_used,
    reason = "vis-gen checks the embedded manifest against its source"
)]
pub(crate) fn speech() -> Vec<Value> {
    serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
        "speech-manifest.gen.json.zst"
    )))
    .expect("pinned speech manifest")
}

/// The pinned prompt-injection classifier. One model, one pin.
pub(crate) fn injection() -> &'static Value {
    static MODEL: std::sync::OnceLock<Value> = std::sync::OnceLock::new();
    MODEL.get_or_init(|| {
        serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
            "injection-manifest.gen.json.zst"
        )))
        .unwrap_or_default()
    })
}

#[expect(
    clippy::expect_used,
    reason = "vis-gen checks the embedded manifest against its source"
)]
fn decisions() -> &'static [Value] {
    static MODELS: std::sync::OnceLock<Vec<Value>> = std::sync::OnceLock::new();
    MODELS.get_or_init(|| {
        serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
            "decisions-manifest.gen.json.zst"
        )))
        .expect("pinned decision manifest")
    })
}

pub(crate) fn decision(id: &str) -> Option<&'static Value> {
    decisions().iter().find(|row| row["id"] == id)
}

/// Count and hash model bytes before the host makes them available to an engine.
#[derive(Debug, Default)]
pub(crate) struct Digest {
    hash: Sha256Hex,
    bytes: u64,
}

impl Digest {
    pub(crate) fn update(&mut self, data: &[u8]) {
        self.hash.update(data);
        self.bytes = self.bytes.saturating_add(data.len() as u64);
    }

    pub(crate) fn sha256(self) -> String {
        self.hash.finish()
    }

    /// Some pins give only a digest. If they give a size, check both facts.
    pub(crate) fn matches(self, bytes: Option<u64>, sha256: &str) -> bool {
        bytes.is_none_or(|bytes| bytes == self.bytes) && self.sha256() == sha256
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn checks_all_chunks_and_the_declared_size() {
        let check = |len, hash| {
            let mut digest = Digest::default();
            digest.update(b"mo");
            digest.update(b"del");
            digest.matches(len, hash)
        };
        let expected = vis_codec::etag::sha256_hex(b"model");
        for (len, hash, valid) in [
            (Some(5), expected.as_str(), true),
            (None, expected.as_str(), true),
            (Some(4), expected.as_str(), false),
            (Some(5), "invalid", false),
        ] {
            assert_eq!(check(len, hash), valid, "{len:?}, {hash}");
        }
    }
}
