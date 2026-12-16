//! Pinned model data and verification. The host owns storage and downloads.

use serde_json::Value;
use vis_codec::etag::Sha256Hex;

pub(crate) fn speech() -> Vec<Value> {
    serde_json::from_str(include_str!("../speech-manifest.json")).expect("pinned speech manifest")
}

/// The pinned prompt-injection classifier. One model, one pin.
pub(crate) fn injection() -> &'static Value {
    static MODEL: std::sync::OnceLock<Value> = std::sync::OnceLock::new();
    MODEL.get_or_init(|| {
        serde_json::from_str(include_str!("../injection-manifest.json")).unwrap_or_default()
    })
}

fn decisions() -> &'static [Value] {
    static MODELS: std::sync::OnceLock<Vec<Value>> = std::sync::OnceLock::new();
    MODELS.get_or_init(|| {
        serde_json::from_str(include_str!("../decisions-manifest.json"))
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
    fn speech_packs_pin_q8_and_all_zonos_presets() {
        let rows = speech();
        for (engine, name) in [
            ("supertonic", "supertonic3.q8.tstt"),
            ("zonos3", "zonos3-zac-keep2-q8.gguf"),
        ] {
            let pack = rows.iter().find(|row| row["engine"] == engine).unwrap();
            assert!(pack["install-dir"].as_str().unwrap().ends_with("-q8"));
            let files = pack["sources"][0]["files"].as_array().unwrap();
            assert_eq!(
                files
                    .iter()
                    .filter(|file| file["url"].as_str().unwrap().ends_with(name))
                    .count(),
                1
            );
        }
        let pack = rows
            .iter()
            .find(|row| row["id"] == crate::zonos::ASSET)
            .unwrap();
        let files = pack["sources"][0]["files"].as_array().unwrap();
        assert_eq!(files.len(), 31);
        let voices = pack["voices"].as_array().unwrap();
        assert_eq!(voices.len(), 27);
        for voice in voices {
            assert!(
                files
                    .iter()
                    .any(|file| file["path"] == voice["embedding"] && file["bytes"] == 768)
            );
        }
    }

    #[test]
    fn decisions_pin_only_official_q8_weights_and_projectors() {
        assert_eq!(decisions().len(), 2);
        for (id, default) in [("d1-omni-600M", true), ("d1-3B", false)] {
            let row = decision(id).unwrap();
            assert_eq!(row["precision"], "int8");
            assert_eq!(row["default"], default);
            let revision = row["revision"].as_str().unwrap();
            let base = format!("https://huggingface.co/LiquidAI/{id}-GGUF/resolve/{revision}");
            let sources = row["sources"].as_array().unwrap();
            assert_eq!(sources.len(), 1);
            let files = sources[0]["files"].as_array().unwrap();
            assert_eq!(files.len(), 2);
            for (file, (name, prefix)) in files
                .iter()
                .zip([("model.gguf", ""), ("mmproj.gguf", "mmproj-")])
            {
                assert_eq!(file["path"], name);
                assert_eq!(file["url"], format!("{base}/{prefix}{id}-Q8_0.gguf"));
                assert!(file["bytes"].as_u64().unwrap() > 0);
                let hash = file["sha256"].as_str().unwrap();
                assert_eq!(hash.len(), 64);
                assert!(hash.bytes().all(|b| b.is_ascii_hexdigit()));
            }
        }
        assert!(decision("d1-3b").is_none());
    }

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
