//! Pinned model data and verification. The host owns storage and downloads.

use serde_json::Value;
use vis_codec::etag::Sha256Hex;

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
    fn decisions_pin_edge_as_the_only_default_with_a_text_only_base() {
        assert_eq!(decisions().len(), 3);
        assert_eq!(
            decisions()
                .iter()
                .filter(|row| row["default"] == true)
                .count(),
            1
        );
        assert_eq!(
            decisions()
                .iter()
                .filter(|row| row["is-opt-in"] == true)
                .count(),
            2
        );
        let row = decision("d3-edge").unwrap();
        assert_eq!(row["precision"], "int8");
        assert_eq!(row["default"], true);
        let revision = row["revision"].as_str().unwrap();
        let files = row["sources"][0]["files"].as_array().unwrap();
        assert_eq!(files.len(), 1);
        let file = &files[0];
        assert_eq!(file["path"], "model.gguf");
        assert_eq!(
            file["url"],
            format!(
                "https://huggingface.co/ggml-org/vllm-d3-edge-GGUF/resolve/{revision}/vllm-d3-edge-Q8_0.gguf"
            )
        );
        assert_eq!(file["bytes"], 806232480);
        assert_eq!(file["sha256"].as_str().unwrap().len(), 64);
    }

    #[test]
    fn liquid_pins_models_projectors_and_license_terms() {
        for (id, model_len, projector_len) in [
            ("d1-omni-600M", 407_207_584, 262_791_232),
            ("d1-3B", 2_874_781_280_u64, 583_109_728),
        ] {
            let row = decision(id).unwrap();
            assert_eq!(row["precision"], "int8");
            assert_eq!(row["default"], false);
            assert_eq!(row["is-opt-in"], true);
            assert_eq!(row["license"], "LFM Open License 1.0");
            let revision = row["revision"].as_str().unwrap();
            let root = format!("https://huggingface.co/LiquidAI/{id}-GGUF");
            assert_eq!(
                row["license-url"],
                format!("{root}/blob/{revision}/LICENSE")
            );
            let files = row["sources"][0]["files"].as_array().unwrap();
            let requires = row["requires"].as_array().unwrap();
            assert_eq!(files.len(), 2);
            assert_eq!(requires.len(), 2);
            for (file, (path, prefix, bytes)) in files.iter().zip([
                ("model.gguf", "", model_len),
                ("mmproj.gguf", "mmproj-", projector_len),
            ]) {
                assert!(requires.iter().any(|name| name == path));
                assert_eq!(file["path"], path);
                assert_eq!(
                    file["url"],
                    format!("{root}/resolve/{revision}/{prefix}{id}-Q8_0.gguf")
                );
                assert_eq!(file["bytes"], bytes);
                assert_eq!(file["sha256"].as_str().unwrap().len(), 64);
            }
        }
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
