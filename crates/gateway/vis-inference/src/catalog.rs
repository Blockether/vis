//! Pinned model data and verification. The host owns storage and downloads.

use serde::Deserialize;
use vis_codec::etag::Sha256Hex;
use vis_contract::voice::VoiceGender;

/// A model that Vis can download.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub(crate) struct Asset {
    pub(crate) id: String,
    pub(crate) revision: Option<String>,
    pub(crate) install_dir: String,
    /// The files that an installed model has.
    pub(crate) requires: Vec<String>,
    pub(crate) sources: Vec<Source>,
    #[serde(default)]
    pub(crate) license: String,
    #[serde(default)]
    pub(crate) license_url: String,
    #[serde(default)]
    pub(crate) attribution: String,
    pub(crate) source_url: Option<String>,
    pub(crate) notice: Option<String>,
    /// A person must accept the license before the download.
    #[serde(default)]
    pub(crate) is_opt_in: bool,
    #[serde(default)]
    pub(crate) voices: Vec<Voice>,
    /// The part of a decision model that reads images.
    pub(crate) projector: Option<Box<Asset>>,
}

impl Asset {
    /// The pinned files of the first source.
    pub(crate) fn files(&self) -> &[Pin] {
        self.sources.first().map_or(&[], |source| &source.files)
    }
}

/// A host that has the files of a model, or one archive of them.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub(crate) struct Source {
    pub(crate) kind: SourceKind,
    pub(crate) is_token_required: bool,
    pub(crate) files: Vec<Pin>,
    pub(crate) url: String,
    pub(crate) bytes: Option<u64>,
    pub(crate) sha256: String,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "kebab-case")]
pub(crate) enum SourceKind {
    #[default]
    Files,
    Archive,
}

impl Source {
    /// The archive that has all files.
    pub(crate) fn archive(&self) -> Option<Pin> {
        (self.kind == SourceKind::Archive).then(|| Pin {
            path: String::new(),
            url: self.url.clone(),
            bytes: self.bytes,
            sha256: self.sha256.clone(),
        })
    }
}

/// One pinned download.
#[derive(Clone, Debug, Default, Deserialize)]
pub(crate) struct Pin {
    /// The place in the directory of the model.
    pub(crate) path: String,
    pub(crate) url: String,
    pub(crate) bytes: Option<u64>,
    pub(crate) sha256: String,
}

/// A voice that comes with a speech model.
#[derive(Clone, Debug, Deserialize)]
pub(crate) struct Voice {
    pub(crate) id: String,
    pub(crate) label: String,
    pub(crate) language: Option<String>,
    pub(crate) gender: Option<VoiceGender>,
    pub(crate) embedding: String,
}

/// The pinned prompt-injection classifier: a model of one file.
#[derive(Debug, Deserialize)]
pub(crate) struct Classifier {
    pub(crate) id: String,
    pub(crate) file: String,
    pub(crate) url: String,
    pub(crate) bytes: Option<u64>,
    pub(crate) sha256: String,
}

impl Classifier {
    pub(crate) fn pin(&self) -> Pin {
        Pin {
            path: self.file.clone(),
            url: self.url.clone(),
            bytes: self.bytes,
            sha256: self.sha256.clone(),
        }
    }
}

#[expect(
    clippy::expect_used,
    reason = "vis-gen checks the embedded manifest against its source"
)]
pub(crate) fn speech() -> Vec<Asset> {
    serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
        "speech-manifest.gen.json.zst"
    )))
    .expect("pinned speech manifest")
}

#[expect(
    clippy::expect_used,
    reason = "vis-gen checks the embedded manifest against its source"
)]
pub(crate) fn injection() -> &'static Classifier {
    static MODEL: std::sync::OnceLock<Classifier> = std::sync::OnceLock::new();
    MODEL.get_or_init(|| {
        serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
            "injection-manifest.gen.json.zst"
        )))
        .expect("pinned injection model")
    })
}

#[expect(
    clippy::expect_used,
    reason = "vis-gen checks the embedded manifest against its source"
)]
fn decisions() -> &'static [Asset] {
    static MODELS: std::sync::OnceLock<Vec<Asset>> = std::sync::OnceLock::new();
    MODELS.get_or_init(|| {
        serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
            "decisions-manifest.gen.json.zst"
        )))
        .expect("pinned decision manifest")
    })
}

pub(crate) fn decision(id: &str) -> Option<&'static Asset> {
    decisions().iter().find(|row| row.id == id)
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
        self.bytes = self
            .bytes
            .saturating_add(u64::try_from(data.len()).unwrap_or(u64::MAX));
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
