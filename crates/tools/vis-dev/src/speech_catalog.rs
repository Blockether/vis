use serde::{Deserialize, Serialize};
use serde_json::{Map, json};
use std::path::Path;

/// One model of `speech-manifest.json`.
#[derive(Deserialize)]
struct Asset {
    id: String,
    #[serde(default)]
    voices: Vec<Voice>,
}

#[derive(Deserialize)]
#[serde(rename_all = "kebab-case")]
struct Voice {
    id: String,
    label: String,
    language: Option<String>,
    clip_text: Option<String>,
}

/// A voice as the gateway lists it before its model is there.
#[derive(Serialize)]
struct PublicVoice {
    id: String,
    label: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    language: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    clip_text: Option<String>,
    model: Model,
}

#[derive(Serialize)]
struct Model {
    status: &'static str,
}

/// Publish only the fields needed to list a voice without model files.
pub(crate) fn generate(root: &Path) -> Vec<u8> {
    let source = std::fs::read(root.join("crates/gateway/vis-inference/speech-manifest.json"))
        .expect("read speech manifest");
    let manifest: Vec<Asset> = serde_json::from_slice(&source).expect("valid speech manifest");
    let mut catalog = Map::new();
    for asset in manifest {
        if asset.id == "zonos3-mini" {
            let voices = asset.voices.into_iter().map(|voice| PublicVoice {
                id: voice.id,
                label: voice.label,
                language: voice.language,
                clip_text: voice.clip_text,
                model: Model { status: "absent" },
            });
            let voices: Vec<PublicVoice> = voices.collect();
            catalog.insert("zonos3-local".into(), json!(voices));
        }
    }
    serde_json::to_vec(&catalog).expect("encode public voices")
}
