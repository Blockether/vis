use serde_json::{Value, json};
use std::path::Path;

/// Publish only the fields needed to list a voice without model files.
pub(crate) fn generate(root: &Path) -> Vec<u8> {
    let source = std::fs::read(root.join("crates/inference/vis-inference/speech-manifest.json"))
        .expect("read speech manifest");
    let manifest: Vec<Value> = serde_json::from_slice(&source).expect("valid speech manifest");
    let mut catalog = serde_json::Map::new();
    for asset in &manifest {
        if let Some((engine, per_voice)) = match asset["id"].as_str() {
            Some("supertonic-3") => Some(("supertonic-local", false)),
            Some("qwen3-tts-12hz-1.7b-customvoice-int4") => Some(("qwen3-tts-local", true)),
            _ => None,
        } {
            let voices = asset["voices"].as_array().expect("model voice list");
            catalog.insert(
                engine.into(),
                Value::Array(
                    voices
                        .iter()
                        .map(|voice| {
                            let mut row = public(voice);
                            if per_voice {
                                row["model"] = json!({"status":"absent"});
                            }
                            row
                        })
                        .collect(),
                ),
            );
        }
    }
    serde_json::to_vec(&catalog).expect("encode public voices")
}

fn public(voice: &Value) -> Value {
    let mut row = json!({"id": voice["id"], "label": voice["label"]});
    for (key, wire) in [("language", "language"), ("clip-text", "clip_text")] {
        if let Some(value) = voice.get(key) {
            row[wire] = value.clone();
        }
    }
    row
}
