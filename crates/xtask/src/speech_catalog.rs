use serde_json::{Value, json};
use std::path::Path;

/// Publish only the fields needed to list a voice without model files.
pub(crate) fn generate(root: &Path) -> Vec<u8> {
    let source =
        std::fs::read(root.join("crates/inference/vis-inference-catalog/speech-manifest.json"))
            .expect("read speech manifest");
    let manifest: Vec<Value> = serde_json::from_slice(&source).expect("valid speech manifest");
    let mut catalog = serde_json::Map::new();
    let mut piper = Vec::new();
    for asset in &manifest {
        if asset["engine"] == "piper" {
            let mut voice = public(&asset["voice"]);
            for (key, wire) in [
                ("license", "license"),
                ("notice", "notice"),
                ("source-url", "source_url"),
                ("is-opt-in", "is_opt_in"),
            ] {
                if let Some(value) = asset.get(key) {
                    voice[wire] = value.clone();
                }
            }
            voice["model"] = json!({"status":"absent"});
            if asset["is-opt-in"] != true {
                voice["is_sample_preparable"] = json!(true);
            }
            piper.push(voice);
        }
        if let Some((engine, preparable, per_voice)) = match asset["id"].as_str() {
            Some("pocket-voice-clips") => Some(("pocket-tts-local", true, false)),
            Some("vibevoice-realtime-0.5b-int8") => Some(("vibevoice-local", false, false)),
            Some("qwen3-tts-12hz-1.7b-customvoice-int4") => Some(("qwen3-tts-local", false, true)),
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
                            if preparable {
                                row["is_sample_preparable"] = json!(true);
                            }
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
    catalog.insert("piper-local".into(), Value::Array(piper));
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
