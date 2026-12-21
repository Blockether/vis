//! Options and responses shared by vis-transcribe and the mobile ABI.
pub use crate::asr::Recording;
use crate::{AsrResult, Transcriber, TranscriptMode};
use crate::{
    asr,
    assets::{self, Assets},
    vad,
};
use serde_json::{Value, json};
use std::path::Path;
use vis_gateway_core::ports::ASR_LANGUAGES;

pub fn error(code: &str, message: &str) -> Value {
    json!({"event": "error", "code": code, "error": message})
}

pub fn status(dir: &Path) -> Value {
    let models = Transcriber::status(dir);
    json!({
        "event": "status",
        "asr_model_installed": models.asr,
        "vad_model_installed": models.vad,
    })
}

/// Check the pinned files on disk without installing anything or opening a model.
pub fn verify(dir: &Path) -> Result<(), Value> {
    let store = Assets::at(dir.to_owned());
    for id in [vad::ASSET, asr::ASSET] {
        let asset = store.entry(id);
        if !assets::inventory_present(asset, &store.dir(asset)) {
            return Err(error(
                "models_missing",
                &format!("Missing or incomplete model: {id}"),
            ));
        }
        let root = store.dir(asset);
        for file in asset["sources"][0]["files"]
            .as_array()
            .expect("pinned files")
        {
            let path = root.join(assets::field(file, "path"));
            if !assets::pinned(&path, file)
                .map_err(|_| error("model_load_failed", "Cannot read model files"))?
            {
                return Err(error("model_corrupt", &format!("SHA-256 mismatch: {id}")));
            }
        }
    }
    Ok(())
}

pub fn language(code: &str) -> Result<Option<&str>, Value> {
    match code {
        "auto" => Ok(None),
        code if ASR_LANGUAGES.contains(&code) => Ok(Some(code)),
        _ => Err(error(
            "unsupported_language",
            &format!(
                "Use auto or one of these language codes: {}",
                ASR_LANGUAGES.join(", ")
            ),
        )),
    }
}

pub fn mode(value: &str) -> Result<TranscriptMode, Value> {
    match value {
        "verbatim" => Ok(TranscriptMode::Verbatim),
        "clean" => Ok(TranscriptMode::Clean),
        _ => Err(error("unsupported_mode", "Use verbatim or clean")),
    }
}

/// Each input keeps its own clock. Only the caller knows the recording start offsets.
#[derive(Debug, Default)]
pub struct Transcript {
    segments: Vec<Value>,
    words: Vec<Value>,
}

impl Transcript {
    pub fn append(&mut self, index: usize, result: AsrResult) {
        let timed = |text: String, start: f64, end: f64| {
            json!({
                "input_index": index,
                "start_ms": (start * 1000.0).round() as u64,
                "end_ms": (end * 1000.0).round() as u64,
                "text": text,
            })
        };
        for segment in result.segments() {
            self.segments.push(timed(
                segment.text,
                segment.start_seconds,
                segment.end_seconds,
            ));
        }
        for word in result.words {
            let mut item = timed(word.text, word.start_seconds, word.end_seconds);
            if let Some(confidence) = word.confidence {
                item["confidence"] = json!(confidence);
            }
            self.words.push(item);
        }
    }

    pub fn into_json(self) -> Value {
        let mut result = json!({"event": "result"});
        result["segments"] = Value::Array(self.segments);
        result["words"] = Value::Array(self.words);
        result
    }
}
