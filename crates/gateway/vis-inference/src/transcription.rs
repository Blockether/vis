//! Options and responses shared by vis-transcribe and the mobile ABI.
pub use crate::asr::Recording;
use crate::{AsrResult, Transcriber, TranscriptMode};
use crate::{
    asr,
    assets::{self, Assets},
    vad,
};
use serde::Serialize;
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
        for file in asset.files() {
            let path = root.join(&file.path);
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
    segments: Vec<Timed>,
    words: Vec<Timed>,
}

/// A segment or a word at its place in the input.
#[derive(Debug, Serialize)]
struct Timed {
    input_index: usize,
    start_ms: u64,
    end_ms: u64,
    text: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    confidence: Option<f32>,
}

fn ms(seconds: f64) -> u64 {
    // Half a millisecond more, because the whole part is taken.
    std::time::Duration::try_from_secs_f64(seconds + 0.0005)
        .ok()
        .and_then(|time| u64::try_from(time.as_millis()).ok())
        .unwrap_or(0)
}

impl Transcript {
    pub fn append(&mut self, index: usize, result: AsrResult) {
        let timed = |text: String, start: f64, end: f64| Timed {
            input_index: index,
            start_ms: ms(start),
            end_ms: ms(end),
            text,
            confidence: None,
        };
        for segment in result.segments() {
            self.segments.push(timed(
                segment.text,
                segment.start_seconds,
                segment.end_seconds,
            ));
        }
        for word in result.words {
            self.words.push(Timed {
                confidence: word.confidence,
                ..timed(word.text, word.start_seconds, word.end_seconds)
            });
        }
    }

    pub fn into_json(self) -> Value {
        json!({"event": "result", "segments": self.segments, "words": self.words})
    }
}
