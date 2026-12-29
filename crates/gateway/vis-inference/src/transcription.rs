//! Options and responses shared by vis-transcribe and the mobile ABI.
pub use crate::asr::Recording;
use crate::{AsrResult, Transcriber, TranscriptMode};
use crate::{
    asr,
    assets::{self, Assets},
    vad,
};
use serde::Serialize;
use std::{fmt, path::Path};
use vis_gateway_core::ports::ASR_LANGUAGES;

/// One JSON line of vis-transcribe, or one reply of the mobile ABI.
#[derive(Debug, Serialize)]
#[serde(tag = "event", rename_all = "kebab-case")]
pub enum Event {
    /// The model is open.
    Ready,
    Status {
        asr_model_installed: bool,
        vad_model_installed: bool,
    },
    InstallProgress {
        model: String,
        stage: String,
        /// The finished part, from 0 to 1.
        progress: f64,
    },
    Progress {
        input_index: usize,
        /// The finished part of all inputs, from 0 to 1.
        progress: f64,
    },
    Result {
        segments: Vec<Timed>,
        words: Vec<Timed>,
        /// The whole text. Only the mobile ABI sends it.
        #[serde(skip_serializing_if = "Option::is_none")]
        text: Option<String>,
    },
}

/// Why there is no result.
#[derive(Debug, Serialize)]
#[serde(tag = "event", rename = "error")]
pub struct Failure {
    pub code: Code,
    #[serde(rename = "error")]
    pub message: String,
    /// The input that failed.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub input_index: Option<usize>,
}

/// The cause of a failure, for the program that reads the reply.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Code {
    Busy,
    Cancelled,
    InstallFailed,
    Internal,
    InvalidArguments,
    InvalidPcm,
    InvalidWav,
    ModelCorrupt,
    ModelLoadFailed,
    ModelsMissing,
    TranscriptionFailed,
    UnsupportedConfidenceMethod,
    UnsupportedLanguage,
    UnsupportedMode,
}

/// The JSON of `value` on one line.
fn line(value: &impl Serialize, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(&vis_codec::json::to_string(value).map_err(|_| fmt::Error)?)
}

impl fmt::Display for Event {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        line(self, f)
    }
}

impl fmt::Display for Failure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        line(self, f)
    }
}

pub fn error(code: Code, message: impl Into<String>) -> Failure {
    Failure {
        code,
        message: message.into(),
        input_index: None,
    }
}

pub fn status(dir: &Path) -> Event {
    let models = Transcriber::status(dir);
    Event::Status {
        asr_model_installed: models.asr,
        vad_model_installed: models.vad,
    }
}

/// Check the pinned files on disk without installing anything or opening a model.
pub fn verify(dir: &Path) -> Result<(), Failure> {
    let store = Assets::at(dir.to_owned());
    for id in [vad::ASSET, asr::ASSET] {
        let asset = store.entry(id);
        if !assets::inventory_present(asset, &store.dir(asset)) {
            return Err(error(
                Code::ModelsMissing,
                format!("Missing or incomplete model: {id}"),
            ));
        }
        let root = store.dir(asset);
        for file in asset.files() {
            let path = root.join(&file.path);
            if !assets::pinned(&path, file)
                .map_err(|_| error(Code::ModelLoadFailed, "Cannot read model files"))?
            {
                return Err(error(Code::ModelCorrupt, format!("SHA-256 mismatch: {id}")));
            }
        }
    }
    Ok(())
}

pub fn language(code: &str) -> Result<Option<&str>, Failure> {
    match code {
        "auto" => Ok(None),
        code if ASR_LANGUAGES.contains(&code) => Ok(Some(code)),
        _ => Err(error(
            Code::UnsupportedLanguage,
            format!(
                "Use auto or one of these language codes: {}",
                ASR_LANGUAGES.join(", ")
            ),
        )),
    }
}

pub fn mode(value: &str) -> Result<TranscriptMode, Failure> {
    match value {
        "verbatim" => Ok(TranscriptMode::Verbatim),
        "clean" => Ok(TranscriptMode::Clean),
        _ => Err(error(Code::UnsupportedMode, "Use verbatim or clean")),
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
pub struct Timed {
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

    /// The result, with the whole `text` for a caller that wants it.
    pub fn into_event(self, text: Option<String>) -> Event {
        Event::Result {
            segments: self.segments,
            words: self.words,
            text,
        }
    }
}
