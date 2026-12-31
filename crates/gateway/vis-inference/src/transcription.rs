//! Options and responses shared by vis-transcribe and the mobile ABI.
pub use crate::asr::Recording;
use crate::{AsrResult, Transcriber};
use crate::{
    asr,
    assets::{self, Assets},
    vad,
};
use std::path::Path;
pub use vis_contract::transcription::{ErrorCode, Event, EventResult, Failure};
use vis_contract::transcription::{Language, Mode, Segment, Word};

/// One reply as JSON on one line.
pub fn line(reply: Result<Event, Failure>) -> String {
    // Text keys and finite numbers always have a JSON form.
    vis_codec::json::to_string(&reply.unwrap_or_else(Event::Error)).unwrap_or_default()
}

pub fn error(code: ErrorCode, message: impl Into<String>) -> Failure {
    Failure::new(code, message.into())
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
                ErrorCode::ModelsMissing,
                format!("Missing or incomplete model: {id}"),
            ));
        }
        let root = store.dir(asset);
        for file in asset.files() {
            let path = root.join(&file.path);
            if !assets::pinned(&path, file)
                .map_err(|_| error(ErrorCode::ModelLoadFailed, "Cannot read model files"))?
            {
                return Err(error(
                    ErrorCode::ModelCorrupt,
                    format!("SHA-256 mismatch: {id}"),
                ));
            }
        }
    }
    Ok(())
}

pub fn language(code: &str) -> Result<Option<&str>, Failure> {
    if code == "auto" {
        return Ok(None);
    }
    Language::from_wire(code)
        .map(|language| Some(language.wire()))
        .ok_or_else(|| {
            let codes: Vec<_> = Language::ALL
                .iter()
                .map(|language| language.wire())
                .collect();
            error(
                ErrorCode::UnsupportedLanguage,
                format!(
                    "Use auto or one of these language codes: {}",
                    codes.join(", ")
                ),
            )
        })
}

pub fn mode(value: &str) -> Result<Mode, Failure> {
    Mode::from_wire(value).ok_or_else(|| error(ErrorCode::UnsupportedMode, "Use verbatim or clean"))
}

/// Each input keeps its own clock. Only the caller knows the recording start offsets.
#[derive(Debug, Default)]
pub struct Transcript {
    segments: Vec<Segment>,
    words: Vec<Word>,
}

fn ms(seconds: f64) -> u64 {
    // Half a millisecond more, because the whole part is taken.
    std::time::Duration::try_from_secs_f64(seconds + 0.0005)
        .ok()
        .and_then(|time| u64::try_from(time.as_millis()).ok())
        .unwrap_or(0)
}

/// The number with the digits of `value`. `f64::from` adds digits that the recognizer never gave.
fn digits(value: f32) -> Option<f64> {
    value.to_string().parse().ok()
}

impl Transcript {
    pub fn append(&mut self, input_index: u64, result: AsrResult) {
        for segment in result.segments() {
            self.segments.push(Segment {
                input_index,
                start_ms: ms(segment.start_seconds),
                end_ms: ms(segment.end_seconds),
                text: segment.text,
            });
        }
        for word in result.words {
            self.words.push(Word {
                input_index,
                start_ms: ms(word.start_seconds),
                end_ms: ms(word.end_seconds),
                text: word.text,
                confidence: word.confidence.and_then(digits),
            });
        }
    }

    /// The result, with the whole `text` for a caller that wants it.
    pub fn into_event(self, text: Option<String>) -> Event {
        Event::Result(EventResult {
            segments: self.segments,
            words: self.words,
            text,
        })
    }
}
