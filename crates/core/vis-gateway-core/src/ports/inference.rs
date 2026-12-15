//! Local model facts and work. No native handle or model path crosses this port.

use crate::{
    ApiError,
    contract_data::DECISION_UPLOAD_MAX,
    http::{BodyChunks, next_chunk},
    services::ApiFuture,
};
use futures_core::Stream;
use serde_json::{Value, json};
use std::pin::Pin;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Direction {
    Transcribe,
    Synthesize,
}

#[derive(Clone, Debug)]
pub struct SpeechEngine {
    pub id: String,
    pub label: String,
    pub voice_import: bool,
}

#[derive(Clone, Debug, Default)]
pub struct SpeechCatalog {
    pub engines: Vec<SpeechEngine>,
    pub selected: Option<String>,
}

#[derive(Clone, Debug)]
pub struct SpeechModel {
    pub direction: Direction,
    pub engine: String,
    pub voice: Option<String>,
    pub license_accepted: bool,
}

#[derive(Clone, Debug)]
pub struct SpeechWork {
    pub engine: String,
    pub voice: Option<String>,
    pub text: String,
    pub seed: Option<u32>,
    /// BCP 47 tag of the text, lowercase; `None` lets the engine choose.
    pub language: Option<String>,
}

#[derive(Clone, Debug)]
pub struct Audio {
    pub bytes: Vec<u8>,
    pub media_type: Option<String>,
}

#[derive(Clone, Debug)]
pub struct VoiceClip {
    pub bytes: Vec<u8>,
    pub name: Option<String>,
    pub language: Option<String>,
    pub text: Option<String>,
}

#[derive(Clone, Debug)]
pub enum SpeechBatch {
    Transcribe {
        engine: String,
        wav: Vec<u8>,
        preserve_audio: bool,
    },
    Synthesize(SpeechWork),
}

pub type JobUpdates = Pin<Box<dyn Stream<Item = Value>>>;

#[derive(Clone, Debug, Default)]
pub struct Residency {
    pub installed: bool,
    pub state: ResidencyState,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum ResidencyState {
    #[default]
    Cold,
    Loading,
    Ready,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Precision {
    Fp32,
    Int8,
}

#[derive(Clone, Debug)]
pub struct DecisionQuestion {
    pub id: String,
    pub kind: QuestionKind,
    pub instructions: String,
    pub raw_instructions: Value,
    pub criteria: Value,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum QuestionKind {
    Choice,
    Score,
    Noul,
}

#[derive(Clone, Debug)]
pub struct DecisionInput {
    pub model: String,
    pub state: Value,
    pub state_text: String,
    pub questions: Vec<DecisionQuestion>,
}

#[derive(Clone, Debug)]
pub struct LocalDecision {
    pub input: DecisionInput,
    pub model_ref: String,
    pub model_id: String,
    pub revision: Option<String>,
    pub precision: Precision,
}

#[derive(Clone, Debug)]
pub struct ImportedDecision {
    pub model_ref: String,
    pub model_id: String,
    pub revision: String,
}

/// Decision refusers do not include request text or model paths in public errors.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum DecisionRefusal {
    InvalidRequest,
    ModelRequired,
    UnknownModel,
    UnknownArtifact,
    ModelNotInstalled,
    ProviderUnavailable,
    InvalidArchive,
    ArchiveChecksum,
    UnsafePath,
    InvalidAlias,
    AliasConflict,
    InvalidRegistry,
    InvalidBundle,
    CapacityExceeded,
    TrainingUnavailable,
    Unavailable(String),
    InputTooLong {
        input_tokens: u64,
        max_input_tokens: u64,
    },
}

impl From<DecisionRefusal> for ApiError {
    fn from(error: DecisionRefusal) -> Self {
        use DecisionRefusal::*;
        let (status, reason, message) = match error {
            InvalidRequest => (
                400,
                "invalid-request",
                "Check the decision request fields and limits.",
            ),
            ModelRequired => (400, "model-required", "Specify a decision model."),
            UnknownModel => (404, "unknown-model", "Select a registered decision model."),
            UnknownArtifact => (
                409,
                "unknown-artifact",
                "Select an available precision for the decision model.",
            ),
            ModelNotInstalled => (
                409,
                "model-not-installed",
                "Install the decision model or select another model.",
            ),
            ProviderUnavailable => (
                409,
                "provider-unavailable",
                "OpenAI decision models need an OpenAI API key.",
            ),
            InvalidArchive => (
                400,
                "invalid-archive",
                "Check the decision archive format and contents.",
            ),
            ArchiveChecksum => (
                400,
                "archive-checksum",
                "The decision archive checksum does not match.",
            ),
            UnsafePath => (
                400,
                "unsafe-path",
                "Use relative paths inside the decision archive.",
            ),
            InvalidAlias => (400, "invalid-alias", "Use a valid decision model alias."),
            AliasConflict => (
                409,
                "alias-conflict",
                "Read the current decision alias before changing it.",
            ),
            InvalidRegistry => {
                return Self::new(409, "error", "Decision alias registry is invalid")
                    .extra("reason", "invalid-registry");
            }
            InvalidBundle => (
                422,
                "invalid-bundle",
                "Check that the bundle supports the decision model.",
            ),
            CapacityExceeded => (
                503,
                "capacity-exceeded",
                "Decision capacity is exhausted. Try again later.",
            ),
            TrainingUnavailable => (
                503,
                "training-unavailable",
                "Decision training is unavailable on this gateway.",
            ),
            Unavailable(diagnostic) => {
                return Self::new(503, "error", diagnostic).extra("reason", "unavailable");
            }
            InputTooLong {
                input_tokens,
                max_input_tokens,
            } => {
                let message = format!(
                    "Decision input has {input_tokens} tokens. The limit for one question is {max_input_tokens}. Shorten the state, question instructions or criteria. Vis does not truncate the input."
                );
                return Self::new(400, "input-too-long", &message)
                    .public(message)
                    .extra("input_tokens", input_tokens)
                    .extra("max_input_tokens", max_input_tokens);
            }
        };
        Self::new(status, "error", message)
            .public(message)
            .extra("reason", reason)
    }
}

pub type DecisionFuture<'a, T> = super::LocalBoxFuture<'a, Result<T, DecisionRefusal>>;

/// The port stages a ZIP by reading chunks until verified EOF. Read all chunks
/// successfully before archive inspection, runtime validation or publication.
pub struct DecisionUpload {
    chunks: BodyChunks,
    declared: Option<u64>,
    sha: String,
    digest: Option<vis_codec::etag::Sha256Hex>,
    count: u64,
    verified: std::rc::Rc<std::cell::Cell<bool>>,
}

impl std::fmt::Debug for DecisionUpload {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("DecisionUpload")
            .field("count", &self.count)
            .finish_non_exhaustive()
    }
}

impl DecisionUpload {
    pub(crate) fn new(
        chunks: BodyChunks,
        declared: Option<u64>,
        sha: String,
    ) -> (Self, std::rc::Rc<std::cell::Cell<bool>>) {
        let verified = std::rc::Rc::new(std::cell::Cell::new(false));
        (
            Self {
                chunks,
                declared,
                sha,
                digest: Some(Default::default()),
                count: 0,
                verified: verified.clone(),
            },
            verified,
        )
    }

    pub fn sha256(&self) -> &str {
        &self.sha
    }

    pub async fn read(&mut self) -> Result<Option<Vec<u8>>, ApiError> {
        let Some(mut digest) = self.digest.take() else {
            return if self.verified.get() {
                Ok(None)
            } else {
                Err(DecisionRefusal::InvalidArchive.into())
            };
        };
        if let Some(chunk) = next_chunk(&mut self.chunks).await {
            let chunk = chunk?;
            self.count = self.count.saturating_add(chunk.len() as u64);
            if self.count > DECISION_UPLOAD_MAX {
                let msg = "Decision archive exceeds the upload limit";
                return Err(ApiError::new(413, "upload-too-large", msg).public(msg));
            }
            digest.update(&chunk);
            self.digest = Some(digest);
            return Ok(Some(chunk));
        }
        if self.count == 0 || self.declared.is_some_and(|length| length != self.count) {
            return Err(DecisionRefusal::InvalidArchive.into());
        }
        if digest.finish() != self.sha {
            return Err(DecisionRefusal::ArchiveChecksum.into());
        }
        self.verified.set(true);
        Ok(None)
    }
}

#[derive(Clone, Debug, Default)]
pub struct LiveReadiness {
    pub asr: bool,
    pub tts: Option<&'static str>,
}

impl LiveReadiness {
    /// Return the shared wire limits for live voice.
    #[expect(
        clippy::expect_used,
        reason = "the contract JSON is embedded at build time"
    )]
    pub fn limits() -> Value {
        serde_json::from_str(crate::contract_data::VOICE_LIMITS)
            .expect("voice limits from contract")
    }

    /// Use the same capabilities in the capability reply, admission and media stream.
    pub fn capabilities(&self) -> Value {
        let Self { asr, tts } = *self;
        let limits: Value = Self::limits();
        let rate = limits["sample_rate"].as_u64().unwrap_or_default();
        let max_samples = rate * limits["max_utterance_ms"].as_u64().unwrap_or_default() / 1000;
        let available = asr && tts.is_some();
        let reason = match (asr, tts) {
            (true, Some(_)) => None,
            (false, Some(_)) => Some("Install GigaAM with FireRedVAD for live speech recognition."),
            (true, None) => Some("Install Supertonic or ZONOS3-Mini for live speech output."),
            (false, None) => {
                Some("Install GigaAM with FireRedVAD and either Supertonic or ZONOS3-Mini.")
            }
        };
        let mut engines = json!({"available": available,
            "asr": {"available": asr, "engine": "gigaam-local", "sample_rate": rate,
                "max_samples": max_samples, "concurrency": 1,
                "languages": ASR_LANGUAGES, "abort_bound_ms": null},
            "tts": {"available": tts.is_some(), "engine": tts.unwrap_or("supertonic-local"), "sample_rate": rate,
                "max_characters": 600, "concurrency": 1, "abort_bound_ms": null}});
        if let Some(reason) = reason {
            engines["reason"] = json!(reason);
        }
        json!({"enabled": true, "available": available, "reason": reason,
            "limits": limits, "engines": engines,
            "profile": {"language": "en", "privacy": "local_speech", "concurrency": 1,
                "clients": ["companion_desktop", "companion_ios_test", "companion_android_test", "tui_headset"],
                "mobile_qualified": false, "playback_precision": "rendered_minus_latency"}})
    }
}

/// Languages the live recognizer can be told to expect. Any other start language decodes with detection.
pub const ASR_LANGUAGES: [&str; 21] = [
    "az", "ba", "be", "de", "en", "es", "fr", "hy", "it", "ka", "kk", "ky", "nl", "pl", "pt", "ro",
    "ru", "tg", "tk", "tt", "uz",
];

/// These facts cross the port when the live coordinator sends audio to a worker.
#[derive(Clone, Debug)]
pub enum LiveWork {
    /// `language` is one of `ASR_LANGUAGES`; `None` detects it.
    OpenAsr {
        language: Option<String>,
    },
    FeedAsr {
        offset: u32,
        pcm: Vec<i16>,
    },
    FinishAsr,
    Synthesize {
        text: String,
        voice: Option<String>,
    },
    Abort,
}

#[derive(Clone, Debug)]
pub enum LiveUpdate {
    Opened,
    Partial { text: String, revision: u32 },
    Final { text: String },
    Pcm { pcm: Vec<i16> },
    Done,
    Aborted,
}

pub type LiveUpdates = Pin<Box<dyn Stream<Item = Result<LiveUpdate, ApiError>>>>;

/// Reads must not load a model or start a download. Preparation starts only on
/// request. Work owns its inputs and returns local futures and streams.
pub trait Inference {
    fn speech_catalog(&self, _direction: Direction) -> ApiFuture<'_, SpeechCatalog> {
        Box::pin(async { Ok(SpeechCatalog::default()) })
    }

    fn speech_readiness(&self, _model: SpeechModel) -> ApiFuture<'_, Value> {
        Box::pin(async { Ok(serde_json::json!({"status": "ready"})) })
    }

    fn prepare(&self, model: SpeechModel) -> ApiFuture<'_, Value> {
        self.speech_readiness(model)
    }

    /// The loaded speech models for `/healthz`. `None` keeps the fixed answer.
    fn speech_models(&self) -> Option<Value> {
        None
    }

    fn submit(&self, _work: SpeechBatch) -> ApiFuture<'_, Value> {
        unavailable()
    }
    fn synthesize(&self, _work: SpeechWork) -> ApiFuture<'_, Audio> {
        unavailable()
    }

    // Job ids share a store across both directions. Keep direction on the row.
    fn speech_job(&self, _id: String) -> ApiFuture<'_, Option<Value>> {
        none()
    }
    fn forget_speech_job(&self, _id: String) -> ApiFuture<'_, ()> {
        Box::pin(async { Ok(()) })
    }
    fn job_audio(&self, _id: String) -> ApiFuture<'_, Option<Audio>> {
        none()
    }
    // The stream starts with the latest state and ends after the terminal row.
    fn job_updates(&self, _id: String) -> ApiFuture<'_, JobUpdates> {
        unavailable()
    }

    fn voices(&self, _engine: String) -> ApiFuture<'_, Vec<Value>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn import_voice(&self, _engine: String, _clip: VoiceClip) -> ApiFuture<'_, Value> {
        unavailable()
    }
    fn update_voice(
        &self,
        _engine: String,
        _id: String,
        _changes: Value,
    ) -> ApiFuture<'_, Option<Value>> {
        none()
    }
    fn forget_voice(&self, _engine: String, _id: String) -> ApiFuture<'_, bool> {
        Box::pin(async { Ok(false) })
    }
    fn voice_sample(&self, _engine: String, _id: String) -> ApiFuture<'_, Option<Audio>> {
        none()
    }

    fn live_readiness(&self) -> ApiFuture<'_, LiveReadiness> {
        Box::pin(async { Ok(LiveReadiness::default()) })
    }
    fn live(&self, _id: String, _work: LiveWork) -> ApiFuture<'_, LiveUpdates> {
        unavailable()
    }

    fn decision_residency(
        &self,
        _model: String,
        _precision: Precision,
    ) -> ApiFuture<'_, Residency> {
        Box::pin(async { Ok(Residency::default()) })
    }
    /// Return the contract decision answer or a typed decision refusal.
    fn decide(&self, _request: LocalDecision) -> DecisionFuture<'_, Value> {
        Box::pin(async {
            Err(DecisionRefusal::Unavailable(
                "Decision model runtime is not available".into(),
            ))
        })
    }
}

fn none<T>() -> ApiFuture<'static, Option<T>> {
    Box::pin(async { Ok(None) })
}

fn unavailable<T>() -> ApiFuture<'static, T> {
    Box::pin(async {
        Err(ApiError::new(
            503,
            "engine-unavailable",
            "The model engine is not available",
        ))
    })
}
