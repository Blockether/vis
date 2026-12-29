//! Local model facts and work. No native handle or model path crosses this port.

use crate::{ApiError, services::ApiFuture};
use futures_core::Stream;
use serde_json::Value;
use std::{collections::BTreeMap, pin::Pin};
pub use vis_contract::decisions::Precision;
use vis_contract::{
    decisions::{
        DecisionAnswer, DecisionModelResidency, DecisionResult, DecisionRouting, DecisionUsage,
    },
    gateway::LoadedModels,
    generation::{Generation, GenerationModels},
    voice::{
        SpeechDirection, SpeechJob, SpeechModelState, SpeechModelStatus, SpeechVoice, VoiceEdit,
        VoiceLimits, VoiceLiveCapabilities, VoiceLiveEngines, VoiceLiveProfile,
        VoiceLiveRecognizer, VoiceLiveSpeech,
    },
};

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
    pub direction: SpeechDirection,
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

/// The session that someone speaks to. Speech in it is usually in one language.
#[derive(Clone, Debug)]
pub struct SpeechSession {
    pub id: String,
    pub title: Option<String>,
}

#[derive(Clone, Debug)]
pub enum SpeechBatch {
    Transcribe {
        engine: String,
        wav: Vec<u8>,
        preserve_audio: bool,
        /// Local language context. Never sent to a provider.
        session: Option<SpeechSession>,
    },
    Synthesize(SpeechWork),
}

pub type JobUpdates = Pin<Box<dyn Stream<Item = SpeechJob> + Send>>;

#[derive(Clone, Debug, Default)]
pub struct Residency {
    pub installed: bool,
    pub state: DecisionModelResidency,
}

#[derive(Clone, Debug)]
pub struct DecisionQuestion {
    pub id: String,
    pub kind: QuestionKind,
    pub instructions: Value,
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
    pub images: Vec<Vec<u8>>,
    pub files: Vec<Vec<u8>>,
    pub questions: Vec<DecisionQuestion>,
}

#[derive(Clone, Debug)]
pub struct LocalGeneration {
    pub model: String,
    pub prompt: String,
    pub max_tokens: i32,
    pub temperature: f32,
    pub media: Vec<Vec<u8>>,
    pub audio: bool,
}

#[derive(Clone, Debug)]
pub struct LocalDecision {
    pub input: DecisionInput,
    pub model_ref: String,
    pub model_id: String,
    pub revision: Option<String>,
    pub precision: Precision,
}

impl LocalDecision {
    /// The answer to this request, with the model that gave it.
    pub fn answer(
        &self,
        answers: BTreeMap<String, DecisionResult>,
        input_tokens: u64,
    ) -> DecisionAnswer {
        DecisionAnswer {
            model: self.model_id.clone(),
            routing: DecisionRouting {
                model: self.input.model.clone(),
                model_ref: self.model_ref.clone(),
                revision: self.revision.clone(),
                precision: self.precision,
            },
            answers,
            usage: DecisionUsage {
                input_tokens,
                output_tokens: 0,
            },
        }
    }
}

/// Decision refusers do not include request text or model paths in public errors.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum DecisionRefusal {
    InvalidRequest,
    UnknownModel,
    UnknownArtifact,
    ModelNotInstalled,
    ProjectorNotInstalled,
    LicenseRequired,
    InvalidBundle,
    CapacityExceeded,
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
            UnknownModel => (404, "unknown-model", "Select a registered decision model."),
            UnknownArtifact => (
                409,
                "unknown-artifact",
                "Select an available precision for the decision model.",
            ),
            LicenseRequired => (
                409,
                "license-required",
                "Read and accept the LFM Open License before downloading this model.",
            ),
            ModelNotInstalled => (409, "model-not-installed", "Install the decision model."),
            ProjectorNotInstalled => (
                409,
                "model-not-installed",
                "D3 images require the projector. Run `vis decisions models download --model d3-edge --projector`.",
            ),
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
            Unavailable(diagnostic) => {
                return Self::new(503, "error", diagnostic)
                    .detail(|error| error.reason = Some("unavailable".into()));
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
                    .detail(|error| error.input_tokens = Some(input_tokens))
                    .detail(|error| error.max_input_tokens = Some(max_input_tokens));
            }
        };
        Self::new(status, "error", message)
            .public(message)
            .detail(|error| error.reason = Some(reason.into()))
    }
}

pub type DecisionFuture<'a, T> = super::BoxFuture<'a, Result<T, DecisionRefusal>>;

#[derive(Clone, Debug, Default)]
pub struct LiveReadiness {
    /// Local recognition: GigaAM with FireRedVAD.
    pub asr: bool,
    pub tts: Option<&'static str>,
    /// FireRedVAD alone. A provider recognizer still needs it to cut utterances.
    pub detector: bool,
    /// Provider engine ids a session can name.
    pub asr_providers: Vec<String>,
    pub tts_providers: Vec<String>,
}

impl LiveReadiness {
    /// Return the shared wire limits for live voice.
    #[expect(
        clippy::expect_used,
        reason = "the contract JSON is embedded at build time"
    )]
    pub fn limits() -> VoiceLimits {
        serde_json::from_str(crate::contract_data::VOICE_LIMITS)
            .expect("voice limits from contract")
    }

    /// Use the same capabilities in the capability reply, admission and media stream.
    pub fn capabilities(&self) -> VoiceLiveCapabilities {
        let limits = Self::limits();
        let sample_rate = limits.sample_rate;
        let available = self.asr || (self.detector && !self.asr_providers.is_empty());
        // Without a speech engine the answers stay text, so only recognition is required.
        let reason = (!available)
            .then(|| "Install GigaAM with FireRedVAD for live speech recognition.".to_owned());
        VoiceLiveCapabilities {
            enabled: true,
            available,
            reason: reason.clone(),
            limits,
            engines: VoiceLiveEngines {
                available,
                reason,
                asr: VoiceLiveRecognizer {
                    available,
                    engine: "gigaam-local".into(),
                    sample_rate,
                    max_samples: sample_rate * limits.max_utterance_ms / 1000,
                    providers: self.asr_providers.clone(),
                    languages: ASR_LANGUAGES.map(str::to_owned).into(),
                    concurrency: 1,
                    abort_bound_ms: None,
                },
                tts: VoiceLiveSpeech {
                    available: self.tts.is_some() || !self.tts_providers.is_empty(),
                    engine: self.tts.unwrap_or("pokka-local").into(),
                    sample_rate,
                    providers: self.tts_providers.clone(),
                    max_characters: 600,
                    concurrency: 1,
                    abort_bound_ms: None,
                },
            },
            profile: VoiceLiveProfile {
                language: "en".into(),
                privacy: "local_speech".into(),
                concurrency: 1,
                clients: LIVE_CLIENTS.map(str::to_owned).into(),
                mobile_qualified: false,
                playback_precision: "rendered_minus_latency".into(),
            },
        }
    }
}

impl LiveReadiness {
    /// Whether a session with these engines can run. A local or absent recognizer
    /// needs the local model; a provider engine must be one this gateway offers.
    /// Without a local speech model the session runs and answers in text.
    pub fn admits(&self, asr_engine: Option<&str>, tts_engine: Option<&str>) -> bool {
        let asr = asr_engine
            .filter(|e| remote_engine(e))
            .map_or(self.asr, |engine| {
                self.detector && self.asr_providers.iter().any(|e| e == engine)
            });
        asr && (self.speaks(tts_engine) || !tts_engine.is_some_and(remote_engine))
    }

    /// Whether a session with this speech engine can speak its answers.
    pub fn speaks(&self, tts_engine: Option<&str>) -> bool {
        tts_engine
            .filter(|e| remote_engine(e))
            .map_or(self.tts.is_some(), |engine| {
                self.tts_providers.iter().any(|e| e == engine)
            })
    }
}

/// The clients that live voice was tested with.
const LIVE_CLIENTS: [&str; 4] = [
    "companion_desktop",
    "companion_ios_test",
    "companion_android_test",
    "tui_headset",
];

/// Languages the recognizer can be told to expect.
pub const ASR_LANGUAGES: [&str; 21] = [
    "az", "ba", "be", "de", "en", "es", "fr", "hy", "it", "ka", "kk", "ky", "nl", "pl", "pt", "ro",
    "ru", "tg", "tk", "tt", "uz",
];

/// The language of a voice session, as its client names it.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub enum SpeechLanguage {
    /// Not named. The local recognizer starts from the languages that people speak to this Vis.
    #[default]
    Learned,
    /// The recognizer does not know the named language, so it detects one.
    Detected,
    /// One of [`ASR_LANGUAGES`].
    Named(String),
}

impl SpeechLanguage {
    pub fn code(&self) -> Option<&str> {
        match self {
            Self::Named(code) => Some(code),
            Self::Learned | Self::Detected => None,
        }
    }
}

/// These facts cross the port when the live coordinator sends audio to a worker.
#[derive(Clone, Debug)]
pub enum LiveWork {
    /// `engine` names a provider recognizer; the utterance then goes to it whole at `FinishAsr`.
    OpenAsr {
        session: SpeechSession,
        language: SpeechLanguage,
        engine: Option<String>,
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
    Partial {
        text: String,
        revision: u32,
    },
    Final {
        text: String,
    },
    Pcm {
        pcm: Vec<i16>,
    },
    Done,
    Aborted,
    /// The utterance could not be transcribed. The session goes on.
    Unheard,
}

pub type LiveUpdates = Pin<Box<dyn Stream<Item = Result<LiveUpdate, ApiError>> + Send>>;

/// Speech engines of the configured model providers. An engine id is
/// `<provider>/<model>`; local engine ids have no slash. Each call signs its
/// own request, so no credential crosses this port.
pub trait RemoteSpeech: Send + Sync {
    /// Engines of signed-in providers. Must not touch the network.
    fn engines(&self, direction: SpeechDirection) -> Vec<SpeechEngine>;
    /// The text of one WAV recording. `language` is a BCP 47 hint.
    fn transcribe(
        &self,
        engine: String,
        wav: Vec<u8>,
        language: Option<String>,
    ) -> ApiFuture<'_, String>;
    /// WAV audio of `work.text`.
    fn synthesize(&self, work: SpeechWork) -> ApiFuture<'_, Audio>;
}

/// Whether `engine` names a provider engine rather than a local one.
pub fn remote_engine(engine: &str) -> bool {
    engine.contains('/')
}

/// Reads must not load a model or start a download. Preparation starts only on
/// request. Work owns its inputs.
pub trait Inference: Send + Sync {
    fn generate(&self, _input: LocalGeneration) -> ApiFuture<'_, Generation> {
        unavailable()
    }

    fn generation_models(&self) -> ApiFuture<'_, GenerationModels> {
        unavailable()
    }

    fn speech_catalog(&self, _direction: SpeechDirection) -> ApiFuture<'_, SpeechCatalog> {
        Box::pin(async { Ok(SpeechCatalog::default()) })
    }

    fn speech_readiness(&self, _model: SpeechModel) -> ApiFuture<'_, SpeechModelState> {
        Box::pin(async { Ok(SpeechModelState::new(SpeechModelStatus::Ready)) })
    }

    fn prepare(&self, model: SpeechModel) -> ApiFuture<'_, SpeechModelState> {
        self.speech_readiness(model)
    }

    /// The loaded speech models for `/healthz`. `None` keeps the fixed answer.
    fn speech_models(&self) -> Option<LoadedModels> {
        None
    }

    fn submit(&self, _work: SpeechBatch) -> ApiFuture<'_, SpeechJob> {
        unavailable()
    }
    fn synthesize(&self, _work: SpeechWork) -> ApiFuture<'_, Audio> {
        unavailable()
    }

    // Job ids share a store across both directions. Keep direction on the row.
    fn speech_job(&self, _id: String) -> ApiFuture<'_, Option<SpeechJob>> {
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

    fn voices(&self, _engine: String) -> ApiFuture<'_, Vec<SpeechVoice>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn import_voice(&self, _engine: String, _clip: VoiceClip) -> ApiFuture<'_, SpeechVoice> {
        unavailable()
    }
    fn update_voice(
        &self,
        _engine: String,
        _id: String,
        _changes: VoiceEdit,
    ) -> ApiFuture<'_, Option<SpeechVoice>> {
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
    fn dictation(
        &self,
        _id: String,
        _offset: usize,
        _pcm: Vec<i16>,
        _session: SpeechSession,
    ) -> ApiFuture<'_, String> {
        unavailable()
    }
    fn live(&self, _id: String, _work: LiveWork) -> ApiFuture<'_, LiveUpdates> {
        unavailable()
    }

    /// Install a pinned model if needed and make it ready for inference.
    fn load_decision(&self, _model: String, _accept_license: bool) -> DecisionFuture<'_, ()> {
        Box::pin(async {
            Err(DecisionRefusal::Unavailable(
                "Decision model runtime is not available".into(),
            ))
        })
    }
    /// Whether this gateway has the optional D3 Edge image weights.
    fn d3_projector_installed(&self) -> bool {
        false
    }
    fn decision_residency(
        &self,
        _model: String,
        _precision: Precision,
    ) -> ApiFuture<'_, Residency> {
        Box::pin(async { Ok(Residency::default()) })
    }
    /// Return the contract decision answer or a typed decision refusal.
    fn decide(&self, _request: LocalDecision) -> DecisionFuture<'_, DecisionAnswer> {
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
