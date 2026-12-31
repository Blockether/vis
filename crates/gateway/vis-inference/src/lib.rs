//! Model state and workers. `vis-inference-c` owns the native bindings.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

pub use vis_inference_c::BertClassifier;

mod asr;
mod assets;
mod catalog;
mod decision;
pub use decision::{install as install_decision, install_d3_projector};
pub use injection::install as install_injection;

/// The built-in pin for an already installed classifier. Does not access the network.
pub fn injection_pin() -> &'static str {
    &catalog::injection().sha256
}
mod dictation;
pub use dictation::Dictation;
mod edge;
mod edge_prompt;
mod fillers;
mod generation;
mod injection;
mod jobs;
mod lexicon;
mod liquid;
mod liquid_prompt;
mod live;
mod live_language;
mod live_text;
mod llama;
mod pokka;
pub use live_language::{LanguageCount, SpokenLanguageStore, SpokenLanguages};
mod pressure;
mod question;
mod readings;
mod resident;
pub use resident::{Limits as SpeechLimits, ModelIdle};
mod regions;
mod speech;
mod speech_cores;
pub use speech::Transcribed;
mod transcriber;
use transcriber::Writing;
mod transcript;
pub mod transcription;
mod tts;
mod vad;
pub use transcriber::{SpeechDetector, Transcriber, TranscriptionStatus};
pub use transcript::{AsrResult, ConfidenceMethod, TimedWord, TranscriptMode, TranscriptSegment};

use catalog::Asset;
use jobs::Jobs;
use std::{
    io,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, OnceLock},
    time::Instant,
};
use vis_contract::{
    decisions::DecisionAnswer,
    env::Var,
    generation::{Generation, GenerationModels},
    voice::{
        ModelTerms, SpeechDirection, SpeechJob, SpeechModelState, SpeechModelStatus, SpeechVoice,
    },
};
use vis_gateway_core::{
    ApiError,
    ports::{
        Audio, Inference, JobUpdates, LiveReadiness, LiveUpdate, LiveUpdates, LiveWork,
        RemoteSpeech, SpeechBatch, SpeechCatalog, SpeechEngine, SpeechLanguage, SpeechModel,
        SpeechSession, SpeechWork, remote_engine,
    },
    services::ApiFuture,
};

#[derive(Debug)]
pub struct NativeInference {
    work: Arc<speech::Worker>,
    decisions: Arc<decision::Store>,
    generation: Arc<generation::Store>,
    idle: Arc<Mutex<ModelIdle>>,
    jobs: Arc<Jobs>,
    remote: Remote,
}

/// Speech engines of the configured providers, bound once by the host.
#[derive(Default)]
struct Remote(
    OnceLock<Arc<dyn RemoteSpeech>>,
    vis_codec::lock::Lock<std::collections::BTreeMap<String, Utterance>>,
);

/// Live audio of one utterance for a provider recognizer, which takes whole recordings.
struct Utterance {
    engine: String,
    /// Only the local fallback uses it. The provider never learns what this Vis knows.
    session: SpeechSession,
    language: SpeechLanguage,
    pcm: Vec<i16>,
}

type Sender = tokio::sync::mpsc::Sender<Result<LiveUpdate, ApiError>>;
type Complete = tokio::sync::oneshot::Sender<()>;

/// Stream local speech in live frames. Runs on a blocking thread.
fn speak_local(worker: &speech::Worker, text: &str, tx: &Sender, complete: Complete) {
    let done = worker.tts_stream(text, &|| tx.is_closed(), &mut |samples| {
        live_frames(samples).all(|pcm| tx.blocking_send(Ok(LiveUpdate::Pcm { pcm })).is_ok())
    });
    complete.send(()).ok();
    tx.blocking_send(done.map(|()| LiveUpdate::Done).map_err(failure))
        .ok();
}

/// Send speech of a provider in live frames.
async fn send_spoken(rate: u32, samples: &[f32], tx: &Sender, complete: Complete) {
    let samples = asr::resample_borrowed(samples, rate, LIVE_RATE);
    for pcm in live_frames(&samples) {
        if tx.send(Ok(LiveUpdate::Pcm { pcm })).await.is_err() {
            break;
        }
    }
    complete.send(()).ok();
    tx.send(Ok(LiveUpdate::Done)).await.ok();
}

/// The IDs of the provider engines for one direction.
fn engine_ids(remote: &dyn RemoteSpeech, direction: SpeechDirection) -> Vec<String> {
    let engines = remote.engines(direction);
    engines.into_iter().map(|engine| engine.id).collect()
}

/// Live input is mono 24 kHz PCM16.
const LIVE_RATE: u32 = 24_000;
const LIVE_FRAME: usize = 480;
const MAX_LIVE_SAMPLES: usize = 720_000;

fn live_frames(samples: &[f32]) -> impl Iterator<Item = Vec<i16>> + '_ {
    samples.chunks(LIVE_FRAME).map(|frame| {
        frame
            .iter()
            .map(|n| (n.clamp(-1.0, 1.0) * 32767.0).round() as i16)
            .collect()
    })
}

impl std::fmt::Debug for Remote {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Remote").finish_non_exhaustive()
    }
}

/// A reading of a phrase that was made before its cut.
#[derive(Debug)]
pub struct Draft {
    samples: usize,
    live: Option<String>,
    /// What the session expected to hear. A draft in other languages is stale.
    expected: Option<live_language::Expected>,
    reading: AsrResult,
}

impl Draft {
    /// The final would read the same audio in the same way.
    fn fits(
        &self,
        samples: usize,
        live: Option<&str>,
        expected: Option<&live_language::Expected>,
    ) -> bool {
        self.samples == samples
            && self.live.as_deref() == live
            && self.expected.as_ref() == expected
    }
}

impl NativeInference {
    /// Uploads, dictation and voice sessions learn the spoken languages together.
    pub fn bind_spoken_languages(&self, store: impl SpokenLanguageStore + 'static) {
        self.work.asr.languages.bind(store);
    }

    /// The final of a phrase before its cut arrives. It changes nothing: `finish_dictation` uses it when
    /// the cut takes this audio and the speaker saw this text.
    pub async fn draft_dictation(
        &self,
        id: String,
        (lead, pcm): (Vec<i16>, Vec<i16>),
        session: SpeechSession,
    ) -> Result<Draft, ApiError> {
        let worker = self.work.clone();
        blocking(move || {
            let samples = pcm.len();
            let live = worker.asr.peek_preview(&id, samples);
            let expected = worker.asr.languages.expected(&session);
            let reading = worker.asr.read_final(
                (&wire_samples(lead), &wire_samples(pcm)),
                live.as_deref(),
                &session,
                &SpeechLanguage::Learned,
                Writing::to_vis(&worker.lexicon),
            )?;
            Ok(Draft {
                samples,
                live,
                expected,
                reading,
            })
        })
        .await
    }

    /// Finish a prefix of the microphone stream at its native 16 kHz rate. `next` is the phrase after it:
    /// `dictation` can read that phrase meanwhile. `lead` is the end of the phrase before it, or empty.
    pub async fn finish_dictation(
        &self,
        id: String,
        (lead, pcm): (Vec<i16>, Vec<i16>),
        session: SpeechSession,
        next: Option<String>,
        draft: Option<Draft>,
    ) -> Result<Transcribed, ApiError> {
        let worker = self.work.clone();
        blocking(move || {
            let live = worker.asr.take_preview(&id, pcm.len());
            if let Some(next) = next {
                worker.asr.open_preview(&next, &session)?;
            }
            if !pcm.iter().any(|v| v.unsigned_abs() > 3) {
                return Ok(Transcribed {
                    speech_spans: Some(Vec::new()),
                    ..Transcribed::default()
                });
            }
            let expected = worker.asr.languages.expected(&session);
            if let Some(draft) = draft
                && draft.fits(pcm.len(), live.as_deref(), expected.as_ref())
            {
                worker.asr.languages.learn(&session, &draft.reading);
                return Ok(draft.reading.into());
            }
            let language = SpeechLanguage::Learned;
            let reading = worker.asr.finish(
                (&wire_samples(lead), &wire_samples(pcm)),
                live.as_deref(),
                &session,
                &language,
                Writing::to_vis(&worker.lexicon),
            )?;
            Ok(reading.into())
        })
        .await
    }

    /// Offer provider speech engines beside the local ones. Bind once.
    pub fn bind_remote(&self, remote: Arc<dyn RemoteSpeech>) {
        let _ = self.remote.0.set(remote);
    }

    /// The provider port for `engine`, when it names a provider engine.
    fn remote_for(&self, engine: &str) -> Option<Result<&Arc<dyn RemoteSpeech>, ApiError>> {
        remote_engine(engine).then(|| {
            self.remote.0.get().ok_or_else(|| {
                let message = "Provider speech engines are not available";
                ApiError::new(501, "engine-unavailable", message).public(message)
            })
        })
    }

    /// The provider's transcript of one live utterance, or the local one when the provider fails.
    async fn transcribe_utterance(&self, utterance: Utterance) -> Result<String, ApiError> {
        let samples: Vec<f32> = utterance
            .pcm
            .iter()
            .map(|n| f32::from(*n) / 32768.0)
            .collect();
        let wav = speech::wav(LIVE_RATE, &samples).map_err(failure)?.bytes;
        let remote = match self.remote_for(&utterance.engine) {
            Some(remote) => remote?.clone(),
            None => return Err(failure("Select a provider speech engine")),
        };
        match remote
            .transcribe(
                utterance.engine,
                wav,
                utterance.language.code().map(str::to_owned),
            )
            .await
        {
            Ok(text) => Ok(text),
            Err(_) if self.work.live_readiness().asr => {
                let worker = self.work.clone();
                let Utterance {
                    session, language, ..
                } = utterance;
                let reading = blocking(move || {
                    let pcm = asr::resample(samples, LIVE_RATE);
                    worker.asr.finish(
                        (&[], &pcm),
                        None,
                        &session,
                        &language,
                        Writing::to_vis(&worker.lexicon),
                    )
                })
                .await?;
                Ok(reading.text)
            }
            Err(error) => Err(error),
        }
    }

    /// A microphone opened: get the recognizer ready in the background.
    pub fn preload_recognizer(&self) {
        // Not on a new thread: the first audio could take the lock of the decoder before it.
        if !self.work.asr.refresh() {
            self.work.preload(SpeechDirection::Transcribe);
        }
    }

    /// Check the installed graphs before the host announces media readiness.
    /// Provider engines skip loading their local counterpart. The detector always loads.
    pub async fn prepare_live(&self, local_asr: bool, local_tts: bool) -> Result<(), ApiError> {
        let worker = self.work.clone();
        blocking(move || worker.prepare_live(local_asr, local_tts)).await
    }

    /// One detector for each live session. `prepare_live` loads the shared weights.
    pub fn speech_detector(&self) -> Result<SpeechDetector, ApiError> {
        self.work.asr.speech_detector().map_err(failure)
    }

    /// Add samples to an utterance that a provider hears at its end.
    fn feed_remote(&self, id: &str, offset: u32, pcm: &[i16]) -> Result<(), ApiError> {
        let start = usize::try_from(offset).unwrap_or(usize::MAX);
        let end = start.saturating_add(pcm.len());
        let mut remote = self.remote.1.lock();
        if end > MAX_LIVE_SAMPLES {
            remote.remove(id);
            return Err(failure("Invalid speech offset or sample limit"));
        }
        let Some(utterance) = remote.get_mut(id) else {
            return Ok(());
        };
        if utterance.pcm.len() < end {
            utterance.pcm.resize(end, 0);
        }
        if let Some(part) = utterance.pcm.get_mut(start..end) {
            part.copy_from_slice(pcm);
        }
        Ok(())
    }

    /// The completion receiver is ready only after the native synth has returned.
    /// Drop the PCM stream to stop generation at the next native callback.
    pub fn start_live_speech(
        &self,
        text: String,
        engine: Option<String>,
    ) -> Result<(LiveUpdates, tokio::sync::oneshot::Receiver<()>), ApiError> {
        if text.trim().is_empty() || text.encode_utf16().count() > 600 {
            return Err(failure("Invalid live speech text length"));
        }
        let worker = self.work.clone();
        let (tx, rx) = tokio::sync::mpsc::channel(8);
        let (complete, completion) = tokio::sync::oneshot::channel();
        let remote_text = text.clone();
        let local = move |worker: Arc<speech::Worker>, tx: Sender, complete: Complete| {
            tokio::task::spawn_blocking(move || speak_local(&worker, &text, &tx, complete));
        };
        match engine.as_deref().and_then(|engine| self.remote_for(engine)) {
            Some(remote) => {
                let remote = remote?.clone();
                let work = SpeechWork {
                    engine: engine.unwrap_or_default(),
                    voice: None,
                    text: remote_text,
                    seed: None,
                    language: None,
                };
                tokio::spawn(async move {
                    let spoken = remote
                        .synthesize(work)
                        .await
                        .ok()
                        .and_then(|audio| speech::mono(&audio.bytes));
                    let Some((rate, samples)) = spoken else {
                        // The provider failed: speak the same text locally.
                        return local(worker, tx, complete);
                    };
                    send_spoken(rate, &samples, &tx, complete).await;
                });
            }
            None => local(worker, tx, complete),
        }
        let updates = Box::pin(futures_util::stream::unfold(rx, |mut rx| async move {
            rx.recv().await.map(|row| (row, rx))
        }));
        Ok((updates, completion))
    }

    /// Apply the model timeouts and speech memory policy on the next sweep.
    pub fn set_model_limits(&self, idle: ModelIdle, speech: SpeechLimits, preload: bool) {
        if let Ok(mut current) = self.idle.lock() {
            *current = idle;
        }
        self.work.set_limits(speech);
        if preload {
            self.work.preload(SpeechDirection::Transcribe);
        }
    }

    /// Dev builds: keep each transcription's audio and result under `dir`.
    pub fn record_to(&self, dir: PathBuf) {
        self.jobs.record_to(dir);
    }

    /// Opening a port does not download weights or start a model.
    pub fn open(home: &Path) -> Self {
        let work = Arc::new(speech::Worker::new(home));
        let decisions = Arc::new(decision::Store::new(home));
        let generation = Arc::new(generation::Store::new(home.join("models/generation")));
        let idle = Arc::new(Mutex::new(ModelIdle::default()));
        sweep_idle_models(
            Arc::downgrade(&work),
            Arc::downgrade(&decisions),
            Arc::downgrade(&generation),
            Arc::clone(&idle),
        );
        Self {
            work,
            decisions,
            generation,
            idle,
            jobs: Arc::new(Jobs::default()),
            remote: Remote::default(),
        }
    }
}

/// Unload idle models until the inference workers are gone.
fn sweep_idle_models(
    worker: std::sync::Weak<speech::Worker>,
    decisions: std::sync::Weak<decision::Store>,
    generation: std::sync::Weak<generation::Store>,
    idle: Arc<Mutex<ModelIdle>>,
) {
    // Check often: memory pressure must unload a model before the system swaps.
    let every = std::time::Duration::from_secs(5);
    let _ = std::thread::Builder::new()
        .name("vis-model-idle".into())
        .spawn(move || {
            loop {
                std::thread::sleep(every);
                let Some(worker) = worker.upgrade() else {
                    return;
                };
                let settings = idle
                    .lock()
                    .map(|settings| settings.clone())
                    .unwrap_or_default();
                let now = Instant::now();
                worker.sweep(now, &settings);
                if let Some(store) = generation.upgrade() {
                    store.sweep(now, &settings);
                }
                if let Some(decisions) = decisions.upgrade() {
                    decisions.sweep(now, |id| settings.for_model(id));
                }
            }
        });
}

/// Print attribution from the pinned asset catalog.
pub fn speech_licenses(markdown: bool) -> String {
    use std::fmt::Write;
    if markdown {
        return include_str!("../THIRD_PARTY_MODELS.md").into();
    }
    let rows = catalog::speech();
    let mut out = String::new();
    for row in rows {
        let _ = writeln!(out, "{}  [{}]\n  {}", row.id, row.license, row.attribution);
        if let Some(notice) = row.notice {
            let _ = writeln!(out, "  Note: {notice}");
        }
        out.push('\n');
    }
    out.push_str("lid.176.ftz  [CC BY-SA 3.0]\n  fastText by Facebook AI Research (unchanged)\n  https://fasttext.cc/docs/en/language-identification.html\n  https://creativecommons.org/licenses/by-sa/3.0/\n");
    out
}

fn env_path(name: impl AsRef<std::ffi::OsStr>) -> Option<PathBuf> {
    let path = vis_contract::env::filled(std::env::var_os(name))?;
    std::path::absolute(PathBuf::from(path)).ok()
}

/// Each update of these tables is complete, so a panic elsewhere leaves them usable.
fn lock<T>(value: &Mutex<T>) -> std::sync::MutexGuard<'_, T> {
    value
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}

fn wire_samples(pcm: Vec<i16>) -> Vec<f32> {
    pcm.into_iter().map(|n| f32::from(n) / 32768.).collect()
}

fn nonce() -> io::Result<String> {
    let mut bytes = [0; 16];
    getrandom::fill(&mut bytes).map_err(|_| io::Error::other("Cannot generate a model work ID"))?;
    Ok(vis_codec::etag::hex(&bytes))
}

fn failure(err: impl AsRef<str>) -> ApiError {
    ApiError::new(503, "engine-unavailable", err.as_ref())
}

async fn blocking<T: Send + 'static>(
    f: impl FnOnce() -> Result<T, String> + Send + 'static,
) -> Result<T, ApiError> {
    tokio::task::spawn_blocking(f)
        .await
        .map_err(|_| failure("The model worker failed"))?
        .map_err(failure)
}

/// The composer checks both selected models before the first microphone click.
fn preload(worker: &Arc<speech::Worker>, request: &SpeechModel, state: &SpeechModelState) {
    if state.status == SpeechModelStatus::Ready {
        match request.engine.as_str() {
            asr::ENGINE => worker.preload(SpeechDirection::Transcribe),
            pokka::ENGINE => worker.preload(SpeechDirection::Synthesize),
            _ => {}
        }
    }
}

fn model(worker: &speech::Worker, request: &SpeechModel, prepare: bool) -> SpeechModelState {
    let assets = &worker.assets;
    let needed = match worker.required(&request.engine, request.voice.as_deref()) {
        Ok(needed) => needed,
        Err(err) => return assets::failed(err),
    };
    // An opt-in asset that is not on disk yet takes on new terms when it downloads, so a
    // client must read those terms and accept them in the call that starts the download.
    let taking_terms = pending_terms(&needed, |row| assets.installed(row));
    if prepare {
        if !request.license_accepted
            && let Some(row) = taking_terms.first()
        {
            let error = format!("Accept {} before downloading {}.", row.license, row.id);
            return SpeechModelState {
                licenses: Some(terms(&taking_terms)),
                ..assets::failed(error)
            };
        }
        for row in &needed {
            assets.start(row);
        }
    }
    let mut state = assets.state(&needed, false);
    if !taking_terms.is_empty() {
        state.licenses = Some(terms(&taking_terms));
    }
    state
}

/// The opt-in assets that preparing now would download, whose terms this machine has not
/// taken on yet.
fn pending_terms<'a>(needed: &[&'a Asset], installed: impl Fn(&Asset) -> bool) -> Vec<&'a Asset> {
    needed
        .iter()
        .copied()
        .filter(|row| row.is_opt_in && !installed(row))
        .collect()
}

/// The terms of those downloads: what a client shows before the first byte arrives.
fn terms(rows: &[&Asset]) -> Vec<ModelTerms> {
    rows.iter()
        .map(|row| ModelTerms {
            asset: row.id.clone(),
            license: row.license.clone(),
            notice: row.notice.clone(),
            source_url: row.source_url.clone(),
        })
        .collect()
}

impl Inference for NativeInference {
    fn generate(
        &self,
        input: vis_gateway_core::ports::LocalGeneration,
    ) -> ApiFuture<'_, Generation> {
        Box::pin(self.generation.clone().run(input))
    }
    fn generation_models(&self) -> ApiFuture<'_, GenerationModels> {
        Box::pin(self.generation.clone().list())
    }

    fn decide(
        &self,
        request: vis_gateway_core::ports::LocalDecision,
    ) -> vis_gateway_core::ports::DecisionFuture<'_, DecisionAnswer> {
        let decisions = self.decisions.clone();
        Box::pin(async move {
            tokio::task::spawn_blocking(move || decisions.predict(request))
                .await
                .map_err(|_| vis_gateway_core::ports::DecisionRefusal::CapacityExceeded)?
        })
    }

    fn load_decision(
        &self,
        model: String,
        accept_license: bool,
    ) -> vis_gateway_core::ports::DecisionFuture<'_, ()> {
        let decisions = self.decisions.clone();
        Box::pin(async move {
            tokio::task::spawn_blocking(move || decisions.load(&model, accept_license))
                .await
                .map_err(|_| vis_gateway_core::ports::DecisionRefusal::CapacityExceeded)?
        })
    }

    fn d3_projector_installed(&self) -> bool {
        self.decisions.d3_projector_installed()
    }

    fn decision_residency(
        &self,
        model: String,
        precision: vis_gateway_core::ports::Precision,
    ) -> ApiFuture<'_, vis_gateway_core::ports::Residency> {
        Box::pin(async move { Ok(self.decisions.residency(&model, precision)) })
    }

    fn speech_catalog(&self, direction: SpeechDirection) -> ApiFuture<'_, SpeechCatalog> {
        Box::pin(async move {
            let (catalog, key): (&[(&str, &str, bool)], _) = match direction {
                SpeechDirection::Transcribe => (
                    &[(asr::ENGINE, "GigaAM (local)", false)],
                    Var::SpeechTranscriptionEngine,
                ),
                SpeechDirection::Synthesize => (
                    &[(pokka::ENGINE, "Pokka (local)", false)],
                    Var::SpeechSynthesisEngine,
                ),
            };
            let mut engines: Vec<_> = catalog
                .iter()
                .map(|(id, label, voice_import)| SpeechEngine {
                    id: (*id).into(),
                    label: (*label).into(),
                    voice_import: *voice_import,
                })
                .collect();
            if let Some(remote) = self.remote.0.get() {
                engines.extend(remote.engines(direction));
            }
            let selected = std::env::var(key)
                .ok()
                .filter(|s| engines.iter().any(|e| &e.id == s))
                .unwrap_or_else(|| catalog[0].0.into());
            Ok(SpeechCatalog {
                selected: Some(selected),
                engines,
            })
        })
    }

    fn speech_readiness(&self, request: SpeechModel) -> ApiFuture<'_, SpeechModelState> {
        Box::pin(async move {
            if remote_engine(&request.engine) {
                return Ok(SpeechModelState::new(SpeechModelStatus::Ready));
            }
            let state = model(&self.work, &request, false);
            preload(&self.work, &request, &state);
            Ok(state)
        })
    }

    fn prepare(&self, request: SpeechModel) -> ApiFuture<'_, SpeechModelState> {
        Box::pin(async move {
            if remote_engine(&request.engine) {
                return Ok(SpeechModelState::new(SpeechModelStatus::Ready));
            }
            let state = model(&self.work, &request, true);
            preload(&self.work, &request, &state);
            Ok(state)
        })
    }

    fn speech_models(&self) -> Option<vis_contract::gateway::LoadedModels> {
        Some(self.work.report())
    }

    fn submit(&self, work: SpeechBatch) -> ApiFuture<'_, SpeechJob> {
        Box::pin(async move {
            let engine = match &work {
                SpeechBatch::Transcribe { engine, .. } => engine,
                SpeechBatch::Synthesize(work) => &work.engine,
            };
            match self.remote_for(engine) {
                Some(remote) => self
                    .jobs
                    .submit_remote(remote?.clone(), self.work.clone(), work),
                None => self.jobs.submit(self.work.clone(), work),
            }
        })
    }

    fn synthesize(&self, request: SpeechWork) -> ApiFuture<'_, Audio> {
        let work = self.work.clone();
        Box::pin(async move {
            let request = match self.remote_for(&request.engine) {
                None => request,
                Some(remote) => {
                    let error = match remote?.synthesize(request.clone()).await {
                        Ok(audio) => return Ok(audio),
                        Err(error) => error,
                    };
                    // The provider failed: speak with an installed local engine.
                    match jobs::local_fallback(&work, SpeechBatch::Synthesize(request)) {
                        Some(SpeechBatch::Synthesize(local)) => local,
                        _ => return Err(error),
                    }
                }
            };
            blocking(move || work.synthesize(&request, |_| {}))
                .await
                .map(|(_, audio)| audio)
        })
    }

    fn live_readiness(&self) -> ApiFuture<'_, LiveReadiness> {
        Box::pin(async {
            let mut readiness = self.work.live_readiness();
            if let Some(remote) = self.remote.0.get() {
                readiness.asr_providers = engine_ids(remote.as_ref(), SpeechDirection::Transcribe);
                readiness.tts_providers = engine_ids(remote.as_ref(), SpeechDirection::Synthesize);
            }
            Ok(readiness)
        })
    }

    fn dictation(
        &self,
        id: String,
        offset: usize,
        pcm: Vec<i16>,
        session: SpeechSession,
    ) -> ApiFuture<'_, String> {
        let worker = self.work.clone();
        Box::pin(
            async move { blocking(move || worker.asr.dictation(id, offset, &pcm, &session)).await },
        )
    }

    fn live(&self, id: String, work: LiveWork) -> ApiFuture<'_, LiveUpdates> {
        let worker = self.work.clone();
        Box::pin(async move {
            let held = self.remote.1.lock().contains_key(&id);
            let updates = match work {
                LiveWork::Synthesize { text, .. } => {
                    return self
                        .start_live_speech(text, None)
                        .map(|(updates, _)| updates);
                }
                LiveWork::OpenAsr {
                    session,
                    language,
                    engine: Some(engine),
                } if remote_engine(&engine) => {
                    if let Some(Err(error)) = self.remote_for(&engine) {
                        return Err(error);
                    }
                    let utterance = Utterance {
                        engine,
                        session,
                        language,
                        pcm: Vec::new(),
                    };
                    self.remote.1.lock().insert(id, utterance);
                    vec![LiveUpdate::Opened]
                }
                LiveWork::FeedAsr { offset, pcm } if held => {
                    self.feed_remote(&id, offset, &pcm)?;
                    Vec::new()
                }
                LiveWork::FinishAsr if held => {
                    let utterance = self.remote.1.lock().remove(&id);
                    match utterance {
                        // A provider outage loses this utterance, not the session.
                        Some(utterance) => {
                            let heard = self.transcribe_utterance(utterance).await;
                            vec![
                                heard
                                    .map_or(LiveUpdate::Unheard, |text| LiveUpdate::Final { text }),
                            ]
                        }
                        None => vec![LiveUpdate::Aborted],
                    }
                }
                LiveWork::Abort if held => {
                    self.remote.1.lock().remove(&id);
                    vec![LiveUpdate::Aborted]
                }
                work @ (LiveWork::OpenAsr { .. }
                | LiveWork::FeedAsr { .. }
                | LiveWork::FinishAsr
                | LiveWork::Abort) => blocking(move || worker.live_asr(id, work)).await?,
            };
            Ok(Box::pin(futures_util::stream::iter(updates.into_iter().map(Ok))) as LiveUpdates)
        })
    }

    fn speech_job(&self, id: String) -> ApiFuture<'_, Option<SpeechJob>> {
        Box::pin(async move { Ok(self.jobs.row(&id)) })
    }

    fn forget_speech_job(&self, id: String) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            self.jobs.forget(&id);
            Ok(())
        })
    }

    fn job_audio(&self, id: String) -> ApiFuture<'_, Option<Audio>> {
        Box::pin(async move { Ok(self.jobs.audio(&id)) })
    }

    fn job_updates(&self, id: String) -> ApiFuture<'_, JobUpdates> {
        Box::pin(async move { Ok(self.jobs.updates(&id)) })
    }

    fn voices(&self, engine: String) -> ApiFuture<'_, Vec<SpeechVoice>> {
        Box::pin(async move {
            if remote_engine(&engine) {
                return Ok(Vec::new());
            }
            Ok(self.work.voices(&engine))
        })
    }

    fn voice_sample(&self, engine: String, id: String) -> ApiFuture<'_, Option<Audio>> {
        let work = self.work.clone();
        Box::pin(async move { blocking(move || work.sample(&engine, &id)).await })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_draft_is_used_only_when_the_final_would_read_the_same() {
        let expected = |first: &str| live_language::Expected {
            first: first.into(),
            usual: None,
            other: None,
            is_latin: true,
        };
        let draft = Draft {
            samples: 16000,
            live: Some("dobra".into()),
            expected: Some(expected("pl")),
            reading: AsrResult::default(),
        };
        let polish = expected("pl");
        assert!(draft.fits(16000, Some("dobra"), Some(&polish)));
        assert!(!draft.fits(16320, Some("dobra"), Some(&polish)));
        assert!(!draft.fits(16000, Some("dobra robota"), Some(&polish)));
        // The session learned another language after the draft.
        assert!(!draft.fits(16000, Some("dobra"), Some(&expected("de"))));
        assert!(!draft.fits(16000, Some("dobra"), None));
    }
    use serde_json::{Value, json};

    /// A download of an opt-in model that is not on disk yet takes on new terms; every
    /// other asset downloads on its own.
    #[test]
    fn a_failed_provider_without_local_engines_reports_the_provider_error() {
        struct Down;
        impl RemoteSpeech for Down {
            fn engines(&self, _: SpeechDirection) -> Vec<SpeechEngine> {
                Vec::new()
            }
            fn transcribe(
                &self,
                _: String,
                _: Vec<u8>,
                _: Option<String>,
            ) -> ApiFuture<'_, String> {
                Box::pin(async { Err(ApiError::new(502, "x", "quota").public("quota")) })
            }
            fn synthesize(&self, _: SpeechWork) -> ApiFuture<'_, Audio> {
                Box::pin(async { Err(ApiError::new(502, "x", "quota").public("quota")) })
            }
        }
        let home = std::env::temp_dir().join(format!("vis-remote-down-{}", std::process::id()));
        let port = NativeInference::open(&home);
        port.bind_remote(Arc::new(Down));
        let runtime = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap();
        let (spoken, row) = runtime.block_on(async {
            let spoken = port
                .synthesize(SpeechWork {
                    engine: "openai/gpt-4o-mini-tts".into(),
                    voice: None,
                    text: "Hi".into(),
                    seed: None,
                    language: None,
                })
                .await;
            let job = port
                .submit(SpeechBatch::Transcribe {
                    engine: "openai-codex/transcribe".into(),
                    wav: b"RIFF".to_vec(),
                    preserve_audio: false,
                    session: None,
                })
                .await
                .unwrap();
            let mut row = job;
            for _ in 0..200 {
                row = port.speech_job(row.id).await.unwrap().unwrap();
                if row.is_done {
                    break;
                }
                tokio::task::yield_now().await;
            }
            (spoken, row)
        });
        assert!(spoken.is_err());
        assert_eq!(row.phase, Some(vis_contract::voice::SpeechPhase::Failed));
        assert_eq!(row.error.as_deref(), Some("quota"));
        let _ = std::fs::remove_dir_all(home);
    }

    #[test]
    fn live_voice_sends_whole_utterances_and_frames_provider_speech() {
        use futures_util::StreamExt;
        use vis_codec::lock::Lock;
        struct Live(Lock<Vec<(usize, Option<String>)>>);
        impl RemoteSpeech for Live {
            fn engines(&self, _: SpeechDirection) -> Vec<SpeechEngine> {
                Vec::new()
            }
            fn transcribe(
                &self,
                _: String,
                wav: Vec<u8>,
                language: Option<String>,
            ) -> ApiFuture<'_, String> {
                let samples = speech::mono(&wav).map_or(0, |(_, pcm)| pcm.len());
                self.0.lock().push((samples, language));
                Box::pin(async { Ok("cześć".into()) })
            }
            fn synthesize(&self, _: SpeechWork) -> ApiFuture<'_, Audio> {
                // 0.1 s at 16 kHz must come out as 0.1 s at 24 kHz.
                Box::pin(async { speech::wav(16_000, &[0.25; 1_600]).map_err(failure) })
            }
        }
        let home = std::env::temp_dir().join(format!("vis-remote-live-{}", std::process::id()));
        let port = NativeInference::open(&home);
        let live = Arc::new(Live(Lock::default()));
        port.bind_remote(live.clone());
        let runtime = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap();
        let (opened, empty_feed, finals, frames) = runtime.block_on(async {
            let collect = |updates: LiveUpdates| updates.map(Result::unwrap).collect::<Vec<_>>();
            let id = || "voice/1".to_owned();
            let opened = collect(
                port.live(
                    id(),
                    LiveWork::OpenAsr {
                        session: SpeechSession {
                            id: "session".into(),
                            title: None,
                        },
                        language: SpeechLanguage::Named("pl".into()),
                        engine: Some("openai-codex/transcribe".into()),
                    },
                )
                .await
                .unwrap(),
            )
            .await;
            let mut empty_feed = 0;
            for offset in [0u32, 480] {
                let feed = LiveWork::FeedAsr {
                    offset,
                    pcm: vec![1_000; 480],
                };
                empty_feed += collect(port.live(id(), feed).await.unwrap()).await.len();
            }
            let finals = collect(port.live(id(), LiveWork::FinishAsr).await.unwrap()).await;
            let (speech, _done) = port
                .start_live_speech("Dzień dobry".into(), Some("openai/gpt-4o-mini-tts".into()))
                .unwrap();
            (opened, empty_feed, finals, collect(speech).await)
        });
        assert!(matches!(opened[..], [LiveUpdate::Opened]));
        assert_eq!(empty_feed, 0);
        assert!(matches!(&finals[..], [LiveUpdate::Final { text }] if text == "cześć"));
        assert_eq!(*live.0.lock(), [(960, Some("pl".to_owned()))]);
        let pcm: usize = frames
            .iter()
            .map(|update| match update {
                LiveUpdate::Pcm { pcm } => {
                    assert!(pcm.len() <= 480);
                    pcm.len()
                }
                _ => 0,
            })
            .sum();
        assert!(matches!(frames.last(), Some(LiveUpdate::Done)));
        assert!((2_350..=2_450).contains(&pcm), "{pcm} samples");
        let _ = std::fs::remove_dir_all(home);
    }

    #[test]
    fn provider_engines_join_the_catalog_and_take_their_own_work() {
        use vis_codec::lock::Lock;
        struct Fake(Lock<Vec<String>>);
        impl RemoteSpeech for Fake {
            fn engines(&self, direction: SpeechDirection) -> Vec<SpeechEngine> {
                (direction == SpeechDirection::Synthesize)
                    .then(|| SpeechEngine {
                        id: "openai/gpt-4o-mini-tts".into(),
                        label: "OpenAI".into(),
                        voice_import: false,
                    })
                    .into_iter()
                    .collect()
            }
            fn transcribe(
                &self,
                _: String,
                _: Vec<u8>,
                _: Option<String>,
            ) -> ApiFuture<'_, String> {
                Box::pin(async { Ok("hej".into()) })
            }
            fn synthesize(&self, work: SpeechWork) -> ApiFuture<'_, Audio> {
                self.0.lock().push(work.engine);
                Box::pin(async {
                    Ok(Audio {
                        bytes: b"RIFF".to_vec(),
                        media_type: Some("audio/wav".into()),
                    })
                })
            }
        }
        let home = std::env::temp_dir().join(format!("vis-remote-speech-{}", std::process::id()));
        let port = NativeInference::open(&home);
        let fake = Arc::new(Fake(Lock::default()));
        port.bind_remote(fake.clone());
        let runtime = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap();
        let (synth, asr, audio) = runtime.block_on(async {
            (
                port.speech_catalog(SpeechDirection::Synthesize)
                    .await
                    .unwrap(),
                port.speech_catalog(SpeechDirection::Transcribe)
                    .await
                    .unwrap(),
                port.synthesize(SpeechWork {
                    engine: "openai/gpt-4o-mini-tts".into(),
                    voice: None,
                    text: "Cześć".into(),
                    seed: None,
                    language: None,
                })
                .await
                .unwrap(),
            )
        });
        let ids: Vec<_> = synth.engines.iter().map(|e| e.id.as_str()).collect();
        assert_eq!(ids.first(), Some(&pokka::ENGINE));
        assert!(ids.contains(&"openai/gpt-4o-mini-tts"));
        assert!(asr.engines.iter().all(|e| !remote_engine(&e.id)));
        assert_eq!(audio.bytes, b"RIFF");
        assert_eq!(*fake.0.lock(), ["openai/gpt-4o-mini-tts"]);
        let _ = std::fs::remove_dir_all(home);
    }

    #[test]
    fn only_an_uninstalled_opt_in_asset_asks_for_terms_first() {
        let row = |id: &str, license: &str, is_opt_in| Asset {
            id: id.into(),
            license: license.into(),
            is_opt_in,
            ..Asset::default()
        };
        let terms_row = Asset {
            notice: Some("Preset voices only.".into()),
            source_url: Some("https://example.com/optional".into()),
            ..row("optional-3", "OpenRAIL-M", true)
        };
        let installed = row("optional-2", "OpenRAIL-M", true);
        let plain = row("gigaam", "MIT", false);
        let needed = [&terms_row, &installed, &plain];
        let asked = pending_terms(&needed, |row| row.id == "optional-2");
        assert_eq!(asked.len(), 1);
        assert_eq!(asked[0].id, "optional-3");
        assert_eq!(
            json!(terms(&asked)),
            json!([{"asset":"optional-3","license":"OpenRAIL-M",
                "notice":"Preset voices only.","source_url":"https://example.com/optional"}])
        );
        assert!(terms(&[]).is_empty());
    }

    #[test]
    fn offline_live_pokka() {
        if std::env::var("VIS_INFERENCE_TEST_LIVE_POKKA").as_deref() != Ok("1") {
            return;
        }
        let home = env_path("VIS_INFERENCE_TEST_HOME").expect("set the test home");
        let port = NativeInference::open(&home);
        let caps = port.work.live_readiness().capabilities();
        assert!(caps.available);
        assert_eq!(caps.engines.tts.engine, pokka::ENGINE);
        port.work
            .prepare_live(true, true)
            .expect("prepare local voice");
        let mut audio = Vec::new();
        port.work
            .tts_stream("Hello there.", &|| false, &mut |pcm| {
                audio.extend_from_slice(pcm);
                true
            })
            .expect("render live speech");
        assert!(audio.iter().any(|sample| sample.abs() > 0.001));
    }

    #[test]
    fn offline_batch_media() {
        if std::env::var("VIS_INFERENCE_TEST").as_deref() != Ok("1") {
            return;
        }
        let home = env_path("VIS_INFERENCE_TEST_HOME")
            .expect("set VIS_INFERENCE_TEST_HOME to a temporary Vis home");
        let port = NativeInference::open(&home);
        let tts = port
            .work
            .synthesize(
                &SpeechWork {
                    engine: crate::pokka::ENGINE.into(),
                    voice: None,
                    text: "This is a local voice.".into(),
                    seed: None,
                    language: Some("en".into()),
                },
                |_| {},
            )
            .expect("render installed Pokka model")
            .1;
        assert_eq!(&tts.bytes[..4], b"RIFF");
        assert!(tts.bytes.len() > 1024);
        let wav = std::fs::read(home.join("reference.wav"))
            .expect("temporary home needs a spoken PCM WAV as reference.wav");
        let text = port
            .work
            .transcribe(asr::ENGINE, &wav, false, None, |_| {})
            .expect("decode with the installed GigaAM model");
        assert!(!text.text.trim().is_empty());
    }

    #[test]
    fn offline_edge() {
        if std::env::var("VIS_INFERENCE_TEST_DECISION").as_deref() != Ok("1") {
            return;
        }
        use vis_gateway_core::ports::{
            DecisionInput, DecisionQuestion, LocalDecision, Precision, QuestionKind,
        };
        let home = env_path("VIS_INFERENCE_TEST_HOME")
            .expect("set VIS_INFERENCE_TEST_HOME to a temporary Vis home");
        let port = NativeInference::open(&home);
        let precision = Precision::Int8;
        let model = "d3-edge";
        assert!(port.decisions.residency(model, precision).installed);
        let predict = |state: &str, questions| {
            let result = json!(
                port.decisions
                    .predict(LocalDecision {
                        model_ref: model.into(),
                        model_id: model.into(),
                        revision: None,
                        precision,
                        input: DecisionInput {
                            model: model.into(),
                            state: json!(state),
                            images: Vec::new(),
                            files: Vec::new(),
                            questions,
                        },
                    })
                    .expect("predict with the pinned Q8 model")
            );
            assert_eq!(result["model"], model);
            assert_eq!(result["usage"]["output_tokens"], 0);
            result
        };
        let ask = |state: &str, kind, prompt: &str, criteria| {
            let q = DecisionQuestion {
                id: "kind".into(),
                kind,
                instructions: json!(prompt),
                criteria,
            };
            predict(state, vec![q])["answers"]["kind"].clone()
        };
        assert_eq!(
            ask(
                "A clear blue sky.",
                QuestionKind::Choice,
                "Describe the weather.",
                json!(["sunny", "rainy"])
            )["choice"],
            "sunny"
        );
        let yes = ask(
            "The sky is blue.",
            QuestionKind::Noul,
            "Is the sky blue?",
            Value::Null,
        );
        assert!(yes["noul"].as_f64().unwrap() > 0.5, "{model}: {yes}");
        let rating = ask(
            "I absolutely love it!",
            QuestionKind::Score,
            "Rate the sentiment.",
            json!(["negative", "neutral", "positive"]),
        );
        assert!(rating["score"].as_f64().unwrap() > 1., "{model}: {rating}");
        let compare = |state: &str, positive: &str, negative: &str| {
            let make = |i: usize| DecisionQuestion {
                id: format!("q{i}"),
                kind: QuestionKind::Noul,
                instructions: json!(if i.is_multiple_of(2) {
                    positive
                } else {
                    negative
                }),
                criteria: Value::Null,
            };
            let single = [0, 1].map(|i| predict(state, vec![make(i)]));
            let batch = predict(state, (0..5).map(make).collect());
            let mut tokens = 0;
            for i in 0..5 {
                let j = i % 2;
                let expected = single[j]["answers"][format!("q{j}")]["noul"]
                    .as_f64()
                    .unwrap();
                let actual = batch["answers"][format!("q{i}")]["noul"].as_f64().unwrap();
                assert!(
                    (actual - expected).abs() < 0.01,
                    "{model}: {actual} vs {expected}"
                );
                tokens += single[j]["usage"]["input_tokens"].as_u64().unwrap();
            }
            assert_eq!(batch["usage"]["input_tokens"], tokens);
        };
        compare("The sky is blue.", "Is the sky blue?", "Is the sky green?");
        // A non-causal sequence cannot be split at the default 512-token microbatch.
        let long = "The sky is blue. ".repeat(120);
        compare(&long, "Is the sky blue?", "Is the sky green?");
    }

    #[test]
    fn offline_liquid() {
        if std::env::var("VIS_INFERENCE_TEST_LIQUID").as_deref() != Ok("1") {
            return;
        }
        use vis_gateway_core::ports::{
            DecisionInput, DecisionQuestion, LocalDecision, Precision, QuestionKind,
        };
        let home = env_path("VIS_INFERENCE_TEST_HOME").expect("set the test home");
        let port = NativeInference::open(&home);
        let media = env_path("VIS_INFERENCE_TEST_MEDIA");
        for model in ["d1-omni-600M", "d1-3B"] {
            let predict = |state, images, files, instructions, criteria| {
                let result = json!(
                    port.decisions
                        .predict(LocalDecision {
                            model_ref: model.to_owned(),
                            model_id: model.to_owned(),
                            revision: None,
                            precision: Precision::Int8,
                            input: DecisionInput {
                                model: model.to_owned(),
                                state,
                                images,
                                files,
                                questions: vec![DecisionQuestion {
                                    id: "test".into(),
                                    kind: QuestionKind::Choice,
                                    instructions,
                                    criteria,
                                }],
                            },
                        })
                        .expect("predict with the installed Liquid model")
                );
                assert_eq!(result["model"], model);
                assert_eq!(result["usage"]["output_tokens"], 0);
                result["answers"]["test"]["choice"].clone()
            };
            assert_eq!(
                predict(
                    json!("A clear blue sky."),
                    vec![],
                    vec![],
                    json!("Describe the weather."),
                    json!(["sunny", "rainy"]),
                ),
                "sunny",
            );
            if let Some(media) = &media {
                assert_eq!(
                    predict(
                        json!("Classify the attachment."),
                        vec![std::fs::read(media.join("cats.png")).expect("read image fixture")],
                        vec![],
                        json!("What animals are in the photo?"),
                        json!({"cats":"Domestic cats", "dogs":"Dogs", "birds":"Birds"}),
                    ),
                    "cats",
                );
                if model == "d1-omni-600M" {
                    assert_eq!(
                        predict(
                            json!("Recording from a public event."),
                            vec![],
                            vec![std::fs::read(media.join("jfk.wav")).expect("read audio fixture")],
                            json!("What kind of utterance is this?"),
                            json!({"request":"A request to do something", "question":"A question asking for information", "speech":"A speech to an audience"}),
                        ),
                        "speech",
                    );
                }
            }
        }
    }

    #[test]
    fn opening_a_port_does_not_create_a_home() {
        let unused = std::env::temp_dir().join(format!("vis-inference-test-{}", nonce().unwrap()));
        let _port = NativeInference::open(&unused);
        assert!(!unused.exists());
    }
}
