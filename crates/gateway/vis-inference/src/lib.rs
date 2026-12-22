//! Model state and workers. `vis-inference-c` owns the native bindings.

pub use vis_inference_c::BertClassifier;

mod asr;
mod assets;
mod catalog;
mod decision;
pub use decision::{install as install_decision, install_d3_projector};
pub use injection::install as install_injection;

/// The built-in pin for an already installed classifier. Does not access the network.
pub fn injection_pin() -> &'static str {
    assets::field(catalog::injection(), "sha256")
}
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
mod llama;
pub use live_language::DictationLanguageStore;
mod pressure;
mod readings;
mod resident;
mod vox;
mod zonos;
pub use resident::{Limits as SpeechLimits, ModelIdle};
mod regions;
mod speech;
mod transcriber;
mod transcript;
pub mod transcription;
mod tts;
mod vad;
pub use transcriber::{SpeechDetector, Transcriber, TranscriptionStatus};
pub use transcript::{AsrResult, ConfidenceMethod, TimedWord, TranscriptMode, TranscriptSegment};
mod voice;

use jobs::Jobs;
use serde_json::{Value, json};
use std::{
    cell::OnceCell,
    io,
    path::{Path, PathBuf},
    rc::Rc,
    sync::{Arc, Mutex},
    time::Instant,
};
use vis_gateway_core::{
    ApiError,
    ports::{
        Audio, Direction, Inference, JobUpdates, LiveReadiness, LiveUpdate, LiveUpdates, LiveWork,
        RemoteSpeech, SpeechBatch, SpeechCatalog, SpeechEngine, SpeechModel, SpeechWork, VoiceClip,
        remote_engine,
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
    OnceCell<Rc<dyn RemoteSpeech>>,
    std::cell::RefCell<std::collections::BTreeMap<String, Utterance>>,
);

/// Live audio of one utterance for a provider recognizer, which takes whole recordings.
struct Utterance {
    engine: String,
    language: Option<String>,
    pcm: Vec<i16>,
}

type Sender = tokio::sync::mpsc::Sender<Result<LiveUpdate, ApiError>>;
type Complete = tokio::sync::oneshot::Sender<()>;

/// Stream local speech in live frames. Runs on a blocking thread.
fn speak_local(
    worker: &speech::Worker,
    use_vox: bool,
    voice: Option<String>,
    text: &str,
    tx: Sender,
    complete: Complete,
) {
    let done = worker.tts_stream(
        use_vox,
        voice.as_deref(),
        text,
        LIVE_RATE,
        &|| tx.is_closed(),
        &mut |samples| {
            live_frames(samples).all(|pcm| tx.blocking_send(Ok(LiveUpdate::Pcm { pcm })).is_ok())
        },
    );
    let _ = complete.send(());
    let _ = tx.blocking_send(done.map(|()| LiveUpdate::Done).map_err(failure));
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

impl NativeInference {
    /// Use the gateway's session metadata for both uploads and streaming dictation.
    pub fn bind_dictation_languages(&self, store: impl DictationLanguageStore + 'static) {
        self.work.asr.languages.bind(store);
    }

    /// Finish a prefix of the microphone stream at its native 16 kHz rate.
    pub async fn finish_dictation(
        &self,
        id: String,
        pcm: Vec<i16>,
        session: vis_gateway_core::ports::DictationSession,
    ) -> Result<Value, ApiError> {
        let worker = self.work.clone();
        blocking(move || {
            let preview = worker.asr.take_preview(&id, pcm.len());
            if !pcm.iter().any(|v| v.unsigned_abs() > 3) {
                return Ok(serde_json::json!({"text":"","speech_spans":[]}));
            }
            let samples: Vec<_> = pcm.into_iter().map(|n| f32::from(n) / 32768.).collect();
            let mut row = worker.transcribe_pcm(&samples, true, Some(&session), &mut |_| {})?;
            if let Some(preview) = preview
                && let Some(recovered) =
                    asr::recover_short_final(&preview, &row.text, &samples, |audio| {
                        worker
                            .transcribe_pcm(audio, true, Some(&session), &mut |_| {})
                            .ok()
                    })
            {
                row.text = recovered.text;
                row.words = recovered.words;
            }
            worker.asr.languages.observe(&session, &row.text);
            Ok(row.into_gateway())
        })
        .await
    }

    /// Offer provider speech engines beside the local ones. Bind once.
    pub fn bind_remote(&self, remote: Rc<dyn RemoteSpeech>) {
        let _ = self.remote.0.set(remote);
    }

    /// The provider port for `engine`, when it names a provider engine.
    fn remote_for(&self, engine: &str) -> Option<Result<&Rc<dyn RemoteSpeech>, ApiError>> {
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
            .transcribe(utterance.engine, wav.clone(), utterance.language)
            .await
        {
            Ok(text) => Ok(text),
            Err(_) if self.work.live_readiness().asr => {
                let worker = self.work.clone();
                let row =
                    blocking(move || worker.transcribe(asr::ENGINE, &wav, false, None, |_| {}))
                        .await?;
                Ok(row.text)
            }
            Err(error) => Err(error),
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

    /// The completion receiver is ready only after the native synth has returned.
    /// Drop the PCM stream to stop generation at the next native callback.
    pub fn start_live_speech(
        &self,
        text: String,
        voice: Option<String>,
        engine: Option<String>,
    ) -> Result<(LiveUpdates, tokio::sync::oneshot::Receiver<()>), ApiError> {
        if text.trim().is_empty() || text.encode_utf16().count() > 600 {
            return Err(failure("Invalid live speech text length"));
        }
        let worker = self.work.clone();
        let (tx, rx) = tokio::sync::mpsc::channel(8);
        let (complete, completion) = tokio::sync::oneshot::channel();
        let use_vox = match engine.as_deref() {
            Some(vox::ENGINE) => true,
            Some(zonos::ENGINE) => false,
            _ => vox::selected(),
        };
        let remote_text = text.clone();
        let local = move |worker: Arc<speech::Worker>, tx: Sender, complete: Complete| {
            tokio::task::spawn_blocking(move || {
                speak_local(&worker, use_vox, voice, &text, tx, complete)
            });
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
                tokio::task::spawn_local(async move {
                    let spoken = remote
                        .synthesize(work)
                        .await
                        .ok()
                        .and_then(|audio| speech::mono(&audio.bytes));
                    let Some((rate, samples)) = spoken else {
                        // The provider failed: speak the same text locally.
                        return local(worker, tx, complete);
                    };
                    let samples = asr::resample_borrowed(&samples, rate, LIVE_RATE);
                    for pcm in live_frames(&samples) {
                        if tx.send(Ok(LiveUpdate::Pcm { pcm })).await.is_err() {
                            break;
                        }
                    }
                    let _ = complete.send(());
                    let _ = tx.send(Ok(LiveUpdate::Done)).await;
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
            self.work.preload_recognizer();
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
        let id = assets::field(&row, "id");
        let license = assets::field(&row, "license");
        let attribution = assets::field(&row, "attribution");
        let _ = writeln!(out, "{id}  [{license}]\n  {attribution}");
        if let Some(notice) = row["notice"].as_str() {
            let _ = writeln!(out, "  Note: {notice}");
        }
        out.push('\n');
    }
    out.push_str("lid.176.ftz  [CC BY-SA 3.0]\n  fastText by Facebook AI Research (unchanged)\n  https://fasttext.cc/docs/en/language-identification.html\n  https://creativecommons.org/licenses/by-sa/3.0/\n");
    out
}

fn env_path(name: &str) -> Option<PathBuf> {
    let path = std::env::var_os(name).filter(|v| !v.is_empty())?;
    std::path::absolute(PathBuf::from(path)).ok()
}

fn nonce() -> io::Result<String> {
    use std::fmt::Write;
    let mut bytes = [0; 16];
    getrandom::fill(&mut bytes).map_err(|_| io::Error::other("Cannot generate a model work ID"))?;
    let mut hex = String::with_capacity(32);
    for byte in bytes {
        write!(hex, "{byte:02x}").expect("String cannot fail to write");
    }
    Ok(hex)
}

fn validate_speaker(job: &SpeechWork) -> Result<(), ApiError> {
    if job.engine == vox::ENGINE {
        vox::validate(job.voice.as_deref())
            .map_err(|message| ApiError::new(400, "invalid-request", message))?;
    }
    Ok(())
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

/// A client reads the transcription model state when it shows a voice control.
/// Start to open a ready recognition model then, so that the first recording does
/// not wait for the load.
fn preload(worker: &Arc<speech::Worker>, request: &SpeechModel, state: &Value) {
    if request.engine == asr::ENGINE && state["status"] == "ready" {
        worker.preload_recognizer();
    }
}

fn model(worker: &speech::Worker, request: &SpeechModel, prepare: bool) -> Value {
    if request.engine == vox::ENGINE {
        return if vox::executable().is_some() && vox::validate(request.voice.as_deref()).is_ok() {
            json!({"status":"ready"})
        } else {
            json!({"status":"failed","error":"Vox or its voice is unavailable"})
        };
    }
    let assets = &worker.assets;
    let needed = match worker.required(&request.engine, request.voice.as_deref()) {
        Ok(needed) => needed,
        Err(err) => return json!({"status":"failed", "error":err}),
    };
    // An opt-in asset that is not on disk yet takes on new terms when it downloads, so a
    // client must read those terms and accept them in the call that starts the download.
    let taking_terms = pending_terms(&needed, |row| assets.installed(row));
    if prepare {
        if !request.license_accepted
            && let Some(row) = taking_terms.first()
        {
            return json!({"status":"failed", "licenses":terms(&taking_terms),
                "error":format!("Accept {} before downloading {}.", assets::field(row, "license"), assets::field(row, "id"))});
        }
        for row in &needed {
            assets.start(row);
        }
    }
    let mut state = assets.state(&needed, false);
    if !taking_terms.is_empty()
        && let Some(obj) = state.as_object_mut()
    {
        obj.insert("licenses".to_owned(), terms(&taking_terms));
    }
    state
}

/// The opt-in assets that preparing now would download, whose terms this machine has not
/// taken on yet.
fn pending_terms<'a>(needed: &[&'a Value], installed: impl Fn(&Value) -> bool) -> Vec<&'a Value> {
    needed
        .iter()
        .copied()
        .filter(|row| row["is-opt-in"] == true && !installed(row))
        .collect()
}

/// The terms of those downloads: what a client shows before the first byte arrives.
fn terms(rows: &[&Value]) -> Value {
    Value::Array(
        rows.iter()
            .map(|row| {
                let mut term = json!({"asset": assets::field(row, "id"),
                    "license": assets::field(row, "license")});
                for (key, field) in [("notice", "notice"), ("source_url", "source-url")] {
                    if let Some(value) = row.get(field).and_then(Value::as_str)
                        && let Some(obj) = term.as_object_mut()
                    {
                        obj.insert(key.to_owned(), json!(value));
                    }
                }
                term
            })
            .collect(),
    )
}

impl Inference for NativeInference {
    fn generate(&self, input: vis_gateway_core::ports::LocalGeneration) -> ApiFuture<'_, Value> {
        Box::pin(self.generation.clone().run(input))
    }
    fn generation_models(&self) -> ApiFuture<'_, Value> {
        Box::pin(self.generation.clone().list())
    }

    fn decide(
        &self,
        request: vis_gateway_core::ports::LocalDecision,
    ) -> vis_gateway_core::ports::DecisionFuture<'_, Value> {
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

    fn speech_catalog(&self, direction: Direction) -> ApiFuture<'_, SpeechCatalog> {
        Box::pin(async move {
            let (catalog, key): (&[(&str, &str, bool)], _) = match direction {
                Direction::Transcribe => (
                    &[(asr::ENGINE, "GigaAM (local)", false)],
                    "VIS_SPEECH_TRANSCRIPTION_ENGINE",
                ),
                Direction::Synthesize => (
                    &[(zonos::ENGINE, "ZONOS3-Mini (local)", true)],
                    "VIS_SPEECH_SYNTHESIS_ENGINE",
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
            if direction == Direction::Synthesize && vox::executable().is_some() {
                engines.push(SpeechEngine {
                    id: vox::ENGINE.into(),
                    label: "VoxCPM2 (local)".into(),
                    voice_import: false,
                });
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

    fn speech_readiness(&self, request: SpeechModel) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            if remote_engine(&request.engine) {
                return Ok(json!({"status": "ready"}));
            }
            let state = model(&self.work, &request, false);
            preload(&self.work, &request, &state);
            Ok(state)
        })
    }

    fn prepare(&self, request: SpeechModel) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            if remote_engine(&request.engine) {
                return Ok(json!({"status": "ready"}));
            }
            let state = model(&self.work, &request, true);
            preload(&self.work, &request, &state);
            Ok(state)
        })
    }

    fn speech_models(&self) -> Option<Value> {
        Some(self.work.report())
    }

    fn submit(&self, work: SpeechBatch) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            let engine = match &work {
                SpeechBatch::Transcribe { engine, .. } => engine,
                SpeechBatch::Synthesize(work) => {
                    validate_speaker(work)?;
                    &work.engine
                }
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
            validate_speaker(&request)?;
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
                let ids = |direction| {
                    remote
                        .engines(direction)
                        .into_iter()
                        .map(|e| e.id)
                        .collect()
                };
                readiness.asr_providers = ids(Direction::Transcribe);
                readiness.tts_providers = ids(Direction::Synthesize);
            }
            Ok(readiness)
        })
    }

    fn dictation(
        &self,
        id: String,
        offset: usize,
        pcm: Vec<i16>,
        session: vis_gateway_core::ports::DictationSession,
    ) -> ApiFuture<'_, String> {
        let worker = self.work.clone();
        Box::pin(
            async move { blocking(move || worker.asr.dictation(id, offset, &pcm, &session)).await },
        )
    }

    fn live(&self, id: String, work: LiveWork) -> ApiFuture<'_, LiveUpdates> {
        let worker = self.work.clone();
        Box::pin(async move {
            let held = self.remote.1.borrow().contains_key(&id);
            let updates = match work {
                LiveWork::Synthesize { text, voice } => {
                    return self
                        .start_live_speech(text, voice, None)
                        .map(|(updates, _)| updates);
                }
                LiveWork::OpenAsr {
                    language,
                    engine: Some(engine),
                } if remote_engine(&engine) => {
                    if let Some(Err(error)) = self.remote_for(&engine) {
                        return Err(error);
                    }
                    let utterance = Utterance {
                        engine,
                        language,
                        pcm: Vec::new(),
                    };
                    self.remote.1.borrow_mut().insert(id, utterance);
                    vec![LiveUpdate::Opened]
                }
                LiveWork::FeedAsr { offset, pcm } if held => {
                    let start = offset as usize;
                    let end = start.saturating_add(pcm.len());
                    if end > MAX_LIVE_SAMPLES {
                        self.remote.1.borrow_mut().remove(&id);
                        return Err(failure("Invalid speech offset or sample limit"));
                    }
                    if let Some(utterance) = self.remote.1.borrow_mut().get_mut(&id) {
                        if utterance.pcm.len() < end {
                            utterance.pcm.resize(end, 0);
                        }
                        utterance.pcm[start..end].copy_from_slice(&pcm);
                    }
                    Vec::new()
                }
                LiveWork::FinishAsr if held => {
                    let utterance = self.remote.1.borrow_mut().remove(&id);
                    match utterance {
                        // A provider outage loses this utterance, not the session.
                        Some(utterance) => match self.transcribe_utterance(utterance).await {
                            Ok(text) => vec![LiveUpdate::Final { text }],
                            Err(_) => vec![LiveUpdate::Unheard],
                        },
                        None => vec![LiveUpdate::Aborted],
                    }
                }
                LiveWork::Abort if held => {
                    self.remote.1.borrow_mut().remove(&id);
                    vec![LiveUpdate::Aborted]
                }
                work => blocking(move || worker.live_asr(id, work)).await?,
            };
            Ok(Box::pin(futures_util::stream::iter(updates.into_iter().map(Ok))) as LiveUpdates)
        })
    }

    fn speech_job(&self, id: String) -> ApiFuture<'_, Option<Value>> {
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

    fn voices(&self, engine: String) -> ApiFuture<'_, Vec<Value>> {
        Box::pin(async move {
            if remote_engine(&engine) {
                return Ok(Vec::new());
            }
            Ok(self.work.voices(&engine))
        })
    }

    fn import_voice(&self, _engine: String, clip: VoiceClip) -> ApiFuture<'_, Value> {
        let work = self.work.clone();
        Box::pin(async move {
            tokio::task::spawn_blocking(move || work.voices.import(clip))
                .await
                .map_err(|_| failure("The voice worker failed"))?
                .map_err(|message| ApiError::new(400, "invalid-voice-clip", &message))
        })
    }

    fn update_voice(
        &self,
        _engine: String,
        id: String,
        changes: Value,
    ) -> ApiFuture<'_, Option<Value>> {
        let work = self.work.clone();
        Box::pin(async move { blocking(move || work.voices.update(&id, &changes)).await })
    }

    fn forget_voice(&self, _engine: String, id: String) -> ApiFuture<'_, bool> {
        let work = self.work.clone();
        Box::pin(async move { blocking(move || work.voices.forget(&id)).await })
    }

    fn voice_sample(&self, engine: String, id: String) -> ApiFuture<'_, Option<Audio>> {
        let work = self.work.clone();
        Box::pin(async move { blocking(move || work.sample(&engine, &id)).await })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A download of an opt-in model that is not on disk yet takes on new terms; every
    /// other asset downloads on its own.
    #[test]
    fn a_failed_provider_without_local_engines_reports_the_provider_error() {
        struct Down;
        impl RemoteSpeech for Down {
            fn engines(&self, _: Direction) -> Vec<SpeechEngine> {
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
        port.bind_remote(Rc::new(Down));
        let runtime = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap();
        let local = tokio::task::LocalSet::new();
        let (spoken, row) = local.block_on(&runtime, async {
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
            let id = job["id"].as_str().unwrap().to_owned();
            let mut row = Value::Null;
            for _ in 0..200 {
                row = port.speech_job(id.clone()).await.unwrap().unwrap();
                if row["is_done"] == true {
                    break;
                }
                tokio::task::yield_now().await;
            }
            (spoken, row)
        });
        assert!(spoken.is_err());
        assert_eq!(row["phase"], "failed");
        assert_eq!(row["error"], "quota");
        let _ = std::fs::remove_dir_all(home);
    }

    #[test]
    fn live_voice_sends_whole_utterances_and_frames_provider_speech() {
        use futures_util::StreamExt;
        use std::cell::RefCell;
        struct Live(RefCell<Vec<(usize, Option<String>)>>);
        impl RemoteSpeech for Live {
            fn engines(&self, _: Direction) -> Vec<SpeechEngine> {
                Vec::new()
            }
            fn transcribe(
                &self,
                _: String,
                wav: Vec<u8>,
                language: Option<String>,
            ) -> ApiFuture<'_, String> {
                let samples = speech::mono(&wav).map_or(0, |(_, pcm)| pcm.len());
                self.0.borrow_mut().push((samples, language));
                Box::pin(async { Ok("cześć".into()) })
            }
            fn synthesize(&self, _: SpeechWork) -> ApiFuture<'_, Audio> {
                // 0.1 s at 16 kHz must come out as 0.1 s at 24 kHz.
                Box::pin(async { speech::wav(16_000, &[0.25; 1_600]).map_err(failure) })
            }
        }
        let home = std::env::temp_dir().join(format!("vis-remote-live-{}", std::process::id()));
        let port = NativeInference::open(&home);
        let live = Rc::new(Live(RefCell::default()));
        port.bind_remote(live.clone());
        let runtime = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap();
        let local = tokio::task::LocalSet::new();
        let (opened, empty_feed, finals, frames) = local.block_on(&runtime, async {
            let collect = |updates: LiveUpdates| updates.map(Result::unwrap).collect::<Vec<_>>();
            let id = || "voice/1".to_owned();
            let opened = collect(
                port.live(
                    id(),
                    LiveWork::OpenAsr {
                        language: Some("pl".into()),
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
                .start_live_speech(
                    "Dzień dobry".into(),
                    None,
                    Some("openai/gpt-4o-mini-tts".into()),
                )
                .unwrap();
            (opened, empty_feed, finals, collect(speech).await)
        });
        assert!(matches!(opened[..], [LiveUpdate::Opened]));
        assert_eq!(empty_feed, 0);
        assert!(matches!(&finals[..], [LiveUpdate::Final { text }] if text == "cześć"));
        assert_eq!(*live.0.borrow(), [(960, Some("pl".to_owned()))]);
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
        use std::cell::RefCell;
        struct Fake(RefCell<Vec<String>>);
        impl RemoteSpeech for Fake {
            fn engines(&self, direction: Direction) -> Vec<SpeechEngine> {
                (direction == Direction::Synthesize)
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
                self.0.borrow_mut().push(work.engine);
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
        let fake = Rc::new(Fake(RefCell::default()));
        port.bind_remote(fake.clone());
        let runtime = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap();
        let (synth, asr, audio) = runtime.block_on(async {
            (
                port.speech_catalog(Direction::Synthesize).await.unwrap(),
                port.speech_catalog(Direction::Transcribe).await.unwrap(),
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
        assert_eq!(ids.first(), Some(&zonos::ENGINE));
        assert!(ids.contains(&"openai/gpt-4o-mini-tts"));
        assert!(asr.engines.iter().all(|e| !remote_engine(&e.id)));
        assert_eq!(audio.bytes, b"RIFF");
        assert_eq!(*fake.0.borrow(), ["openai/gpt-4o-mini-tts"]);
        let _ = std::fs::remove_dir_all(home);
    }

    #[test]
    fn only_an_uninstalled_opt_in_asset_asks_for_terms_first() {
        let terms_row = json!({"id":"optional-3","license":"OpenRAIL-M",
            "notice":"Preset voices only.","source-url":"https://example.com/optional",
            "is-opt-in": true});
        let installed = json!({"id":"optional-2","license":"OpenRAIL-M","is-opt-in": true});
        let plain = json!({"id":"gigaam","license":"MIT"});
        let needed = [&terms_row, &installed, &plain];
        let asked = pending_terms(&needed, |row| row["id"] == "optional-2");
        assert_eq!(asked.len(), 1);
        assert_eq!(assets::field(asked[0], "id"), "optional-3");
        assert_eq!(
            terms(&asked),
            json!([{"asset":"optional-3","license":"OpenRAIL-M",
                "notice":"Preset voices only.","source_url":"https://example.com/optional"}])
        );
        assert_eq!(terms(&[]), json!([]));
    }

    #[test]
    fn offline_vox_speech() {
        if std::env::var("VIS_INFERENCE_TEST_VOX").as_deref() != Ok("1") {
            return;
        }
        let home = env_path("VIS_INFERENCE_TEST_HOME").expect("set the test home");
        let port = NativeInference::open(&home);
        let runtime = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap();
        let audio = runtime.block_on(async {
            let catalog = port.speech_catalog(Direction::Synthesize).await.unwrap();
            assert!(catalog.engines.iter().any(|e| e.id == "vox-local"));
            assert_eq!(port.work.live_readiness().tts, Some("vox-local"));
            assert_eq!(port.work.live_tts().unwrap(), vox::DARKMAN);
            let voices = port.voices(vox::ENGINE.into()).await.unwrap();
            assert_eq!(
                voices,
                [
                    json!({"id":"darkman","name":"Darkman"}),
                    json!({"id":"gosia","name":"Gosia"}),
                ]
            );
            let invalid = SpeechWork {
                engine: vox::ENGINE.into(),
                voice: Some("missing".into()),
                text: "Próba.".into(),
                seed: None,
                language: None,
            };
            assert_eq!(
                port.synthesize(invalid.clone()).await.unwrap_err().status,
                400
            );
            assert_eq!(
                port.submit(SpeechBatch::Synthesize(invalid))
                    .await
                    .unwrap_err()
                    .status,
                400
            );
            port.synthesize(SpeechWork {
                engine: "vox-local".into(),
                voice: None,
                text: "Zaraz do ciebie wrócę.".into(),
                seed: Some(4200),
                language: Some("pl".into()),
            })
            .await
            .unwrap()
        });
        let (rate, channels, pcm) = speech::pcm_wave(&audio.bytes).unwrap();
        assert_eq!((rate, channels), (48000, 1));
        assert!(pcm.len() > 48000 && pcm.iter().any(|v| *v != 0));
        runtime.block_on(async {
            use futures_util::StreamExt;
            let cases = [
                ("Zaraz do ciebie wrócę.", vox::GOSIA),
                ("Zaraz do ciebie wrócę.", vox::DARKMAN),
            ];
            for (text, voice) in cases {
                let (mut updates, complete) = port
                    .start_live_speech(text.into(), Some(voice.into()), Some(vox::ENGINE.into()))
                    .unwrap();
                let mut samples = 0;
                let mut done = false;
                while let Some(update) = updates.next().await {
                    assert!(!done);
                    match update.unwrap() {
                        LiveUpdate::Pcm { pcm } => samples += pcm.len(),
                        LiveUpdate::Done => done = true,
                        _ => panic!("Unexpected voice event"),
                    }
                }
                complete.await.unwrap();
                assert!(done && samples > 12000);
            }
        });
        assert!(
            port.work.report()["models"]
                .as_array()
                .unwrap()
                .contains(&json!("vox-local"))
        );
    }

    #[test]
    fn offline_live_zonos() {
        if std::env::var("VIS_INFERENCE_TEST_LIVE_ZONOS").as_deref() != Ok("1") {
            return;
        }
        let home = env_path("VIS_INFERENCE_TEST_HOME").expect("set the test home");
        let port = NativeInference::open(&home);
        let caps = port.work.live_readiness().capabilities();
        assert_eq!(caps["available"], true);
        assert_eq!(caps["engines"]["tts"]["engine"], zonos::ENGINE);
        port.work
            .prepare_live(true, true)
            .expect("prepare local voice");
        let mut audio = Vec::new();
        port.work
            .tts_stream(false, None, "Hello there.", 24_000, &|| false, &mut |pcm| {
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
                    engine: crate::zonos::ENGINE.into(),
                    voice: None,
                    text: "This is a local voice.".into(),
                    seed: None,
                    language: Some("en".into()),
                },
                |_| {},
            )
            .expect("render installed ZONOS3 model")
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
            let result = port
                .decisions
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
                .expect("predict with the pinned Q8 model");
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
                let result = port
                    .decisions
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
                    .expect("predict with the installed Liquid model");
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
