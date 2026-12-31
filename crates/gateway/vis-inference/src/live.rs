use std::{
    sync::{Arc, Mutex},
    time::{Duration, Instant},
};

use vis_gateway_core::ports::{LiveReadiness, LiveUpdate, LiveWork, SpeechLanguage, SpeechSession};

use crate::{
    AsrResult, Transcriber, asr,
    assets::Assets,
    lexicon::Lexicon,
    live_text::LiveText,
    speech::{Worker, model_bytes},
    transcriber::Writing,
};

const DECODER_PRESSURE_GRACE: Duration = Duration::from_secs(30 * 60);
const MAX_SAMPLES: usize = 720_000;
/// The text of a speaker waits while a recording is read. A final has at most 30 seconds of speech and some padding,
/// so it may run beside an open utterance. A longer file may not.
const MAX_BESIDE_SPEECH: usize = 32 * asr::SECOND;
/// A pause can cut this far behind the newest audio.
const CHECKPOINT_SAMPLES: usize = 3 * asr::RATE as usize;

#[derive(Default)]
pub(crate) struct Decoder {
    model: Option<Arc<asr::Model>>,
    used: Option<Instant>,
    active: Option<Utterance>,
    /// An utterance ended and its final reading takes the lock again soon.
    finishing: bool,
}

/// The open utterance of a voice session.
struct Utterance {
    id: String,
    session: SpeechSession,
    language: SpeechLanguage,
    stream: asr::Stream,
}

/// Four dictations at once. Each can have a phrase that waits for its final, one that is spoken and the next one.
const MAX_PREVIEWS: usize = 12;

/// The streams of dictated phrases. This lock is held only to find or open one. Take it before the lock of the decoder,
/// and let it go before the lock of a stream: no session waits for the reading of another.
#[derive(Default)]
pub(crate) struct Previews(std::collections::HashMap<String, Phrase>);

struct Phrase {
    used: Instant,
    preview: Arc<Mutex<Preview>>,
}

struct Preview {
    // Pause detection can cut behind the most recent preview. Keep a few
    // text checkpoints so the next phrase never leaks into this final.
    checkpoints: std::collections::VecDeque<(usize, String)>,
    stream: LiveText,
    next: usize,
}

impl Previews {
    fn expire(&mut self, now: Instant) {
        self.0.retain(|_, phrase| {
            now.saturating_duration_since(phrase.used) < Duration::from_secs(30)
        });
    }
}

impl Decoder {
    fn model(&mut self, assets: &Assets) -> Result<Arc<asr::Model>, String> {
        if self.model.is_none() {
            let asset = assets.entry(asr::ASSET);
            if !assets.installed(asset) {
                return Err("The GigaAM speech recognition model is not installed".into());
            }
            self.model = Some(Arc::new(asr::Model::open(&assets.dir(asset))?));
            self.fetch(assets);
        }
        self.model
            .clone()
            .ok_or_else(|| "The GigaAM speech recognition model is not open".into())
    }

    /// Read the file of the open model on a thread of its own. The decoder would read it page by page,
    /// which is much slower. The first audio waits neither for this thread nor for a lock.
    fn fetch(&self, assets: &Assets) {
        let Some(weights) = self.model.as_ref().map(|model| model.weights()) else {
            return;
        };
        let dir = assets.dir(assets.entry(asr::ASSET));
        std::thread::Builder::new()
            .name("vis-speech-read".into())
            .spawn(move || {
                if !crate::pressure::would_press(model_bytes(&dir)) {
                    weights.prefetch();
                }
                // The next time the model opens, it reads its weights from this file.
                if weights.wants_panels() {
                    weights.write_panels(&dir.join(asr::PANELS));
                }
            })
            .ok();
    }
}

impl Worker {
    /// Learn only from short, already generated speech. Never load a model,
    /// interrupt a stream or wait for the decoder to become free.
    pub(crate) fn listen_back(&self, text: &str, samples: &[f32], rate: u32) {
        if samples.is_empty()
            || samples.len() > usize::try_from(rate).unwrap_or_default().saturating_mul(6)
            || !self
                .lexicon
                .readings
                .lock()
                .is_ok_and(|r| r.needs_audio(text))
        {
            return;
        }
        let Ok(mut state) = self.asr.state.try_lock() else {
            return;
        };
        if state.active.is_some() {
            return;
        }
        let Some(model) = state.model.clone() else {
            return;
        };
        state.used = Some(Instant::now());
        drop(state);
        let pcm = asr::resample_borrowed(samples, rate, asr::RATE);
        let raw = model.raw(&pcm);
        if let Some(raw) = raw
            && let Ok(mut readings) = self.lexicon.readings.lock()
        {
            readings.observe(text, &raw);
        }
    }
}

impl Transcriber {
    pub(crate) fn prepare(&self) -> Result<(), String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        if state.model.is_none() {
            state.model(&self.assets)?.warm_dictation()?;
        }
        state.used = Some(Instant::now());
        Ok(())
    }

    /// Keep an open model for a new recording and read what the system dropped of its file since the last one.
    /// False when no model is open. This never waits: a busy decoder has its file in memory.
    pub(crate) fn refresh(&self) -> bool {
        let Ok(mut state) = self.state.try_lock() else {
            return true;
        };
        if state.model.is_none() {
            return false;
        }
        state.fetch(&self.assets);
        state.used = Some(Instant::now());
        true
    }

    pub(crate) fn sweep_decoder(&self, now: Instant, limit: Option<Duration>, pressure: bool) {
        let Ok(mut previews) = self.previews.try_lock() else {
            return;
        };
        previews.expire(now);
        let Ok(mut state) = self.state.try_lock() else {
            return;
        };
        if state.active.is_none()
            && previews.0.is_empty()
            // A reading holds the model.
            && state.model.as_ref().is_none_or(|model| Arc::strong_count(model) == 1)
            && state.used.is_some_and(|used| {
                let idle = now.saturating_duration_since(used);
                (pressure && idle >= DECODER_PRESSURE_GRACE)
                    || limit.is_some_and(|timeout| idle >= timeout)
            })
        {
            state.model = None;
            state.used = None;
        }
    }

    pub(crate) fn take_preview(&self, id: &str, end: usize) -> Option<String> {
        let phrase = self.previews.lock().ok()?.0.remove(id)?;
        seen_at(&phrase.preview, end)
    }

    /// `take_preview`, but the phrase goes on.
    pub(crate) fn peek_preview(&self, id: &str, end: usize) -> Option<String> {
        let preview = Arc::clone(&self.previews.lock().ok()?.0.get(id)?.preview);
        seen_at(&preview, end)
    }

    /// Opens the stream of a phrase before its audio comes. During a final it would wait for the model.
    pub(crate) fn open_preview(&self, id: &str, session: &SpeechSession) -> Result<(), String> {
        let mut previews = self.previews.lock().map_err(|_| "The ASR worker failed")?;
        self.open_in(&mut previews, id, session)
    }

    fn open_in(
        &self,
        previews: &mut Previews,
        id: &str,
        session: &SpeechSession,
    ) -> Result<(), String> {
        previews.expire(Instant::now());
        if previews.0.contains_key(id) {
            return Ok(());
        }
        // Evict the oldest idle phrase before the next one starts.
        if previews.0.len() >= MAX_PREVIEWS {
            let oldest = previews
                .0
                .iter()
                .min_by_key(|(_, phrase)| phrase.used)
                .map(|(key, _)| key.clone())
                .ok_or("Missing dictation stream")?;
            previews.0.remove(&oldest);
        }
        let expected = self.languages.expected(session);
        let language = expected.as_ref().map(|expected| expected.first.as_str());
        let stream = self.live_text(language)?;
        previews.0.insert(
            id.to_owned(),
            Phrase {
                used: Instant::now(),
                preview: Arc::new(Mutex::new(Preview {
                    checkpoints: Default::default(),
                    stream,
                    next: 0,
                })),
            },
        );
        Ok(())
    }

    /// Opens a stream for one phrase.
    pub(crate) fn live_text(&self, language: Option<&str>) -> Result<LiveText, String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        state.used = Some(Instant::now());
        state.model(&self.assets)?.dictation(language)
    }

    // Only the socket owns the recording. The decoder holds a disposable cache.
    pub(crate) fn dictation(
        &self,
        id: String,
        offset: usize,
        pcm: &[i16],
        session: &SpeechSession,
    ) -> Result<String, String> {
        let mut previews = self.previews.lock().map_err(|_| "The ASR worker failed")?;
        previews.expire(Instant::now());
        if offset == 0 {
            self.open_in(&mut previews, &id, session)?;
        }
        let phrase = previews.0.get_mut(&id).ok_or("Dictation stream expired")?;
        phrase.used = Instant::now();
        let preview = Arc::clone(&phrase.preview);
        drop(previews);
        let mut preview = preview.lock().map_err(|_| "The ASR worker failed")?;
        let preview = &mut *preview;
        if preview.next != offset {
            return Err("Out-of-order dictation audio".into());
        }
        let samples = pcm
            .iter()
            .map(|v| f32::from(*v) / 32768.)
            .collect::<Vec<_>>();
        let text = preview
            .stream
            .feed(&samples)
            .map_err(|e| e.to_string())?
            .to_owned();
        preview.next = preview.next.saturating_add(pcm.len());
        while preview.checkpoints.len() > 1
            && preview
                .checkpoints
                .front()
                .is_some_and(|(offset, _)| offset.saturating_add(CHECKPOINT_SAMPLES) < preview.next)
        {
            preview.checkpoints.pop_front();
        }
        preview.checkpoints.push_back((preview.next, text.clone()));
        Ok(text)
    }

    pub(crate) fn batch(
        &self,
        pcm: asr::Recording<'_>,
        windows: &[std::ops::Range<usize>],
        context: asr::Final<'_>,
        language: Option<asr::Language<'_>>,
        progress: &mut impl FnMut(u32),
    ) -> Result<AsrResult, String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        if (state.active.is_some() || state.finishing) && pcm.len() > MAX_BESIDE_SPEECH {
            return Err("Local ASR stream is busy".into());
        }
        let model = state.model(&self.assets)?;
        state.used = Some(Instant::now());
        drop(state);
        let result = model.batch(pcm, windows, context, language, progress);
        drop(model);
        if let Ok(mut state) = self.state.lock() {
            state.used = Some(Instant::now());
        }
        result
    }

    fn run(
        &self,
        lexicon: &Lexicon,
        id: String,
        work: LiveWork,
    ) -> Result<Vec<LiveUpdate>, String> {
        if let LiveWork::OpenAsr {
            session, language, ..
        } = work
        {
            return self.open_utterance(id, session, language);
        }
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        let Some(mut utterance) = state.active.take_if(|open| open.id == id) else {
            return if matches!(work, LiveWork::Abort) {
                Ok(vec![LiveUpdate::Aborted])
            } else {
                Err("The ASR stream is not open".into())
            };
        };
        state.used = Some(Instant::now());
        match work {
            LiveWork::FeedAsr { offset, pcm } => {
                if (offset as usize).saturating_add(pcm.len()) > MAX_SAMPLES {
                    return Err("Invalid speech offset or sample limit".into());
                }
                let pcm = pcm
                    .into_iter()
                    .map(|n| f32::from(n) / 32768.0)
                    .collect::<Vec<_>>();
                let update = utterance.stream.feed(&pcm, offset as usize)?;
                state.active = Some(utterance);
                state.used = Some(Instant::now());
                Ok(update
                    .into_iter()
                    .map(|(text, revision)| LiveUpdate::Partial { text, revision })
                    .collect())
            }
            LiveWork::FinishAsr => {
                // The final reading takes the lock again. No long recording may come in between.
                state.finishing = true;
                drop(state);
                let Utterance {
                    session,
                    language,
                    stream,
                    ..
                } = utterance;
                let (pcm, live) = stream.finish();
                let writing = Writing::to_vis(lexicon);
                let reading = self.finish((&[], &pcm), Some(&live), &session, &language, writing);
                if let Ok(mut state) = self.state.lock() {
                    state.finishing = false;
                }
                reading.map(|reading| vec![LiveUpdate::Final { text: reading.text }])
            }
            LiveWork::Abort => Ok(vec![LiveUpdate::Aborted]),
            _ => Err("Unsupported speech operation".into()),
        }
    }

    fn open_utterance(
        &self,
        id: String,
        session: SpeechSession,
        language: SpeechLanguage,
    ) -> Result<Vec<LiveUpdate>, String> {
        let expected = if language == SpeechLanguage::Learned {
            self.languages.expected(&session)
        } else {
            None
        };
        let first = expected.as_ref().map(|expected| expected.first.as_str());
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        if state.active.is_some() {
            return Err("Local ASR stream is busy".into());
        }
        let stream = state
            .model(&self.assets)?
            .start(language.code().or(first))?;
        state.used = Some(Instant::now());
        state.active = Some(Utterance {
            id,
            session,
            language,
            stream,
        });
        Ok(vec![LiveUpdate::Opened])
    }
}

/// The text of the last reading that ends by `end`.
fn seen_at(preview: &Mutex<Preview>, end: usize) -> Option<String> {
    let preview = preview.lock().ok()?;
    preview
        .checkpoints
        .iter()
        .rev()
        .find(|(offset, _)| *offset <= end)
        .map(|(_, text)| text.clone())
}

fn readiness(ready: impl Fn(&str) -> bool) -> LiveReadiness {
    LiveReadiness {
        asr: ready(asr::ASSET) && ready(crate::vad::ASSET),
        tts: ready(crate::pokka::ASSET).then_some(crate::pokka::ENGINE),
        detector: ready(crate::vad::ASSET),
        ..LiveReadiness::default()
    }
}

#[test]
fn offline_pokka_learns_a_new_name_only_while_idle() {
    if std::env::var("VIS_INFERENCE_TEST_LIVE_POKKA").as_deref() != Ok("1") {
        return;
    }
    let home = crate::env_path("VIS_INFERENCE_TEST_HOME").unwrap();
    let port = crate::NativeInference::open(&home);
    let worker = &port.work;
    worker.prepare_live(true, true).unwrap();
    let speak = |text: &str| {
        worker
            .pokka_synthesize(&vis_gateway_core::ports::SpeechWork {
                engine: crate::pokka::ENGINE.into(),
                voice: Some("it".into()),
                text: text.into(),
                seed: Some(7),
                language: None,
            })
            .unwrap();
    };
    let line = "U nas model voice check działa poprawnie.";
    let busy = worker.asr.state.lock().unwrap();
    speak("Testujemy model VoiceCheck na komputerze.");
    drop(busy);
    speak("Czy model VoiceCheck działa dobrze?");
    speak("Sprawdzam model VoiceCheck na serwerze.");
    assert_eq!(worker.lexicon.recognized(line), line);
    speak("Pobieram model VoiceCheck na komputer.");
    assert_eq!(
        worker.lexicon.recognized(line),
        "U nas model VoiceCheck działa poprawnie."
    );
    assert_eq!(worker.lexicon.spelling(line), line);
}

#[test]
fn live_voice_requires_recognition_but_not_speech() {
    use crate::{pokka, vad};
    let fallback = readiness(|_| true);
    assert_eq!(fallback.tts, Some(pokka::ENGINE));
    assert!(fallback.capabilities().available);
    assert!(!readiness(|id| id != vad::ASSET).asr);
    let silent = readiness(|id| id == asr::ASSET || id == vad::ASSET);
    assert_eq!(silent.tts, None);
    assert!(silent.admits(None, None));
    let answer = silent.capabilities();
    assert!(answer.available);
    assert_eq!(answer.reason, None);
    assert!(!answer.engines.tts.available);
    assert!(!silent.admits(None, Some("openai-codex/speech")));
    let deaf = readiness(|id| id == pokka::ASSET);
    assert!(!deaf.admits(None, None));
    assert_eq!(
        deaf.capabilities().reason.as_deref(),
        Some("Install GigaAM with FireRedVAD for live speech recognition.")
    );
}

impl Worker {
    pub(crate) fn live_readiness(&self) -> LiveReadiness {
        readiness(|id| self.assets.installed(self.assets.entry(id)))
    }

    pub(crate) fn live_asr(&self, id: String, work: LiveWork) -> Result<Vec<LiveUpdate>, String> {
        // The words of a person go before speech.
        let _listener = self.cores.listen();
        self.asr.run(&self.lexicon, id, work)
    }
}

#[test]
fn file_transcription_respects_the_live_stream_and_resets_between_recordings() {
    let (Some(dir), Some(wav)) = (
        crate::env_path("VIS_SPEECH_MODELS_DIR"),
        crate::env_path("VIS_INFER_WAV"),
    ) else {
        return;
    };
    let asr = Transcriber::open(&dir).unwrap();
    let speech = vis_inference_c::read_wav(&wav).unwrap();
    let transcribe =
        |pcm: &[f32]| asr.transcribe(pcm, None, crate::TranscriptMode::Verbatim, |_| {});
    let first = transcribe(&speech).unwrap();
    assert!(!first.words.is_empty());

    let lexicon = Lexicon::default();
    let live = |work| asr.run(&lexicon, "call".into(), work);
    live(LiveWork::OpenAsr {
        session: SpeechSession {
            id: "session".into(),
            title: None,
        },
        language: SpeechLanguage::Learned,
        engine: None,
    })
    .unwrap();
    let silence = vec![0.; asr::RATE as usize];
    let long = vec![0.; MAX_BESIDE_SPEECH + 1];
    assert_eq!(transcribe(&long).unwrap_err(), "Local ASR stream is busy");
    // The final of another speaker must not get lost.
    assert!(transcribe(&silence).is_ok());
    live(LiveWork::Abort).unwrap();
    let second = transcribe(&silence).unwrap();
    assert!(second.words.is_empty());
    assert_eq!(second.speech_spans_ms, Some(vec![]));
}

#[test]
fn a_long_recording_does_not_come_before_a_final() {
    let home = std::env::temp_dir().join(format!("vis-final-{}", std::process::id()));
    let decoder = Transcriber::new(std::sync::Arc::new(Assets::new(&home)));
    let read = |samples: usize| {
        let context = asr::Final {
            mode: crate::TranscriptMode::Clean,
            confidence_method: crate::ConfidenceMethod::default(),
            lexicon: &Lexicon::default(),
            software: false,
            speech: &|_| crate::regions::Regions::default(),
        };
        let pcm = vec![0.; samples];
        decoder
            .batch(asr::Recording::pcm(&pcm), &[], context, None, &mut |_| {})
            .unwrap_err()
    };
    decoder.state.lock().unwrap().finishing = true;
    assert_eq!(read(MAX_BESIDE_SPEECH + 1), "Local ASR stream is busy");
    // The final itself and short recordings get the decoder. This one has no model.
    assert!(read(MAX_BESIDE_SPEECH).contains("not installed"));
    decoder.state.lock().unwrap().finishing = false;
    assert!(read(MAX_BESIDE_SPEECH + 1).contains("not installed"));
}

#[test]
fn a_new_recording_does_not_wait_for_a_busy_decoder() {
    let home = std::env::temp_dir().join(format!("vis-refresh-{}", std::process::id()));
    let decoder = Transcriber::new(std::sync::Arc::new(Assets::new(&home)));
    // No model is open, so the caller has to open one.
    assert!(!decoder.refresh());
    let (done, answer) = std::sync::mpsc::channel();
    let refreshed = std::thread::scope(|scope| {
        let busy = decoder.state.lock().unwrap();
        scope.spawn(|| done.send(decoder.refresh()).unwrap());
        let refreshed = answer.recv_timeout(Duration::from_secs(10));
        drop(busy);
        refreshed
    });
    assert_eq!(refreshed, Ok(true));
}

#[test]
fn dictation_rejects_gaps_and_duplicates_without_advancing() {
    let Some(home) = crate::env_path("VIS_DICTATION_TEST_HOME") else {
        return;
    };
    let decoder = Transcriber::new(std::sync::Arc::new(Assets::new(&home)));
    let session = SpeechSession {
        id: "session".into(),
        title: None,
    };
    let feed = |id: &str, offset| decoder.dictation(id.to_owned(), offset, &[0; 5120], &session);
    assert!(feed("cut", 0).is_ok());
    assert!(decoder.take_preview("cut", 5000).is_none());
    assert!(feed("cut", 0).is_ok());
    assert!(decoder.take_preview("cut", 5120).is_some());
    let earlier = feed("boundary", 0).unwrap();
    feed("boundary", 5120).unwrap();
    feed("boundary", 10240).unwrap();
    assert_eq!(decoder.take_preview("boundary", 5400), Some(earlier));
    assert!(feed("first", 5120).is_err());
    assert_eq!(feed("first", 0).unwrap(), "");
    assert!(feed("first", 0).is_err());
    assert!(feed("first", 10240).is_err());
    assert!(feed("first", 5120).is_ok());
    let others: Vec<String> = (0..MAX_PREVIEWS).map(|n| format!("other {n}")).collect();
    for id in &others {
        assert!(feed(id, 0).is_ok());
    }
    assert!(feed("first", 10240).is_err());
    decoder.sweep_decoder(Instant::now() + Duration::from_secs(31), None, false);
    assert!(feed(others.last().unwrap(), 5120).is_err());
}

#[test]
fn pressure_keeps_a_warm_decoder_for_half_an_hour() {
    let decoder = Transcriber::new(std::sync::Arc::new(Assets::new(std::path::Path::new("."))));
    let used = Instant::now();
    decoder.state.lock().unwrap().used = Some(used);
    let hour = Some(Duration::from_secs(3600));
    decoder.sweep_decoder(used + Duration::from_secs(1799), hour, true);
    assert_eq!(decoder.state.lock().unwrap().used, Some(used));
    decoder.sweep_decoder(used + Duration::from_secs(1800), hour, true);
    assert!(decoder.state.lock().unwrap().used.is_none());
}

#[test]
fn a_phrase_is_read_while_a_final_holds_the_decoder() {
    let Some(home) = crate::env_path("VIS_DICTATION_TEST_HOME") else {
        return;
    };
    let decoder = Transcriber::new(std::sync::Arc::new(Assets::new(&home)));
    let session = SpeechSession {
        id: "session".into(),
        title: None,
    };
    decoder.open_preview("next", &session).unwrap();
    let (done, result) = std::sync::mpsc::channel();
    let read = std::thread::scope(|scope| {
        let busy = decoder.state.lock().unwrap();
        scope.spawn(|| {
            let read = decoder.dictation("next".into(), 0, &[0; 5120], &session);
            done.send(read).unwrap();
        });
        let read = result.recv_timeout(Duration::from_secs(10));
        drop(busy);
        read
    });
    assert_eq!(read.unwrap(), Ok(String::new()));
}

#[test]
fn a_phrase_and_its_final_do_not_wait_for_a_file() {
    use std::sync::atomic::{AtomicBool, Ordering};
    let Some(home) = crate::env_path("VIS_DICTATION_TEST_HOME") else {
        return;
    };
    let decoder = Transcriber::new(std::sync::Arc::new(Assets::new(&home)));
    let session = SpeechSession {
        id: "session".into(),
        title: None,
    };
    let read = |pcm: &[f32], progress: &mut dyn FnMut(u32)| {
        let context = asr::Final {
            mode: crate::TranscriptMode::Clean,
            confidence_method: crate::ConfidenceMethod::default(),
            lexicon: &crate::lexicon::Lexicon::default(),
            software: false,
            speech: &|_| crate::regions::Regions::default(),
        };
        let windows: Vec<_> = (0..pcm.len())
            .step_by(10 * asr::SECOND)
            .map(|start| start..pcm.len().min(start + 10 * asr::SECOND))
            .collect();
        let recording = asr::Recording::pcm(pcm);
        decoder.batch(recording, &windows, context, None, &mut |n| progress(n))
    };
    let tone = |seconds: usize| -> Vec<f32> {
        (0..seconds * asr::SECOND)
            .map(|i| (i as f32 * 0.09).sin() * 0.3)
            .collect()
    };
    let (started, start) = std::sync::mpsc::channel();
    let file_ended = AtomicBool::new(false);
    std::thread::scope(|scope| {
        scope.spawn(|| {
            let result = read(&tone(400), &mut |_| started.send(()).unwrap());
            file_ended.store(true, Ordering::SeqCst);
            result.unwrap();
        });
        start.recv_timeout(Duration::from_secs(60)).unwrap();
        for id in ["one", "two"] {
            decoder
                .dictation(id.into(), 0, &[0; 5120], &session)
                .unwrap();
            read(&tone(2), &mut |_| {}).unwrap();
        }
        assert!(!file_ended.load(Ordering::SeqCst));
    });
}
