use std::time::{Duration, Instant};

use vis_gateway_core::ports::{DictationSession, LiveReadiness, LiveUpdate, LiveWork};

use crate::{AsrResult, Transcriber, asr, assets::Assets, speech::Worker};

const DECODER_PRESSURE_GRACE: Duration = Duration::from_secs(30 * 60);
const MAX_SAMPLES: usize = 720_000;

#[derive(Default)]
pub(crate) struct Decoder {
    model: Option<asr::Model>,
    used: Option<Instant>,
    active: Option<(String, asr::Stream)>,
    previews: std::collections::HashMap<String, Preview>,
}

// Align only the preview decoder. The socket and final keep the original PCM
// and offsets. Bound the wait for quiet speakers to two seconds.
#[derive(Default)]
struct PreviewStart {
    pending: Vec<i16>,
    started: bool,
}

impl PreviewStart {
    fn push(&mut self, pcm: &[i16]) -> Vec<i16> {
        if self.started {
            return pcm.to_vec();
        }
        let limit = 2 * asr::RATE as usize;
        let attack = pcm
            .iter()
            .take(limit - self.pending.len())
            .position(|v| v.unsigned_abs() >= 820)
            .map(|index| self.pending.len() + index);
        self.pending.extend_from_slice(pcm);
        if attack.is_none() && self.pending.len() < limit {
            return Vec::new();
        }
        self.started = true;
        let mut samples = std::mem::take(&mut self.pending);
        if let Some(start) = attack {
            let window = asr::LIVE_CHUNK_MS as usize * asr::RATE as usize / 1000;
            let pad = (window + window / 2 - start % window) % window;
            samples.resize(samples.len() + pad, 0);
            samples.rotate_right(pad);
        }
        samples
    }
}

struct Preview {
    start: PreviewStart,
    // Pause detection can cut behind the most recent preview. Keep a few
    // text checkpoints so the next phrase never leaks into this final.
    checkpoints: std::collections::VecDeque<(usize, String)>,
    stream: vis_inference_c::Stream,
    next: usize,
    used: Instant,
}

impl Decoder {
    fn expire_previews(&mut self, now: Instant) {
        self.previews.retain(|_, preview| {
            now.saturating_duration_since(preview.used) < Duration::from_secs(30)
        });
    }

    fn model(&mut self, assets: &Assets) -> Result<&mut asr::Model, String> {
        if self.model.is_none() {
            let asset = assets.entry(asr::ASSET);
            if !assets.installed(asset) {
                return Err("The GigaAM speech recognition model is not installed".into());
            }
            self.model = Some(asr::Model::open(&assets.dir(asset))?);
        }
        Ok(self.model.as_mut().expect("model was opened"))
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
        let Some(model) = &state.model else { return };
        let pcm = asr::resample_borrowed(samples, rate, asr::RATE);
        let raw = model.raw(&pcm);
        state.used = Some(Instant::now());
        drop(state);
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

    pub(crate) fn sweep_decoder(&self, now: Instant, limit: Option<Duration>, pressure: bool) {
        let Ok(mut state) = self.state.try_lock() else {
            return;
        };
        state.expire_previews(now);
        if state.active.is_none()
            && state.previews.is_empty()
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
        let mut state = self.state.lock().ok()?;
        let preview = state.previews.remove(id)?;
        preview
            .checkpoints
            .into_iter()
            .rev()
            .find(|(offset, _)| *offset <= end)
            .map(|(_, text)| text)
    }

    // Only the socket owns the recording. The decoder holds a disposable cache.
    pub(crate) fn dictation(
        &self,
        id: String,
        offset: usize,
        pcm: &[i16],
        session: &DictationSession,
    ) -> Result<String, String> {
        let hint = if offset == 0 {
            self.languages.hint(session)
        } else {
            None
        };
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        state.expire_previews(Instant::now());
        if offset == 0 && !state.previews.contains_key(&id) {
            // Evict the oldest idle phrase before the next one starts.
            if state.previews.len() >= 4 {
                let oldest = state
                    .previews
                    .iter()
                    .min_by_key(|(_, preview)| preview.used)
                    .map(|(key, _)| key.clone())
                    .ok_or("Missing dictation stream")?;
                state.previews.remove(&oldest);
            }
            let stream = state.model(&self.assets)?.dictation(hint.as_deref())?;
            state.previews.insert(
                id.clone(),
                Preview {
                    start: PreviewStart::default(),
                    checkpoints: Default::default(),
                    stream,
                    next: 0,
                    used: Instant::now(),
                },
            );
        }
        let preview = state
            .previews
            .get_mut(&id)
            .ok_or("Dictation stream expired")?;
        if preview.next != offset {
            return Err("Out-of-order dictation audio".into());
        }
        let samples = preview
            .start
            .push(pcm)
            .into_iter()
            .map(|v| f32::from(v) / 32768.)
            .collect::<Vec<_>>();
        if !samples.is_empty() {
            preview.stream.feed(&samples).map_err(|e| e.to_string())?;
        }
        preview.next += pcm.len();
        preview.used = Instant::now();
        let text = preview.stream.text().trim().to_owned();
        if preview.checkpoints.len() == 4 {
            preview.checkpoints.pop_front();
        }
        preview.checkpoints.push_back((preview.next, text.clone()));
        state.used = Some(Instant::now());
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
        if state.active.is_some() {
            return Err("Local ASR stream is busy".into());
        }
        let result = state
            .model(&self.assets)?
            .batch(pcm, windows, context, language, progress);
        state.used = Some(Instant::now());
        result
    }

    fn run(
        &self,
        lexicon: &crate::lexicon::Lexicon,
        id: String,
        work: LiveWork,
    ) -> Result<Vec<LiveUpdate>, String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        if let LiveWork::OpenAsr { language, .. } = &work {
            if state.active.is_some() {
                return Err("Local ASR stream is busy".into());
            }
            let stream = state.model(&self.assets)?.start(language.as_deref());
            state.used = Some(Instant::now());
            state.active = Some((id, stream?));
            return Ok(vec![LiveUpdate::Opened]);
        }
        if state.active.as_ref().is_none_or(|(owner, _)| owner != &id) {
            return if matches!(work, LiveWork::Abort) {
                Ok(vec![LiveUpdate::Aborted])
            } else {
                Err("The ASR stream is not open".into())
            };
        }
        let (_, mut stream) = state.active.take().expect("checked stream owner");
        let result = match work {
            LiveWork::FeedAsr { offset, pcm } => {
                if (offset as usize).saturating_add(pcm.len()) > MAX_SAMPLES {
                    Err("Invalid speech offset or sample limit".into())
                } else {
                    let pcm = pcm
                        .into_iter()
                        .map(|n| f32::from(n) / 32768.0)
                        .collect::<Vec<_>>();
                    stream.feed(&pcm, offset as usize).map(|update| {
                        state.active = Some((id, stream));
                        update
                            .into_iter()
                            .map(|(text, revision)| LiveUpdate::Partial { text, revision })
                            .collect()
                    })
                }
            }
            LiveWork::FinishAsr => stream
                .finish(asr::Final {
                    mode: crate::TranscriptMode::Clean,
                    confidence_method: self.confidence_method,
                    lexicon,
                    speech: &|part| self.speech_regions(part),
                })
                .map(|result| vec![LiveUpdate::Final { text: result.text }]),
            LiveWork::Abort => Ok(vec![LiveUpdate::Aborted]),
            _ => Err("Unsupported speech operation".into()),
        };
        state.used = Some(Instant::now());
        result
    }
}

fn readiness(ready: impl Fn(&str) -> bool) -> LiveReadiness {
    LiveReadiness {
        asr: ready(asr::ASSET) && ready(crate::vad::ASSET),
        tts: if ready(crate::tts::ASSET) {
            Some(crate::tts::ENGINE)
        } else if ready(crate::zonos::ASSET) {
            Some(crate::zonos::ENGINE)
        } else {
            None
        },
        detector: ready(crate::vad::ASSET),
        ..LiveReadiness::default()
    }
}

#[test]
fn offline_zonos_learns_a_new_name_only_while_idle() {
    if std::env::var("VIS_INFERENCE_TEST_LIVE_ZONOS").as_deref() != Ok("1") {
        return;
    }
    let home = crate::env_path("VIS_INFERENCE_TEST_HOME").unwrap();
    let port = crate::NativeInference::open(&home);
    let worker = &port.work;
    worker.prepare_live(true, true).unwrap();
    let speak = |text: &str| {
        worker
            .zonos_synthesize(&vis_gateway_core::ports::SpeechWork {
                engine: crate::zonos::ENGINE.into(),
                voice: Some("ginevra".into()),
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
fn live_voice_accepts_either_synthesizer_and_requires_detection() {
    use crate::{tts, vad, zonos};
    assert_eq!(readiness(|_| true).tts, Some(tts::ENGINE));
    let fallback = readiness(|id| id != tts::ASSET);
    assert_eq!(fallback.tts, Some(zonos::ENGINE));
    assert_eq!(fallback.capabilities()["available"], true);
    assert!(!readiness(|id| id != vad::ASSET).asr);
    assert_eq!(
        readiness(|id| id == asr::ASSET || id == vad::ASSET).tts,
        None
    );
}

impl Worker {
    pub(crate) fn live_readiness(&self) -> LiveReadiness {
        readiness(|id| self.assets.installed(self.assets.entry(id)))
    }

    pub(crate) fn live_asr(&self, id: String, work: LiveWork) -> Result<Vec<LiveUpdate>, String> {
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

    let lexicon = crate::lexicon::Lexicon::default();
    let live = |work| asr.run(&lexicon, "call".into(), work);
    live(LiveWork::OpenAsr {
        language: None,
        engine: None,
    })
    .unwrap();
    let silence = vec![0.; asr::RATE as usize];
    assert_eq!(
        transcribe(&silence).unwrap_err(),
        "Local ASR stream is busy"
    );
    live(LiveWork::Abort).unwrap();
    let second = transcribe(&silence).unwrap();
    assert!(second.words.is_empty());
    assert_eq!(second.speech_spans_ms, Some(vec![]));
}

#[test]
fn dictation_rejects_gaps_and_duplicates_without_advancing() {
    let Some(home) = crate::env_path("VIS_DICTATION_TEST_HOME") else {
        return;
    };
    let decoder = Transcriber::new(std::sync::Arc::new(Assets::new(&home)));
    let session = DictationSession {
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
    for id in ["two", "three", "four", "five", "six"] {
        assert!(feed(id, 0).is_ok());
    }
    assert!(feed("first", 10240).is_err());
    decoder.sweep_decoder(Instant::now() + Duration::from_secs(31), None, false);
    assert!(feed("six", 5120).is_err());
}

#[test]
fn preview_aligns_the_first_attack_without_losing_soft_samples() {
    for lead in [0, 1203, 5320, 19210] {
        let mut input = vec![40_i16; lead];
        input.extend([1100, 900, 850, -512]);
        let mut align = PreviewStart::default();
        let mut actual = Vec::new();
        for part in input.chunks(1103) {
            actual.extend(align.push(part));
        }
        let attack = actual.iter().position(|&x| x == 1100).unwrap();
        assert_eq!(attack % 5120, 2560);
        assert!(actual.ends_with(&input));
        assert_eq!(align.push(&[11, 12]), [11, 12]);
    }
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
