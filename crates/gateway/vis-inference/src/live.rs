use std::{
    sync::Mutex,
    time::{Duration, Instant},
};

use serde_json::Value;
use vis_gateway_core::ports::{LiveReadiness, LiveUpdate, LiveWork};

use crate::{asr, assets::Assets, speech::Worker};

const MAX_SAMPLES: usize = 720_000;

#[derive(Default)]
pub(crate) struct Decoder {
    state: Mutex<State>,
}

impl std::fmt::Debug for Decoder {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Decoder").finish_non_exhaustive()
    }
}

#[derive(Default)]
struct State {
    model: Option<asr::Model>,
    used: Option<Instant>,
    active: Option<(String, asr::Stream)>,
}

impl State {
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

impl Decoder {
    pub(crate) fn prepare(&self, assets: &Assets) -> Result<(), String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        state.model(assets)?;
        state.used = Some(Instant::now());
        Ok(())
    }

    pub(crate) fn sweep(&self, now: Instant, limit: Option<Duration>, pressure: bool) {
        if let Ok(mut state) = self.state.try_lock()
            && state.active.is_none()
            && state
                .used
                .is_some_and(|used| crate::resident::expired(now, used, limit, pressure))
        {
            state.model = None;
            state.used = None;
        }
    }

    pub(crate) fn batch(
        &self,
        worker: &Worker,
        pcm: &[f32],
        windows: &[std::ops::Range<usize>],
        progress: &mut impl FnMut(u32),
    ) -> Result<Value, String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        if state.active.is_some() {
            return Err("Local ASR stream is busy".into());
        }
        let result = state.model(&worker.assets)?.batch(
            pcm,
            windows,
            asr::Final {
                lexicon: &worker.lexicon,
                speech: &|part| worker.speech_regions(part),
            },
            progress,
        );
        state.used = Some(Instant::now());
        result
    }

    fn run(&self, worker: &Worker, id: String, work: LiveWork) -> Result<Vec<LiveUpdate>, String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        if let LiveWork::OpenAsr { language, .. } = &work {
            if state.active.is_some() {
                return Err("Local ASR stream is busy".into());
            }
            let stream = state.model(&worker.assets)?.start(language.as_deref());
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
                    lexicon: &worker.lexicon,
                    speech: &|part| worker.speech_regions(part),
                })
                .map(|value| {
                    vec![LiveUpdate::Final {
                        text: value["text"].as_str().unwrap_or_default().into(),
                    }]
                }),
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
        self.asr.run(self, id, work)
    }
}
