use std::sync::Mutex;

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

impl Decoder {
    pub(crate) fn prepare(&self, assets: &Assets) -> Result<(), String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        state.model(assets)?;
        Ok(())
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
        state.model(&worker.assets)?.batch(
            pcm,
            windows,
            asr::Final {
                lexicon: &worker.lexicon,
                speech: &|part| worker.has_speech(part),
            },
            progress,
        )
    }

    fn run(&self, worker: &Worker, id: String, work: LiveWork) -> Result<Vec<LiveUpdate>, String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        if let LiveWork::OpenAsr { language } = &work {
            if state.active.is_some() {
                return Err("Local ASR stream is busy".into());
            }
            let stream = state.model(&worker.assets)?.start(language.as_deref())?;
            state.active = Some((id, stream));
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
        match work {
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
                    speech: &|part| worker.has_speech(part),
                })
                .map(|value| {
                    vec![LiveUpdate::Final {
                        text: value["text"].as_str().unwrap_or_default().into(),
                    }]
                }),
            LiveWork::Abort => Ok(vec![LiveUpdate::Aborted]),
            _ => Err("Unsupported speech operation".into()),
        }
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
    }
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
