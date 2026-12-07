use std::sync::Mutex;

use serde_json::Value;
use vis_core::ports::{LiveReadiness, LiveUpdate, LiveWork};
use vis_inference_ffi::AsrAbort;

use crate::{
    asr,
    assets::{Assets, CLIPS, POCKET},
    speech::Worker,
};

const MAX_SAMPLES: usize = 720_000;

#[derive(Default)]
pub(crate) struct Decoder {
    state: Mutex<State>,
    abort: Mutex<Option<(String, AsrAbort)>>,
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
                return Err("The VibeVoice ASR model is not installed".into());
            }
            self.model = Some(asr::Model::open(&assets.dir(asset))?);
        }
        Ok(self.model.as_mut().expect("model was opened"))
    }
}

impl Decoder {
    pub(crate) fn prepare(&self, assets: &Assets) -> Result<(), String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        state.model(assets)?.start(true)?;
        Ok(())
    }

    pub(crate) fn batch(
        &self,
        assets: &Assets,
        pcm: Vec<f32>,
        progress: &mut impl FnMut(u32),
    ) -> Result<Value, String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        if state.active.is_some() {
            return Err("Local ASR stream is busy".into());
        }
        state.model(assets)?.batch(pcm, progress)
    }

    pub(crate) fn signal_abort(&self, id: &str) {
        if let Ok(abort) = self.abort.lock()
            && let Some((owner, handle)) = &*abort
            && owner == id
        {
            handle.abort();
        }
    }

    fn clear_abort(&self) {
        if let Ok(mut abort) = self.abort.lock() {
            *abort = None;
        }
    }

    fn run(&self, assets: &Assets, id: String, work: LiveWork) -> Result<Vec<LiveUpdate>, String> {
        let mut state = self.state.lock().map_err(|_| "The ASR worker failed")?;
        if matches!(work, LiveWork::OpenAsr) {
            if state.active.is_some() {
                return Err("Local ASR stream is busy".into());
            }
            let stream = state.model(assets)?.start(true)?;
            *self.abort.lock().map_err(|_| "The ASR worker failed")? =
                Some((id.clone(), stream.abort_handle()));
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
        let result = match work {
            LiveWork::FeedAsr { offset, pcm } => {
                if (offset as usize).saturating_add(pcm.len()) > MAX_SAMPLES {
                    Err("Invalid speech offset or sample limit".into())
                } else {
                    let pcm = pcm
                        .into_iter()
                        .map(|n| f32::from(n) / 32768.0)
                        .collect::<Vec<_>>();
                    state
                        .model(assets)?
                        .feed(&mut stream, &pcm, offset as usize)
                        .map(|update| {
                            state.active = Some((id, stream));
                            update
                                .into_iter()
                                .map(|(text, revision)| LiveUpdate::Partial { text, revision })
                                .collect()
                        })
                }
            }
            LiveWork::FinishAsr => state.model(assets)?.finish(stream).map(|value| {
                vec![LiveUpdate::Final {
                    text: value["text"].as_str().unwrap_or_default().into(),
                }]
            }),
            LiveWork::Abort => Ok(vec![LiveUpdate::Aborted]),
            _ => Err("Unsupported speech operation".into()),
        };
        if state.active.is_none() {
            self.clear_abort();
        }
        result
    }
}

impl Worker {
    pub(crate) fn live_readiness(&self) -> LiveReadiness {
        let ready = |id| self.assets.installed(self.assets.entry(id));
        LiveReadiness {
            asr: ready(asr::ASSET),
            tts: ready(POCKET) && ready(CLIPS),
        }
    }

    pub(crate) fn live_asr(&self, id: String, work: LiveWork) -> Result<Vec<LiveUpdate>, String> {
        self.asr.run(&self.assets, id, work)
    }
}
