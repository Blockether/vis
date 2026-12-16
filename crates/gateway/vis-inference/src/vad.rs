//! Voice activity with FireRedVAD Stream-VAD in the C engine (`vis-inference-c`).

use std::path::Path;

use crate::asr::{LIVE_RATE, RATE, Resampler};

pub(crate) const ASSET: &str = "fireredvad-stream-q8";
pub(crate) const FILE: &str = "fireredvad-stream.q8.vvad";

pub(crate) fn open(dir: &Path) -> Result<vis_inference_c::Vad, String> {
    vis_inference_c::Vad::open(&dir.join(FILE)).map_err(|err| err.to_string())
}

/// Speech probability of live audio. Each push returns one value for each 10 ms the model completed.
pub(crate) struct SpeechDetector {
    stream: vis_inference_c::VadStream,
    resampler: Resampler,
}

impl std::fmt::Debug for SpeechDetector {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("SpeechDetector").finish_non_exhaustive()
    }
}

impl SpeechDetector {
    pub(crate) fn new(model: &vis_inference_c::Vad) -> Result<Self, String> {
        Ok(Self {
            stream: model.stream().map_err(|err| err.to_string())?,
            resampler: Resampler::new(LIVE_RATE, RATE),
        })
    }

    /// Feeds audio at the voice wire rate.
    pub(crate) fn push(&mut self, pcm: &[i16]) -> Result<Vec<f32>, String> {
        let pcm = pcm
            .iter()
            .map(|&n| f32::from(n) / 32768.0)
            .collect::<Vec<_>>();
        let pcm = self.resampler.push(&pcm);
        self.stream.feed(&pcm).map_err(|err| err.to_string())
    }

    /// Forgets the audio before a gap, such as a mute.
    pub(crate) fn reset(&mut self) {
        self.stream.reset();
        self.resampler = Resampler::new(LIVE_RATE, RATE);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Real model check: `VIS_INFER_VAD=<dir with the .vvad> VIS_INFER_WAV=<speech wav> cargo test -p vis-inference live_detector`.
    #[test]
    fn live_detector_agrees_with_the_model_rate() {
        let (Some(dir), Some(wav)) = (
            std::env::var_os("VIS_INFER_VAD"),
            std::env::var_os("VIS_INFER_WAV"),
        ) else {
            return;
        };
        let model = open(Path::new(&dir)).unwrap();
        let (rate, pcm) = crate::speech::mono(&std::fs::read(wav).unwrap()).unwrap();
        let direct = model
            .stream()
            .unwrap()
            .feed(&crate::asr::resample_to(pcm.clone(), rate, RATE))
            .unwrap();
        let live_pcm = crate::asr::resample_to(pcm, rate, LIVE_RATE)
            .iter()
            .map(|n| (n * 32767.0).round() as i16)
            .collect::<Vec<_>>();
        let mut detector = SpeechDetector::new(&model).unwrap();
        let live = live_pcm
            .chunks(480)
            .flat_map(|frame| detector.push(frame).unwrap())
            .collect::<Vec<_>>();
        assert!(
            live.len().abs_diff(direct.len()) <= 2,
            "{} {}",
            live.len(),
            direct.len()
        );
        let agree = live
            .iter()
            .zip(&direct)
            .filter(|(a, b)| (**a >= 0.5) == (**b >= 0.5))
            .count();
        assert!(
            agree * 100 >= live.len().min(direct.len()) * 98,
            "{agree} of {}",
            live.len()
        );
    }
}
