//! File speech intervals on the original 16 kHz clock. Live already has an endpoint.
use crate::asr::Recording;
use std::ops::Range;
use vis_inference_c::{VAD_HOP, VAD_WINDOW};

const MIN_SKIP_MS: usize = 1500;
const MS: usize = VAD_HOP / 10;
/// The samples of one read.
const BLOCK: usize = 20_000 * MS;

#[derive(Default)]
pub(crate) struct Regions {
    spans: Vec<Range<usize>>,
    active: Vec<bool>,
    pub(crate) voiced: usize,
}

impl Regions {
    pub(crate) fn detect(model: &vis_inference_c::Vad, pcm: &[f32]) -> Result<Self, String> {
        Self::scan(model, &mut Recording::pcm(pcm), |_| {})
    }

    pub(crate) fn scan(
        model: &vis_inference_c::Vad,
        pcm: &mut Recording<'_>,
        mut progress: impl FnMut(u32),
    ) -> Result<Self, String> {
        let len = pcm.len();
        let file = pcm.is_file();
        if !file && len > vis_inference_c::MAX_SAMPLES {
            return Err("Audio is longer than one hour".into());
        }
        // Quiet files need one gain across all blocks. The decoder always sees the original audio.
        let mut peak = 0.0_f32;
        for start in (0..len).step_by(BLOCK) {
            let block = pcm.read(start..start.saturating_add(BLOCK).min(len))?;
            peak = block.iter().fold(peak, |v, x| v.max(x.abs()));
            if peak >= 0.1 {
                break;
            }
        }
        let mut stream = model.stream().map_err(|e| e.to_string())?;
        let mut regions = Self::default();
        let mut scores = Vec::new();
        let mut offset = 0;
        for start in (0..len).step_by(BLOCK) {
            let end = start.saturating_add(BLOCK).min(len);
            let block = pcm.read(start..end)?;
            if peak > 0. && peak < 0.1 {
                let raised = block.iter().map(|x| (x / peak) * 0.1).collect::<Vec<_>>();
                scores.extend(stream.feed(&raised).map_err(|e| e.to_string())?);
            } else {
                scores.extend(stream.feed(block).map_err(|e| e.to_string())?);
            }
            regions.append_votes(&scores, offset, !file);
            // A vote spans five frames. Carry the last four across reads.
            let consumed = scores.len().saturating_sub(4);
            offset = consumed.saturating_mul(VAD_HOP).saturating_add(offset);
            scores.drain(..consumed);
            if file {
                let percent = end.saturating_mul(20).checked_div(len);
                progress(percent.and_then(|n| u32::try_from(n).ok()).unwrap_or(20));
            }
        }
        Ok(regions)
    }

    #[cfg(test)]
    pub(crate) fn from_scores(scores: &[f32]) -> Self {
        let mut regions = Self::default();
        regions.append_votes(scores, 0, true);
        regions
    }

    fn append_votes(&mut self, scores: &[f32], offset: usize, keep_activity: bool) {
        // Keep short replies. Three positive frames in 50 ms reject isolated spikes.
        for (i, frame) in scores.windows(5).enumerate() {
            let speech = frame.iter().filter(|&&p| p >= 0.35).count() >= 3;
            if keep_activity {
                self.active.push(speech);
            }
            if speech {
                self.voiced = self.voiced.saturating_add(VAD_HOP);
                let start = i.saturating_mul(VAD_HOP).saturating_add(offset);
                extend(
                    &mut self.spans,
                    start..start.saturating_add(4 * VAD_HOP + VAD_WINDOW),
                    300 * MS,
                );
            }
        }
    }

    /// Each five-score vote is centered about three hops after its start.
    pub(crate) fn active_at(&self, sample: usize) -> bool {
        let center = (sample / VAD_HOP).saturating_sub(3);
        self.active
            .iter()
            .enumerate()
            .skip(center.saturating_sub(8))
            .take_while(|(i, _)| *i <= center.saturating_add(8))
            .filter(|(_, active)| **active)
            .count()
            >= 13
    }

    /// Cut only at VAD gaps, leaving enough context for each new decode.
    pub(crate) fn retry_cuts(&self, len: usize) -> Vec<usize> {
        let mut cuts = Vec::new();
        let mut start = 0;
        for [left, right] in self.spans.array_windows() {
            let mid = usize::midpoint(left.end, right.start);
            if mid.saturating_sub(start) >= 2000 * MS && len.saturating_sub(mid) >= 2000 * MS {
                cuts.push(mid);
                start = mid;
            }
        }
        cuts
    }

    pub(crate) fn intervals(&self) -> Vec<Range<u64>> {
        self.spans
            .iter()
            .map(|r| (r.start / MS) as u64..r.end.div_ceil(MS) as u64)
            .collect()
    }

    pub(crate) fn windows(&self, len: usize, preserve: bool) -> Vec<Range<usize>> {
        if preserve {
            return std::iter::once(0..len).collect();
        }
        // Leave context on both sides, and keep ordinary pauses within one decode.
        let mut windows = Vec::new();
        for span in &self.spans {
            let start = span.start.saturating_sub(400 * MS);
            let end = span.end.saturating_add(400 * MS).min(len);
            extend(&mut windows, start..end, MIN_SKIP_MS * MS);
        }
        // Small shifts in context can change the recognition of short phrases.
        if let Some(first) = windows.first_mut()
            && first.start < MIN_SKIP_MS * MS
        {
            first.start = 0;
        }
        if let Some(last) = windows.last_mut()
            && len.saturating_sub(last.end) < MIN_SKIP_MS * MS
        {
            last.end = len;
        }
        windows
    }
}

fn extend(out: &mut Vec<Range<usize>>, next: Range<usize>, gap: usize) {
    if let Some(last) = out.last_mut()
        && next.start <= last.end.saturating_add(gap)
    {
        last.end = next.end;
    } else {
        out.push(next);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn real_recording_keeps_both_replies_on_the_input_clock() {
        let (Some(dir), Some(wav)) = (
            std::env::var_os("VIS_INFER_VAD"),
            std::env::var_os("VIS_INFER_WAV"),
        ) else {
            return;
        };
        let vad = crate::vad::open(std::path::Path::new(&dir)).unwrap();
        let speech = vis_inference_c::read_wav(std::path::Path::new(&wav)).unwrap();
        let mut pcm = vec![0.; 48000];
        for _ in 0..2 {
            pcm.extend_from_slice(&speech);
            pcm.resize(pcm.len() + 64000, 0.);
        }
        let regions = Regions::detect(&vad, &pcm).unwrap();
        let windows = regions.windows(pcm.len(), false);
        assert_eq!(windows.len(), 2);
        assert!(windows[0].start > 0 && windows[0].end < windows[1].start);
        assert!(windows[1].end < pcm.len());
        if let Some(asr) = std::env::var_os("VIS_INFER_GIGAAM") {
            let model = crate::asr::Model::open(std::path::Path::new(&asr)).unwrap();
            let row = model
                .batch(
                    crate::asr::Recording::pcm(&pcm),
                    &windows,
                    crate::asr::Final {
                        mode: crate::TranscriptMode::Clean,
                        confidence_method: crate::ConfidenceMethod::default(),
                        lexicon: &crate::lexicon::Lexicon::default(),
                        software: false,
                        speech: &|part| Regions::detect(&vad, part).unwrap(),
                    },
                    None,
                    &mut |_| {},
                )
                .unwrap();
            let lines = row.segments();
            assert!(lines.len() >= 2);
            assert!(lines.last().unwrap().start_seconds > 6.0);
        }
    }

    #[test]
    fn silence_and_isolated_spikes_are_not_speech() {
        let regions = Regions::from_scores(&[0., 0., 1., 0., 0.]);
        assert!(regions.intervals().is_empty());
        assert!(regions.windows(16000, false).is_empty());
        assert_eq!(regions.windows(16000, true).first(), Some(&(0..16000)));
    }

    #[test]
    fn short_words_share_context_but_long_gaps_keep_their_offsets() {
        let mut scores = vec![0.; 500];
        for start in [0, 100, 497] {
            scores[start..start + 3].fill(0.9);
        }
        let regions = Regions::from_scores(&scores);
        let len = 499 * VAD_HOP + VAD_WINDOW;
        assert_eq!(regions.spans.len(), 3);
        assert_eq!(
            regions.retry_cuts(len),
            [usize::midpoint(1065 * MS, 4950 * MS)]
        );
        assert_eq!(
            regions.windows(len, false),
            vec![0..1465 * MS, 4550 * MS..len]
        );
        assert_eq!(regions.intervals()[2].end, 5015);
    }
}
