//! Speech recognition with GigaAM Multilingual v2 in the C engine (`vis-infer`).
//!
//! One model serves both modes: files decode whole windows split at pauses; live audio decodes in 640 ms chunks
//! and reports only new text.

use std::path::Path;

use serde_json::Value;

pub(crate) const ENGINE: &str = "gigaam-local";
pub(crate) const ASSET: &str = "gigaam-multilingual-v2-q8";
pub(crate) const FILE: &str = "gigaam-multilingual-v2.q8.tstt";
pub(crate) const RATE: u32 = vis_infer::SAMPLE_RATE;
/// Live audio arrives at the voice wire rate (`contract/schema/voice.json`).
pub(crate) const LIVE_RATE: u32 = 24_000;
/// Live chunk: 640 ms gave the lowest error of the streaming sizes (Polish FLEURS 9.6% against 12.1% at 160 ms).
const CHUNK_MS: u32 = 640;
/// Longest window of one full-context decode; attention cost grows with its square.
const WINDOW_S: f32 = 20.0;

fn threads() -> usize {
    std::thread::available_parallelism().map_or(1, |n| n.get().min(4))
}

pub(crate) struct Model(vis_infer::Model);

pub(crate) struct Stream {
    inner: vis_infer::Stream,
    resampler: Resampler,
    received: usize,
    revision: u32,
}

fn failed(err: vis_infer::Error) -> String {
    err.to_string()
}

impl Model {
    pub(crate) fn open(dir: &Path) -> Result<Self, String> {
        let model = vis_infer::Model::open(&dir.join(FILE)).map_err(failed)?;
        model.set_threads(threads()).map_err(failed)?;
        Ok(Self(model))
    }

    pub(crate) fn start(&mut self) -> Result<Stream, String> {
        Ok(Stream {
            inner: self.0.stream(CHUNK_MS, threads()).map_err(failed)?,
            resampler: Resampler::new(LIVE_RATE, RATE),
            received: 0,
            revision: 0,
        })
    }

    pub(crate) fn batch(
        &mut self,
        pcm: &[f32],
        report: &mut impl FnMut(u32),
    ) -> Result<Value, String> {
        let spans = vis_infer::split(pcm, WINDOW_S).map_err(failed)?;
        let mut chunks = Vec::with_capacity(spans.len());
        for (index, span) in spans.iter().enumerate() {
            let text = self
                .0
                .transcribe(&pcm[span.clone()], None)
                .map_err(failed)?;
            chunks.push((seconds(span.start), seconds(span.end), text));
            report(((index + 1) * 100 / spans.len()).min(99) as u32);
        }
        Ok(crate::transcript::render_timed(&chunks))
    }

    pub(crate) fn feed(
        &mut self,
        state: &mut Stream,
        samples: &[f32],
        offset: usize,
    ) -> Result<Option<(String, u32)>, String> {
        if offset != state.received || !samples.iter().all(|n| n.is_finite()) {
            return Err("Invalid speech offset or samples".into());
        }
        let pcm = state.resampler.push(samples);
        let new = state.inner.feed(&pcm).map_err(failed)?;
        state.received += samples.len();
        if new.is_empty() {
            return Ok(None);
        }
        state.revision += 1;
        Ok(Some((state.inner.text().trim().to_owned(), state.revision)))
    }

    pub(crate) fn finish(&mut self, mut state: Stream) -> Result<Value, String> {
        let tail = state.resampler.flush();
        state.inner.feed(&tail).map_err(failed)?;
        state.inner.finish().map_err(failed)?;
        let text = state.inner.text().to_owned();
        let end = state.received as f64 / f64::from(LIVE_RATE);
        Ok(crate::transcript::render_timed(&[(0.0, end, text)]))
    }
}

fn seconds(samples: usize) -> f64 {
    samples as f64 / f64::from(RATE)
}

/// Windowed-sinc resampler for audio that arrives in pieces. It keeps the input it still needs, so piece
/// edges give the same output as one whole call.
pub(crate) struct Resampler {
    ratio: f64,
    cutoff: f64,
    width: f64,
    /// Input samples from absolute index `base`.
    buf: Vec<f32>,
    base: usize,
    /// Index of the next output sample.
    produced: usize,
}

impl Resampler {
    pub(crate) fn new(from: u32, to: u32) -> Self {
        let ratio = f64::from(to) / f64::from(from);
        let cutoff = ratio.min(1.0);
        Self {
            ratio,
            cutoff,
            width: 16.0 / cutoff,
            buf: Vec::new(),
            base: 0,
            produced: 0,
        }
    }

    fn sample(&self, t: f64) -> f32 {
        let end = self.base + self.buf.len();
        let lo = ((t - self.width).ceil().max(0.0) as usize).max(self.base);
        let hi = ((t + self.width).floor() as usize + 1).min(end);
        (lo..hi)
            .map(|j| {
                let d = j as f64 - t;
                let x = std::f64::consts::PI * self.cutoff * d;
                let sinc = if x == 0.0 { 1.0 } else { x.sin() / x };
                let w = 0.5 + 0.5 * (std::f64::consts::PI * d / self.width).cos();
                f64::from(self.buf[j - self.base]) * self.cutoff * sinc * w
            })
            .sum::<f64>() as f32
    }

    fn drain(&mut self, limit: f64) -> Vec<f32> {
        let mut out = Vec::new();
        loop {
            let t = self.produced as f64 / self.ratio;
            if t >= limit {
                break;
            }
            out.push(self.sample(t));
            self.produced += 1;
        }
        let keep = ((self.produced as f64 / self.ratio - self.width)
            .floor()
            .max(0.0) as usize)
            .max(self.base);
        self.buf.drain(..(keep - self.base).min(self.buf.len()));
        self.base = keep;
        out
    }

    /// Adds input and returns every output sample whose window is complete.
    pub(crate) fn push(&mut self, input: &[f32]) -> Vec<f32> {
        if self.ratio == 1.0 {
            return input.to_vec();
        }
        self.buf.extend_from_slice(input);
        let end = (self.base + self.buf.len()) as f64;
        self.drain(end - self.width)
    }

    /// Returns the remaining output; the missing input after the end counts as silence.
    pub(crate) fn flush(&mut self) -> Vec<f32> {
        if self.ratio == 1.0 {
            return Vec::new();
        }
        let end = (self.base + self.buf.len()) as f64;
        self.drain(end)
    }
}

pub(crate) fn resample(pcm: Vec<f32>, rate: u32) -> Vec<f32> {
    resample_to(pcm, rate, RATE)
}

pub(crate) fn resample_to(pcm: Vec<f32>, rate: u32, target: u32) -> Vec<f32> {
    if rate == target {
        return pcm;
    }
    let ratio = f64::from(target) / f64::from(rate);
    let cutoff = ratio.min(1.0);
    let width = 16.0 / cutoff;
    (0..(pcm.len() as f64 * ratio) as usize)
        .map(|i| {
            let t = i as f64 / ratio;
            let lo = (t - width).ceil().max(0.0) as usize;
            let hi = ((t + width).floor() as usize + 1).min(pcm.len());
            (lo..hi)
                .map(|j| {
                    let d = j as f64 - t;
                    let x = std::f64::consts::PI * cutoff * d;
                    let sinc = if x == 0.0 { 1.0 } else { x.sin() / x };
                    let w = 0.5 + 0.5 * (std::f64::consts::PI * d / width).cos();
                    f64::from(pcm[j]) * cutoff * sinc * w
                })
                .sum::<f64>() as f32
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pieces_resample_like_one_call() {
        let pcm: Vec<f32> = (0..24_000)
            .map(|i| (i as f32 * 0.07).sin() * 0.5 + (i as f32 * 0.31).sin() * 0.2)
            .collect();
        let whole = resample_to(pcm.clone(), 24_000, 16_000);
        let mut resampler = Resampler::new(24_000, 16_000);
        let mut pieces = Vec::new();
        for frame in pcm.chunks(480) {
            pieces.extend(resampler.push(frame));
        }
        pieces.extend(resampler.flush());
        assert_eq!(pieces.len(), whole.len());
        let worst = pieces
            .iter()
            .zip(&whole)
            .map(|(a, b)| (a - b).abs())
            .fold(0.0, f32::max);
        assert!(worst < 1e-5, "largest difference {worst}");
    }

    #[test]
    fn the_same_rate_passes_through() {
        let mut resampler = Resampler::new(16_000, 16_000);
        assert_eq!(resampler.push(&[0.25, -0.5]), vec![0.25, -0.5]);
        assert!(resampler.flush().is_empty());
    }
}
