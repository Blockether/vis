use std::{fs, path::Path};

use serde_json::Value;
use tokenizers::Tokenizer;
use vis_inference_ffi::{AsrAbort, AsrConfig, AsrModel, AsrRequest};

pub(crate) const ENGINE: &str = "vibevoice-asr-local";
pub(crate) const ASSET: &str = "vibevoice-asr-streaming-1.5b-int8";
pub(crate) const RATE: u32 = 24_000;

pub(crate) struct Model {
    graph: AsrModel,
    tokenizer: Tokenizer,
    prompt: Vec<i64>,
    strip: Vec<String>,
    window: usize,
    hop: usize,
}

pub(crate) struct Stream {
    request: AsrRequest,
    pcm: Vec<f32>,
    received: usize,
    processed: usize,
    chunks: Vec<(f64, f64, String)>,
    live: bool,
}

impl Model {
    pub(crate) fn open(dir: &Path) -> Result<Self, String> {
        let meta: Value = serde_json::from_slice(
            &fs::read(dir.join("vibevoice_asr.json"))
                .map_err(|_| "Cannot read VibeVoice ASR metadata")?,
        )
        .map_err(|_| "Invalid VibeVoice ASR metadata")?;
        let num = |key: &str| {
            meta[key]
                .as_u64()
                .and_then(|n| usize::try_from(n).ok())
                .ok_or("Invalid VibeVoice ASR dimension")
        };
        let id = |key: &str| {
            meta["ids"][key]
                .as_i64()
                .ok_or("Missing VibeVoice ASR token")
        };
        let frame = num("samples_per_frame")?;
        let frames = num("chunk_frames")?
            .checked_add(num("lookahead_frames")?)
            .ok_or("Invalid ASR window")?;
        let window = frame.checked_mul(frames).ok_or("Invalid ASR window")?;
        let hop = frame
            .checked_mul(num("chunk_frames")?)
            .ok_or("Invalid ASR hop")?;
        if num("sample_rate")? != RATE as usize || hop == 0 || hop > window || window > 240_000 {
            return Err("Unsupported VibeVoice ASR window".into());
        }
        let tokenizer = Tokenizer::from_file(dir.join("tokenizer.json"))
            .map_err(|_| "Cannot open the VibeVoice ASR tokenizer")?;
        let prompt = meta["prompt"]
            .as_str()
            .ok_or("Missing VibeVoice ASR prompt")?
            .replace("{extra}", "");
        let prompt = tokenizer
            .encode(prompt, false)
            .map_err(|_| "Cannot encode the VibeVoice ASR prompt")?
            .get_ids()
            .iter()
            .map(|&id| i64::from(id))
            .collect();
        let strip = meta["strip_tokens"]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(Value::as_str)
            .map(str::to_owned)
            .collect();
        let graph = AsrModel::open(
            dir,
            AsrConfig {
                layers: num("layers")?,
                heads: num("kv_heads")?,
                head_dim: num("head_dim")?,
                hidden: num("hidden")?,
                frames,
                window,
                speech: [id("speech_start")?, id("speech_pad")?, id("speech_end")?],
                stop: [id("text_chunk_end")?, id("eos")?],
                noise_std: meta["acoustic_noise_std"]
                    .as_f64()
                    .ok_or("Missing VibeVoice ASR noise scale")?,
            },
        )?;
        Ok(Self {
            graph,
            tokenizer,
            prompt,
            strip,
            window,
            hop,
        })
    }

    pub(crate) fn start(&mut self, live: bool) -> Result<Stream, String> {
        Ok(Stream {
            request: self
                .graph
                .start(self.prompt.clone(), live.then_some(4096))?,
            pcm: Vec::with_capacity(self.window),
            received: 0,
            processed: 0,
            chunks: Vec::new(),
            live,
        })
    }

    pub(crate) fn batch(
        &mut self,
        pcm: Vec<f32>,
        report: &mut impl FnMut(u32),
    ) -> Result<Value, String> {
        let mut state = self.start(false)?;
        let chunks = pcm.len().div_ceil(self.hop).max(1);
        for (index, offset) in (0..pcm.len()).step_by(self.hop).enumerate() {
            state
                .pcm
                .extend_from_slice(&pcm[offset..pcm.len().min(offset + self.window)]);
            self.step(&mut state, index + 1 < chunks)?;
            state.pcm.clear();
            report(((index + 1) * 100 / chunks).min(99) as u32);
        }
        Ok(crate::transcript::render_vibevoice(&state.chunks))
    }

    fn step(&mut self, state: &mut Stream, keep_context: bool) -> Result<(), String> {
        let tokens = self
            .graph
            .step(&mut state.request, state.pcm.clone(), keep_context)?;
        let mut text = self
            .tokenizer
            .decode(&tokens, false)
            .map_err(|_| "Cannot decode VibeVoice ASR tokens")?;
        for strip in &self.strip {
            text = text.replace(strip, "");
        }
        let start = state.processed as f64 / f64::from(RATE);
        let used = self.hop.min(state.pcm.len());
        state.processed += used;
        let end = state.processed as f64 / f64::from(RATE);
        state.pcm.drain(..used);
        state.chunks.push((start, end, text));
        Ok(())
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
        let before = state.chunks.len();
        let mut samples = samples;
        while !samples.is_empty() {
            let n = samples.len().min(self.window - state.pcm.len());
            state.pcm.extend_from_slice(&samples[..n]);
            state.received += n;
            samples = &samples[n..];
            if state.pcm.len() == self.window {
                self.step(state, true)?;
            }
        }
        Ok((state.live && state.chunks.len() != before).then(|| {
            let value = crate::transcript::render_vibevoice(&state.chunks);
            (
                value["text"].as_str().unwrap_or_default().into(),
                state.chunks.len() as u32,
            )
        }))
    }

    pub(crate) fn finish(&mut self, mut state: Stream) -> Result<Value, String> {
        while !state.pcm.is_empty() {
            let keep = state.live || state.pcm.len() > self.hop;
            self.step(&mut state, keep)?;
        }
        Ok(crate::transcript::render_vibevoice(&state.chunks))
    }
}

impl Stream {
    pub(crate) fn abort_handle(&self) -> AsrAbort {
        self.request.abort_handle()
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
