//! VibeVoice ASR uses the same encoder, greedy decoder, and KV cache as Vis.

use ort::{
    memory::Allocator,
    session::{RunOptions, Session, SessionInputValue},
    value::{DynValue, Tensor},
};
use std::{path::Path, sync::Arc};

#[derive(Debug)]
pub struct AsrConfig {
    pub layers: usize,
    pub heads: usize,
    pub head_dim: usize,
    pub hidden: usize,
    pub frames: usize,
    pub window: usize,
    pub speech: [i64; 3],
    pub stop: [i64; 2],
    pub noise_std: f64,
}

#[derive(Debug)]
pub struct AsrModel {
    encoder: Session,
    decoder: Session,
    config: AsrConfig,
    past: Vec<String>,
    present: Vec<String>,
    marker: Tensor<i64>,
    silence: Tensor<f32>,
    empty: Tensor<f32>,
}

pub struct AsrRequest {
    noise: u64,
    cache: Vec<DynValue>,
    positions: usize,
    limit: Option<usize>,
    token: i64,
    options: Arc<RunOptions>,
    encoder_options: Arc<RunOptions>,
}

/// A request may be stopped even while ONNX Runtime is active.
#[derive(Clone)]
pub struct AsrAbort(Arc<RunOptions>, Arc<RunOptions>);

impl std::fmt::Debug for AsrRequest {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("AsrRequest")
            .field("positions", &self.positions)
            .finish_non_exhaustive()
    }
}

impl std::fmt::Debug for AsrAbort {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("AsrAbort").finish_non_exhaustive()
    }
}

impl AsrAbort {
    pub fn abort(&self) {
        let _ = self.0.terminate();
        let _ = self.1.terminate();
    }
}

pub(crate) fn cache_names(prefix: &str, layers: usize) -> Vec<String> {
    (0..layers)
        .flat_map(|i| [format!("{prefix}_key_{i}"), format!("{prefix}_value_{i}")])
        .collect()
}

pub(crate) fn session(dir: &Path, file: &str) -> ort::Result<Session> {
    let loaded = Session::builder()?
        .with_intra_threads(4)?
        .with_inter_op_spinning(false)?
        .with_intra_op_spinning(false)?
        .commit_from_file(dir.join(file));
    if let Err(error) = &loaded {
        eprintln!("VibeVoice ASR cannot load {file}: {error}");
    }
    loaded
}

impl AsrModel {
    pub fn open(dir: &Path, config: AsrConfig) -> Result<Self, String> {
        if !(1..=128).contains(&config.layers)
            || !(1..=128).contains(&config.heads)
            || !(1..=512).contains(&config.head_dim)
            || !(1..=16384).contains(&config.hidden)
            || !(1..=240_000).contains(&config.window)
            || !(1..=config.window).contains(&config.frames)
            || !config.noise_std.is_finite()
        {
            return Err("Unsupported ASR graph dimensions".into());
        }
        let result = (|| {
            let mut ids = vec![config.speech[1]; config.frames + 2];
            ids[0] = config.speech[0];
            ids[config.frames + 1] = config.speech[2];
            Ok(Self {
                encoder: session(dir, "speech_encoder.onnx")?,
                decoder: session(dir, "decoder.onnx")?,
                past: cache_names("past", config.layers),
                present: cache_names("present", config.layers),
                marker: Tensor::from_array(([1, ids.len()], ids))?,
                silence: Tensor::from_array(([1, 1, config.hidden], vec![0.0; config.hidden]))?,
                // The decoder starts with no past tokens. Array-backed tensors reject zero.
                empty: Tensor::new(&Allocator::default(), [1, config.heads, 0, config.head_dim])?,
                config,
            })
        })();
        result.map_err(|error: ort::Error| {
            eprintln!("VibeVoice ASR setup failed: {error}");
            "Cannot open the VibeVoice ASR graphs".into()
        })
    }

    pub fn start(&mut self, prompt: Vec<i64>, limit: Option<usize>) -> Result<AsrRequest, String> {
        let mut state = AsrRequest {
            noise: 7,
            cache: Vec::new(),
            positions: 0,
            limit,
            token: 0,
            options: Arc::new(RunOptions::new().map_err(|e| e.to_string())?),
            encoder_options: Arc::new(RunOptions::new().map_err(|e| e.to_string())?),
        };
        let width = prompt.len();
        let ids = Tensor::from_array(([1, width], prompt)).map_err(|e| e.to_string())?;
        self.decode(&mut state, Some(ids), None, width)?;
        Ok(state)
    }

    fn decode(
        &mut self,
        state: &mut AsrRequest,
        tokens: Option<Tensor<i64>>,
        speech: Option<&DynValue>,
        width: usize,
    ) -> Result<(), String> {
        state.positions = state
            .positions
            .checked_add(width)
            .ok_or("ASR context limit reached")?;
        if state.limit.is_some_and(|max| state.positions > max) {
            return Err("ASR context limit reached".into());
        }
        let tokens = tokens.as_ref().unwrap_or(&self.marker);
        let speech = speech.map_or_else(
            || SessionInputValue::from(&self.silence),
            SessionInputValue::from,
        );
        let mut inputs = vec![("input_ids", tokens.into()), ("speech", speech)];
        for (i, key) in self.past.iter().enumerate() {
            let cache = state
                .cache
                .get(i)
                .map_or_else(|| (&self.empty).into(), Into::into);
            inputs.push((key.as_str(), cache));
        }
        let mut result = self
            .decoder
            .run_with_options(inputs, &state.options)
            .map_err(|_| "VibeVoice ASR decoder failed")?;
        state.token = *result
            .get("token")
            .ok_or("Missing ASR token")?
            .try_extract_tensor::<i64>()
            .map_err(|_| "Invalid ASR token tensor")?
            .1
            .first()
            .ok_or("Empty ASR token tensor")?;
        state.cache = self
            .present
            .iter()
            .map(|name| result.remove(name).ok_or("Missing ASR cache"))
            .collect::<Result<Vec<_>, _>>()?;
        Ok(())
    }

    pub fn step(
        &mut self,
        state: &mut AsrRequest,
        mut audio: Vec<f32>,
        keep_context: bool,
    ) -> Result<Vec<u32>, String> {
        audio.resize(self.config.window, 0.0);
        let (g, _) = gaussian(&mut state.noise);
        let scale = self.config.noise_std * f64::from(g);
        let frames = self.config.frames;
        let mut noise = Vec::with_capacity(frames * 64);
        for _ in 0..frames * 32 {
            let (a, b) = gaussian(&mut state.noise);
            noise.extend([a, b]);
        }
        let features = (|| {
            let mut result = self.encoder.run_with_options(
                ort::inputs! {
                    "audio" => Tensor::from_array(([1, self.config.window], audio))?,
                    "noise" => Tensor::from_array(([1, frames, 64], noise))?,
                    "noise_scale" => Tensor::from_array(([1], vec![scale as f32]))?,
                },
                &state.encoder_options,
            )?;
            Ok(result.remove("features"))
        })()
        .map_err(|_: ort::Error| "VibeVoice ASR encoder failed")?
        .ok_or("Missing ASR features")?;
        self.decode(state, None, Some(&features), frames + 2)?;
        let mut out = Vec::new();
        for _ in 0..256 {
            let token = state.token;
            if self.config.stop.contains(&token) {
                break;
            }
            out.push(u32::try_from(token).map_err(|_| "Invalid ASR token ID")?);
            self.decode_token(state, token)?;
        }
        if keep_context {
            self.decode_token(state, self.config.stop[0])?;
        }
        Ok(out)
    }

    fn decode_token(&mut self, state: &mut AsrRequest, token: i64) -> Result<(), String> {
        let tensor = Tensor::from_array(([1, 1], vec![token])).map_err(|e| e.to_string())?;
        self.decode(state, Some(tensor), None, 1)
    }
}

impl AsrRequest {
    pub fn abort_handle(&self) -> AsrAbort {
        AsrAbort(self.options.clone(), self.encoder_options.clone())
    }
}

pub(crate) fn uniform(seed: &mut u64) -> f64 {
    *seed = seed.wrapping_add(0x9E3779B97F4A7C15);
    let mut z = *seed;
    z = (z ^ (z >> 30)).wrapping_mul(0xBF58476D1CE4E5B9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94D049BB133111EB);
    ((z ^ (z >> 31)) >> 11) as f64 * (1.0 / (1u64 << 53) as f64)
}

pub(crate) fn gaussian(seed: &mut u64) -> (f32, f32) {
    let r = (-2.0 * (1.0 - uniform(seed)).ln()).sqrt();
    let t = std::f64::consts::TAU * uniform(seed);
    ((r * t.cos()) as f32, (r * t.sin()) as f32)
}
