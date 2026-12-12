//! VibeVoice uses two language graphs, diffusion, and an acoustic decoder.

use crate::graph::{cache_names, gaussian, session};
use ort::{
    session::{Session, SessionInputValue},
    value::{DynValue, Tensor},
};
use std::{collections::BTreeMap, path::Path};

const WIDTH: usize = 64;
const MAX_POSITIONS: i64 = 8192;

#[derive(Debug)]
pub struct VibeTts {
    base: Session,
    language: Session,
    diffusion: Session,
    decoder: Session,
    base_names: CacheNames,
    tts_names: CacheNames,
    text_window: usize,
    speech_window: usize,
}

#[derive(Debug)]
struct CacheNames {
    past: Vec<String>,
    present: Vec<String>,
}

impl CacheNames {
    fn new(layers: usize) -> Self {
        Self {
            past: cache_names("past", layers),
            present: cache_names("present", layers),
        }
    }
}

#[derive(Debug, Default)]
pub struct VibeVoicePrompt(BTreeMap<String, Tensor<f32>>);

impl VibeVoicePrompt {
    pub fn insert(&mut self, name: String, shape: Vec<i64>, data: Vec<f32>) -> Result<(), String> {
        let tensor = Tensor::from_array((shape, data)).map_err(|_| "Invalid voice tensor shape")?;
        if self.0.insert(name, tensor).is_some() {
            return Err("Duplicate voice tensor".into());
        }
        Ok(())
    }
}

struct Step {
    hidden: DynValue,
    cache: Vec<DynValue>,
    eos: Option<f32>,
}

fn step<'a>(
    graph: &mut Session,
    names: &'a CacheNames,
    seed: (&'a VibeVoicePrompt, &str),
    prior: Option<&'a Step>,
    mut inputs: Vec<(&'a str, SessionInputValue<'a>)>,
) -> Result<Step, String> {
    for (i, name) in names.past.iter().enumerate() {
        let value = match prior {
            Some(prior) => SessionInputValue::from(&prior.cache[i]),
            None => SessionInputValue::from(
                seed.0
                    .0
                    .get(&format!("{}.{name}", seed.1))
                    .ok_or("Missing speaker cache")?,
            ),
        };
        inputs.push((name, value));
    }
    let mut res = graph
        .run(inputs)
        .map_err(|_| "VibeVoice language graph failed")?;
    let eos = res
        .get("eos")
        .map(|value| {
            value
                .try_extract_tensor::<f32>()
                .ok()
                .and_then(|(_, data)| data.first().copied())
                .ok_or("Invalid end-of-speech value")
        })
        .transpose()?;
    let hidden = res
        .remove("hidden")
        .ok_or("Missing VibeVoice hidden state")?;
    let cache = names
        .present
        .iter()
        .map(|name| res.remove(name).ok_or("Missing VibeVoice language cache"))
        .collect::<Result<Vec<_>, _>>()?;
    Ok(Step { hidden, cache, eos })
}

fn width(value: &DynValue, dim: usize) -> Result<usize, String> {
    value
        .try_extract_tensor::<f32>()
        .ok()
        .and_then(|(shape, _)| shape.get(dim).and_then(|&n| usize::try_from(n).ok()))
        .ok_or_else(|| "Invalid VibeVoice output dimension".into())
}

fn language(
    graph: &mut Session,
    names: &CacheNames,
    seed: (&VibeVoicePrompt, &str),
    prior: Option<&Step>,
    hidden: &DynValue,
    text: bool,
) -> Result<Step, String> {
    let len = width(hidden, 1)?;
    let kind = Tensor::from_array(([1, len], vec![i64::from(text); len]))
        .map_err(|_| "Invalid VibeVoice language input")?;
    step(
        graph,
        names,
        seed,
        prior,
        vec![("hidden_in", hidden.into()), ("type_ids", (&kind).into())],
    )
}

impl VibeTts {
    pub fn open(
        dir: &Path,
        base_layers: usize,
        tts_layers: usize,
        text_window: usize,
        speech_window: usize,
    ) -> Result<Self, String> {
        if !(1..=128).contains(&base_layers)
            || !(1..=128).contains(&tts_layers)
            || !(1..=1024).contains(&text_window)
            || !(1..=1024).contains(&speech_window)
        {
            return Err("Unsupported VibeVoice TTS dimensions".into());
        }
        let open =
            |file| session(dir, file).map_err(|_| format!("Cannot open VibeVoice TTS {file}"));
        Ok(Self {
            base: open("base_lm.onnx")?,
            language: open("tts_lm.onnx")?,
            diffusion: open("diffusion.onnx")?,
            decoder: open("acoustic_decoder.onnx")?,
            base_names: CacheNames::new(base_layers),
            tts_names: CacheNames::new(tts_layers),
            text_window,
            speech_window,
        })
    }

    pub fn synthesize(
        &mut self,
        ids: &[i64],
        voice: &VibeVoicePrompt,
        mut noise: u64,
        mut progress: impl FnMut(u32),
    ) -> Result<Vec<f32>, String> {
        if ids.is_empty() || ids.len() > MAX_POSITIONS as usize {
            return Err("Invalid VibeVoice text token count".into());
        }
        let guidance = Tensor::from_array(([1], vec![1.5f32])).map_err(|_| "Invalid guidance")?;
        let initial_negative = voice
            .0
            .get("neg_tts.hidden")
            .ok_or("Missing speaker prompt state")?;
        let mut state = (None, None, None);
        let mut latents = Vec::new();
        let mut chunks = ids.chunks(self.text_window);
        let total = chunks.len();
        for window in 1.. {
            if let Some(tokens) = chunks.next() {
                let input = Tensor::from_array(([1, tokens.len()], tokens.to_vec()))
                    .map_err(|_| "Invalid VibeVoice text input")?;
                let base = step(
                    &mut self.base,
                    &self.base_names,
                    (voice, "base"),
                    state.0.as_ref(),
                    vec![("input_ids", (&input).into())],
                )?;
                state.1 = Some(language(
                    &mut self.language,
                    &self.tts_names,
                    (voice, "tts"),
                    state.1.as_ref(),
                    &base.hidden,
                    true,
                )?);
                state.0 = Some(base);
            }
            progress((100 * window / total).min(99) as u32);
            for _ in 0..self.speech_window {
                let positive: &Step = state.1.as_ref().ok_or("Missing positive language state")?;
                let negative: SessionInputValue<'_> = state
                    .2
                    .as_ref()
                    .map_or_else(|| initial_negative.into(), |v: &Step| (&v.hidden).into());
                let (embed, latent) = diffusion(
                    &mut self.diffusion,
                    &mut noise,
                    &guidance,
                    &positive.hidden,
                    negative,
                )?;
                state.1 = Some(language(
                    &mut self.language,
                    &self.tts_names,
                    (voice, "tts"),
                    Some(positive),
                    &embed,
                    false,
                )?);
                state.2 = Some(language(
                    &mut self.language,
                    &self.tts_names,
                    (voice, "neg_tts"),
                    state.2.as_ref(),
                    &embed,
                    false,
                )?);
                latents.extend(latent);
                let positive = state.1.as_ref().expect("language state");
                if positive.eos.ok_or("Missing end-of-speech value")? > 0.5
                    || width(positive.cache.first().ok_or("Missing language cache")?, 2)?
                        >= MAX_POSITIONS as usize
                    || latents.len() >= MAX_POSITIONS as usize * WIDTH
                {
                    return decode(&mut self.decoder, latents);
                }
            }
        }
        unreachable!("The acoustic frame count is bounded")
    }
}

fn diffusion(
    graph: &mut Session,
    noise: &mut u64,
    guidance: &Tensor<f32>,
    positive: &DynValue,
    negative: SessionInputValue<'_>,
) -> Result<(DynValue, [f32; WIDTH]), String> {
    let mut values = Vec::with_capacity(WIDTH);
    for _ in 0..WIDTH / 2 {
        let (a, b) = gaussian(noise);
        values.extend([a, b]);
    }
    let noise = Tensor::from_array(([1, WIDTH], values)).map_err(|_| "Invalid noise tensor")?;
    let mut result = graph
        .run(vec![
            ("noise", (&noise).into()),
            ("cfg_scale", guidance.into()),
            ("positive", positive.into()),
            ("negative", negative),
        ])
        .map_err(|_| "VibeVoice diffusion graph failed")?;
    let latent = result
        .get("latent")
        .and_then(|v| v.try_extract_tensor::<f32>().ok())
        .and_then(|(_, data)| data.try_into().ok())
        .ok_or("Invalid acoustic latent")?;
    let embed = result.remove("embed").ok_or("Missing acoustic embedding")?;
    Ok((embed, latent))
}

fn decode(graph: &mut Session, samples: Vec<f32>) -> Result<Vec<f32>, String> {
    let n = samples.len() / WIDTH;
    let input =
        Tensor::from_array(([1, n, WIDTH], samples)).map_err(|_| "Invalid acoustic input")?;
    let mut result = graph
        .run(ort::inputs! {"latents" => input})
        .map_err(|_| "VibeVoice acoustic graph failed")?;
    let audio = result.remove("audio").ok_or("Missing VibeVoice audio")?;
    let (_, audio) = audio
        .try_extract_tensor::<f32>()
        .map_err(|_| "Invalid VibeVoice audio type")?;
    if audio.is_empty() || audio.iter().any(|v| !v.is_finite()) {
        return Err("Invalid VibeVoice samples".into());
    }
    Ok(audio.to_vec())
}
