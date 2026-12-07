//! Load the pinned VibeVoice TTS graphs and their speaker prompt pack.

use crate::{
    assets::{Assets, field},
    speech::{Worker, wav_with},
};
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    fs::{self, File},
    io::{Read, Seek, SeekFrom},
    path::Path,
};
use tokenizers::Tokenizer;
use vis_core::ports::{Audio, SpeechWork};
use vis_inference_ffi::{VibeTts, VibeVoicePrompt};

pub(crate) const ENGINE: &str = "vibevoice-local";
pub(crate) const ASSET: &str = "vibevoice-realtime-0.5b-int8";
const SAMPLES: &str = "vibevoice-voice-samples";

#[derive(Debug)]
pub(crate) struct Model {
    graph: VibeTts,
    tokenizer: Tokenizer,
    index: Value,
    rate: u32,
    prompts: BTreeMap<String, VibeVoicePrompt>,
}

fn read_json(path: &Path) -> Result<Value, String> {
    serde_json::from_reader(File::open(path).map_err(|_| "Cannot open VibeVoice metadata")?)
        .map_err(|_| "Invalid VibeVoice metadata".into())
}

impl Model {
    fn open(path: &Path) -> Result<Self, String> {
        let meta = read_json(&path.join("vibevoice.json"))?;
        let dim = |key| {
            meta[key]
                .as_u64()
                .and_then(|n| usize::try_from(n).ok())
                .ok_or("Missing VibeVoice dimension")
        };
        let rate = u32::try_from(dim("sample_rate")?)
            .ok()
            .filter(|n| (8000..=96000).contains(n))
            .ok_or("Invalid VibeVoice sample rate")?;
        let tokenizer = Tokenizer::from_file(path.join("tokenizer.json"))
            .map_err(|_| "Cannot open the VibeVoice tokenizer")?;
        Ok(Self {
            graph: VibeTts::open(
                path,
                dim("base_layers")?,
                dim("tts_layers")?,
                dim("text_window")?,
                dim("speech_window")?,
            )?,
            tokenizer,
            index: read_json(&path.join("voices.json"))?,
            rate,
            prompts: BTreeMap::new(),
        })
    }

    fn speak(
        &mut self,
        path: &Path,
        id: &str,
        text: &str,
        seed: u64,
        progress: impl FnMut(u32),
    ) -> Result<(u32, Vec<f32>), String> {
        if !self.prompts.contains_key(id) {
            let tensors = self.index["voices"]
                .as_array()
                .into_iter()
                .flatten()
                .find(|row| row["id"] == id)
                .and_then(|row| row["tensors"].as_array())
                .ok_or("Missing VibeVoice speaker prompt")?;
            let prompt = load_prompt(&path.join("voices.bin"), tensors)?;
            // Bound retained prompt data. Graph sessions stay resident.
            self.prompts.clear();
            self.prompts.insert(id.into(), prompt);
        }
        let encoded = self
            .tokenizer
            .encode(format!("{}\n", text.trim()), false)
            .map_err(|_| "Cannot tokenize VibeVoice text")?;
        let tokens: Vec<_> = encoded.get_ids().iter().map(|&id| i64::from(id)).collect();
        self.graph
            .synthesize(&tokens, &self.prompts[id], seed, progress)
            .map(|samples| (self.rate, samples))
    }
}

fn load_prompt(path: &Path, tensors: &[Value]) -> Result<VibeVoicePrompt, String> {
    let mut input = File::open(path).map_err(|_| "Cannot open VibeVoice speaker prompts")?;
    let file_size = input
        .metadata()
        .map_err(|_| "Cannot inspect VibeVoice speaker prompts")?
        .len();
    let mut budget = 128 * 1024 * 1024u64;
    let mut prompt = VibeVoicePrompt::default();
    for spec in tensors {
        let invalid = "Invalid VibeVoice speaker tensor";
        let name = spec["name"].as_str().ok_or(invalid)?;
        if name.len() > 96 {
            return Err(invalid.into());
        }
        let shape: Vec<i64> = spec["shape"]
            .as_array()
            .filter(|dims| (1..=4).contains(&dims.len()))
            .ok_or(invalid)?
            .iter()
            .map(|dim| {
                dim.as_i64()
                    .filter(|n| (1..=16384).contains(n))
                    .ok_or(invalid)
            })
            .collect::<Result<_, _>>()?;
        let bytes = shape
            .iter()
            .try_fold(2u64, |size, &dim| size.checked_mul(dim as u64))
            .ok_or(invalid)?;
        let offset = spec["offset"]
            .as_u64()
            .filter(|pos| pos.checked_add(bytes).is_some_and(|end| end <= file_size))
            .ok_or(invalid)?;
        if spec["bytes"].as_u64() != Some(bytes) || bytes > budget {
            return Err(invalid.into());
        }
        budget -= bytes;
        let mut raw = vec![0; bytes as usize];
        input
            .seek(SeekFrom::Start(offset))
            .and_then(|_| input.read_exact(&mut raw))
            .map_err(|_| invalid)?;
        let data = raw
            .as_chunks::<2>()
            .0
            .iter()
            .map(|&bits| f32::from_bits(u32::from(u16::from_le_bytes(bits)) << 16))
            .collect();
        prompt.insert(name.into(), shape, data)?;
    }
    Ok(prompt)
}

fn catalogue(assets: &Assets) -> &[Value] {
    assets.entry(ASSET)["voices"]
        .as_array()
        .expect("VibeVoice catalog")
}

pub(crate) fn asset<'a>(assets: &'a Assets, id: Option<&str>) -> Result<&'a Value, String> {
    let known = id.is_none_or(|id| catalogue(assets).iter().any(|row| row["id"] == id));
    if !known {
        return Err("No VibeVoice voice has this name".into());
    }
    Ok(assets.entry(ASSET))
}

fn packed(assets: &Assets, id: &str) -> bool {
    assets.entry(SAMPLES)["requires"]
        .as_array()
        .expect("VibeVoice samples")
        .iter()
        .any(|file| file == &format!("{id}.wav"))
}

impl Worker {
    pub(crate) fn vibe_synthesize(
        &self,
        work: &SpeechWork,
        progress: impl FnMut(u32),
    ) -> Result<(u32, Audio), String> {
        let model = asset(&self.assets, work.voice.as_deref())?;
        let id = work
            .voice
            .as_deref()
            .unwrap_or_else(|| field(&catalogue(&self.assets)[0], "id"));
        let path = self.assets.dir(model);
        let (rate, samples) = self.vibe_samples(
            &path,
            id,
            &work.text,
            u64::from(work.seed.unwrap_or(7)),
            progress,
        )?;
        Ok((rate, wave(rate, &samples)?))
    }

    fn vibe_samples(
        &self,
        path: &Path,
        id: &str,
        text: &str,
        seed: u64,
        progress: impl FnMut(u32),
    ) -> Result<(u32, Vec<f32>), String> {
        let mut slot = self.vibe.lock().map_err(|_| "The speech worker failed")?;
        if slot.is_none() {
            *slot = Some(Model::open(path)?);
        }
        slot.as_mut()
            .expect("opened VibeVoice model")
            .speak(path, id, text, seed, progress)
    }

    pub(crate) fn vibe_voices(&self) -> Vec<Value> {
        catalogue(&self.assets)
            .iter()
            .map(|voice| {
                let id = field(voice, "id");
                let mut row =
                    json!({"id": id, "label": voice["label"], "language": voice["language"]});
                if self.vibe_sample_path(id).is_some() {
                    row["is_sample_ready"] = json!(true);
                } else if packed(&self.assets, id)
                    || self.assets.installed(self.assets.entry(ASSET))
                {
                    row["is_sample_preparable"] = json!(true);
                }
                row
            })
            .collect()
    }

    fn vibe_sample_path(&self, id: &str) -> Option<std::path::PathBuf> {
        let file = format!("{id}.wav");
        [
            self.assets.dir(self.assets.entry(SAMPLES)).join(&file),
            self.assets.spoken_sample("vibevoice", &file),
        ]
        .into_iter()
        .find(|f| f.is_file())
    }

    pub(crate) fn vibe_sample(&self, id: &str) -> Result<Option<Audio>, String> {
        let Some(voice) = catalogue(&self.assets).iter().find(|row| row["id"] == id) else {
            return Ok(None);
        };
        let pack = self.assets.entry(SAMPLES);
        if self.vibe_sample_path(id).is_none() && packed(&self.assets, id) {
            crate::assets::install(pack, &self.assets.dir(pack), |_, _| {})
                .map_err(|_| "Cannot install the VibeVoice samples")?;
        }
        if let Some(path) = self.vibe_sample_path(id) {
            let bytes = fs::read(path).map_err(|_| "Cannot read the sample")?;
            return Ok(Some(Audio {
                bytes,
                media_type: Some("audio/wav".into()),
            }));
        }
        let model = self.assets.entry(ASSET);
        if !self.assets.installed(model) {
            return Ok(None);
        }
        let (rate, mut samples) = self.vibe_samples(
            &self.assets.dir(model),
            id,
            sample_text(field(voice, "language")),
            7,
            |_| {},
        )?;
        let peak = samples
            .iter()
            .fold(0.0f32, |peak, value| peak.max(value.abs()));
        if peak >= 1.0e-6 {
            samples.iter_mut().for_each(|n| *n *= 0.7 / peak);
        }
        let audio = wave(rate, &samples)?;
        let path = self.assets.spoken_sample("vibevoice", &format!("{id}.wav"));
        fs::create_dir_all(path.parent().expect("spoken sample directory"))
            .and_then(|()| crate::voice::write_atomic(&path, &audio.bytes))
            .map_err(|_| "Cannot save the VibeVoice sample")?;
        Ok(Some(audio))
    }
}

fn wave(rate: u32, samples: &[f32]) -> Result<Audio, String> {
    wav_with(rate, samples, |n| {
        (0.5 + 32767.0 * f64::from(n.clamp(-1.0, 1.0))).floor() as i16
    })
}

fn sample_text(language: &str) -> &str {
    match language.split('-').next().unwrap_or_default() {
        "de" => {
            "So klinge ich, wenn ich in normalem Tempo lese, mit den Pausen dort, wo sie hingehören."
        }
        "es" => "Así sueno yo, leyendo a un ritmo normal, con las pausas donde caen.",
        "fr" => {
            "Voici ma voix, quand je lis à un rythme normal, avec les pauses là où elles tombent."
        }
        "it" => "Ecco come suono, leggendo a un ritmo normale, con le pause dove capitano.",
        "ja" => "これが私の声です。普通の速さで、区切りは自然なところで読んでいます。",
        "ko" => "이것이 제 목소리입니다. 보통 속도로, 쉼은 자연스러운 곳에 두고 읽고 있습니다.",
        "nl" => "Zo klink ik, als ik in normaal tempo lees, met de pauzes waar ze vallen.",
        "pl" => "Tak brzmię, czytając w zwykłym tempie, z pauzami tam, gdzie wypadają.",
        "pt" => "É assim que eu soo, lendo num ritmo normal, com as pausas onde elas caem.",
        _ => {
            "This is how I sound, reading at an ordinary pace, with the pauses left where they fall."
        }
    }
}
