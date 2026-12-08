//! Qwen's pinned speech catalogue, installed bundles and text prompts.

use crate::{
    assets::field,
    speech::{Worker, mono, wav_with},
};
use serde_json::{Value, json};
use std::{
    fs,
    path::{Path, PathBuf},
};
use tokenizers::Tokenizer;
use vis_core::ports::{Audio, SpeechWork};
use vis_inference_ffi::{Qwen, QwenChunk, QwenReference};

pub(crate) const ENGINE: &str = "qwen3-tts-local";
const ASSET: &str = "qwen3-tts-12hz-1.7b-customvoice-int4";
const BASE: &str = "qwen3-tts-12hz-1.7b-base-int4";
const EXPORT: &str = "qwen3-tts-12hz-1.7b-base-vis-export";
const RATE: u32 = 24000;
const SAMPLE: &str =
    "This is how I sound, reading at an ordinary pace, with the pauses left where they fall.";

#[derive(Debug)]
pub(crate) struct Model {
    graph: Qwen,
    tokenizer: Tokenizer,
    config: Value,
    clone: bool,
}

impl Model {
    fn open(dir: &Path, shared: &Path, export: Option<&Path>) -> Result<Self, String> {
        let config = fs::File::open(dir.join("config.json"))
            .map_err(|_| "Cannot open the Qwen3-TTS profile")?;
        let config = serde_json::from_reader(config).map_err(|_| "Invalid Qwen3-TTS profile")?;
        let tokenizer = Tokenizer::from_file(shared.join("tokenizer.json"))
            .map_err(|_| "Cannot open the Qwen3-TTS tokenizer")?;
        Ok(Self {
            graph: Qwen::open(dir, shared, export)?,
            tokenizer,
            config,
            clone: export.is_some(),
        })
    }

    fn tokenize(&self, prompt: String) -> Result<Vec<i64>, String> {
        let row = self
            .tokenizer
            .encode(prompt, false)
            .map_err(|_| "Cannot tokenize the Qwen3-TTS prompt")?;
        if row.get_ids().len() > 4096 {
            return Err("The Qwen3-TTS prompt is too long".into());
        }
        Ok(row.get_ids().iter().map(|&id| i64::from(id)).collect())
    }

    fn reference(&mut self, recording: &Path, text: &str) -> Result<QwenReference, String> {
        let bytes = fs::read(recording).map_err(|_| "Cannot read the reference clip")?;
        let (rate, pcm) = mono(&bytes).ok_or("Invalid voice clip")?;
        let tokens = if text.trim().is_empty() {
            Vec::new()
        } else {
            let prompt = self.tokenize(format!(
                "<|im_start|>assistant\n{}<|im_end|>\n",
                text.trim()
            ))?;
            prompt
                .get(3..prompt.len().saturating_sub(2))
                .ok_or("Invalid Qwen3-TTS reference prompt")?
                .to_vec()
        };
        self.graph
            .reference(crate::asr::resample_to(pcm, rate, RATE), tokens)
    }

    fn speak(
        &mut self,
        text: &str,
        voice: &str,
        reference: Option<&QwenReference>,
        mut seed: u64,
        mut progress: impl FnMut(u32),
    ) -> Result<Vec<f32>, String> {
        let chunks = chunks(text);
        let config = &self.config;
        let talker = &config["talker_config"];
        let token = |value: &Value| {
            value
                .as_i64()
                .filter(|v| *v >= 0)
                .ok_or("Invalid Qwen3-TTS codec profile")
        };
        let codec = |key| token(&talker[key]);
        let special = [
            token(&config["tts_bos_token_id"])?,
            token(&config["tts_eos_token_id"])?,
            token(&config["tts_pad_token_id"])?,
        ];
        let eos = usize::try_from(codec("codec_eos_token_id")?)
            .map_err(|_| "Invalid Qwen3-TTS profile")?;
        let mut audio = Vec::new();
        for (i, piece) in chunks.iter().enumerate() {
            let n = piece.encode_utf16().count();
            let mut ids = Vec::new();
            let language = language(piece);
            let spoken = if language == "chinese" {
                talker["spk_is_dialect"][voice].as_str().unwrap_or(language)
            } else {
                language
            };
            if let Some(lang) = talker["codec_language_id"][spoken].as_i64() {
                ids.extend([codec("codec_think_id")?, codec("codec_think_bos_id")?, lang]);
            } else {
                ids.extend([codec("codec_nothink_id")?, codec("codec_think_bos_id")?]);
            }
            ids.push(codec("codec_think_eos_id")?);
            let speaker_row = ids.len();
            let pad = codec("codec_pad_id")?;
            ids.extend([
                if reference.is_some() {
                    pad
                } else {
                    token(&talker["spk_id"][voice])?
                },
                pad,
                codec("codec_bos_id")?,
            ]);
            let text = self.tokenize(format!(
                "<|im_start|>assistant\n{piece}<|im_end|>\n<|im_start|>assistant\n"
            ))?;
            let chunk = QwenChunk {
                text: &text,
                codec: &ids,
                speaker_row,
                eos,
                special,
                limit: 2048.min(75 + 6 * n),
            };
            if i != 0 {
                audio.resize(audio.len() + 4800, 0.0);
            }
            audio.extend(self.graph.speak(chunk, reference, &mut seed, |frames| {
                let part = (frames as f64 / n.max(20) as f64).min(0.95);
                progress(99.min((100.0 * (i as f64 + part) / chunks.len() as f64) as u32));
            })?);
        }
        Ok(audio)
    }
}

impl Worker {
    pub(crate) fn required(&self, engine: &str, id: Option<&str>) -> Result<Vec<&Value>, String> {
        if engine != ENGINE {
            return self.assets.required(engine, id);
        }
        let mut assets = vec![self.assets.entry(ASSET)];
        if id.is_some_and(|id| self.voices.clip(id).is_some()) {
            assets.extend([self.assets.entry(BASE), self.assets.entry(EXPORT)]);
        }
        Ok(assets)
    }

    fn qwen_builtins(&self) -> impl Iterator<Item = &Value> {
        self.assets.entry(ASSET)["voices"]
            .as_array()
            .into_iter()
            .flatten()
    }

    pub(crate) fn qwen_voices(&self) -> Vec<Value> {
        let imports = self.voices.all();
        self.qwen_builtins()
            .filter(|row| !imports.iter().any(|other| other["id"] == row["id"]))
            .cloned()
            .chain(imports.iter().cloned())
            .map(|mut row| {
                let id = field(&row, "id");
                let model = self
                    .required(ENGINE, Some(id))
                    .map(|assets| self.assets.state(&assets, false));
                if self.qwen_sample_path(id).is_some_and(|p| p.is_file()) {
                    row["is_sample_ready"] = json!(true);
                } else if self.qwen_ready(id) {
                    row["is_sample_preparable"] = json!(true);
                }
                if let Ok(model) = model {
                    row["model"] = model;
                }
                row.as_object_mut()
                    .expect("Qwen voice row")
                    .remove("gender");
                row
            })
            .collect()
    }

    fn qwen_ready(&self, id: &str) -> bool {
        self.required(ENGINE, Some(id))
            .is_ok_and(|assets| assets.iter().all(|asset| self.assets.installed(asset)))
    }

    pub(crate) fn qwen_synthesize(
        &self,
        work: &SpeechWork,
        progress: impl FnMut(u32),
    ) -> Result<(u32, Audio), String> {
        let available = || {
            self.qwen_voices()
                .into_iter()
                .next()
                .and_then(|row| row["id"].as_str().map(str::to_owned))
        };
        let voice = work
            .voice
            .clone()
            .or_else(available)
            .ok_or("No Qwen3-TTS voice is available")?;
        let samples = self.qwen_speak(
            &voice,
            &work.text,
            u64::from(work.seed.unwrap_or(7)),
            progress,
        )?;
        Ok((RATE, wave(&samples)?))
    }

    fn qwen_speak(
        &self,
        id: &str,
        text: &str,
        seed: u64,
        progress: impl FnMut(u32),
    ) -> Result<Vec<f32>, String> {
        let clip = self.voices.clip(id);
        if clip.is_none() && !self.qwen_builtins().any(|row| row["id"] == id) {
            return Err(format!("No Qwen3-TTS voice named {id:?}"));
        }
        if !self.qwen_ready(id) {
            return Err("The Qwen3-TTS model is not installed".into());
        }
        let clone = clip.is_some();
        let mut slot = self.qwen.lock().map_err(|_| "The speech worker failed")?;
        if slot.as_ref().is_none_or(|model| model.clone != clone) {
            *slot = None;
            let shared = self.assets.dir(self.assets.entry(ASSET));
            let model = if clone {
                Model::open(
                    &self.assets.dir(self.assets.entry(BASE)),
                    &shared,
                    Some(&self.assets.dir(self.assets.entry(EXPORT))),
                )?
            } else {
                Model::open(&shared, &shared, None)?
            };
            *slot = Some(model);
        }
        let model = slot.as_mut().expect("opened Qwen3-TTS model");
        let reference = clip
            .map(|clip| {
                let meta = self.voices.public(id).unwrap_or_default();
                model.reference(&clip, field(&meta, "clip_text"))
            })
            .transpose()?;
        model.speak(text, id, reference.as_ref(), seed, progress)
    }

    fn qwen_sample_path(&self, id: &str) -> Option<PathBuf> {
        let stem = if let Some(clip) = self.voices.clip(id) {
            let meta = fs::metadata(clip).ok()?;
            let modified = meta
                .modified()
                .ok()?
                .duration_since(std::time::UNIX_EPOCH)
                .ok()?
                .as_millis() as u64;
            let voice = self.voices.public(id)?;
            let hash = vector_hash(meta.len(), modified, voice["clip_text"].as_str());
            format!("imported-{id}-{hash:x}")
        } else if self.qwen_builtins().any(|v| v["id"] == id) {
            id.to_owned()
        } else {
            return None;
        };
        Some(
            self.assets
                .spoken_sample("qwen3-tts", &format!("{stem}.wav")),
        )
    }

    pub(crate) fn qwen_sample(&self, id: &str) -> Result<Option<Audio>, String> {
        let Some(path) = self.qwen_sample_path(id) else {
            return Ok(None);
        };
        if path.is_file() {
            let bytes = fs::read(path).map_err(|_| "Cannot read the Qwen3-TTS sample")?;
            return Ok(Some(Audio {
                bytes,
                media_type: Some("audio/wav".into()),
            }));
        }
        if !self.qwen_ready(id) {
            return Ok(None);
        }
        let mut samples = self.qwen_speak(id, SAMPLE, 7, |_| {})?;
        let peak = samples
            .iter()
            .fold(0.0_f32, |peak, sample| peak.max(sample.abs()));
        if peak >= 1.0e-6 {
            samples.iter_mut().for_each(|n| *n *= 0.7 / peak);
        }
        let audio = wave(&samples)?;
        fs::create_dir_all(path.parent().expect("spoken sample directory"))
            .and_then(|()| crate::voice::write_atomic(&path, &audio.bytes))
            .map_err(|_| "Cannot save the Qwen3-TTS sample")?;
        Ok(Some(audio))
    }
}

fn wave(samples: &[f32]) -> Result<Audio, String> {
    wav_with(RATE, samples, |n| {
        (0.5 + 32767.0 * f64::from(n.clamp(-1.0, 1.0))).floor() as i16
    })
}

fn chunks(text: &str) -> Vec<String> {
    let mut parts = Vec::new();
    let mut current = String::new();
    let mut start = 0;
    let mut end_sentence = false;
    for (i, ch) in text.char_indices() {
        if ch == '\n' || ch.is_whitespace() && end_sentence {
            push_sentence(&mut parts, &mut current, &text[start..i]);
            start = i + ch.len_utf8();
        }
        end_sentence = ".!?…。！？".contains(ch);
    }
    push_sentence(&mut parts, &mut current, &text[start..]);
    if !current.is_empty() {
        parts.push(current);
    }
    parts
}

fn push_sentence(parts: &mut Vec<String>, current: &mut String, sentence: &str) {
    let sentence = sentence.trim();
    if sentence.is_empty() {
        return;
    }
    if !current.is_empty()
        && current.encode_utf16().count() + 1 + sentence.encode_utf16().count() > 300
    {
        parts.push(std::mem::take(current));
    }
    if !current.is_empty() {
        current.push(' ');
    }
    current.push_str(sentence);
}

fn language(text: &str) -> &str {
    let codes = text.chars().map(u32::from);
    if codes
        .clone()
        .any(|n| matches!(n, 0x3040..=0x30ff | 0x31f0..=0x31ff | 0xff66..=0xff9f))
    {
        return "japanese";
    }
    if codes
        .clone()
        .any(|n| matches!(n, 0x1100..=0x11ff | 0x3130..=0x318f | 0xa960..=0xa97f | 0xac00..=0xd7ff))
    {
        return "korean";
    }
    if codes.clone().any(
        |n| matches!(n, 0x3400..=0x4dbf | 0x4e00..=0x9fff | 0xf900..=0xfaff | 0x20000..=0x323af),
    ) {
        return "chinese";
    }
    if codes
        .clone()
        .any(|n| matches!(n, 0x0400..=0x052f | 0x2de0..=0x2dff | 0xa640..=0xa69f))
    {
        return "russian";
    }
    const WORDS: [(&str, &str); 6] = [
        (
            "english",
            "the and is of to in that it was for with are this you not on they have but be",
        ),
        (
            "german",
            "der die das und ist nicht ich mit sie ein eine zu den auf es auch sich dem wir wie",
        ),
        (
            "french",
            "le la les et est une des que pas dans pour qui sur du au ce il elle nous avec",
        ),
        (
            "spanish",
            "el los las y es una del por con para se su como pero muy está hay sus fue al",
        ),
        (
            "italian",
            "il gli e è della per non con sono di che una nel anche ma questo alla dei delle più",
        ),
        (
            "portuguese",
            "o os e é uma do da não em para com um se mais como dos das foi ao muito",
        ),
    ];
    let lower = text.to_lowercase();
    let words = lower
        .split(|ch: char| !ch.is_alphabetic())
        .filter(|w| !w.is_empty());
    let mut scores = WORDS.map(|(lang, list)| {
        (
            words
                .clone()
                .filter(|word| list.split(' ').any(|w| w == *word))
                .count(),
            lang,
        )
    });
    scores.sort_unstable_by_key(|r| r.0);
    let (best, lang) = scores[5];
    if best >= 2 && best > scores[4].0 {
        lang
    } else {
        ""
    }
}

// The ordered vector hash uses Murmur3 over the hash of each item.
fn vector_hash(length: u64, modified: u64, text: Option<&str>) -> u32 {
    fn mix(hash: u32, key: u32) -> u32 {
        let key = key
            .wrapping_mul(0xcc9e2d51)
            .rotate_left(15)
            .wrapping_mul(0x1b873593);
        (hash ^ key)
            .rotate_left(13)
            .wrapping_mul(5)
            .wrapping_add(0xe6546b64)
    }
    fn finish(mut hash: u32, len: u32) -> u32 {
        hash ^= len;
        hash = (hash ^ (hash >> 16)).wrapping_mul(0x85ebca6b);
        hash = (hash ^ (hash >> 13)).wrapping_mul(0xc2b2ae35);
        hash ^ (hash >> 16)
    }
    let long = |v: u64| {
        if v == 0 {
            0
        } else {
            finish(mix(mix(0, v as u32), (v >> 32) as u32), 8)
        }
    };
    let text = text.map_or(0, |text| {
        let hash = text
            .encode_utf16()
            .fold(0_u32, |h, c| h.wrapping_mul(31).wrapping_add(u32::from(c)));
        if hash == 0 {
            0
        } else {
            finish(mix(0, hash), 4)
        }
    });
    let ordered = [long(length), long(modified), text]
        .into_iter()
        .fold(1_u32, |h, v| h.wrapping_mul(31).wrapping_add(v));
    finish(mix(0, ordered), 3)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn prompt_language_and_chunks() {
        for (text, expected) in [
            ("This is how I sound with pauses.", "english"),
            ("日本語です。测试", "japanese"),
            ("一句中文的句子。", "chinese"),
            ("Carter", ""),
        ] {
            assert_eq!(language(text), expected, "{text}");
        }
        let first = format!("{}!", "a".repeat(295));
        assert_eq!(
            chunks(&format!(" {first} Again?\n Yes. ")),
            [first, "Again? Yes.".to_owned()]
        );
    }

    #[test]
    fn sample_stems_match_the_recorded_vector_hash() {
        for (stem, expected) in [
            (None, 0x8c6293ee),
            (Some("narration"), 0x09c1f442),
            (Some("Tōkyō"), 0x3cd0d785),
        ] {
            assert_eq!(
                vector_hash(123456, 1740000000000, stem),
                expected,
                "{stem:?}"
            );
        }
    }
}
