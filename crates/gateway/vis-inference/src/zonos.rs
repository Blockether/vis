//! ZONOS3-Mini in the Vis engine: voices cloned from a short clip.

use crate::{
    assets::field,
    speech::{Worker, mono, wav_with},
};
use serde_json::{Value, json};
use std::{fs, path::PathBuf, time::UNIX_EPOCH};
use vis_gateway_core::ports::{Audio, SpeechWork};

pub(crate) const ENGINE: &str = "zonos3-local";
pub(crate) const ASSET: &str = "zonos3-mini";
pub(crate) const RATE: u32 = 44_100;
const SAMPLE: &str =
    "This is how I sound, reading at an ordinary pace, with the pauses left where they fall.";

impl Worker {
    pub(crate) fn required(&self, engine: &str, _id: Option<&str>) -> Result<Vec<&Value>, String> {
        if engine == ENGINE {
            Ok(vec![self.assets.entry(ASSET)])
        } else {
            self.assets.required(engine)
        }
    }

    fn zonos_builtins(&self) -> impl Iterator<Item = &Value> {
        self.assets.entry(ASSET)["voices"]
            .as_array()
            .into_iter()
            .flatten()
    }

    fn zonos_ready(&self) -> bool {
        self.assets.installed(self.assets.entry(ASSET))
    }

    pub(crate) fn zonos_voices(&self) -> Vec<Value> {
        let imports = self.voices.all();
        let model = self.assets.state(&[self.assets.entry(ASSET)], false);
        let builtins = self
            .zonos_builtins()
            .filter(|voice| !imports.iter().any(|import| import["id"] == voice["id"]))
            .cloned()
            .collect::<Vec<_>>();
        builtins
            .into_iter()
            .chain(imports)
            .map(|mut row| {
                let id = field(&row, "id").to_owned();
                if self
                    .zonos_sample_path(&id)
                    .is_some_and(|path| path.is_file())
                {
                    row["is_sample_ready"] = json!(true);
                } else if self.zonos_ready() {
                    row["is_sample_preparable"] = json!(true);
                }
                row["model"] = model.clone();
                if let Some(row) = row.as_object_mut() {
                    row.remove("embedding");
                }
                row
            })
            .collect()
    }

    pub(crate) fn zonos_synthesize(&self, work: &SpeechWork) -> Result<(u32, Audio), String> {
        let voice = match &work.voice {
            Some(voice) => voice.clone(),
            None => self.default_zonos_voice()?,
        };
        let samples = self.zonos_speak(
            &voice,
            &self.lexicon.spelling(&work.text),
            work.seed.unwrap_or(7),
        )?;
        self.listen_back(&work.text, &samples, RATE);
        Ok((RATE, wave(&samples)?))
    }

    pub(crate) fn default_zonos_voice(&self) -> Result<String, String> {
        self.zonos_voices()
            .first()
            .map(|row| field(row, "id").to_owned())
            .ok_or_else(|| "No ZONOS3 voice is available".into())
    }

    /// Key of an imported clip: changes when the clip file or its transcript changes.
    fn clip_key(&self, id: &str) -> Option<String> {
        let clip = self.voices.clip(id)?;
        let meta = fs::metadata(clip).ok()?;
        let modified = meta
            .modified()
            .ok()?
            .duration_since(UNIX_EPOCH)
            .ok()?
            .as_millis();
        let voice = self.voices.public(id)?;
        let text = voice["clip_text"].as_str().unwrap_or_default();
        let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
        let input = format!("{}:{modified}:{text}", meta.len());
        for byte in input.bytes() {
            hash = (hash ^ u64::from(byte)).wrapping_mul(0x0100_0000_01b3);
        }
        Some(format!("imported-{id}-{hash:x}"))
    }

    fn zonos_sample_path(&self, id: &str) -> Option<PathBuf> {
        let stem = if self.voices.clip(id).is_some() {
            self.clip_key(id)?
        } else if self.zonos_builtins().any(|voice| voice["id"] == id) {
            id.to_owned()
        } else {
            return None;
        };
        Some(self.assets.spoken_sample("zonos3", &format!("{stem}.wav")))
    }

    /// The speaker embedding of a voice. An imported clip is embedded once and cached.
    fn zonos_embedding(
        &self,
        model: &vis_inference_c::Zonos,
        id: &str,
    ) -> Result<Vec<f32>, String> {
        if let Some(clip) = self.voices.clip(id) {
            let key = self.clip_key(id).ok_or("Cannot read the voice clip")?;
            let cache = self.assets.spoken_sample("zonos3", &format!("{key}.f32"));
            if let Ok(bytes) = fs::read(&cache) {
                return Ok(floats(&bytes));
            }
            let bytes = fs::read(clip).map_err(|_| "Cannot read the voice clip")?;
            let (rate, pcm) = mono(&bytes).ok_or("The voice clip is not a WAV file")?;
            let pcm = crate::asr::resample_to(pcm, rate, RATE);
            let embedding = model.embed(&pcm).map_err(|err| err.to_string())?;
            let raw = embedding
                .iter()
                .flat_map(|n| n.to_le_bytes())
                .collect::<Vec<_>>();
            fs::create_dir_all(cache.parent().ok_or("Cannot save the voice")?)
                .and_then(|()| crate::voice::write_atomic(&cache, &raw))
                .map_err(|_| "Cannot save the voice")?;
            return Ok(embedding);
        }
        let voice = self
            .zonos_builtins()
            .find(|voice| voice["id"] == id)
            .ok_or_else(|| format!("No ZONOS3 voice named {id:?}"))?;
        let path = self
            .assets
            .dir(self.assets.entry(ASSET))
            .join(field(voice, "embedding"));
        fs::read(path)
            .map(|bytes| floats(&bytes))
            .map_err(|_| format!("Cannot read the ZONOS3 voice {id:?}"))
    }

    pub(crate) fn with_zonos<T>(
        &self,
        run: impl FnOnce(&vis_inference_c::Zonos) -> Result<T, String>,
    ) -> Result<T, String> {
        if !self.zonos_ready() {
            return Err("The ZONOS3 model is not installed".into());
        }
        let mut slot = self.zonos.lock().map_err(|_| "The speech worker failed")?;
        if slot.is_none() {
            let dir = self.assets.dir(self.assets.entry(ASSET));
            let model = vis_inference_c::Zonos::open(&dir).map_err(|err| err.to_string())?;
            *slot = Some((model, std::time::Instant::now()));
        }
        let (model, used) = slot.as_mut().ok_or("The speech worker failed")?;
        let result = run(model);
        *used = std::time::Instant::now();
        result
    }

    pub(crate) fn zonos_speak(&self, id: &str, text: &str, seed: u32) -> Result<Vec<f32>, String> {
        self.with_zonos(|model| {
            let embedding = self.zonos_embedding(model, id)?;
            model
                .speak(text, &embedding, seed)
                .map_err(|err| err.to_string())
        })
    }

    pub(crate) fn zonos_sample(&self, id: &str) -> Result<Option<Audio>, String> {
        let Some(path) = self.zonos_sample_path(id) else {
            return Ok(None);
        };
        if path.is_file() {
            let bytes = fs::read(path).map_err(|_| "Cannot read the ZONOS3 sample")?;
            return Ok(Some(Audio {
                bytes,
                media_type: Some("audio/wav".into()),
            }));
        }
        if !self.zonos_ready() {
            return Ok(None);
        }
        let mut samples = self.zonos_speak(id, SAMPLE, 7)?;
        let peak = samples.iter().fold(0.0_f32, |peak, n| peak.max(n.abs()));
        if peak >= 1.0e-6 {
            samples.iter_mut().for_each(|n| *n *= 0.7 / peak);
        }
        let audio = wave(&samples)?;
        fs::create_dir_all(path.parent().ok_or("Cannot save the ZONOS3 sample")?)
            .and_then(|()| crate::voice::write_atomic(&path, &audio.bytes))
            .map_err(|_| "Cannot save the ZONOS3 sample")?;
        Ok(Some(audio))
    }
}

fn floats(bytes: &[u8]) -> Vec<f32> {
    bytes
        .as_chunks::<4>()
        .0
        .iter()
        .map(|chunk| f32::from_le_bytes(*chunk))
        .collect()
}

fn wave(samples: &[f32]) -> Result<Audio, String> {
    wav_with(RATE, samples, |n| {
        (0.5 + 32767.0 * f64::from(n.clamp(-1.0, 1.0))).floor() as i16
    })
}

#[cfg(test)]
mod tests {
    use super::{RATE, floats, fs};

    /// Exercise both local models with VIS_INFER_ZONOS and VIS_INFER_GIGAAM model directories.
    #[test]
    fn spoken_technical_terms_survive_recognition() {
        let (Some(dir), Some(asr)) = (
            crate::env_path("VIS_INFER_ZONOS"),
            crate::env_path("VIS_INFER_GIGAAM"),
        ) else {
            return;
        };
        let tts = vis_inference_c::Zonos::open(&dir).unwrap();
        let voice = floats(&fs::read(dir.join("voices/willow.f32")).unwrap());
        let mut model = crate::asr::Model::open(&asr).unwrap();
        let lexicon = crate::lexicon::Lexicon::default();
        let language = crate::LiveLanguage::default();
        for (lang, text) in [
            ("en", "Please check whether SQLite works correctly."),
            (
                "pl",
                "Chciałbym teraz sprawdzić, czy sqlite działa poprawnie.",
            ),
        ] {
            let spoken = lexicon.spelling(text);
            assert_eq!(language.for_sentence(&spoken), lang);
            assert!(spoken.contains("SQLite"));
            let pcm = crate::asr::resample(tts.speak(&spoken, &voice, 7).unwrap(), RATE);
            let row = model
                .batch(
                    crate::asr::Recording::Pcm(&pcm),
                    std::slice::from_ref(&(0..pcm.len())),
                    crate::asr::Final {
                        mode: crate::TranscriptMode::Clean,
                        confidence_method: crate::ConfidenceMethod::default(),
                        lexicon: &lexicon,
                        speech: &|_| crate::regions::Regions::from_scores(&[1.; 5]),
                    },
                    None,
                    &mut |_| {},
                )
                .unwrap();
            assert!(
                row.text.split_whitespace().any(|w| w == "SQLite"),
                "{row:?}"
            );
        }
    }

    /// Discover a single-word confusion from independent voices, without feeding
    /// corrected transcripts back into recognition. No audio or guesses are saved.
    #[test]
    fn synthetic_voices_agree_on_a_polish_model_alias() {
        let (Some(dir), Some(asr)) = (
            crate::env_path("VIS_INFER_ZONOS"),
            crate::env_path("VIS_INFER_GIGAAM"),
        ) else {
            return;
        };
        let tts = vis_inference_c::Zonos::open(&dir).unwrap();
        let recognizer = vis_inference_c::Model::open(&asr.join(crate::asr::FILE)).unwrap();
        recognizer.set_threads(2).unwrap();
        let prompt = "Chciałbym teraz sprawdzić, czy Parakeet działa poprawnie.";
        let mut votes = std::collections::BTreeMap::new();
        for name in ["willow", "rupert", "jett", "liesel"] {
            let embedding = floats(&fs::read(dir.join(format!("voices/{name}.f32"))).unwrap());
            let pcm = crate::asr::resample(tts.speak(prompt, &embedding, 7).unwrap(), RATE);
            let heard = recognizer.transcribe(&pcm, None).unwrap().to_lowercase();
            if let Some(alias) = heard
                .strip_prefix("chciałbym teraz sprawdzić, czy ")
                .and_then(|s| s.strip_suffix(" działa poprawnie."))
                .filter(|s| !s.is_empty() && s.chars().all(char::is_alphabetic) && *s != "parakeet")
            {
                *votes.entry(alias.to_owned()).or_insert(0) += 1;
            }
        }
        let (alias, _) = votes
            .iter()
            .find(|(_, count)| **count >= 3)
            .expect("three independent voices must agree");
        let lexicon = crate::lexicon::Lexicon::default();
        assert_eq!(lexicon.spelling(prompt), prompt);
        let heard = prompt.replace("Parakeet", alias);
        assert_eq!(lexicon.recognized(&heard), prompt);
    }

    #[test]
    fn an_embedding_file_reads_back_as_floats() {
        let raw = [0.5_f32, -1.25]
            .iter()
            .flat_map(|n| n.to_le_bytes())
            .collect::<Vec<_>>();
        assert_eq!(floats(&raw), vec![0.5, -1.25]);
    }
}
