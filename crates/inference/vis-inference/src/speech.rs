use crate::assets::{Assets, CLIPS, PARAKEET, POCKET, field};
use crate::resident::{Limits, Resident};
use serde_json::{Value, json};
use std::{
    fs,
    path::{Path, PathBuf},
    sync::{Arc, Mutex},
};
use vis_core::ports::{Audio, SpeechWork};
use vis_inference_ffi::{Recognizer, Runtime, Voice};

/// A loaded Sherpa model.
#[derive(Debug)]
enum Model {
    Asr(Recognizer),
    Tts(Voice),
}

/// The bytes of the regular files directly in `dir`: the model files.
fn model_bytes(dir: &Path) -> u64 {
    fs::read_dir(dir).map_or(0, |entries| {
        entries
            .filter_map(Result::ok)
            .filter_map(|entry| entry.metadata().ok())
            .filter(fs::Metadata::is_file)
            .map(|meta| meta.len())
            .sum()
    })
}

#[derive(Debug)]
pub(crate) struct Worker {
    pub(crate) assets: Arc<Assets>,
    // Loaded Sherpa models. They come before `runtime`, so they drop before
    // the library that owns their destructors.
    models: Resident<Model>,
    limits: Mutex<Limits>,
    preloading: std::sync::atomic::AtomicBool,
    runtime: Runtime,
    batch: Mutex<()>,
    pub(crate) asr: crate::live::Decoder,
    pub(crate) voices: crate::voice::Voices,
    pub(crate) qwen: Mutex<Option<crate::qwen::Model>>,
    pub(crate) vibe: Mutex<Option<crate::vibe_tts::Model>>,
}

impl Worker {
    pub(crate) fn new(home: &Path, runtime: Runtime) -> Self {
        Self {
            assets: Arc::new(Assets::new(home)),
            models: Resident::default(),
            limits: Mutex::default(),
            preloading: std::sync::atomic::AtomicBool::new(false),
            runtime,
            batch: Mutex::new(()),
            asr: crate::live::Decoder::default(),
            voices: crate::voice::Voices::new(home),
            vibe: Mutex::default(),
            qwen: Mutex::default(),
        }
    }

    pub(crate) fn transcribe(
        &self,
        engine: &str,
        wav: &[u8],
        mut progress: impl FnMut(u32),
    ) -> Result<Value, String> {
        let (rate, pcm) = mono(wav).ok_or("The WAV must contain 16-bit PCM samples")?;
        if engine == crate::asr::ENGINE {
            if pcm.len() < rate as usize {
                return Err("Audio is too short to transcribe (minimum 1 second)".into());
            }
            return self
                .asr
                .batch(&self.assets, crate::asr::resample(pcm, rate), &mut progress);
        }
        let asset = self.assets.entry(PARAKEET);
        if !self.assets.installed(asset) {
            return Err("The Parakeet model is not installed".into());
        }
        let _batch = self.batch.lock().map_err(|_| "The speech worker failed")?;
        let chunks = self.recognizer(&self.assets.dir(asset), |recognizer| {
            self.runtime.transcribe(recognizer, rate, &pcm, progress)
        })?;
        crate::transcript::render(chunks)
    }

    fn limits(&self) -> Limits {
        self.limits.lock().map(|limits| *limits).unwrap_or_default()
    }

    pub(crate) fn set_limits(&self, limits: Limits) {
        if let Ok(mut current) = self.limits.lock() {
            *current = limits;
        }
    }

    fn recognizer<R>(
        &self,
        dir: &Path,
        work: impl FnOnce(&Recognizer) -> Result<R, String>,
    ) -> Result<R, String> {
        self.models.with(
            &format!("asr:{}", dir.display()),
            self.limits(),
            || {
                Ok((
                    Model::Asr(self.runtime.open_recognizer(dir)?),
                    model_bytes(dir),
                ))
            },
            |model| match model {
                Model::Asr(recognizer) => work(recognizer),
                Model::Tts(_) => Err("The speech worker failed".into()),
            },
        )
    }

    fn voice<R>(
        &self,
        key: &str,
        dir: &Path,
        open: impl FnOnce() -> Result<Voice, String>,
        work: impl FnOnce(&Voice) -> Result<R, String>,
    ) -> Result<R, String> {
        self.models.with(
            key,
            self.limits(),
            || Ok((Model::Tts(open()?), model_bytes(dir))),
            |model| match model {
                Model::Tts(voice) => work(voice),
                Model::Asr(_) => Err("The speech worker failed".into()),
            },
        )
    }

    /// Load the installed Parakeet model in the background, so that the first
    /// recording does not wait for it. Skip it under memory pressure.
    pub(crate) fn preload_recognizer(self: &Arc<Self>) {
        use std::sync::atomic::Ordering;
        let asset = self.assets.entry(PARAKEET);
        let dir = self.assets.dir(asset);
        if !self.assets.installed(asset)
            || self.models.loaded(&format!("asr:{}", dir.display()))
            || crate::pressure::would_press(model_bytes(&dir))
            || self.preloading.swap(true, Ordering::AcqRel)
        {
            return;
        }
        let worker = Arc::clone(self);
        let started = std::thread::Builder::new()
            .name("vis-speech-preload".into())
            .spawn(move || {
                let _ = worker.recognizer(&dir, |_| Ok(()));
                worker.preloading.store(false, Ordering::Release);
            });
        if started.is_err() {
            self.preloading.store(false, Ordering::Release);
        }
    }

    /// Drop the speech models that are idle for the limit, or every model that
    /// is not in use under memory pressure.
    pub(crate) fn sweep(&self) {
        let pressure = crate::pressure::now();
        self.models
            .sweep(std::time::Instant::now(), self.limits(), pressure);
    }

    /// The `speech_models` value of `/healthz`.
    pub(crate) fn report(&self) -> Value {
        let limits = self.limits();
        let (models, bytes) = self.models.report();
        json!({
            "models": models,
            "bytes": bytes,
            "limit_bytes": limits.memory.unwrap_or(0),
            "idle_unload_seconds": limits.idle.map_or(0, |idle| idle.as_secs()),
        })
    }

    fn pocket_model<R>(&self, work: impl FnOnce(&Voice) -> Result<R, String>) -> Result<R, String> {
        let dir = self.assets.dir(self.assets.entry(POCKET));
        self.voice(
            &format!("pocket:{}", dir.display()),
            &dir,
            || self.runtime.open_pocket(&dir),
            work,
        )
    }

    pub(crate) fn synthesize(
        &self,
        work: &SpeechWork,
        progress: impl FnMut(u32),
    ) -> Result<(u32, Audio), String> {
        let assets = self.required(&work.engine, work.voice.as_deref())?;
        if assets.iter().any(|asset| !self.assets.installed(asset)) {
            return Err("The speech model is not installed".into());
        }
        let _batch = self.batch.lock().map_err(|_| "The speech worker failed")?;
        if work.engine == crate::qwen::ENGINE {
            return self.qwen_synthesize(work, progress);
        }
        if work.engine == crate::vibe_tts::ENGINE {
            return self.vibe_synthesize(work, progress);
        }
        let (rate, samples) = if work.engine == "piper-local" {
            let asset = assets[0];
            let dir = self.assets.dir(asset);
            let file = asset["requires"]
                .as_array()
                .and_then(|files| {
                    files
                        .iter()
                        .filter_map(Value::as_str)
                        .find(|file| file.ends_with(".onnx"))
                })
                .expect("Piper model file");
            let espeak =
                crate::env_path("VIS_ESPEAK_NG_DATA").unwrap_or_else(|| dir.join("espeak-ng-data"));
            self.voice(
                &format!("piper:{}:{file}:{}", dir.display(), espeak.display()),
                &dir,
                || self.runtime.open_piper(&dir, file, &espeak),
                |voice| self.runtime.piper(voice, &work.text),
            )?
        } else {
            let clip_pack = self.assets.entry(CLIPS);
            let (path, transcript) = if let Some(id) = work.voice.as_deref()
                && let Some(path) = self.voices.clip(id)
            {
                let meta = self.voices.public(id).unwrap_or_default();
                (path, meta["clip_text"].as_str().unwrap_or_default().into())
            } else {
                let voice = self
                    .pocket_voice(work.voice.as_deref())
                    .ok_or("No Pocket TTS voice has this name")?;
                (
                    self.assets.dir(clip_pack).join(field(voice, "clip")),
                    field(voice, "clip-text").to_owned(),
                )
            };
            let clip = fs::read(path).map_err(|_| "Cannot read the reference clip")?;
            let (rate, pcm) = mono(&clip).ok_or("Invalid voice clip")?;
            self.pocket_model(|voice| {
                self.runtime
                    .pocket(voice, (rate, &pcm), &transcript, &work.text)
            })?
        };
        Ok((rate, wav(rate, &samples)?))
    }

    pub(crate) fn prepare_live(&self) -> Result<(), String> {
        self.asr.prepare(&self.assets)?;
        self.pocket_input(None)?;
        // Load the model now and keep it for the first sentence.
        self.pocket_model(|_| Ok(()))
    }

    pub(crate) fn pocket_stream(
        &self,
        id: Option<&str>,
        text: &str,
        cancelled: &dyn Fn() -> bool,
        sink: &mut dyn FnMut(&[f32]) -> bool,
    ) -> Result<(), String> {
        let _batch = self.batch.lock().map_err(|_| "The speech worker failed")?;
        if cancelled() {
            return Ok(());
        }
        let (clip, transcript) = self.pocket_input(id)?;
        let (rate, pcm) = mono(&clip).ok_or("Invalid voice clip")?;
        self.pocket_model(|voice| {
            self.runtime
                .pocket_stream(voice, (rate, &pcm), &transcript, text, sink)
        })
    }

    fn pocket_input(&self, id: Option<&str>) -> Result<(Vec<u8>, String), String> {
        let model = self.assets.entry(POCKET);
        let pack = self.assets.entry(CLIPS);
        if !self.assets.installed(model) || !self.assets.installed(pack) {
            return Err("The Pocket voice model is not installed".into());
        }
        if let Some(id) = id
            && let Some(path) = self.voices.clip(id)
        {
            let bytes = fs::read(path).map_err(|_| "Cannot read the reference clip")?;
            let meta = self.voices.public(id).unwrap_or_default();
            return Ok((bytes, meta["clip_text"].as_str().unwrap_or_default().into()));
        }
        let voice = self.pocket_voice(id).ok_or("Missing Pocket voice")?;
        let bytes = fs::read(self.assets.dir(pack).join(field(voice, "clip")))
            .map_err(|_| "Cannot read the reference clip")?;
        Ok((bytes, field(voice, "clip-text").into()))
    }

    fn pocket_voice(&self, id: Option<&str>) -> Option<&Value> {
        self.assets.entry(CLIPS)["voices"]
            .as_array()?
            .iter()
            .find(|row| row["id"] == id.unwrap_or("alba"))
    }

    fn sample_path(&self, engine: &str, id: &str) -> Option<PathBuf> {
        let pack = if engine == "piper-local" {
            self.assets.required(engine, Some(id)).ok()?;
            "voice-samples"
        } else {
            if let Some(path) = self.voices.clip(id) {
                return Some(path);
            }
            self.pocket_voice(Some(id))?;
            "pocket-voice-samples"
        };
        let path = self
            .assets
            .dir(self.assets.entry(pack))
            .join(format!("{id}.wav"));
        path.is_file().then_some(path)
    }

    pub(crate) fn sample(&self, engine: &str, id: &str) -> Result<Option<Audio>, String> {
        if engine == crate::qwen::ENGINE {
            return self.qwen_sample(id);
        }
        if engine == crate::vibe_tts::ENGINE {
            return self.vibe_sample(id);
        }
        self.sample_path(engine, id)
            .map(|path| {
                fs::read(path)
                    .map(|bytes| Audio {
                        bytes,
                        media_type: Some("audio/wav".into()),
                    })
                    .map_err(|_| "Cannot read the sample".into())
            })
            .transpose()
    }

    pub(crate) fn voices(&self, engine: &str) -> Vec<Value> {
        let voices: Vec<_> = match engine {
            crate::vibe_tts::ENGINE => return self.vibe_voices(),
            crate::qwen::ENGINE => return self.qwen_voices(),
            "piper-local" => self
                .assets
                .all()
                .iter()
                .filter(|row| row["engine"] == "piper")
                .map(|row| (&row["voice"], row))
                .collect(),
            "pocket-tts-local" => {
                let pack = self.assets.entry(CLIPS);
                pack["voices"]
                    .as_array()
                    .expect("Pocket voices")
                    .iter()
                    .map(|row| (row, pack))
                    .collect()
            }
            _ => return Vec::new(),
        };
        let rows = voices
            .into_iter()
            .map(|(voice, asset)| {
                let id = field(voice, "id");
                let mut row = json!({"id":id, "label":voice["label"]});
                for (key, wire) in [("language", "language"), ("clip-text", "clip_text")] {
                    if !voice[key].is_null() {
                        row[wire] = voice[key].clone();
                    }
                }
                for (key, wire) in [
                    ("license", "license"),
                    ("notice", "notice"),
                    ("source-url", "source_url"),
                    ("is-opt-in", "is_opt_in"),
                ] {
                    let terms = if engine == "piper-local" {
                        asset
                    } else {
                        voice
                    };
                    if !terms[key].is_null() {
                        row[wire] = terms[key].clone();
                    }
                }
                if engine == "piper-local" {
                    row["model"] = self.assets.state(&[asset], true);
                }
                if self.sample_path(engine, id).is_some() {
                    row["is_sample_ready"] = json!(true);
                } else if engine == "piper-local" && (id != "ryan" || self.assets.installed(asset))
                    || engine == "pocket-tts-local"
                {
                    row["is_sample_preparable"] = json!(true);
                }
                row
            })
            .collect::<Vec<_>>();
        if engine != "pocket-tts-local" {
            return rows;
        }
        let imported = self.voices.all();
        rows.into_iter()
            .filter(|row| !imported.iter().any(|other| other["id"] == row["id"]))
            .chain(imported.iter().cloned().map(|mut row| {
                row["is_sample_ready"] = json!(true);
                row
            }))
            .collect()
    }
}

fn u16le(bytes: &[u8]) -> u16 {
    u16::from_le_bytes(bytes[..2].try_into().expect("checked WAV field"))
}
fn u32le(bytes: &[u8]) -> u32 {
    u32::from_le_bytes(bytes[..4].try_into().expect("checked WAV field"))
}

// Validate the full chunk envelope before passing the bytes to the C reader.
pub(crate) fn mono(bytes: &[u8]) -> Option<(u32, Vec<f32>)> {
    let (rate, channels, raw) = pcm_wave(bytes)?;
    let pcm = raw
        .chunks_exact(usize::from(channels) * 2)
        .map(|frame| {
            let sum: i32 = frame
                .as_chunks::<2>()
                .0
                .iter()
                .map(|sample| i32::from(i16::from_le_bytes(*sample)))
                .sum();
            (sum / i32::from(channels)) as f32 / 32768.0
        })
        .collect();
    Some((rate, pcm))
}

pub(crate) fn pcm_wave(bytes: &[u8]) -> Option<(u32, u16, &[u8])> {
    if bytes.len() < 44
        || &bytes[..4] != b"RIFF"
        || &bytes[8..12] != b"WAVE"
        || u32le(&bytes[4..]) as u64 + 8 != bytes.len() as u64
    {
        return None;
    }
    let mut rest = &bytes[12..];
    let mut block = None;
    while rest.len() >= 8 {
        let size = u32le(&rest[4..]) as usize;
        let padded = size.checked_add(size % 2).and_then(|n| n.checked_add(8))?;
        if padded > rest.len() {
            return None;
        }
        let data = &rest[8..8 + size];
        match &rest[..4] {
            b"fmt " if data.len() >= 16 => {
                let channels = u16le(&data[2..]);
                let rate = u32le(&data[4..]);
                if u16le(data) != 1
                    || !matches!(channels, 1 | 2)
                    || !(8000..=192000).contains(&rate)
                    || u16le(&data[14..]) != 16
                    || u16le(&data[12..]) != channels * 2
                    || u32le(&data[8..]) != rate * u32::from(channels) * 2
                {
                    return None;
                }
                block = Some((rate, channels));
            }
            b"data" => {
                let (rate, channels) = block?;
                return (size > 0 && size.is_multiple_of(usize::from(channels) * 2))
                    .then_some((rate, channels, data));
            }
            _ => {}
        }
        rest = &rest[padded..];
    }
    None
}

pub(crate) fn wav(rate: u32, samples: &[f32]) -> Result<Audio, String> {
    wav_with(rate, samples, |sample| (sample * 32768.0) as i16)
}

pub(crate) fn wav_with(
    rate: u32,
    samples: &[f32],
    sample_to_pcm: impl Fn(f32) -> i16,
) -> Result<Audio, String> {
    let bytes = u32::try_from(samples.len())
        .ok()
        .and_then(|n| n.checked_mul(2))
        .filter(|n| *n <= u32::MAX - 36)
        .ok_or("The audio output is too large")?;
    let speed = rate
        .checked_mul(2)
        .ok_or("The audio sample rate is too large")?;
    let mut wav = Vec::with_capacity(bytes as usize + 44);
    wav.extend_from_slice(b"RIFF");
    wav.extend_from_slice(&(bytes + 36).to_le_bytes());
    wav.extend_from_slice(b"WAVEfmt ");
    wav.extend_from_slice(&16u32.to_le_bytes());
    wav.extend_from_slice(&1u16.to_le_bytes());
    wav.extend_from_slice(&1u16.to_le_bytes());
    wav.extend_from_slice(&rate.to_le_bytes());
    wav.extend_from_slice(&speed.to_le_bytes());
    wav.extend_from_slice(&2u16.to_le_bytes());
    wav.extend_from_slice(&16u16.to_le_bytes());
    wav.extend_from_slice(b"data");
    wav.extend_from_slice(&bytes.to_le_bytes());
    for &sample in samples {
        wav.extend_from_slice(&sample_to_pcm(sample).to_le_bytes());
    }
    Ok(Audio {
        bytes: wav,
        media_type: Some("audio/wav".into()),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn refuse_bad_wave_chunk_sizes() {
        let mut audio = wav(16000, &[0.0; 128]).unwrap().bytes;
        assert!(pcm_wave(&audio).is_some());
        audio[40..44].copy_from_slice(&u32::MAX.to_le_bytes());
        assert!(pcm_wave(&audio).is_none());
    }
}
