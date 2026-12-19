use crate::assets::Assets;
use crate::resident::{Limits, ModelIdle, Resident, expired};
use serde_json::{Value, json};
use std::{
    fs,
    path::{Path, PathBuf},
    sync::{Arc, Mutex},
    time::Instant,
};
use vis_gateway_core::ports::{Audio, SpeechWork};

/// The bytes of the regular files directly in `dir`: the model files.
pub(crate) fn model_bytes(dir: &Path) -> u64 {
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
struct VadWeights {
    model: vis_inference_c::Vad,
    used: Mutex<Instant>,
}

/// Pin the shared weights for a batch detection or a live detector's lifetime.
#[derive(Debug)]
struct VadUse(Arc<VadWeights>);

impl Drop for VadUse {
    fn drop(&mut self) {
        if let Ok(mut used) = self.0.used.lock() {
            *used = Instant::now();
        }
    }
}

/// Speech probability detector for a live audio stream.
#[derive(Debug)]
pub struct SpeechDetector {
    stream: crate::vad::SpeechDetector,
    _weights: VadUse,
}

impl SpeechDetector {
    pub fn push(&mut self, pcm: &[i16]) -> Result<Vec<f32>, String> {
        self.stream.push(pcm)
    }

    pub fn reset(&mut self) {
        self.stream.reset();
    }
}

#[derive(Debug)]
pub(crate) struct Worker {
    pub(crate) assets: Arc<Assets>,
    /// Loaded Supertonic models, unloaded when idle or under memory pressure.
    pub(crate) models: Resident<crate::tts::Model>,
    limits: Mutex<Limits>,
    preloading: std::sync::atomic::AtomicBool,
    batch: Mutex<()>,
    pub(crate) lexicon: crate::lexicon::Lexicon,
    pub(crate) asr: crate::live::Decoder,
    pub(crate) voices: crate::voice::Voices,
    pub(crate) zonos: Mutex<Option<(vis_inference_c::Zonos, Instant)>>,
    /// FireRedVAD weights, shared by the detectors of recordings and live sessions.
    vad: Mutex<Option<Arc<VadWeights>>>,
}

impl Worker {
    pub(crate) fn new(home: &Path) -> Self {
        Self {
            assets: Arc::new(Assets::new(home)),
            models: Resident::default(),
            limits: Mutex::default(),
            preloading: std::sync::atomic::AtomicBool::new(false),
            batch: Mutex::new(()),
            lexicon: crate::lexicon::Lexicon::open(home),
            asr: crate::live::Decoder::default(),
            voices: crate::voice::Voices::new(home),
            zonos: Mutex::default(),
            vad: Mutex::default(),
        }
    }

    pub(crate) fn transcribe(
        &self,
        engine: &str,
        wav: &[u8],
        preserve_audio: bool,
        session: Option<&vis_gateway_core::ports::DictationSession>,
        mut progress: impl FnMut(u32),
    ) -> Result<Value, String> {
        let pcm = recording_samples(wav)?;
        if engine != crate::asr::ENGINE {
            return Err("The model engine is not available".into());
        }
        if pcm.len() < crate::asr::RATE as usize {
            return Err("Audio is too short to transcribe (minimum 1 second)".into());
        }
        let row = self.transcribe_pcm(&pcm, preserve_audio, session, &mut progress)?;
        if let Some(session) = session {
            self.asr.languages.observe(session, &row);
        }
        Ok(row)
    }

    pub(crate) fn transcribe_pcm(
        &self,
        pcm: &[f32],
        preserve_audio: bool,
        session: Option<&vis_gateway_core::ports::DictationSession>,
        progress: &mut impl FnMut(u32),
    ) -> Result<Value, String> {
        let regions = crate::regions::Regions::detect(&self.vad_model()?.0.model, pcm)?;
        let windows = regions.windows(pcm.len(), preserve_audio);
        let mut row = self.asr.batch(self, pcm, &windows, session, progress)?;
        row.as_object_mut()
            .ok_or("Invalid transcript")?
            .insert("speech_spans".into(), regions.intervals());
        Ok(row)
    }

    pub(crate) fn limits(&self) -> Limits {
        self.limits.lock().map(|limits| *limits).unwrap_or_default()
    }

    pub(crate) fn set_limits(&self, limits: Limits) {
        if let Ok(mut current) = self.limits.lock() {
            *current = limits;
        }
    }

    /// Open the installed speech recognition model in the background, so that the
    /// first recording does not wait for it. Skip it under memory pressure.
    pub(crate) fn preload_recognizer(self: &Arc<Self>) {
        use std::sync::atomic::Ordering;
        let asset = self.assets.entry(crate::asr::ASSET);
        if !self.assets.installed(asset)
            || crate::pressure::would_press(model_bytes(&self.assets.dir(asset)))
            || self.preloading.swap(true, Ordering::AcqRel)
        {
            return;
        }
        let worker = Arc::clone(self);
        let started = std::thread::Builder::new()
            .name("vis-speech-preload".into())
            .spawn(move || {
                let _ = worker.asr.prepare(&worker.assets);
                worker.preloading.store(false, Ordering::Release);
            });
        if started.is_err() {
            self.preloading.store(false, Ordering::Release);
        }
    }

    /// Unload idle models without interrupting batch work or live streams.
    pub(crate) fn sweep(&self, now: Instant, idle: &ModelIdle) {
        let pressure = crate::pressure::now();
        self.models.sweep(now, |id| idle.for_model(id), pressure);
        self.asr
            .sweep(now, idle.for_model(crate::asr::ASSET), pressure);
        if let Ok(mut slot) = self.zonos.try_lock()
            && slot.as_ref().is_some_and(|(_, used)| {
                expired(now, *used, idle.for_model(crate::zonos::ASSET), pressure)
            })
        {
            *slot = None;
        }
        if let Ok(mut slot) = self.vad.try_lock()
            && slot.as_ref().is_some_and(|weights| {
                Arc::strong_count(weights) == 1
                    && weights.used.lock().is_ok_and(|used| {
                        expired(now, *used, idle.for_model(crate::vad::ASSET), pressure)
                    })
            })
        {
            *slot = None;
        }
    }

    /// The `speech_models` value of `/healthz`.
    pub(crate) fn report(&self) -> Value {
        let limits = self.limits();
        let (models, bytes) = self.models.report();
        json!({
            "models": models,
            "bytes": bytes,
            "limit_bytes": limits.memory.unwrap_or(0),
        })
    }

    pub(crate) fn synthesize(
        &self,
        work: &SpeechWork,
        mut progress: impl FnMut(u32),
    ) -> Result<(u32, Audio), String> {
        let assets = self.required(&work.engine, work.voice.as_deref())?;
        if assets.iter().any(|asset| !self.assets.installed(asset)) {
            return Err("The speech model is not installed".into());
        }
        let _batch = self.batch.lock().map_err(|_| "The speech worker failed")?;
        let spoken = if work.engine == crate::zonos::ENGINE {
            self.zonos_synthesize(work)?
        } else if work.engine == crate::tts::ENGINE {
            self.tts_synthesize(work)?
        } else {
            return Err("The model engine is not available".into());
        };
        progress(100);
        Ok(spoken)
    }

    /// Load what a live session uses. A provider engine replaces its local model.
    pub(crate) fn prepare_live(&self, local_asr: bool, local_tts: bool) -> Result<(), String> {
        if local_asr {
            self.asr.prepare(&self.assets)?;
        }
        self.speech_detector()?;
        if local_tts {
            // Load the model now and keep it for the first sentence.
            self.live_tts()?;
        }
        Ok(())
    }

    /// Loads the detector weights on the first call.
    pub(crate) fn speech_detector(&self) -> Result<SpeechDetector, String> {
        let weights = self.vad_model()?;
        Ok(SpeechDetector {
            stream: crate::vad::SpeechDetector::new(&weights.0.model)?,
            _weights: weights,
        })
    }

    pub(crate) fn speech_regions(&self, pcm: &[f32]) -> crate::regions::Regions {
        self.vad_model()
            .and_then(|vad| crate::regions::Regions::detect(&vad.0.model, pcm))
            .unwrap_or_default()
    }

    fn vad_model(&self) -> Result<VadUse, String> {
        let mut slot = self.vad.lock().map_err(|_| "The speech detector failed")?;
        if let Some(weights) = slot.as_ref() {
            return Ok(VadUse(Arc::clone(weights)));
        }
        let asset = self.assets.entry(crate::vad::ASSET);
        if !self.assets.installed(asset) {
            return Err("The FireRedVAD speech detector is not installed".into());
        }
        let weights = Arc::new(VadWeights {
            model: crate::vad::open(&self.assets.dir(asset))?,
            used: Mutex::new(Instant::now()),
        });
        *slot = Some(Arc::clone(&weights));
        Ok(VadUse(weights))
    }

    /// An imported clip plays as its own sample.
    fn sample_path(&self, id: &str) -> Option<PathBuf> {
        self.voices.clip(id)
    }

    pub(crate) fn sample(&self, engine: &str, id: &str) -> Result<Option<Audio>, String> {
        if engine == crate::zonos::ENGINE {
            return self.zonos_sample(id);
        }
        if engine == crate::tts::ENGINE {
            return self.tts_sample(id);
        }
        self.sample_path(id)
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
        match engine {
            crate::tts::ENGINE => self.tts_voices(),
            crate::zonos::ENGINE => self.zonos_voices(),
            _ => Vec::new(),
        }
    }
}

fn u16le(bytes: &[u8]) -> u16 {
    u16::from_le_bytes(bytes[..2].try_into().expect("checked WAV field"))
}
fn u32le(bytes: &[u8]) -> u32 {
    u32::from_le_bytes(bytes[..4].try_into().expect("checked WAV field"))
}

fn recording_samples(bytes: &[u8]) -> Result<Vec<f32>, String> {
    if bytes.starts_with(b"RIFF") {
        let (rate, pcm) = mono(bytes).ok_or("The WAV must contain 16-bit PCM samples")?;
        return Ok(crate::asr::resample(pcm, rate));
    }
    compressed_samples(bytes)
}

fn compressed_samples(bytes: &[u8]) -> Result<Vec<f32>, String> {
    use crate::asr::{RATE, Resampler};
    use symphonia::core::{
        formats::{TrackType, probe::Hint},
        io::MediaSourceStream,
    };

    let source = MediaSourceStream::new(
        Box::new(std::io::Cursor::new(bytes.to_vec())),
        Default::default(),
    );
    let invalid = "Cannot decode the recording as MP3 or AAC";
    let mut format = symphonia::default::get_probe()
        .probe(&Hint::new(), source, Default::default(), Default::default())
        .map_err(|_| invalid)?;
    let track = format.default_track(TrackType::Audio).ok_or(invalid)?;
    let id = track.id;
    let params = track
        .codec_params
        .as_ref()
        .and_then(|p| p.audio())
        .ok_or(invalid)?;
    let rate = params
        .sample_rate
        .filter(|r| (8000..=192000).contains(r))
        .ok_or(invalid)?;
    let mut decoder = symphonia::default::get_codecs()
        .make_audio_decoder(params, &Default::default())
        .map_err(|_| invalid)?;
    let mut sampler = Resampler::new(rate, RATE);
    let mut pcm = Vec::new();
    let mut frame = Vec::<f32>::new();
    let mut mono_frame = Vec::new();
    let limit = usize::try_from(RATE.saturating_mul(3600)).map_err(|_| invalid)?;
    while let Some(packet) = format.next_packet().map_err(|_| invalid)? {
        if packet.track_id != id {
            continue;
        }
        let audio = decoder.decode(&packet).map_err(|_| invalid)?;
        let channels = audio.spec().channels().count();
        if !matches!(channels, 1 | 2) || audio.spec().rate() != rate {
            return Err(invalid.into());
        }
        frame.resize(audio.samples_interleaved(), 0.0);
        audio.copy_to_slice_interleaved(&mut frame);
        let samples = if channels == 2 {
            mono_frame.clear();
            let (pairs, _) = frame.as_chunks::<2>();
            mono_frame.extend(pairs.iter().map(|[left, right]| left.midpoint(*right)));
            &mono_frame
        } else {
            &frame
        };
        pcm.extend(sampler.push(samples));
        // Bound decoded memory even for very small compressed inputs.
        if pcm.len() > limit {
            return Err("Recording exceeds one hour".into());
        }
    }
    pcm.extend(sampler.flush());
    Ok(pcm)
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
    fn imported_recordings_reach_asr_as_mono_16khz() {
        for bytes in [
            include_bytes!("../tests/fixtures/tone.mp3").as_slice(),
            include_bytes!("../tests/fixtures/tone.m4a").as_slice(),
        ] {
            let pcm = recording_samples(bytes).unwrap();
            assert!((16_000..20_000).contains(&pcm.len()));
            assert!(pcm.iter().any(|sample| sample.abs() > 0.02));
        }
        assert!(recording_samples(b"not audio").is_err());
    }

    #[test]
    fn refuse_bad_wave_chunk_sizes() {
        let mut audio = wav(16000, &[0.0; 128]).unwrap().bytes;
        assert!(pcm_wave(&audio).is_some());
        audio[40..44].copy_from_slice(&u32::MAX.to_le_bytes());
        assert!(pcm_wave(&audio).is_none());
    }
}
