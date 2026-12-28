use crate::resident::{Limits, ModelIdle, expired};
use crate::{AsrResult, assets::Assets};
use std::{
    fs,
    path::{Path, PathBuf},
    sync::{Arc, Mutex},
    time::Instant,
};
use vis_contract::{
    gateway::LoadedModels,
    voice::{SpeechJobSpeechSpans, SpeechSegment, SpeechVoice},
};
use vis_gateway_core::ports::{Audio, SpeechWork};

/// The words of a recording, as a job answers them.
#[derive(Debug, Default, serde::Serialize)]
pub struct Transcribed {
    pub text: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub segments: Option<Vec<SpeechSegment>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub speech_spans: Option<Vec<SpeechJobSpeechSpans>>,
}

impl From<AsrResult> for Transcribed {
    fn from(result: AsrResult) -> Self {
        let segments = result.segments().into_iter();
        let segments = segments.map(|segment| SpeechSegment {
            start: segment.start_seconds,
            end: segment.end_seconds,
            text: segment.text,
        });
        let segments = Some(segments.collect());
        let spans = result.speech_spans_ms.map(|spans| {
            let spans = spans.into_iter().map(|span| SpeechJobSpeechSpans {
                start_ms: span.start,
                end_ms: span.end,
            });
            spans.collect()
        });
        Self {
            text: result.text,
            segments,
            speech_spans: spans,
        }
    }
}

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
pub(crate) struct Worker {
    pub(crate) assets: Arc<Assets>,
    limits: Mutex<Limits>,
    preloading: std::sync::atomic::AtomicBool,
    batch: Mutex<()>,
    pub(crate) lexicon: crate::lexicon::Lexicon,
    pub(crate) asr: crate::Transcriber,
    pub(crate) voices: crate::voice::Voices,
    pub(crate) zonos: Mutex<Option<(vis_inference_c::Zonos, Instant)>>,
}

impl Worker {
    pub(crate) fn new(home: &Path) -> Self {
        let assets = Arc::new(Assets::new(home));
        Self {
            asr: crate::Transcriber::new(Arc::clone(&assets)),
            assets,
            limits: Mutex::default(),
            preloading: std::sync::atomic::AtomicBool::new(false),
            batch: Mutex::new(()),
            lexicon: crate::lexicon::Lexicon::open(home),
            voices: crate::voice::Voices::new(home),
            zonos: Mutex::default(),
        }
    }

    pub(crate) fn transcribe(
        &self,
        engine: &str,
        wav: &[u8],
        preserve_audio: bool,
        session: Option<&vis_gateway_core::ports::DictationSession>,
        mut progress: impl FnMut(u32),
    ) -> Result<AsrResult, String> {
        let pcm = recording_samples(wav)?;
        if engine != crate::asr::ENGINE {
            return Err("The model engine is not available".into());
        }
        if pcm.len() < crate::asr::SECOND {
            return Err("Audio is too short to transcribe (minimum 1 second)".into());
        }
        let row = self.transcribe_pcm(&pcm, preserve_audio, session, &mut progress)?;
        if let Some(session) = session {
            self.asr.languages.observe(session, &row.text);
        }
        Ok(row)
    }

    pub(crate) fn transcribe_pcm(
        &self,
        pcm: &[f32],
        preserve_audio: bool,
        session: Option<&vis_gateway_core::ports::DictationSession>,
        progress: &mut impl FnMut(u32),
    ) -> Result<AsrResult, String> {
        let hint = session.and_then(|s| self.asr.languages.hint(s));
        self.asr.transcribe_with(
            crate::asr::Recording::pcm(pcm),
            preserve_audio,
            crate::TranscriptMode::Clean,
            &self.lexicon,
            hint.as_deref().map(crate::asr::Language::Hint),
            progress,
        )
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
                let _ = worker.asr.prepare();
                worker.preloading.store(false, Ordering::Release);
            });
        if started.is_err() {
            self.preloading.store(false, Ordering::Release);
        }
    }

    /// Unload idle models without interrupting batch work or live streams.
    pub(crate) fn sweep(&self, now: Instant, idle: &ModelIdle) {
        let pressure = crate::pressure::now();
        self.asr.sweep(now, idle, pressure);
        if let Ok(mut slot) = self.zonos.try_lock()
            && slot.as_ref().is_some_and(|(_, used)| {
                expired(now, *used, idle.for_model(crate::zonos::ASSET), pressure)
            })
        {
            *slot = None;
        }
    }

    /// The `speech_models` value of `/healthz`.
    pub(crate) fn report(&self) -> LoadedModels {
        let limits = self.limits();
        let (models, bytes) = if self.zonos.try_lock().is_ok_and(|slot| slot.is_some()) {
            (
                vec![crate::zonos::ASSET.to_owned()],
                model_bytes(&self.assets.dir(self.assets.entry(crate::zonos::ASSET))),
            )
        } else {
            (Vec::new(), 0)
        };
        LoadedModels {
            models,
            bytes,
            limit_bytes: limits.memory.unwrap_or(0),
        }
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
        } else {
            return Err("The model engine is not available".into());
        };
        progress(100);
        Ok(spoken)
    }

    /// Load what a live session uses. A provider engine replaces its local model.
    pub(crate) fn prepare_live(&self, local_asr: bool, local_tts: bool) -> Result<(), String> {
        if local_asr {
            self.asr.prepare()?;
        }
        self.asr.speech_detector()?;
        if local_tts {
            // Load the model now and keep it for the first sentence.
            self.live_tts()?;
        }
        Ok(())
    }

    /// An imported clip plays as its own sample.
    fn sample_path(&self, id: &str) -> Option<PathBuf> {
        self.voices.clip(id)
    }

    pub(crate) fn sample(&self, engine: &str, id: &str) -> Result<Option<Audio>, String> {
        if engine == crate::zonos::ENGINE {
            return self.zonos_sample(id);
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

    pub(crate) fn voices(&self, engine: &str) -> Vec<SpeechVoice> {
        match engine {
            crate::zonos::ENGINE => self.zonos_voices(),
            _ => Vec::new(),
        }
    }
}

fn u16le(bytes: &[u8]) -> u16 {
    bytes.first_chunk().map_or(0, |b| u16::from_le_bytes(*b))
}
fn u32le(bytes: &[u8]) -> u32 {
    bytes.first_chunk().map_or(0, |b| u32::from_le_bytes(*b))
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
        || usize::try_from(u32le(&bytes[4..])).ok() != bytes.len().checked_sub(8)
    {
        return None;
    }
    let mut rest = &bytes[12..];
    let mut block = None;
    while rest.len() >= 8 {
        let size = usize::try_from(u32le(&rest[4..])).ok()?;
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
    use serde_json::json;

    #[test]
    fn text_only_recognition_has_no_synthetic_segments_or_speech_spans() {
        let result = AsrResult::text_only("Dzień dobry.".into());
        assert_eq!(
            json!(Transcribed::from(result)),
            json!({"text":"Dzień dobry.", "segments":[]})
        );
    }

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
