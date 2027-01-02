use crate::resident::{Limits, ModelIdle, expired};
use crate::{AsrResult, assets::Assets};
use std::{
    fs,
    path::Path,
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
    time::Instant,
};
use vis_contract::{
    gateway::LoadedModels,
    voice::{SpeechDirection, SpeechJobSpeechSpans, SpeechSegment, SpeechVoice},
};
use vis_gateway_core::ports::{Audio, SpeechSession, SpeechWork};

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

/// The bytes of the regular files directly in `dir`: the model files. The packed weights stand for weights of the model
/// in memory and do not count again.
pub(crate) fn model_bytes(dir: &Path) -> u64 {
    fs::read_dir(dir).map_or(0, |entries| {
        entries
            .filter_map(Result::ok)
            .filter(|entry| {
                let name = entry.file_name();
                Path::new(&name).file_stem() != Path::new(crate::asr::PANELS).file_stem()
            })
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
    loading_asr: AtomicBool,
    loading_tts: AtomicBool,
    pub(crate) lexicon: crate::lexicon::Lexicon,
    pub(crate) asr: crate::Transcriber,
    pub(crate) pokka: Mutex<Option<(Arc<crate::pokka::Pokka>, Instant)>>,
    /// The fast cores that all readings share.
    pub(crate) cores: crate::speech_cores::SpeechCores,
    /// The language of the last speech.
    pub(crate) spoken: Mutex<Option<String>>,
}

impl Worker {
    pub(crate) fn new(home: &Path) -> Self {
        let assets = Arc::new(Assets::new(home));
        Self {
            asr: crate::Transcriber::new(Arc::clone(&assets)),
            assets,
            limits: Mutex::default(),
            loading_asr: AtomicBool::new(false),
            loading_tts: AtomicBool::new(false),
            lexicon: crate::lexicon::Lexicon::open(home),
            pokka: Mutex::default(),
            cores: crate::speech_cores::SpeechCores::new(crate::asr::threads::beside().0),
            spoken: Mutex::default(),
        }
    }

    pub(crate) fn transcribe(
        &self,
        engine: &str,
        wav: &[u8],
        preserve_audio: bool,
        session: Option<&SpeechSession>,
        mut progress: impl FnMut(u32),
    ) -> Result<AsrResult, String> {
        let pcm = recording_samples(wav)?;
        if engine != crate::asr::ENGINE {
            return Err("The model engine is not available".into());
        }
        if pcm.len() < crate::asr::SECOND {
            return Err("Audio is too short to transcribe (minimum 1 second)".into());
        }
        let languages = &self.asr.languages;
        let expected = session.and_then(|session| languages.expected(session));
        let reading = self.asr.transcribe_with(
            crate::asr::Recording::pcm(&pcm),
            preserve_audio,
            crate::transcriber::Writing {
                mode: crate::TranscriptMode::Clean,
                lexicon: &self.lexicon,
                software: session.is_some(),
            },
            expected.as_ref().map(crate::asr::Language::Expected),
            &mut progress,
        )?;
        if let Some(session) = session {
            languages.learn(session, &reading);
        }
        Ok(reading)
    }

    pub(crate) fn limits(&self) -> Limits {
        self.limits.lock().map(|limits| *limits).unwrap_or_default()
    }

    pub(crate) fn set_limits(&self, limits: Limits) {
        if let Ok(mut current) = self.limits.lock() {
            *current = limits;
        }
    }

    fn loading(&self, direction: SpeechDirection) -> &AtomicBool {
        match direction {
            SpeechDirection::Transcribe => &self.loading_asr,
            SpeechDirection::Synthesize => &self.loading_tts,
        }
    }

    /// One background load per direction. A status poll must not renew an idle voice.
    pub(crate) fn preload(self: &Arc<Self>, direction: SpeechDirection) {
        let id = match direction {
            SpeechDirection::Transcribe => crate::asr::ASSET,
            SpeechDirection::Synthesize => {
                if !self.pokka.try_lock().is_ok_and(|slot| slot.is_none()) {
                    return;
                }
                crate::pokka::ASSET
            }
        };
        let asset = self.assets.entry(id);
        if !self.assets.installed(asset) || self.loading(direction).swap(true, Ordering::AcqRel) {
            return;
        }
        let worker = Arc::clone(self);
        let started = std::thread::Builder::new()
            .name("vis-speech-preload".into())
            .spawn(move || {
                let bytes = model_bytes(&worker.assets.dir(worker.assets.entry(id)));
                if !crate::pressure::would_press(bytes)
                    && worker.limits().memory.is_none_or(|limit| bytes <= limit)
                {
                    let _ = match direction {
                        SpeechDirection::Transcribe => worker.asr.prepare(),
                        SpeechDirection::Synthesize => worker.preload_pokka(),
                    };
                }
                worker.loading(direction).store(false, Ordering::Release);
            });
        if started.is_err() {
            self.loading(direction).store(false, Ordering::Release);
        }
    }

    /// Unload idle models without interrupting batch work or live streams.
    pub(crate) fn sweep(&self, now: Instant, idle: &ModelIdle) {
        let pressure = crate::pressure::now();
        self.asr.sweep(now, idle, pressure);
        if let Ok(mut slot) = self.pokka.try_lock()
            && let Some((pokka, used)) = slot.as_ref()
            // A reading holds the model while it speaks.
            && Arc::strong_count(pokka) == 1
        {
            if expired(now, *used, idle.for_model(crate::pokka::ASSET), pressure) {
                *slot = None;
            } else if now.saturating_duration_since(*used) >= crate::pokka::REST {
                pokka.rest();
            }
        }
    }

    /// The `speech_models` value of `/healthz`.
    pub(crate) fn report(&self) -> LoadedModels {
        let limits = self.limits();
        let (models, bytes) = if self.pokka.try_lock().is_ok_and(|slot| slot.is_some()) {
            (
                vec![crate::pokka::ASSET.to_owned()],
                model_bytes(&self.assets.dir(self.assets.entry(crate::pokka::ASSET))),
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
        let spoken = if work.engine == crate::pokka::ENGINE {
            self.pokka_synthesize(work)?
        } else {
            return Err("The model engine is not available".into());
        };
        progress(100);
        Ok(spoken)
    }

    /// Load what a live session uses. A provider engine replaces its local model.
    pub(crate) fn prepare_live(&self, local_asr: bool, local_tts: bool) -> Result<(), String> {
        let listen = || {
            if local_asr {
                self.asr.refresh();
                self.asr.prepare()?;
            }
            self.asr.speech_detector()?;
            Ok(())
        };
        if !local_tts {
            return listen();
        }
        std::thread::scope(|scope| {
            let speech = scope.spawn(|| self.live_tts());
            let listening = listen();
            let ready = speech.join().map_err(|_| "The speech worker failed")?;
            listening.and(ready)
        })
    }

    pub(crate) fn sample(&self, engine: &str, id: &str) -> Result<Option<Audio>, String> {
        if engine == crate::pokka::ENGINE {
            self.pokka_sample(id)
        } else {
            Ok(None)
        }
    }

    pub(crate) fn voices(&self, engine: &str) -> Vec<SpeechVoice> {
        match engine {
            crate::pokka::ENGINE => self.pokka_voices(),
            _ => Vec::new(),
        }
    }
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
    // Each push makes the filter table again, and a packet holds only 20 ms. With a second in each push, the words of
    // a 44.1 kHz file come after a third less time.
    let mut waiting = Vec::<f32>::new();
    let second = usize::try_from(rate).map_err(|_| invalid)?;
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
        add_mono(&mut waiting, &frame, channels == 2);
        if waiting.len() >= second {
            pcm.extend(sampler.push(&waiting));
            waiting.clear();
        }
        // Bound decoded memory even for very small compressed inputs.
        if pcm.len() > limit {
            return Err("Recording exceeds one hour".into());
        }
    }
    pcm.extend(sampler.push(&waiting));
    pcm.extend(sampler.flush());
    Ok(pcm)
}

fn add_mono(pcm: &mut Vec<f32>, frame: &[f32], is_stereo: bool) {
    if is_stereo {
        let (pairs, _) = frame.as_chunks::<2>();
        pcm.extend(pairs.iter().map(|[left, right]| left.midpoint(*right)));
    } else {
        pcm.extend_from_slice(frame);
    }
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
            let mean = sum.checked_div(i32::from(channels));
            f32::from(mean.and_then(|n| i16::try_from(n).ok()).unwrap_or(0)) / 32768.0
        })
        .collect();
    Some((rate, pcm))
}

pub(crate) fn pcm_wave(bytes: &[u8]) -> Option<(u32, u16, &[u8])> {
    let (head, mut rest) = bytes.split_first_chunk::<12>()?;
    let [b'R', b'I', b'F', b'F', a, b, c, d, b'W', b'A', b'V', b'E'] = *head else {
        return None;
    };
    let size = usize::try_from(u32::from_le_bytes([a, b, c, d])).ok();
    if bytes.len() < 44 || size != bytes.len().checked_sub(8) {
        return None;
    }
    let mut block = None;
    while let Some((&[k0, k1, k2, k3, s0, s1, s2, s3], body)) = rest.split_first_chunk::<8>() {
        let size = usize::try_from(u32::from_le_bytes([s0, s1, s2, s3])).ok()?;
        let data = body.get(..size)?;
        rest = body.get(size.checked_add(size % 2)?..)?;
        match &[k0, k1, k2, k3] {
            b"fmt " => {
                if let Some(format) = data.first_chunk() {
                    block = Some(pcm_format(format)?);
                }
            }
            b"data" => {
                let (rate, channels) = block?;
                return (size > 0 && size.is_multiple_of(usize::from(channels) * 2))
                    .then_some((rate, channels, data));
            }
            _ => {}
        }
    }
    None
}

/// The rate and the channels of 16-bit PCM. Other formats give `None`.
fn pcm_format(format: &[u8; 16]) -> Option<(u32, u16)> {
    let &[
        t0,
        t1,
        c0,
        c1,
        r0,
        r1,
        r2,
        r3,
        b0,
        b1,
        b2,
        b3,
        a0,
        a1,
        w0,
        w1,
    ] = format;
    let channels = u16::from_le_bytes([c0, c1]);
    let rate = u32::from_le_bytes([r0, r1, r2, r3]);
    let frame = channels.checked_mul(2)?;
    let known = u16::from_le_bytes([t0, t1]) == 1
        && matches!(channels, 1 | 2)
        && (8000..=192000).contains(&rate)
        && u16::from_le_bytes([w0, w1]) == 16
        && u16::from_le_bytes([a0, a1]) == frame
        && Some(u32::from_le_bytes([b0, b1, b2, b3])) == rate.checked_mul(u32::from(frame));
    known.then_some((rate, channels))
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
    wav.extend_from_slice(&bytes.saturating_add(36).to_le_bytes());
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
