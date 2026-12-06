//! One interruptible speaker at a time. Decode and queue small PCM chunks.

use cpal::{
    Device, FromSample, SampleFormat, SizedSample, Stream, StreamConfig,
    traits::{DeviceTrait, HostTrait, StreamTrait},
};
use std::{
    fs::File,
    io::Read,
    path::Path,
    process::{Command, Stdio},
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, AtomicU64, Ordering},
        mpsc,
    },
    thread,
    time::{Duration, Instant},
};
use symphonia::core::{
    codecs::audio::AudioDecoder,
    formats::{FormatReader, TrackType, probe::Hint},
    io::MediaSourceStream,
};
use tempfile::NamedTempFile;

use super::{recorder::executable_path, sample::Resampler};

const WAIT: Duration = Duration::from_millis(10);

pub(super) fn output_config(
    device: &Device,
    channels: u16,
    rate: u32,
) -> Result<(StreamConfig, SampleFormat), cpal::Error> {
    let exact = device
        .supported_output_configs()
        .ok()
        .and_then(|mut ranges| {
            ranges
                .find(|r| {
                    r.channels() == channels
                        && r.sample_format() == SampleFormat::I16
                        && (r.min_sample_rate()..=r.max_sample_rate()).contains(&rate)
                })
                .map(|r| r.with_sample_rate(rate))
        });
    let config = match exact {
        Some(c) => c,
        None => device.default_output_config()?,
    };
    Ok((config.config(), config.sample_format()))
}

struct Decoder {
    format: Box<dyn FormatReader>,
    decoder: Box<dyn AudioDecoder>,
    id: u32,
    rate: u32,
    channels: usize,
    total: Option<u64>,
}

impl Decoder {
    fn open(path: &Path) -> anyhow::Result<Self> {
        let source = MediaSourceStream::new(Box::new(File::open(path)?), Default::default());
        let format = symphonia::default::get_probe().probe(
            &Hint::new(),
            source,
            Default::default(),
            Default::default(),
        )?;
        let track = format
            .default_track(TrackType::Audio)
            .ok_or_else(|| anyhow::anyhow!("no audio track"))?;
        let params = track
            .codec_params
            .as_ref()
            .and_then(|p| p.audio())
            .ok_or_else(|| anyhow::anyhow!("no audio format"))?;
        let rate = params
            .sample_rate
            .filter(|r| (1000..=768000).contains(r))
            .ok_or_else(|| anyhow::anyhow!("unsupported audio rate"))?;
        let channels = params
            .channels
            .as_ref()
            .map(|c| c.count())
            .filter(|&n| n > 0)
            .ok_or_else(|| anyhow::anyhow!("no audio channels"))?;
        let id = track.id;
        let total = track
            .num_frames
            .filter(|&n| n > 0)
            .map(|n| n / u64::from(rate));
        let decoder =
            symphonia::default::get_codecs().make_audio_decoder(params, &Default::default())?;
        Ok(Self {
            format,
            decoder,
            id,
            rate,
            channels,
            total,
        })
    }

    fn next(&mut self, pcm: &mut Vec<f32>) -> anyhow::Result<bool> {
        while let Some(packet) = self.format.next_packet()? {
            if packet.track_id == self.id {
                let audio = self.decoder.decode(&packet)?;
                anyhow::ensure!(
                    audio.spec().channels().count() == self.channels,
                    "audio channel count changed"
                );
                pcm.resize(audio.samples_interleaved(), 0.0);
                audio.copy_to_slice_interleaved(pcm);
                return Ok(true);
            }
        }
        Ok(false)
    }
}

/// Play one file. Return quietly if playback is replaced or stopped.
pub(super) fn play(
    path: &Path,
    convert: bool,
    current: impl Fn() -> bool + Send + Sync + 'static,
    mut progress: impl FnMut(u64, Option<u64>),
) -> anyhow::Result<()> {
    if !current() {
        return Ok(());
    }
    let converted;
    let mut decoder = match Decoder::open(path) {
        Ok(audio) => audio,
        Err(_) if convert => {
            let Some(file) = convert_wav(path, &current)? else {
                return Ok(());
            };
            converted = file;
            Decoder::open(converted.path())?
        }
        Err(error) => return Err(error),
    };
    if !current() {
        return Ok(());
    }
    let device = cpal::default_host()
        .default_output_device()
        .ok_or_else(|| anyhow::anyhow!("no default output device"))?;
    let (config, format) = output_config(&device, u16::try_from(decoder.channels)?, decoder.rate)?;
    anyhow::ensure!(
        config.channels > 0 && config.sample_rate > 0,
        "invalid speaker format"
    );
    let (sender, receiver) = mpsc::sync_channel(4);
    let shared = Arc::new(OutputState {
        current: Box::new(current),
        ..OutputState::default()
    });
    let stream = match_pcm!(
        format,
        build_output(&device, &config, receiver, shared.clone())
    )?;
    stream.play()?;
    let mut resampler = Resampler::new(decoder.rate, config.sample_rate);
    let channels = usize::from(config.channels);
    let frames_per_second = u64::from(config.sample_rate);
    let chunk_size = (config.sample_rate as usize / 20) * channels;
    let mut raw = Vec::new();
    let mut chunk = Vec::with_capacity(chunk_size);
    let total = decoder.total;
    let mut last_time = None;
    let mut announce = || {
        let elapsed = shared.played.load(Ordering::Relaxed) / frames_per_second;
        if last_time != Some(elapsed) {
            last_time = Some(elapsed);
            progress(elapsed, total);
        }
    };
    while (shared.current)() && decoder.next(&mut raw)? {
        for frame in raw.chunks_exact(decoder.channels) {
            for _ in 0..resampler.copies() {
                mix_frame(frame, channels, &mut chunk);
                if chunk.len() >= chunk_size {
                    let data = std::mem::replace(&mut chunk, Vec::with_capacity(chunk_size));
                    if !queue(data, &sender, &shared, &mut announce)? {
                        return Ok(());
                    }
                }
            }
        }
    }
    if !chunk.is_empty() && !queue(chunk, &sender, &shared, &mut announce)? {
        return Ok(());
    }
    drop(sender);
    while (shared.current)() && !shared.drained.load(Ordering::Acquire) {
        shared.check()?;
        announce();
        thread::sleep(WAIT);
    }
    shared.check()?;
    // The device has consumed the last chunk. Keep its stream alive to play the buffered tail.
    let tail = Instant::now();
    while (shared.current)() && tail.elapsed() < Duration::from_millis(100) {
        thread::sleep(WAIT);
    }
    Ok(())
}

fn mix_frame(source: &[f32], channels: usize, target: &mut Vec<f32>) {
    if channels == 1 {
        target.push(source.iter().sum::<f32>() / source.len() as f32);
    } else if source.len() == 1 {
        target.extend(std::iter::repeat_n(source[0], channels));
    } else {
        let kept = channels.min(source.len());
        target.extend_from_slice(&source[..kept]);
        target.extend(std::iter::repeat_n(0.0, channels - kept));
    }
}

struct OutputState {
    current: Box<dyn Fn() -> bool + Send + Sync>,
    played: AtomicU64,
    drained: AtomicBool,
    error: Mutex<Option<String>>,
}

impl Default for OutputState {
    fn default() -> Self {
        Self {
            current: Box::new(|| false),
            played: AtomicU64::default(),
            drained: AtomicBool::default(),
            error: Mutex::default(),
        }
    }
}

impl OutputState {
    fn check(&self) -> anyhow::Result<()> {
        if let Ok(error) = self.error.lock()
            && let Some(error) = error.as_ref()
        {
            anyhow::bail!(error.clone());
        }
        Ok(())
    }
}

fn build_output<T: SizedSample + FromSample<f32>>(
    device: &Device,
    config: &StreamConfig,
    receiver: mpsc::Receiver<Vec<f32>>,
    shared: Arc<OutputState>,
) -> anyhow::Result<Stream> {
    let channels = u64::from(config.channels);
    let errors = shared.clone();
    let mut queued = Vec::new().into_iter();
    Ok(device.build_output_stream(
        *config,
        move |data: &mut [T], _| {
            let mut frames = 0;
            data.fill(T::EQUILIBRIUM);
            if !(shared.current)() {
                return;
            }
            for sample in data {
                if queued.len() == 0 {
                    match receiver.try_recv() {
                        Ok(next) => queued = next.into_iter(),
                        Err(mpsc::TryRecvError::Disconnected) => {
                            shared.drained.store(true, Ordering::Release);
                            break;
                        }
                        Err(mpsc::TryRecvError::Empty) => break,
                    }
                }
                if let Some(value) = queued.next() {
                    *sample = T::from_sample(value);
                    frames += 1;
                }
            }
            shared
                .played
                .fetch_add(frames / channels, Ordering::Relaxed);
        },
        move |e| {
            if let Ok(mut error) = errors.error.try_lock() {
                *error = Some(e.to_string());
            }
        },
        None,
    )?)
}

fn queue(
    mut pcm: Vec<f32>,
    sender: &mpsc::SyncSender<Vec<f32>>,
    shared: &OutputState,
    progress: &mut impl FnMut(),
) -> anyhow::Result<bool> {
    while (shared.current)() {
        shared.check()?;
        progress();
        match sender.try_send(pcm) {
            Ok(()) => return Ok(true),
            Err(mpsc::TrySendError::Full(data)) => pcm = data,
            Err(mpsc::TrySendError::Disconnected(_)) => anyhow::bail!("speaker stopped"),
        }
        thread::sleep(WAIT);
    }
    Ok(false)
}

fn convert_wav(path: &Path, current: &impl Fn() -> bool) -> anyhow::Result<Option<NamedTempFile>> {
    let name = path.file_name().unwrap_or_default().to_string_lossy();
    let ffmpeg = executable_path("ffmpeg").ok_or_else(|| {
        anyhow::anyhow!(
            "This computer has no ffmpeg to play {name}. Install ffmpeg, then play it again."
        )
    })?;
    let output = tempfile::Builder::new()
        .prefix("vis-recording-")
        .suffix(".wav")
        .tempfile()?;
    let errors = tempfile::tempfile()?;
    let mut process = Command::new(ffmpeg)
        .args(["-nostdin", "-v", "error", "-y", "-i"])
        .arg(path)
        .args(["-c:a", "pcm_s16le"])
        .arg(output.path())
        .stdout(Stdio::null())
        .stderr(errors.try_clone()?)
        .spawn()?;
    loop {
        if !current() {
            let _ = process.kill();
            let _ = process.wait();
            return Ok(None);
        }
        match process.try_wait() {
            Ok(Some(status)) if status.success() => return Ok(Some(output)),
            Ok(Some(_)) => break,
            Ok(None) => thread::sleep(WAIT),
            Err(error) => {
                let _ = process.kill();
                let _ = process.wait();
                return Err(error.into());
            }
        }
    }
    use std::io::Seek;
    let mut errors = errors;
    errors.rewind()?;
    let mut text = Vec::new();
    errors.take(2048).read_to_end(&mut text)?;
    anyhow::bail!(
        "ffmpeg cannot read {name}: {}",
        String::from_utf8_lossy(&text).trim()
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;

    #[test]
    fn pcm_wave_decodes_signed_samples_without_a_speaker() {
        let mut file = NamedTempFile::new().unwrap();
        file.write_all(b"RIFF\x2c\0\0\0WAVEfmt \x10\0\0\0\x01\0\x01\0\x80\x3e\0\0\0\x7d\0\0\x02\0\x10\0data\x08\0\0\0\0\x80\0\0\0\x40\0\xc0").unwrap();
        let mut decoder = Decoder::open(file.path()).unwrap();
        assert_eq!((decoder.channels, decoder.rate), (1, 16_000));
        let mut pcm = Vec::new();
        assert!(decoder.next(&mut pcm).unwrap());
        assert_eq!(pcm, [-1.0, 0.0, 0.5, -0.5]);
        assert!(!decoder.next(&mut pcm).unwrap());
        assert!(play(Path::new("no-file"), true, || false, |_, _| unreachable!()).is_ok());
    }
}
