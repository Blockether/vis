//! Dev builds keep each live voice session for debugging: the whole microphone stream, every cut
//! sent to ASR, every TTS segment, and timed events with ASR and TTS latency.
//!
//! Layout: `<home>/voice-debug/<session>/<voice>/` with `input.wav`, `utterance-<id>.wav`,
//! `output-<epoch>-<segment>.wav`, `events.jsonl` and `summary.json`. Only the newest
//! `KEEP` voice sessions stay. A write error turns recording off; the call goes on.

use serde::Serialize;
use std::{
    collections::BTreeMap,
    fs::{self, File},
    io::{self, BufWriter, Seek, SeekFrom, Write},
    path::{Path, PathBuf},
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};
use vis_contract::{
    event::VoicePlayback,
    voice::{VoiceEvent, VoiceLiveCapabilities},
};

const KEEP: usize = 20;

struct Wav {
    file: BufWriter<File>,
    rate: u32,
    samples: u64,
}

impl Wav {
    fn create(path: &Path, rate: u32) -> io::Result<Self> {
        let mut wav = Self {
            file: BufWriter::new(File::create(path)?),
            rate,
            samples: 0,
        };
        wav.header()?;
        Ok(wav)
    }

    fn header(&mut self) -> io::Result<()> {
        let data = u32::try_from(self.samples.saturating_mul(2))
            .unwrap_or(u32::MAX)
            .min(u32::MAX - 36);
        let f = &mut self.file;
        f.write_all(b"RIFF")?;
        f.write_all(&data.saturating_add(36).to_le_bytes())?;
        f.write_all(b"WAVEfmt ")?;
        f.write_all(&16u32.to_le_bytes())?;
        f.write_all(&1u16.to_le_bytes())?;
        f.write_all(&1u16.to_le_bytes())?;
        f.write_all(&self.rate.to_le_bytes())?;
        f.write_all(&self.rate.saturating_mul(2).to_le_bytes())?;
        f.write_all(&2u16.to_le_bytes())?;
        f.write_all(&16u16.to_le_bytes())?;
        f.write_all(b"data")?;
        f.write_all(&data.to_le_bytes())
    }

    fn push(&mut self, pcm: &[i16]) -> io::Result<()> {
        for sample in pcm {
            self.file.write_all(&sample.to_le_bytes())?;
        }
        self.samples = self
            .samples
            .saturating_add(u64::try_from(pcm.len()).unwrap_or(u64::MAX));
        Ok(())
    }

    fn seconds(&self) -> f64 {
        float(self.samples) / f64::from(self.rate.max(1))
    }

    fn close(mut self) -> io::Result<()> {
        self.file.seek(SeekFrom::Start(0))?;
        self.header()?;
        self.file.flush()
    }
}

struct Cut {
    wav: Wav,
    opened: Instant,
    input_sample: u64,
    ended: Option<Instant>,
    first_partial: Option<Instant>,
}

struct Segment {
    wav: Wav,
    committed: Instant,
    first_pcm: Option<Instant>,
    text: String,
}

/// Audio can catch up after a stall. Keep the peak and the remaining lag separately.
/// Each unmute starts a new clock at its first frame, excluding setup and muted time.
#[derive(Default, Serialize)]
struct InputTiming {
    #[serde(skip)]
    start: Option<(u64, u64)>,
    #[serde(skip)]
    late: bool,
    peak_lag_ms: u64,
    lag_ms: u64,
    stalls: u64,
}

impl InputTiming {
    fn frame(&mut self, now: u64, sample: u64, rate: u32) -> bool {
        let (start, first) = *self.start.get_or_insert((now, sample));
        let audio_ms = sample
            .saturating_sub(first)
            .saturating_mul(1000)
            .checked_div(u64::from(rate.max(1)))
            .unwrap_or_default();
        self.lag_ms = now.saturating_sub(start).saturating_sub(audio_ms);
        self.peak_lag_ms = self.peak_lag_ms.max(self.lag_ms);
        let late = self.lag_ms >= if self.late { 250 } else { 1000 };
        if late == self.late {
            return false;
        }
        self.late = late;
        self.stalls = self.stalls.saturating_add(u64::from(late));
        true
    }
}

struct Inner {
    dir: PathBuf,
    start: Instant,
    asr_rate: u32,
    tts_rate: u32,
    input: Wav,
    timing: InputTiming,
    events: BufWriter<File>,
    cuts: BTreeMap<u32, Cut>,
    segments: BTreeMap<(u32, u32), Segment>,
    asr: Vec<Heard>,
    tts: Vec<Spoken>,
    skipped: BTreeMap<String, u32>,
    playback: bool,
}

/// One line of `events.jsonl`.
#[derive(Serialize)]
struct Line<'a> {
    #[serde(flatten)]
    entry: &'a Entry<'a>,
    t_ms: u64,
}

/// What happened in the call.
#[derive(Serialize)]
#[serde(tag = "event")]
pub(super) enum Entry<'a> {
    #[serde(rename = "session.opened")]
    Opened {
        session_id: &'a str,
        voice_session_id: &'a str,
        wall_ms: u64,
        asr_rate: u32,
        tts_rate: u32,
        capabilities: &'a VoiceLiveCapabilities,
    },
    #[serde(rename = "session.closed")]
    Closed { reason: &'a str },
    #[serde(rename = "preparation_failed")]
    PreparationFailed,
    #[serde(rename = "fault")]
    Fault { code: &'a str, message: &'a str },
    #[serde(rename = "input.lag")]
    InputLag {
        input_sample: u64,
        lag_ms: u64,
        late: bool,
    },
    #[serde(rename = "playback.receipt")]
    Receipt(&'a VoicePlayback),
    #[serde(rename = "playback")]
    Playback { on: bool, input_sample: u64 },
    #[serde(rename = "asr.open")]
    CutOpened {
        utterance_id: u32,
        accepted: bool,
        input_sample: u64,
    },
    #[serde(rename = "asr.end")]
    CutEnded(CutEnd),
    #[serde(rename = "asr.partial")]
    Partial {
        utterance_id: u32,
        revision: u32,
        text: &'a str,
        first_partial_ms: Option<u64>,
    },
    #[serde(rename = "asr.final")]
    Heard(&'a Heard),
    #[serde(rename = "asr.failed")]
    RecognitionFailed { utterance_id: u32, code: &'a str },
    #[serde(rename = "asr.unheard")]
    Unheard { utterance_id: u32 },
    #[serde(rename = "tts.request")]
    SpeechRequested {
        turn_id: &'a str,
        source: &'a str,
        text: &'a str,
        skipped: Option<&'a str>,
    },
    #[serde(rename = "tts.committed")]
    Committed(&'a VoiceEvent),
    #[serde(rename = "tts.first_audio")]
    FirstAudio {
        output_epoch: u32,
        segment_id: u32,
        first_audio_ms: u64,
    },
    #[serde(rename = "tts.finished")]
    Spoken(&'a Spoken),
    #[serde(rename = "tts.aborted")]
    Aborted { reason: &'a str, output_epoch: u32 },
    #[serde(rename = "tts.abort_acknowledged")]
    AbortAcknowledged(&'a VoiceEvent),
}

/// The end of the audio of an utterance. The times are absent when no cut was open.
#[derive(Default, Serialize)]
pub(super) struct CutEnd {
    utterance_id: u32,
    #[serde(skip_serializing_if = "Option::is_none")]
    audio_s: Option<f64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    open_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    input_sample: Option<u64>,
}

/// The text of an utterance. The times are absent when no cut was open.
#[derive(Default, Serialize)]
pub(super) struct Heard {
    utterance_id: u32,
    text: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    audio_s: Option<f64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    input_sample: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    first_partial_ms: Option<u64>,
    /// How long the user waits after they stop speaking.
    #[serde(skip_serializing_if = "Option::is_none")]
    end_to_final_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    open_to_final_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    rtf: Option<f64>,
}

/// One segment of speech. The times are absent when no segment was open.
#[derive(Default, Serialize)]
pub(super) struct Spoken {
    output_epoch: u32,
    segment_id: u32,
    receipt: Option<VoicePlayback>,
    #[serde(skip_serializing_if = "Option::is_none")]
    text: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    audio_s: Option<f64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    first_audio_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    synth_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    rtf: Option<f64>,
}

/// `summary.json`.
#[derive(Serialize)]
struct Summary<'a> {
    reason: &'a str,
    duration_ms: u64,
    input_s: f64,
    input_timing: &'a InputTiming,
    asr: Recognition<'a>,
    tts: Speech<'a>,
}

#[derive(Serialize)]
struct Recognition<'a> {
    utterances: usize,
    unfinished: Vec<u32>,
    avg_end_to_final_ms: Option<f64>,
    avg_first_partial_ms: Option<f64>,
    avg_rtf: Option<f64>,
    rows: &'a [Heard],
}

#[derive(Serialize)]
struct Speech<'a> {
    segments: usize,
    unfinished: Vec<String>,
    skipped: &'a BTreeMap<String, u32>,
    avg_first_audio_ms: Option<f64>,
    avg_rtf: Option<f64>,
    rows: &'a [Spoken],
}

fn average(values: impl Iterator<Item = f64>) -> Option<f64> {
    let values: Vec<f64> = values.collect();
    (!values.is_empty()).then(|| values.iter().sum::<f64>() / float(values.len()))
}

/// A recorder that does nothing unless the gateway is a dev build.
#[derive(Default)]
pub(super) struct Record(Option<Inner>);

fn ms(from: Instant, to: Instant) -> u64 {
    u64::try_from(to.saturating_duration_since(from).as_millis()).unwrap_or(u64::MAX)
}

/// A count as a float; counts past `u32::MAX` (over a day of audio samples) saturate.
fn float(count: impl TryInto<u32>) -> f64 {
    count.try_into().map_or(f64::from(u32::MAX), f64::from)
}

/// The real-time factor, processing time over audio time, when there is audio.
fn rtf(elapsed_ms: u64, seconds: f64) -> Option<f64> {
    (seconds > 0.0).then(|| Duration::from_millis(elapsed_ms).as_secs_f64() / seconds)
}

/// The output epoch and the segment ID of synthesized speech.
type SegmentKey = (u32, u32);

fn wall_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |d| u64::try_from(d.as_millis()).unwrap_or(0))
}

/// Keeps the newest `keep` voice directories under `root`, oldest first out.
fn prune(root: &Path, keep: usize) {
    let mut dirs: Vec<(SystemTime, PathBuf)> = fs::read_dir(root)
        .into_iter()
        .flatten()
        .flatten()
        .flat_map(|session| fs::read_dir(session.path()).into_iter().flatten().flatten())
        .filter_map(|voice| {
            let modified = voice.metadata().and_then(|m| m.modified()).ok()?;
            voice
                .file_type()
                .ok()?
                .is_dir()
                .then(|| (modified, voice.path()))
        })
        .collect();
    dirs.sort();
    let excess = dirs.len().saturating_sub(keep);
    for (_, dir) in dirs.into_iter().take(excess) {
        // Pruning is best effort: a directory that stays is pruned on the next open.
        fs::remove_dir_all(&dir).ok();
        if let Some(parent) = dir.parent() {
            // Fails while the session still has other voice directories; that is fine.
            fs::remove_dir(parent).ok();
        }
    }
}

fn safe(name: &str) -> String {
    name.chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || c == '-' {
                c
            } else {
                '_'
            }
        })
        .collect()
}

impl Record {
    pub(super) fn open(
        root: Option<&Path>,
        session: &str,
        voice: &str,
        capabilities: &VoiceLiveCapabilities,
    ) -> Self {
        let Some(root) = root else {
            return Self(None);
        };
        let engines = &capabilities.engines;
        let rate = |rate| u32::try_from(rate).unwrap_or(24_000);
        let (asr_rate, tts_rate) = (rate(engines.asr.sample_rate), rate(engines.tts.sample_rate));
        let opened = (|| -> io::Result<Inner> {
            prune(root, KEEP - 1);
            let dir = root.join(safe(session)).join(safe(voice));
            fs::create_dir_all(&dir)?;
            Ok(Inner {
                timing: InputTiming::default(),
                input: Wav::create(&dir.join("input.wav"), asr_rate)?,
                events: BufWriter::new(File::create(dir.join("events.jsonl"))?),
                dir,
                start: Instant::now(),
                asr_rate,
                tts_rate,
                cuts: BTreeMap::new(),
                segments: BTreeMap::new(),
                asr: Vec::new(),
                tts: Vec::new(),
                skipped: BTreeMap::new(),
                playback: false,
            })
        })();
        let mut record = Self(opened.ok());
        record.event(&Entry::Opened {
            session_id: session,
            voice_session_id: voice,
            wall_ms: wall_ms(),
            asr_rate,
            tts_rate,
            capabilities,
        });
        record
    }

    /// Runs one write; an error turns recording off for the rest of the session.
    fn with(&mut self, write: impl FnOnce(&mut Inner) -> io::Result<()>) {
        if let Some(inner) = self.0.as_mut()
            && write(inner).is_err()
        {
            self.0 = None;
        }
    }

    pub(super) fn event(&mut self, entry: &Entry<'_>) {
        self.with(|inner| {
            let t_ms = ms(inner.start, Instant::now());
            let mut line = vis_codec::json::to_vec(&Line { entry, t_ms })?;
            line.push(b'\n');
            inner.events.write_all(&line)?;
            inner.events.flush()
        });
    }

    pub(super) fn restart_capture(&mut self) {
        if let Some(inner) = &mut self.0 {
            inner.timing.start = None;
            inner.timing.late = false;
        }
    }

    /// The whole microphone stream, before endpointing cuts it. Echo suppression while the
    /// assistant plays can drop words, so the record marks where playback starts and stops.
    pub(super) fn input(&mut self, pcm: &[i16], playback: bool) {
        let Some(inner) = self.0.as_mut() else { return };
        let sample = inner.input.samples;
        let now = ms(inner.start, Instant::now());
        let changed = inner.timing.frame(now, sample, inner.asr_rate);
        let lag_ms = inner.timing.lag_ms;
        let late = inner.timing.late;
        let edge = inner.playback != playback;
        inner.playback = playback;
        self.with(|inner| inner.input.push(pcm));
        if changed {
            self.event(&Entry::InputLag {
                input_sample: sample,
                lag_ms,
                late,
            });
        }
        if edge {
            self.event(&Entry::Playback {
                on: playback,
                input_sample: sample,
            });
        }
    }

    pub(super) fn cut_open(&mut self, id: u32, accepted: bool) {
        let mut sample = 0;
        self.with(|inner| {
            sample = inner.input.samples;
            if accepted {
                let path = inner.dir.join(format!("utterance-{id}.wav"));
                let wav = Wav::create(&path, inner.asr_rate)?;
                inner.cuts.insert(
                    id,
                    Cut {
                        wav,
                        opened: Instant::now(),
                        input_sample: sample,
                        ended: None,
                        first_partial: None,
                    },
                );
            }
            Ok(())
        });
        self.event(&Entry::CutOpened {
            utterance_id: id,
            accepted,
            input_sample: sample,
        });
    }

    pub(super) fn cut_frame(&mut self, id: u32, pcm: &[i16]) {
        self.with(|inner| match inner.cuts.get_mut(&id) {
            Some(cut) => cut.wav.push(pcm),
            None => Ok(()),
        });
    }

    pub(super) fn cut_end(&mut self, id: u32) {
        let mut end = CutEnd {
            utterance_id: id,
            ..CutEnd::default()
        };
        self.with(|inner| {
            if let Some(cut) = inner.cuts.get_mut(&id) {
                let now = Instant::now();
                cut.ended = Some(now);
                end.audio_s = Some(cut.wav.seconds());
                end.open_ms = Some(ms(cut.opened, now));
                end.input_sample = Some(inner.input.samples);
            }
            Ok(())
        });
        self.event(&Entry::CutEnded(end));
    }

    pub(super) fn partial(&mut self, id: u32, revision: u32, text: &str) {
        let mut latency = None;
        self.with(|inner| {
            if let Some(cut) = inner.cuts.get_mut(&id)
                && cut.first_partial.is_none()
            {
                let now = Instant::now();
                cut.first_partial = Some(now);
                latency = Some(ms(cut.opened, now));
            }
            Ok(())
        });
        self.event(&Entry::Partial {
            utterance_id: id,
            revision,
            text,
            first_partial_ms: latency,
        });
    }

    pub(super) fn final_text(&mut self, id: u32, text: &str) {
        let mut heard = Heard {
            utterance_id: id,
            text: text.into(),
            ..Heard::default()
        };
        self.with(|inner| {
            if let Some(cut) = inner.cuts.remove(&id) {
                let now = Instant::now();
                let seconds = cut.wav.seconds();
                let open_ms = ms(cut.opened, now);
                heard.audio_s = Some(seconds);
                heard.input_sample = Some(cut.input_sample);
                heard.first_partial_ms = cut.first_partial.map(|t| ms(cut.opened, t));
                heard.end_to_final_ms = cut.ended.map(|t| ms(t, now));
                heard.open_to_final_ms = Some(open_ms);
                heard.rtf = rtf(open_ms, seconds);
                cut.wav.close()?;
            }
            Ok(())
        });
        self.event(&Entry::Heard(&heard));
        if let Some(inner) = &mut self.0 {
            inner.asr.push(heard);
        }
    }

    /// One spoken reply, or the reason it stays silent.
    pub(super) fn speech(&mut self, turn: &str, source: &str, text: &str, skipped: Option<&str>) {
        if let Some(reason) = skipped
            && let Some(inner) = self.0.as_mut()
        {
            let count = inner.skipped.entry(reason.to_owned()).or_default();
            *count = count.saturating_add(1);
        }
        self.event(&Entry::SpeechRequested {
            turn_id: turn,
            source,
            text,
            skipped,
        });
    }

    pub(super) fn segment_committed(&mut self, key: SegmentKey, event: &VoiceEvent, text: &str) {
        self.with(|inner| {
            let path = inner.dir.join(format!("output-{}-{}.wav", key.0, key.1));
            let wav = Wav::create(&path, inner.tts_rate)?;
            inner.segments.insert(
                key,
                Segment {
                    wav,
                    committed: Instant::now(),
                    first_pcm: None,
                    text: text.into(),
                },
            );
            Ok(())
        });
        self.event(&Entry::Committed(event));
    }

    pub(super) fn segment_pcm(&mut self, epoch: u32, id: u32, pcm: &[i16]) {
        let mut first = None;
        self.with(|inner| match inner.segments.get_mut(&(epoch, id)) {
            Some(segment) => {
                if segment.first_pcm.is_none() {
                    let now = Instant::now();
                    segment.first_pcm = Some(now);
                    first = Some(ms(segment.committed, now));
                }
                segment.wav.push(pcm)
            }
            None => Ok(()),
        });
        if let Some(first) = first {
            self.event(&Entry::FirstAudio {
                output_epoch: epoch,
                segment_id: id,
                first_audio_ms: first,
            });
        }
    }

    pub(super) fn segment_finished(&mut self, key: SegmentKey, receipt: Option<&VoicePlayback>) {
        let mut spoken = Spoken {
            output_epoch: key.0,
            segment_id: key.1,
            receipt: receipt.cloned(),
            ..Spoken::default()
        };
        self.with(|inner| {
            if let Some(segment) = inner.segments.remove(&key) {
                let now = Instant::now();
                let seconds = segment.wav.seconds();
                let synth_ms = ms(segment.committed, now);
                spoken.first_audio_ms = segment.first_pcm.map(|t| ms(segment.committed, t));
                spoken.text = Some(segment.text);
                spoken.audio_s = Some(seconds);
                spoken.synth_ms = Some(synth_ms);
                spoken.rtf = rtf(synth_ms, seconds);
                segment.wav.close()?;
            }
            Ok(())
        });
        self.event(&Entry::Spoken(&spoken));
        if let Some(inner) = &mut self.0 {
            inner.tts.push(spoken);
        }
    }

    /// Playback usually finishes after synthesis. Keep the last receipt with the segment.
    pub(super) fn receipt(&mut self, receipt: &VoicePlayback) {
        let Some(inner) = &mut self.0 else { return };
        if let Some(row) = inner.tts.iter_mut().rev().find(|row| {
            u64::from(row.output_epoch) == receipt.output_epoch
                && u64::from(row.segment_id) == receipt.segment_id
        }) {
            row.receipt = Some(receipt.clone());
        }
        self.event(&Entry::Receipt(receipt));
    }

    /// Closes open files and writes the summary; unfinished cuts and segments are marked so.
    pub(super) fn close(&mut self, reason: &str) {
        self.event(&Entry::Closed { reason });
        let Some(mut inner) = self.0.take() else {
            return;
        };
        let unfinished_asr: Vec<u32> = inner.cuts.keys().copied().collect();
        let unfinished_tts: Vec<String> = inner
            .segments
            .keys()
            .map(|(e, s)| format!("{e}-{s}"))
            .collect();
        // Closing is best effort: the summary below still lists these as unfinished.
        let wavs = std::mem::take(&mut inner.cuts)
            .into_values()
            .map(|cut| cut.wav)
            .chain(
                std::mem::take(&mut inner.segments)
                    .into_values()
                    .map(|segment| segment.wav),
            );
        for wav in wavs {
            wav.close().ok();
        }
        let (asr, tts) = (&inner.asr, &inner.tts);
        let summary = Summary {
            reason,
            duration_ms: ms(inner.start, Instant::now()),
            input_s: inner.input.seconds(),
            input_timing: &inner.timing,
            asr: Recognition {
                utterances: asr.len(),
                unfinished: unfinished_asr,
                avg_end_to_final_ms: average(
                    asr.iter().filter_map(|row| row.end_to_final_ms).map(float),
                ),
                avg_first_partial_ms: average(
                    asr.iter().filter_map(|row| row.first_partial_ms).map(float),
                ),
                avg_rtf: average(asr.iter().filter_map(|row| row.rtf)),
                rows: asr,
            },
            tts: Speech {
                segments: tts.len(),
                unfinished: unfinished_tts,
                skipped: &inner.skipped,
                avg_first_audio_ms: average(
                    tts.iter().filter_map(|row| row.first_audio_ms).map(float),
                ),
                avg_rtf: average(tts.iter().filter_map(|row| row.rtf)),
                rows: tts,
            },
        };
        let summary = serde_json::to_vec_pretty(&summary);
        // Recording never stops the call, so the last writes are best effort too.
        inner.input.close().ok();
        inner.events.flush().ok();
        if let Ok(text) = summary {
            fs::write(inner.dir.join("summary.json"), text).ok();
        }
    }
}

impl Drop for Record {
    fn drop(&mut self) {
        if self.0.is_some() {
            self.close("dropped");
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::Value;
    use vis_gateway_core::ports::LiveReadiness;

    fn read(path: &Path) -> Vec<u8> {
        fs::read(path).unwrap()
    }

    #[test]
    fn delayed_input_can_catch_up_without_losing_audio() {
        let mut timing = InputTiming::default();
        assert!(!timing.frame(3000, 0, 24000));
        assert!(timing.frame(4020, 480, 24000));
        assert!(!timing.frame(4100, 960, 24000));
        assert!(timing.frame(4100, 26400, 24000));
        assert_eq!(
            (timing.peak_lag_ms, timing.lag_ms, timing.stalls),
            (1060, 0, 1)
        );
        timing.start = None;
        assert!(!timing.frame(9000, 26880, 24000));
        assert_eq!(timing.lag_ms, 0);
    }

    #[test]
    fn dev_builds_keep_raw_input_cuts_speech_and_timings() {
        let root = std::env::temp_dir().join(format!("vis-voice-record-{}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        let mut caps = LiveReadiness::default().capabilities();
        caps.engines.asr.sample_rate = 16_000;
        let mut record = Record::open(Some(&root), "sess", "voice", &caps);
        record.input(&[1; 100], false);
        record.cut_open(1, true);
        record.cut_frame(1, &[2; 40]);
        record.input(&[3; 50], true);
        record.cut_end(1);
        record.partial(1, 1, "dzień");
        record.final_text(1, "dzień dobry");
        record.speech("t", "presentation:a", "hej", Some("muted"));
        let committed = VoiceEvent::SpeechCommitted {
            output_epoch: 0,
            segment_id: 1,
            turn_id: "t".into(),
            text: "Cześć".into(),
            source: "test".into(),
        };
        record.segment_committed((0, 1), &committed, "Cześć");
        record.segment_pcm(0, 1, &[4; 30]);
        record.segment_finished((0, 1), None);
        let receipt =
            VoicePlayback::new("voice".into(), 1, "t".into(), 0, 30, 30, "drained".into());
        record.receipt(&receipt);
        let row = &record.0.as_ref().unwrap().tts[0];
        assert_eq!(row.receipt.as_ref(), Some(&receipt));
        record.close("user_ended");

        let dir = root.join("sess").join("voice");
        let input = read(&dir.join("input.wav"));
        assert_eq!(&input[..4], b"RIFF");
        assert_eq!(u32::from_le_bytes(input[24..28].try_into().unwrap()), 16000);
        assert_eq!(
            input.len(),
            44 + 150 * 2,
            "the raw stream keeps every sample"
        );
        assert_eq!(read(&dir.join("utterance-1.wav")).len(), 44 + 40 * 2);
        assert_eq!(read(&dir.join("output-0-1.wav")).len(), 44 + 30 * 2);
        let events = String::from_utf8(read(&dir.join("events.jsonl"))).unwrap();
        for kind in [
            "asr.final",
            "tts.first_audio",
            "tts.finished",
            "playback",
            "playback.receipt",
            "session.closed",
        ] {
            assert!(
                events.contains(&format!("\"event\":\"{kind}\"")),
                "{kind} missing"
            );
        }
        let summary: Value = serde_json::from_slice(&read(&dir.join("summary.json"))).unwrap();
        assert_eq!(summary["asr"]["rows"][0]["text"], "dzień dobry");
        assert!(summary["asr"]["rows"][0]["end_to_final_ms"].is_u64());
        assert!(summary["tts"]["rows"][0]["first_audio_ms"].is_u64());
        assert_eq!(summary["tts"]["skipped"]["muted"], 1);
        let _ = fs::remove_dir_all(&root);
    }

    #[test]
    fn only_the_newest_sessions_stay() {
        let root = std::env::temp_dir().join(format!("vis-voice-prune-{}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        for n in 0..5 {
            fs::create_dir_all(root.join(format!("s{n}")).join("v")).unwrap();
            std::thread::sleep(std::time::Duration::from_millis(15));
        }
        prune(&root, 2);
        let left: Vec<_> = fs::read_dir(&root)
            .unwrap()
            .flatten()
            .map(|e| e.file_name())
            .collect();
        assert_eq!(left.len(), 2);
        assert!(root.join("s4").exists() && root.join("s3").exists());
        let _ = fs::remove_dir_all(&root);
    }
}
