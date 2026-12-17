//! Dev builds keep each live voice session for debugging: the whole microphone stream, every cut
//! sent to ASR, every TTS segment, and timed events with ASR and TTS latency.
//!
//! Layout: `<home>/voice-debug/<session>/<voice>/` with `input.wav`, `utterance-<id>.wav`,
//! `output-<epoch>-<segment>.wav`, `events.jsonl` and `summary.json`. Only the newest
//! `KEEP` voice sessions stay. A write error turns recording off; the call goes on.

use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    fs::{self, File},
    io::{self, BufWriter, Seek, SeekFrom, Write},
    path::{Path, PathBuf},
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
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

struct Inner {
    dir: PathBuf,
    start: Instant,
    asr_rate: u32,
    tts_rate: u32,
    input: Wav,
    events: BufWriter<File>,
    cuts: BTreeMap<u32, Cut>,
    segments: BTreeMap<(u32, u32), Segment>,
    asr: Vec<Value>,
    tts: Vec<Value>,
    skipped: BTreeMap<String, u32>,
    playback: bool,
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

/// Sets the real-time factor, processing time over audio time, when there is audio.
fn set_rtf(metric: &mut Value, elapsed_ms: u64, seconds: f64) {
    if seconds > 0.0 {
        let elapsed = Duration::from_millis(elapsed_ms).as_secs_f64();
        set(metric, "rtf", json!(elapsed / seconds));
    }
}

/// Sets `key` on a JSON object; other values stay as they are.
fn set(fields: &mut Value, key: &str, value: Value) {
    if let Some(map) = fields.as_object_mut() {
        map.insert(key.to_owned(), value);
    }
}

/// The `(output_epoch, segment_id)` key of a TTS segment event.
fn segment_key(fields: &Value) -> (u32, u32) {
    let id = |key: &str| {
        fields
            .get(key)
            .and_then(Value::as_u64)
            .and_then(|n| u32::try_from(n).ok())
            .unwrap_or_default()
    };
    (id("output_epoch"), id("segment_id"))
}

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
        capabilities: &Value,
    ) -> Self {
        let Some(root) = root else {
            return Self(None);
        };
        let rate = |engine: &str| {
            capabilities
                .get("engines")
                .and_then(|engines| engines.get(engine))
                .and_then(|engine| engine.get("sample_rate"))
                .and_then(Value::as_u64)
                .and_then(|r| u32::try_from(r).ok())
                .filter(|r| *r > 0)
                .unwrap_or(24_000)
        };
        let (asr_rate, tts_rate) = (rate("asr"), rate("tts"));
        let opened = (|| -> io::Result<Inner> {
            prune(root, KEEP - 1);
            let dir = root.join(safe(session)).join(safe(voice));
            fs::create_dir_all(&dir)?;
            Ok(Inner {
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
        record.event(
            "session.opened",
            json!({"session_id": session, "voice_session_id": voice, "wall_ms": wall_ms(),
                "asr_rate": asr_rate, "tts_rate": tts_rate, "capabilities": capabilities}),
        );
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

    pub(super) fn event(&mut self, kind: &str, mut fields: Value) {
        self.with(|inner| {
            if !fields.is_object() {
                fields = json!({"value": fields});
            }
            set(&mut fields, "event", json!(kind));
            set(&mut fields, "t_ms", json!(ms(inner.start, Instant::now())));
            serde_json::to_writer(&mut inner.events, &fields)?;
            inner.events.write_all(b"\n")?;
            inner.events.flush()
        });
    }

    /// The whole microphone stream, before endpointing cuts it.
    /// The whole microphone stream, before endpointing cuts it. Echo suppression while the
    /// assistant plays can drop words, so the record marks where playback starts and stops.
    pub(super) fn input(&mut self, pcm: &[i16], playback: bool) {
        let Some(inner) = self.0.as_mut() else { return };
        let sample = inner.input.samples;
        let edge = inner.playback != playback;
        inner.playback = playback;
        self.with(|inner| inner.input.push(pcm));
        if edge {
            self.event("playback", json!({"on": playback, "input_sample": sample}));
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
        self.event(
            "asr.open",
            json!({"utterance_id": id, "accepted": accepted, "input_sample": sample}),
        );
    }

    pub(super) fn cut_frame(&mut self, id: u32, pcm: &[i16]) {
        self.with(|inner| match inner.cuts.get_mut(&id) {
            Some(cut) => cut.wav.push(pcm),
            None => Ok(()),
        });
    }

    pub(super) fn cut_end(&mut self, id: u32) {
        let mut fields = json!({"utterance_id": id});
        self.with(|inner| {
            if let Some(cut) = inner.cuts.get_mut(&id) {
                let now = Instant::now();
                cut.ended = Some(now);
                set(&mut fields, "audio_s", json!(cut.wav.seconds()));
                set(&mut fields, "open_ms", json!(ms(cut.opened, now)));
                set(&mut fields, "input_sample", json!(inner.input.samples));
            }
            Ok(())
        });
        self.event("asr.end", fields);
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
        self.event(
            "asr.partial",
            json!({"utterance_id": id, "revision": revision, "text": text, "first_partial_ms": latency}),
        );
    }

    pub(super) fn final_text(&mut self, id: u32, text: &str) {
        let mut metric = json!({"utterance_id": id, "text": text});
        self.with(|inner| {
            if let Some(cut) = inner.cuts.remove(&id) {
                let now = Instant::now();
                let seconds = cut.wav.seconds();
                set(&mut metric, "audio_s", json!(seconds));
                set(&mut metric, "input_sample", json!(cut.input_sample));
                let first_partial = cut.first_partial.map(|t| ms(cut.opened, t));
                set(&mut metric, "first_partial_ms", json!(first_partial));
                // Time the user waits after they stop speaking.
                set(
                    &mut metric,
                    "end_to_final_ms",
                    json!(cut.ended.map(|t| ms(t, now))),
                );
                set(&mut metric, "open_to_final_ms", json!(ms(cut.opened, now)));
                set_rtf(&mut metric, ms(cut.opened, now), seconds);
                cut.wav.close()?;
            }
            inner.asr.push(metric.clone());
            Ok(())
        });
        self.event("asr.final", metric);
    }

    /// One spoken reply, or the reason it stays silent.
    pub(super) fn speech(&mut self, turn: &str, source: &str, text: &str, skipped: Option<&str>) {
        if let Some(reason) = skipped
            && let Some(inner) = self.0.as_mut()
        {
            let count = inner.skipped.entry(reason.to_owned()).or_default();
            *count = count.saturating_add(1);
        }
        self.event(
            "tts.request",
            json!({"turn_id": turn, "source": source, "text": text, "skipped": skipped}),
        );
    }

    pub(super) fn segment_committed(&mut self, fields: &Value, text: &str) {
        let key = segment_key(fields);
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
        self.event("tts.committed", fields.clone());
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
            self.event(
                "tts.first_audio",
                json!({"output_epoch": epoch, "segment_id": id, "first_audio_ms": first}),
            );
        }
    }

    pub(super) fn segment_finished(&mut self, event: &Value, receipt: Option<&Value>) {
        let key = segment_key(event);
        let mut metric = json!({"output_epoch": key.0, "segment_id": key.1, "receipt": receipt});
        self.with(|inner| {
            if let Some(segment) = inner.segments.remove(&key) {
                let now = Instant::now();
                let seconds = segment.wav.seconds();
                set(&mut metric, "text", json!(segment.text));
                set(&mut metric, "audio_s", json!(seconds));
                let first_audio = segment.first_pcm.map(|t| ms(segment.committed, t));
                set(&mut metric, "first_audio_ms", json!(first_audio));
                set(&mut metric, "synth_ms", json!(ms(segment.committed, now)));
                set_rtf(&mut metric, ms(segment.committed, now), seconds);
                segment.wav.close()?;
            }
            inner.tts.push(metric.clone());
            Ok(())
        });
        self.event("tts.finished", metric);
    }

    /// Closes open files and writes the summary; unfinished cuts and segments are marked so.
    pub(super) fn close(&mut self, reason: &str) {
        self.event("session.closed", json!({"reason": reason}));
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
        let average = |rows: &[Value], key: &str| {
            let values: Vec<f64> = rows
                .iter()
                .filter_map(|r| r.get(key).and_then(Value::as_f64))
                .collect();
            (!values.is_empty()).then(|| values.iter().sum::<f64>() / float(values.len()))
        };
        let summary = json!({
            "reason": reason,
            "duration_ms": ms(inner.start, Instant::now()),
            "input_s": inner.input.seconds(),
            "asr": {"utterances": inner.asr.len(), "unfinished": unfinished_asr,
                "avg_end_to_final_ms": average(&inner.asr, "end_to_final_ms"),
                "avg_first_partial_ms": average(&inner.asr, "first_partial_ms"),
                "avg_rtf": average(&inner.asr, "rtf"), "rows": inner.asr},
            "tts": {"segments": inner.tts.len(), "unfinished": unfinished_tts,
                "skipped": inner.skipped,
                "avg_first_audio_ms": average(&inner.tts, "first_audio_ms"),
                "avg_rtf": average(&inner.tts, "rtf"), "rows": inner.tts},
        });
        // Recording never stops the call, so the last writes are best effort too.
        inner.input.close().ok();
        inner.events.flush().ok();
        if let Ok(text) = serde_json::to_vec_pretty(&summary) {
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

    fn read(path: &Path) -> Vec<u8> {
        fs::read(path).unwrap()
    }

    #[test]
    fn release_builds_record_nothing() {
        let mut record = Record::open(None, "s", "v", &json!({}));
        record.input(&[1, 2, 3], false);
        record.cut_open(1, true);
        assert!(record.0.is_none());
    }

    #[test]
    fn dev_builds_keep_raw_input_cuts_speech_and_timings() {
        let root = std::env::temp_dir().join(format!("vis-voice-record-{}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        let caps =
            json!({"engines": {"asr": {"sample_rate": 16000}, "tts": {"sample_rate": 24000}}});
        let mut record = Record::open(Some(&root), "sess", "voice", &caps);
        record.input(&[1; 100], false);
        record.cut_open(1, true);
        record.cut_frame(1, &[2; 40]);
        record.input(&[3; 50], true);
        record.cut_end(1);
        record.partial(1, 1, "dzień");
        record.final_text(1, "dzień dobry");
        record.speech("t", "presentation:a", "hej", Some("muted"));
        let fields = json!({"output_epoch": 0, "segment_id": 1});
        record.segment_committed(&fields, "Cześć");
        record.segment_pcm(0, 1, &[4; 30]);
        record.segment_finished(&fields, None);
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
