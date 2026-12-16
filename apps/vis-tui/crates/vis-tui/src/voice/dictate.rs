//! Cut live microphone audio into short chunks the gateway transcribes while recording.

use std::{
    fs::{self, File},
    io::{self, Read, Seek, SeekFrom},
    path::{Path, PathBuf},
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    thread,
    time::{Duration, Instant},
};
use tempfile::TempPath;
use tokio::sync::mpsc::{Sender, channel};
use vis_tui_wire::{Client, VoiceOptions};

use super::{VoiceMsg, VoiceOwner, recorder::RATE, recordings::temp_audio};

/// Silence is judged per window, and every cut lands on a window boundary.
const WINDOW: usize = 1600; // 100 ms
/// A window quieter than this root-mean-square amplitude counts as silence (about -44 dBFS).
const QUIET_RMS: f64 = 200.0;
/// Speech needed before a quiet pause may close a chunk.
const MIN_CHUNK: usize = 24_000; // 1.5 s
/// Silence that closes a chunk.
const QUIET_CUT: usize = 4_800; // 0.3 s
/// Ceiling that keeps a chunk bounded when nobody pauses.
const MAX_CHUNK: usize = 48_000; // 3 s
/// The recognizer refuses audio shorter than one second.
const MIN_TRANSCRIBE: usize = RATE as usize;
/// A tail this short is a click, not speech.
const MIN_TAIL: usize = 3_200; // 0.2 s
/// Samples below this amplitude are noise, not words.
const AUDIBLE: u16 = 100;
/// How often the feeder reads the growing recording.
const POLL: Duration = Duration::from_millis(120);
/// Chunks waiting for the recognizer, so a slow model cannot grow a queue without end.
const QUEUE: usize = 4;
/// Stop feeding a capture that never ends.
const MAX_CAPTURE: Duration = Duration::from_secs(1800);
/// Bytes read to find the WAV `data` chunk.
const HEADER_SCAN: u64 = 4096;

/// Group captured samples into chunks that end on a pause, never in the middle of one.
pub(super) struct Chunker {
    pcm: Vec<i16>,
    scanned: usize,
    quiet: usize,
}

impl Chunker {
    pub(super) fn new() -> Self {
        Self {
            pcm: Vec::new(),
            scanned: 0,
            quiet: 0,
        }
    }

    /// Add captured samples and return a chunk once speech pauses or the ceiling is reached.
    pub(super) fn push(&mut self, samples: &[i16]) -> Option<Vec<i16>> {
        self.pcm.extend_from_slice(samples);
        while self.pcm.len() - self.scanned >= WINDOW {
            let window = &self.pcm[self.scanned..self.scanned + WINDOW];
            self.scanned += WINDOW;
            if rms(window) < QUIET_RMS {
                self.quiet += WINDOW;
            } else {
                self.quiet = 0;
            }
            if self.scanned >= MAX_CHUNK {
                return Some(self.take(MAX_CHUNK));
            }
            if self.scanned >= MIN_CHUNK && self.quiet >= QUIET_CUT && self.scanned > self.quiet {
                // A read may already include speech beyond the pause.
                return Some(self.take(self.scanned - self.quiet));
            }
        }
        None
    }

    /// Return the remaining speech, padded up to the recognizer minimum.
    pub(super) fn flush(&mut self) -> Option<Vec<i16>> {
        let mut pcm = self.take(self.pcm.len());
        while pcm.len() > WINDOW && rms(&pcm[pcm.len() - WINDOW..]) < QUIET_RMS {
            pcm.truncate(pcm.len() - WINDOW);
        }
        if pcm.len() < MIN_TAIL || !pcm.iter().any(|sample| sample.unsigned_abs() >= AUDIBLE) {
            return None;
        }
        pcm.resize(pcm.len().max(MIN_TRANSCRIBE), 0);
        Some(pcm)
    }

    fn take(&mut self, at: usize) -> Vec<i16> {
        let rest = self.pcm.split_off(at);
        self.scanned = 0;
        self.quiet = 0;
        std::mem::replace(&mut self.pcm, rest)
    }
}

fn rms(window: &[i16]) -> f64 {
    if window.is_empty() {
        return 0.0;
    }
    let energy: f64 = window
        .iter()
        .map(|sample| {
            let value = f64::from(*sample);
            value * value
        })
        .sum();
    (energy / window.len() as f64).sqrt()
}

/// A self-contained mono, 16-bit, 16 kHz WAV file with the given samples.
pub(super) fn wav(pcm: &[i16]) -> Vec<u8> {
    let data = u32::try_from(pcm.len() * 2).unwrap_or(0);
    let mut out = Vec::with_capacity(44 + data as usize);
    out.extend_from_slice(b"RIFF");
    out.extend_from_slice(&(36 + data).to_le_bytes());
    out.extend_from_slice(b"WAVEfmt ");
    out.extend_from_slice(&16u32.to_le_bytes());
    out.extend_from_slice(&1u16.to_le_bytes());
    out.extend_from_slice(&1u16.to_le_bytes());
    out.extend_from_slice(&RATE.to_le_bytes());
    out.extend_from_slice(&(RATE * 2).to_le_bytes());
    out.extend_from_slice(&2u16.to_le_bytes());
    out.extend_from_slice(&16u16.to_le_bytes());
    out.extend_from_slice(b"data");
    out.extend_from_slice(&data.to_le_bytes());
    for sample in pcm {
        out.extend_from_slice(&sample.to_le_bytes());
    }
    out
}

/// Drop a silent chunk and pad every other one to the recognizer minimum.
fn ready(mut pcm: Vec<i16>) -> Option<Vec<i16>> {
    if !pcm.iter().any(|sample| sample.unsigned_abs() >= AUDIBLE) {
        return None;
    }
    pcm.resize(pcm.len().max(MIN_TRANSCRIBE), 0);
    Some(pcm)
}

fn chunk_file(pcm: &[i16]) -> io::Result<TempPath> {
    let file = temp_audio("chunk.wav")?;
    fs::write(&file, wav(pcm))?;
    Ok(file)
}

/// Read the samples a recorder appends to its WAV file while it is still writing.
pub(super) struct Tail {
    path: PathBuf,
    data: Option<u64>,
    cursor: u64,
    spare: Option<u8>,
}

impl Tail {
    pub(super) fn new(path: impl Into<PathBuf>) -> Self {
        Self {
            path: path.into(),
            data: None,
            cursor: 0,
            spare: None,
        }
    }

    /// Samples appended since the last call. Empty until the recorder writes its header.
    pub(super) fn poll(&mut self) -> io::Result<Vec<i16>> {
        let mut file = match File::open(&self.path) {
            Ok(file) => file,
            Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(Vec::new()),
            Err(error) => return Err(error),
        };
        let len = file.metadata()?.len();
        if self.data.is_none() {
            let mut head = vec![0; HEADER_SCAN.min(len) as usize];
            file.read_exact(&mut head)?;
            self.data = data_offset(&head);
            if self.data.is_none() {
                return if len < HEADER_SCAN {
                    Ok(Vec::new())
                } else {
                    Err(io::Error::other("the recorder wrote no WAV data chunk"))
                };
            }
        }
        let start = self.cursor.max(self.data.unwrap_or(0));
        if len <= start {
            return Ok(Vec::new());
        }
        file.seek(SeekFrom::Start(start))?;
        let mut bytes = Vec::with_capacity(usize::try_from(len - start).unwrap_or(0) + 1);
        file.take(len - start).read_to_end(&mut bytes)?;
        self.cursor = start + bytes.len() as u64;
        Ok(self.decode(bytes))
    }

    fn decode(&mut self, bytes: Vec<u8>) -> Vec<i16> {
        let mut samples = Vec::with_capacity(bytes.len() / 2 + 1);
        let mut index = 0;
        if let Some(low) = self.spare.take() {
            let Some(&high) = bytes.first() else {
                self.spare = Some(low);
                return samples;
            };
            samples.push(i16::from_le_bytes([low, high]));
            index = 1;
        }
        while index + 1 < bytes.len() {
            samples.push(i16::from_le_bytes([bytes[index], bytes[index + 1]]));
            index += 2;
        }
        if index < bytes.len() {
            self.spare = Some(bytes[index]);
        }
        samples
    }
}

/// Byte offset of the first `data` chunk body in a RIFF/WAVE header.
fn data_offset(head: &[u8]) -> Option<u64> {
    if head.get(..4)? != &b"RIFF"[..] || head.get(8..12)? != &b"WAVE"[..] {
        return None;
    }
    let mut at = 12;
    while at + 8 <= head.len() {
        let id = head.get(at..at + 4)?;
        let size = u32::from_le_bytes(head.get(at + 4..at + 8)?.try_into().ok()?);
        if id == b"data" {
            return Some(at as u64 + 8);
        }
        let advance = usize::try_from(size).ok()?.checked_add(8)?;
        at = at.checked_add(advance + (advance & 1))?;
    }
    None
}

/// Stop signals shared by the reducer, the recorder, and the feeder thread.
#[derive(Clone, Default)]
pub(super) struct Control {
    /// The recorder stopped: read the last bytes and flush the tail.
    pub stop: Arc<AtomicBool>,
    /// The user cancelled: stop chunking without handing the audio to the recognizer.
    pub cancel: Arc<AtomicBool>,
}

pub(super) struct Request {
    pub id: u64,
    pub owner: VoiceOwner,
    pub engine: Option<String>,
    pub path: PathBuf,
}

#[derive(Debug, Default)]
pub(super) struct Outcome {
    /// Every chunk reached the recognizer.
    pub complete: bool,
    /// Chunks the recognizer answered.
    pub jobs: usize,
    pub error: Option<String>,
}

impl Outcome {
    /// Only a single chunk is the whole recording already. Several short chunks lose words
    /// and switch language, so the file is decoded once more in long windows.
    pub(super) fn needs_whole_file(&self) -> bool {
        !self.complete || self.jobs > 1
    }
}

enum Piece {
    Chunk(Vec<i16>),
    WholeRecording,
    Broken,
}

/// The queue holds disjoint samples, not hypotheses. Decode its backlog once,
/// without waiting for more speech or discarding a repeated word.
async fn next_piece(
    rx: &mut tokio::sync::mpsc::Receiver<Piece>,
    control: &Control,
    jobs: usize,
) -> Option<Piece> {
    let first = rx.recv().await?;
    // A lone short chunk carries the padding required by the recognizer.
    if control.stop.load(Ordering::Acquire) && (jobs > 0 || !rx.is_empty()) {
        // The stopped WAV includes this unread tail. Skip obsolete preview jobs.
        return Some(Piece::WholeRecording);
    }
    let Piece::Chunk(mut pcm) = first else {
        return Some(first);
    };
    for _ in 0..rx.len() {
        match rx.try_recv() {
            Ok(Piece::Chunk(next)) => pcm.extend(next),
            Ok(other) => return Some(other),
            Err(_) => break,
        }
    }
    Some(Piece::Chunk(pcm))
}

/// Transcribe the recording chunk by chunk and send each result to the app queue.
pub(super) async fn run(
    request: Request,
    control: Control,
    client: Arc<Client>,
    send: impl Fn(VoiceMsg) + Send + Sync + 'static,
) -> Outcome {
    let (tx, mut rx) = channel(QUEUE);
    let path = request.path.clone();
    let stop = control.stop.clone();
    if let Err(error) = thread::Builder::new()
        .name("vis-voice-chunks".into())
        .spawn(move || feed(&path, &stop, &tx))
    {
        return Outcome {
            complete: false,
            jobs: 0,
            error: Some(error.to_string()),
        };
    }
    let mut outcome = Outcome {
        complete: true,
        jobs: 0,
        error: None,
    };
    let options = VoiceOptions {
        engine: request.engine.as_deref(),
        ..VoiceOptions::default()
    };
    let mut preview = Preview::default();
    while let Some(piece) = next_piece(&mut rx, &control, outcome.jobs).await {
        let Piece::Chunk(pcm) = piece else {
            outcome.complete = false;
            if matches!(piece, Piece::Broken) {
                outcome.error = Some("The recorder wrote no readable WAV audio".into());
            }
            break;
        };
        if !outcome.complete || control.cancel.load(Ordering::Acquire) {
            continue;
        }
        let file = match chunk_file(preview.extend(&pcm)) {
            Ok(file) => file,
            Err(error) => {
                outcome.complete = false;
                outcome.error = Some(error.to_string());
                continue;
            }
        };
        match client
            .transcribe_audio(&request.owner.session_id, &file, options, |_| {})
            .await
        {
            Ok(text) => {
                outcome.jobs += 1;
                if let Some(text) = preview.revise(&text) {
                    send(VoiceMsg::Partial {
                        id: request.id,
                        text,
                    });
                }
            }
            Err(error) => {
                tracing::warn!(target: "vis_tui::voice", %error, "voice-chunk-asr-failed");
                outcome.complete = false;
                outcome.error = Some(error.to_string());
            }
        }
    }
    outcome
}

/// Re-decode a bounded phrase, keeping earlier words when the audio window rolls.
#[derive(Default)]
struct Preview {
    pcm: Vec<i16>,
    text: String,
    confirmed: usize,
}

impl Preview {
    fn extend(&mut self, pcm: &[i16]) -> &[i16] {
        if self.pcm.len() + pcm.len() > 20 * RATE as usize {
            self.pcm.clear();
            self.confirmed = self.text.len();
        }
        self.pcm.extend_from_slice(pcm);
        &self.pcm
    }

    fn revise(&mut self, words: &str) -> Option<String> {
        let words = words.trim();
        if words.is_empty() {
            return None;
        }
        self.text.truncate(self.confirmed);
        if !self.text.is_empty() {
            self.text.push(' ');
        }
        self.text.push_str(words);
        Some(self.text.clone())
    }
}

/// Read the growing recording and hand chunks to the transcription loop until it stops.
fn feed(path: &Path, stop: &AtomicBool, tx: &Sender<Piece>) {
    let mut tail = Tail::new(path);
    let mut chunker = Chunker::new();
    let deadline = Instant::now() + MAX_CAPTURE;
    let push = |chunker: &mut Chunker, pcm: &[i16]| {
        chunker
            .push(pcm)
            .and_then(ready)
            .is_none_or(|chunk| tx.blocking_send(Piece::Chunk(chunk)).is_ok())
    };
    while !stop.load(Ordering::Acquire) {
        match tail.poll() {
            Ok(pcm) => {
                if !push(&mut chunker, &pcm) {
                    return;
                }
            }
            Err(error) => {
                tracing::warn!(target: "vis_tui::voice", %error, "voice-dictation-stream-failed");
                let _ = tx.blocking_send(Piece::Broken);
                return;
            }
        }
        if tx.is_closed() || Instant::now() > deadline {
            return;
        }
        thread::sleep(POLL);
    }
    // The recorder has stopped: take the last bytes, then whatever speech is left over.
    if let Ok(pcm) = tail.poll()
        && let Some(chunk) = chunker.push(&pcm).and_then(ready)
    {
        let _ = tx.blocking_send(Piece::Chunk(chunk));
    }
    if let Some(chunk) = chunker.flush().and_then(ready) {
        let _ = tx.blocking_send(Piece::Chunk(chunk));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write as _;

    #[tokio::test]
    async fn a_slow_recognizer_gets_one_update_with_all_queued_samples() {
        let (tx, mut rx) = channel(QUEUE);
        for chunk in [vec![1, 2], vec![1, 2], vec![3]] {
            tx.try_send(Piece::Chunk(chunk)).unwrap();
        }
        drop(tx);
        let control = Control::default();
        let Some(Piece::Chunk(samples)) = next_piece(&mut rx, &control, 1).await else {
            panic!("missing audio");
        };
        assert_eq!(samples, [1, 2, 1, 2, 3]);
        assert!(next_piece(&mut rx, &control, 2).await.is_none());
    }

    #[tokio::test]
    async fn stop_prefers_the_whole_file_to_pending_previews() {
        let (tx, mut rx) = channel(QUEUE);
        tx.try_send(Piece::Chunk(vec![1])).unwrap();
        let control = Control::default();
        control.stop.store(true, Ordering::Release);
        assert!(matches!(
            next_piece(&mut rx, &control, 1).await,
            Some(Piece::WholeRecording)
        ));
    }

    #[tokio::test]
    async fn stop_keeps_the_padding_of_a_single_short_word() {
        let (tx, mut rx) = channel(QUEUE);
        tx.try_send(Piece::Chunk(ready(speech(MIN_TAIL)).unwrap()))
            .unwrap();
        let control = Control::default();
        control.stop.store(true, Ordering::Release);
        assert!(matches!(next_piece(&mut rx, &control, 0).await,
            Some(Piece::Chunk(pcm)) if pcm.len() == MIN_TRANSCRIBE));
    }

    #[test]
    fn live_corrections_replace_only_the_current_phrase() {
        let mut preview = Preview::default();
        preview.extend(&speech(19 * RATE as usize));
        preview.revise("Добра");
        assert_eq!(preview.extend(&[1]).len(), 19 * RATE as usize + 1);
        assert_eq!(preview.revise("Dobrze").as_deref(), Some("Dobrze"));
        let next = speech(RATE as usize);
        assert_eq!(preview.extend(&next), next);
        preview.revise("potem");
        assert_eq!(preview.revise("później").as_deref(), Some("Dobrze później"));
    }

    fn speech(samples: usize) -> Vec<i16> {
        (0..samples)
            .map(|index| if index % 2 == 0 { 2_000 } else { -2_000 })
            .collect()
    }

    fn silence(samples: usize) -> Vec<i16> {
        vec![0; samples]
    }

    fn growing(path: &Path) -> fs::File {
        fs::OpenOptions::new().append(true).open(path).unwrap()
    }

    #[test]
    fn a_single_complete_chunk_is_the_whole_recording_already() {
        let outcome = Outcome {
            complete: true,
            jobs: 1,
            error: None,
        };
        assert!(!outcome.needs_whole_file());
        let silent = Outcome {
            complete: true,
            jobs: 0,
            error: None,
        };
        assert!(!silent.needs_whole_file());
    }

    #[test]
    fn several_chunks_or_a_failed_one_need_the_whole_file() {
        for outcome in [
            Outcome {
                complete: true,
                jobs: 2,
                error: None,
            },
            Outcome {
                complete: false,
                jobs: 1,
                error: Some("gateway HTTP 502".into()),
            },
        ] {
            assert!(outcome.needs_whole_file(), "{outcome:?}");
        }
    }

    #[test]
    fn a_quiet_pause_closes_a_chunk_where_speech_ends() {
        let mut chunker = Chunker::new();
        assert!(chunker.push(&speech(MIN_CHUNK)).is_none());
        let chunk = chunker.push(&silence(QUIET_CUT)).expect("chunk");
        assert_eq!(chunk.len(), MIN_CHUNK);
        // The pause becomes the lead-in of the next chunk instead of its own chunk.
        assert!(chunker.flush().is_none());
    }

    #[test]
    fn dictation_boundary_keeps_speech_after_a_pause_in_the_same_read() {
        let mut chunker = Chunker::new();
        let first = speech(MIN_CHUNK);
        let next = speech(WINDOW * 4);
        let packet = [first.clone(), silence(QUIET_CUT), next.clone()].concat();
        let cut = chunker.push(&packet).unwrap();
        assert_eq!(cut.len(), first.len());
        assert_eq!(cut, first);
        let tail = chunker.flush().unwrap();
        assert_eq!(&tail[QUIET_CUT..QUIET_CUT + next.len()], &next);
    }

    #[test]
    fn continuous_speech_is_cut_at_the_ceiling() {
        let mut chunker = Chunker::new();
        let chunk = chunker
            .push(&speech(MAX_CHUNK + WINDOW))
            .expect("bounded chunk");
        assert_eq!(chunk.len(), MAX_CHUNK);
    }

    #[test]
    fn a_short_tail_is_padded_to_the_recognizer_minimum() {
        let mut chunker = Chunker::new();
        chunker.push(&speech(MIN_TAIL));
        let tail = chunker.flush().expect("tail");
        assert_eq!(tail.len(), MIN_TRANSCRIBE);
        assert_eq!(tail[0], speech(1)[0]);
    }

    #[test]
    fn a_silent_tail_is_not_sent() {
        let mut chunker = Chunker::new();
        chunker.push(&silence(MIN_TRANSCRIBE * 2));
        assert!(chunker.flush().is_none());
    }

    #[test]
    fn a_chunk_is_a_mono_sixteen_bit_sixteen_kilohertz_wav() {
        let bytes = wav(&[1, -2]);
        assert_eq!(bytes.len(), 48);
        assert_eq!(&bytes[..4], b"RIFF");
        assert_eq!(&bytes[8..16], b"WAVEfmt ");
        assert_eq!(u32::from_le_bytes(bytes[16..20].try_into().unwrap()), 16);
        assert_eq!(u16::from_le_bytes(bytes[20..22].try_into().unwrap()), 1);
        assert_eq!(u16::from_le_bytes(bytes[22..24].try_into().unwrap()), 1);
        assert_eq!(u32::from_le_bytes(bytes[24..28].try_into().unwrap()), RATE);
        assert_eq!(
            u32::from_le_bytes(bytes[28..32].try_into().unwrap()),
            RATE * 2
        );
        assert_eq!(u16::from_le_bytes(bytes[32..34].try_into().unwrap()), 2);
        assert_eq!(u16::from_le_bytes(bytes[34..36].try_into().unwrap()), 16);
        assert_eq!(&bytes[36..40], b"data");
        assert_eq!(u32::from_le_bytes(bytes[40..44].try_into().unwrap()), 4);
        assert_eq!(i16::from_le_bytes(bytes[44..46].try_into().unwrap()), 1);
        assert_eq!(i16::from_le_bytes(bytes[46..48].try_into().unwrap()), -2);
    }

    #[test]
    fn the_tail_reads_only_samples_appended_since_the_last_poll() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("live.wav");
        fs::write(&path, wav(&[1, 2, 3])).unwrap();
        let mut tail = Tail::new(&path);
        assert_eq!(tail.poll().unwrap(), vec![1, 2, 3]);
        assert!(tail.poll().unwrap().is_empty());
        growing(&path).write_all(&wav(&[4, 5])[44..]).unwrap();
        assert_eq!(tail.poll().unwrap(), vec![4, 5]);
    }

    #[test]
    fn the_tail_finds_the_data_chunk_after_an_extra_header_chunk() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("list.wav");
        let mut bytes = Vec::new();
        bytes.extend_from_slice(b"RIFF");
        bytes.extend_from_slice(&0u32.to_le_bytes());
        bytes.extend_from_slice(b"WAVE");
        bytes.extend_from_slice(b"LIST");
        bytes.extend_from_slice(&4u32.to_le_bytes());
        bytes.extend_from_slice(b"INFO");
        bytes.extend_from_slice(b"data");
        bytes.extend_from_slice(&0u32.to_le_bytes());
        bytes.extend_from_slice(&7i16.to_le_bytes());
        fs::write(&path, &bytes).unwrap();
        assert_eq!(Tail::new(&path).poll().unwrap(), vec![7]);
    }

    #[test]
    fn a_partial_sample_waits_for_its_second_byte() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("split.wav");
        let file = wav(&[0x1234]);
        fs::write(&path, &file[..45]).unwrap();
        let mut tail = Tail::new(&path);
        assert!(tail.poll().unwrap().is_empty());
        growing(&path).write_all(&file[45..]).unwrap();
        assert_eq!(tail.poll().unwrap(), vec![0x1234]);
    }

    #[test]
    fn a_file_without_a_wav_header_stops_the_stream() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("noise.bin");
        fs::write(&path, vec![0u8; HEADER_SCAN as usize]).unwrap();
        assert!(Tail::new(&path).poll().is_err());
    }
}
