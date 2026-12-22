//! One resident Vox process per inference worker.
//! Requests carry an ID, seed, UTF-8 byte length and voice flags. Replies carry the ID
//! and a sample count, then 48 kHz mono f32. Zero ends a reply. All words are LE.
use std::{
    io::{Read, Write},
    path::PathBuf,
    process::{Command, Stdio},
    sync::mpsc::{self, RecvTimeoutError},
    time::{Duration, Instant},
};

pub(crate) const ENGINE: &str = "vox-local";
pub(crate) const RATE: u32 = 48_000;
pub(crate) const BARITONE: &str = "baritone";

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Voice {
    Baritone,
}

// VoxCPM2 reads a leading parenthesis as a style cue. Keep explicit cues intact.
fn delivery(text: &str, language: Option<&str>) -> String {
    let english = language.is_some_and(|tag| {
        tag.split('-')
            .next()
            .is_some_and(|s| s.eq_ignore_ascii_case("en"))
    });
    if !english || text.trim_start().starts_with('(') {
        return text.to_owned();
    }
    let mut spoken = String::with_capacity(text.len());
    for part in text.split_inclusive(char::is_whitespace) {
        let name = part
            .trim_end()
            .trim_matches(['"', '“', '”', '.', ',', '!', '?', ':', ';']);
        let sound = match name {
            "Edinburgh" => "Edinburra",
            "Worcester" => "Wuster",
            "Siobhan" => "Shivawn",
            "Saoirse" => "Sursha",
            _ => {
                spoken.push_str(part);
                continue;
            }
        };
        spoken.push_str(&part.replacen(name, sound, 1));
    }
    // A byte-level BPE cannot produce more tokens than input bytes.
    if spoken.len() <= 512 {
        spoken
    } else {
        text.to_owned()
    }
}

impl Voice {
    fn flags(self, language: Option<&str>) -> u32 {
        let polish = language.is_none_or(|tag| {
            tag.split('-')
                .next()
                .is_some_and(|s| s.eq_ignore_ascii_case("pl"))
        });
        u32::from(polish) | 2
    }
}

pub(crate) fn executable() -> Option<PathBuf> {
    let path = match std::env::var_os("VIS_VOX_EXECUTABLE") {
        Some(path) => PathBuf::from(path),
        None => std::env::current_exe().ok()?.with_file_name("vox-stream"),
    };
    let dir = path.parent()?;
    (path.is_absolute()
        && path.is_file()
        && [
            "VOX2.tstt",
            "VOX2.header",
            "baritone.f",
            "baritone.pl.txt",
            "bpe.bin",
        ]
        .iter()
        .all(|file| dir.join(file).is_file()))
    .then_some(path)
}

pub(crate) fn selected() -> bool {
    std::env::var("VIS_SPEECH_SYNTHESIS_ENGINE").as_deref() == Ok(ENGINE) && executable().is_some()
}

pub(crate) fn validate(voice: Option<&str>) -> Result<Voice, String> {
    match voice {
        None | Some(BARITONE) => Ok(Voice::Baritone),
        Some(_) => Err("Unknown Vox voice".into()),
    }
}

fn frame(bytes: &[u8]) -> Result<Vec<f32>, String> {
    if !bytes.len().is_multiple_of(4) {
        return Err("Truncated Vox audio".into());
    }
    bytes
        .as_chunks::<4>()
        .0
        .iter()
        .map(|p| {
            let v = f32::from_le_bytes(*p);
            if v.is_finite() {
                Ok(v.clamp(-1., 1.))
            } else {
                Err("Invalid Vox sample".into())
            }
        })
        .collect()
}

#[derive(Debug, Default)]
pub(crate) struct Engine(std::sync::Mutex<Option<Runner>>);

#[derive(Debug)]
struct Runner {
    child: std::process::Child,
    path: PathBuf,
    requests: mpsc::SyncSender<Vec<u8>>,
    output: mpsc::Receiver<Vec<u8>>,
    id: u32,
    used: Instant,
}
impl Drop for Runner {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

fn read_chunk(reader: &mut impl Read, id: u32) -> std::io::Result<Vec<u8>> {
    let mut word = [0; 4];
    reader.read_exact(&mut word)?;
    if u32::from_le_bytes(word) != id {
        return Err(std::io::ErrorKind::InvalidData.into());
    }
    reader.read_exact(&mut word)?;
    let count = u32::from_le_bytes(word) as usize;
    if count > 8192 {
        return Err(std::io::ErrorKind::InvalidData.into());
    }
    let mut buf = vec![0; count * 4];
    reader.read_exact(&mut buf)?;
    Ok(buf)
}

impl Runner {
    fn start(path: PathBuf) -> Result<Self, String> {
        let child = Command::new(&path)
            .arg("--stream")
            .current_dir(path.parent().ok_or("Invalid Vox path")?)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .map_err(|e| format!("Cannot start Vox: {e}"))?;
        let (requests, rx) = mpsc::sync_channel::<Vec<u8>>(1);
        let (tx, output) = mpsc::sync_channel(2);
        let mut runner = Self {
            child,
            path,
            requests,
            output,
            id: 0,
            used: Instant::now(),
        };
        let mut stdin = runner.child.stdin.take().ok_or("Vox input unavailable")?;
        let mut stdout = runner.child.stdout.take().ok_or("Vox output unavailable")?;
        std::thread::Builder::new()
            .name("vox-pcm".into())
            .spawn(move || {
                if stdin.write_all(b"VOXS").is_err() {
                    return;
                }
                for request in rx {
                    let Ok(bytes) = request[..4].try_into() else {
                        return;
                    };
                    let id = u32::from_le_bytes(bytes);
                    if stdin.write_all(&request).is_err() {
                        return;
                    }
                    loop {
                        let Ok(chunk) = read_chunk(&mut stdout, id) else {
                            return;
                        };
                        let end = chunk.is_empty();
                        if tx.send(chunk).is_err() {
                            return;
                        }
                        if end {
                            break;
                        }
                    }
                }
            })
            .map_err(|e| e.to_string())?;
        Ok(runner)
    }
}

impl Engine {
    pub(crate) fn sweep(&self, now: Instant, idle: &crate::resident::ModelIdle, pressure: bool) {
        if let Ok(mut slot) = self.0.try_lock()
            && slot.as_ref().is_some_and(|r| {
                crate::resident::expired(now, r.used, idle.for_model(ENGINE), pressure)
            })
        {
            *slot = None;
        }
    }

    pub(crate) fn loaded_bytes(&self) -> Option<u64> {
        let slot = self.0.try_lock().ok()?;
        let dir = slot.as_ref()?.path.parent()?;
        Some(
            ["VOX2.tstt", "bpe.bin", "baritone.f", "baritone.pl.txt"]
                .iter()
                .filter_map(|f| dir.join(f).metadata().ok())
                .map(|m| m.len())
                .sum(),
        )
    }

    pub(crate) fn speak(
        &self,
        text: &str,
        seed: u32,
        voice: Voice,
        language: Option<&str>,
        cancelled: &dyn Fn() -> bool,
        sink: &mut dyn FnMut(&[f32]) -> bool,
    ) -> Result<(), String> {
        if text.len() > 8192 || text.trim().is_empty() {
            return Err("Invalid Vox sentence length".into());
        }
        let path = executable().ok_or("Vox is not installed")?;
        let start = Instant::now();
        let mut slot = loop {
            if cancelled() {
                return Ok(());
            }
            if start.elapsed() > Duration::from_secs(300) {
                return Err("Vox queue timed out".into());
            }
            match self.0.try_lock() {
                Ok(slot) => break slot,
                Err(std::sync::TryLockError::WouldBlock) => {
                    std::thread::sleep(Duration::from_millis(10))
                }
                Err(_) => return Err("Vox worker failed".into()),
            }
        };
        // Return a child to the pool only after consuming the matching end marker.
        let mut runner = if let Some(mut r) = slot.take()
            && r.path == path
            && matches!(r.child.try_wait(), Ok(None))
        {
            r
        } else {
            Runner::start(path)?
        };
        runner.id = runner.id.wrapping_add(1);
        let text = delivery(text, language).replace(['\n', '\r'], " ");
        let mut request = Vec::with_capacity(text.len() + 16);
        for word in [runner.id, seed, text.len() as u32, voice.flags(language)] {
            request.extend_from_slice(&word.to_le_bytes());
        }
        request.extend_from_slice(text.as_bytes());
        runner
            .requests
            .try_send(request)
            .map_err(|_| "Vox input interrupted")?;
        let mut samples = 0;
        loop {
            if cancelled() {
                return Ok(());
            }
            if start.elapsed() > Duration::from_secs(300) {
                return Err("Vox synthesis timed out".into());
            }
            let buf = match runner.output.recv_timeout(Duration::from_millis(50)) {
                Ok(b) => b,
                Err(RecvTimeoutError::Timeout) => continue,
                Err(RecvTimeoutError::Disconnected) => return Err("Vox audio interrupted".into()),
            };
            if buf.is_empty() {
                if samples == 0 {
                    return Err("Vox returned no audio".into());
                }
                runner.used = Instant::now();
                *slot = Some(runner);
                return Ok(());
            }
            let pcm = frame(&buf)?;
            samples += pcm.len();
            if samples > RATE as usize * 60 {
                return Err("Vox audio exceeds one minute".into());
            }
            for part in pcm.chunks(960) {
                if cancelled() || !sink(part) {
                    return Ok(());
                }
            }
        }
    }
}
#[cfg(test)]
mod tests {
    #[test]
    fn vox_pcm_rejects_partial_and_nonfinite_samples() {
        assert!(super::frame(&[0, 0]).is_err());
        assert!(super::frame(&f32::NAN.to_le_bytes()).is_err());
        assert_eq!(super::frame(&0.25f32.to_le_bytes()).unwrap(), [0.25]);
        assert!(super::validate(Some("unavailable")).is_err());
    }
    #[test]
    fn english_delivery_preserves_identifiers_and_other_languages() {
        let line = "Edinburgh, Worcester, Siobhan, Saoirse, Worcestershire and /Worcester.";
        assert_eq!(
            super::delivery(line, Some("EN-us")),
            "Edinburra, Wuster, Shivawn, Sursha, Worcestershire and /Worcester."
        );
        for lang in [None, Some("pl"), Some("fr"), Some("eng")] {
            assert_eq!(super::delivery(line, lang), line);
        }
        let custom = "(quietly)Hello, Siobhan.";
        assert_eq!(super::delivery(custom, Some("en")), custom);
        let long = "Siobhan ".repeat(80);
        assert_eq!(super::delivery(&long, Some("en")), long);
    }

    #[test]
    fn only_baritone_is_available() {
        assert_eq!(super::validate(None).unwrap().flags(None), 3);
        assert!(super::validate(Some("gosia")).is_err());
        assert!(super::validate(Some("darkman")).is_err());
        let baritone = super::validate(Some("baritone")).unwrap();
        assert_eq!(baritone.flags(Some("pl-PL")), 3);
        assert_eq!(baritone.flags(Some("en")), 2);
    }

    #[test]
    fn vox_frames_keep_requests_separate() {
        let data = [11_u32, 1, 0.125_f32.to_bits(), 11, 0, 12, 0]
            .into_iter()
            .flat_map(u32::to_le_bytes)
            .collect::<Vec<_>>();
        let mut reader = data.as_slice();
        assert_eq!(
            super::read_chunk(&mut reader, 11).unwrap(),
            0.125_f32.to_le_bytes()
        );
        assert!(super::read_chunk(&mut reader, 11).unwrap().is_empty());
        assert!(super::read_chunk(&mut reader, 12).unwrap().is_empty());
        assert!(reader.is_empty());
    }

    #[test]
    fn vox_rejects_bad_frames_before_delivery() {
        for (id, len) in [(9_u32, 0_u32), (7, 8193), (7, 1)] {
            let frame = [id.to_le_bytes(), len.to_le_bytes()].concat();
            assert!(super::read_chunk(&mut frame.as_slice(), 7).is_err());
        }
    }

    #[test]
    fn offline_vox_worker_lifecycle() {
        if std::env::var("VIS_INFERENCE_TEST_VOX").as_deref() != Ok("1") {
            return;
        }
        let engine = super::Engine::default();
        let pid = || engine.0.lock().unwrap().as_ref().map(|r| r.child.id());
        let say = |text: &str, voice, language: &str| {
            let mut pcm = Vec::new();
            engine
                .speak(
                    text,
                    u32::MAX,
                    voice,
                    Some(language),
                    &|| false,
                    &mut |buf| {
                        pcm.extend_from_slice(buf);
                        true
                    },
                )
                .unwrap();
            assert!(!pcm.is_empty());
            pcm
        };
        use super::Voice::Baritone;
        assert_eq!(
            say("I spoke with Siobhan after lunch.", Baritone, "en-GB"),
            say("I spoke with Shivawn after lunch.", Baritone, "en"),
        );
        let text = "Zaraz do ciebie wrócę.";
        let first = say(text, Baritone, "pl");
        let id = pid().unwrap();
        for (sentence, language) in [(text, "pl"), ("I will be right back.", "en")] {
            let a = say(sentence, Baritone, language);
            assert_eq!(say(sentence, Baritone, language), a);
            assert_eq!(pid(), Some(id));
        }
        engine
            .speak(
                "Interrupt this sentence.",
                1,
                super::Voice::Baritone,
                None,
                &|| false,
                &mut |_| false,
            )
            .unwrap();
        assert_eq!(pid(), None);
        assert_eq!(say(text, Baritone, "pl"), first);
        engine.sweep(
            std::time::Instant::now() + std::time::Duration::from_secs(7200),
            &crate::resident::ModelIdle::default(),
            false,
        );
        assert_eq!(pid(), None);
    }
}
