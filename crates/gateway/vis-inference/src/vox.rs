//! Optional local Vox runner. The operator supplies its absolute path.
//! One line on stdin produces 48 kHz mono little-endian f32 on stdout.
use std::{
    io::{Read, Write},
    path::PathBuf,
    process::{Command, Stdio},
    sync::mpsc::{self, RecvTimeoutError},
    time::{Duration, Instant},
};

pub(crate) const ENGINE: &str = "vox-local";
pub(crate) const RATE: u32 = 48_000;
pub(crate) const VOICE: &str = "poziomka";

pub(crate) fn executable() -> Option<PathBuf> {
    let path = PathBuf::from(std::env::var_os("VIS_VOX_EXECUTABLE")?);
    let dir = path.parent()?;
    (path.is_absolute()
        && path.is_file()
        && ["VOX2.tstt", "VOX2.header", "voice.f", "bpe.bin"]
            .iter()
            .all(|file| dir.join(file).is_file()))
    .then_some(path)
}

pub(crate) fn selected() -> bool {
    std::env::var("VIS_SPEECH_SYNTHESIS_ENGINE").as_deref() == Ok(ENGINE) && executable().is_some()
}

pub(crate) fn validate(voice: Option<&str>) -> Result<(), String> {
    if voice.is_some_and(|id| id != VOICE) {
        return Err("Unknown Vox voice".into());
    }
    Ok(())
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

pub(crate) fn speak(
    text: &str,
    seed: u32,
    cancelled: &dyn Fn() -> bool,
    sink: &mut dyn FnMut(&[f32]) -> bool,
) -> Result<(), String> {
    if text.len() > 8192 || text.trim().is_empty() {
        return Err("Invalid Vox sentence length".into());
    }
    let path = executable().ok_or("Vox is not installed")?;
    let mut child = Command::new(&path)
        .current_dir(path.parent().ok_or("Invalid Vox path")?)
        .arg(seed.to_string())
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .map_err(|e| format!("Cannot start Vox: {e}"))?;
    let result = (|| {
        let mut input = child.stdin.take().ok_or("Vox input unavailable")?;
        let mut output = child.stdout.take().ok_or("Vox output unavailable")?;
        let line = text.replace(['\n', '\r'], " ");
        let (tx, rx) = mpsc::sync_channel(2);
        let _reader = std::thread::Builder::new()
            .name("vox-pcm".into())
            .spawn(move || {
                if writeln!(input, "{line}").is_err() {
                    return;
                }
                drop(input);
                loop {
                    let mut buf = vec![0; 3840];
                    let mut filled = 0;
                    while filled < buf.len() {
                        match output.read(&mut buf[filled..]) {
                            Ok(0) => break,
                            Ok(n) => filled += n,
                            Err(_) => return,
                        }
                    }
                    buf.truncate(filled);
                    if tx.send(buf).is_err() || filled == 0 {
                        return;
                    }
                }
            })
            .map_err(|e| e.to_string())?;
        let start = Instant::now();
        let mut samples = 0;
        loop {
            if cancelled() {
                return Ok(());
            }
            if start.elapsed() > Duration::from_secs(300) {
                return Err("Vox synthesis timed out".into());
            }
            let buf = match rx.recv_timeout(Duration::from_millis(50)) {
                Ok(b) => b,
                Err(RecvTimeoutError::Timeout) => continue,
                Err(RecvTimeoutError::Disconnected) => return Err("Vox audio interrupted".into()),
            };
            if buf.is_empty() {
                while start.elapsed() < Duration::from_secs(300) {
                    if cancelled() {
                        return Ok(());
                    }
                    if let Some(status) = child.try_wait().map_err(|e| e.to_string())? {
                        return if status.success() && samples > 0 {
                            Ok(())
                        } else {
                            Err("Vox synthesis failed".into())
                        };
                    }
                    std::thread::sleep(Duration::from_millis(10));
                }
                return Err("Vox did not exit".into());
            }
            let pcm = frame(&buf)?;
            samples += pcm.len();
            if samples > RATE as usize * 60 {
                return Err("Vox audio exceeds one minute".into());
            }
            if !sink(&pcm) {
                return Ok(());
            }
        }
    })();
    let _ = child.kill();
    let _ = child.wait();
    result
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
}
