//! Capture mono, 16-bit, 16 kHz WAV files with CPAL or a host recorder.

use cpal::{
    Device, FromSample, Sample, SampleFormat, SizedSample, Stream, StreamConfig,
    traits::{DeviceTrait, HostTrait, StreamTrait},
};
use std::{
    env, fs,
    io::{self, BufWriter, Read, Seek, Write},
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    sync::{Arc, Mutex, mpsc},
    thread,
    time::{Duration, Instant},
};
use tempfile::{NamedTempFile, TempPath};

pub(super) const RATE: u32 = 16000;
const STARTUP: Duration = Duration::from_millis(150);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Reason {
    MissingExecutable,
    PermissionDenied,
    CaptureFailed,
}

#[derive(Debug)]
pub struct Attempt {
    pub backend: &'static str,
    pub reason: Reason,
    pub error: String,
}

#[derive(Debug, thiserror::Error)]
#[error("No microphone capture backend could start. {remediation}")]
pub struct CaptureError {
    pub native_error: String,
    pub attempts: Vec<Attempt>,
    pub reason: Reason,
    pub remediation: &'static str,
}

#[derive(Clone, Copy)]
pub(super) struct Program {
    pub name: &'static str,
    pub command: &'static str,
    args: &'static [&'static str],
}

pub(super) fn programs(os: &str) -> &'static [Program] {
    match os {
        "macos" => &[
            Program {
                name: "sox",
                command: "sox",
                args: &[
                    "-q",
                    "-d",
                    "-r",
                    "16000",
                    "-c",
                    "1",
                    "-b",
                    "16",
                    "-e",
                    "signed-integer",
                ],
            },
            Program {
                name: "ffmpeg",
                command: "ffmpeg",
                args: &[
                    "-nostdin",
                    "-f",
                    "avfoundation",
                    "-i",
                    ":default",
                    "-ar",
                    "16000",
                    "-ac",
                    "1",
                    "-c:a",
                    "pcm_s16le",
                    "-f",
                    "wav",
                ],
            },
        ],
        "linux" => &[
            Program {
                name: "pipewire",
                command: "pw-record",
                args: &["--format=s16", "--rate=16000", "--channels=1"],
            },
            Program {
                name: "pulse",
                command: "parec",
                args: &[
                    "--file-format=wav",
                    "--format=s16le",
                    "--rate=16000",
                    "--channels=1",
                ],
            },
        ],
        _ => &[],
    }
}

fn command_paths(os: &str) -> Vec<PathBuf> {
    let mut paths: Vec<_> = env::split_paths(&env::var_os("PATH").unwrap_or_default())
        .filter(|p| !p.as_os_str().is_empty())
        .collect();
    if os == "macos" {
        paths.extend(["/opt/homebrew/bin".into(), "/usr/local/bin".into()]);
    }
    paths
}

fn executable_in(command: &str, paths: &[PathBuf]) -> Option<PathBuf> {
    paths
        .iter()
        .map(|path| path.join(command))
        .find(|path| executable(path))
        .and_then(|path| std::path::absolute(path).ok())
}

pub(super) fn executable_path(command: &str) -> Option<PathBuf> {
    executable_in(command, &command_paths(env::consts::OS))
}

fn executable(path: &Path) -> bool {
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        path.metadata()
            .is_ok_and(|m| m.is_file() && m.permissions().mode() & 0o111 != 0)
    }
    #[cfg(not(unix))]
    path.is_file()
}

fn classify(error: &str) -> Reason {
    let lower = error.to_ascii_lowercase();
    if [
        "permission denied",
        "not permitted",
        "not authorized",
        "access denied",
        "microphone denied",
    ]
    .iter()
    .any(|needle| lower.contains(needle))
    {
        Reason::PermissionDenied
    } else {
        Reason::CaptureFailed
    }
}

fn fallback<T>(
    os: &str,
    native: impl FnOnce() -> anyhow::Result<T>,
    mut external: impl FnMut(Program) -> Result<T, Attempt>,
) -> Result<T, CaptureError> {
    let native_error = match native() {
        Ok(value) => return Ok(value),
        Err(error) => error.to_string(),
    };
    let mut attempts = Vec::new();
    for &program in programs(os) {
        match external(program) {
            Ok(value) => return Ok(value),
            Err(failure) => attempts.push(failure),
        }
    }
    let reason = if !attempts.is_empty()
        && attempts
            .iter()
            .all(|a| a.reason == Reason::MissingExecutable)
    {
        Reason::MissingExecutable
    } else if classify(&native_error) == Reason::PermissionDenied
        || attempts
            .iter()
            .any(|a| a.reason == Reason::PermissionDenied)
    {
        Reason::PermissionDenied
    } else {
        Reason::CaptureFailed
    };
    let remediation = match (os, reason) {
        ("macos", Reason::MissingExecutable) => {
            "SoX/FFmpeg were not found in PATH or the standard Homebrew locations. Install a recorder with `brew install sox` or `brew install ffmpeg`, then retry."
        }
        ("macos", Reason::PermissionDenied) => {
            "A capture backend reported a permission error. Allow microphone access for your terminal or Vis in System Settings > Privacy & Security > Microphone, then retry."
        }
        ("macos", _) => {
            "A capture backend is installed but could not record. Check the microphone in System Settings > Sound > Input. If access was blocked, allow it in System Settings > Privacy & Security > Microphone. Run `vis-agent tui --check-audio` for backend paths."
        }
        ("linux", Reason::MissingExecutable) => {
            "Install PipeWire tools (`pw-record`) or PulseAudio tools (`parec`), then retry."
        }
        ("linux", _) => {
            "Check microphone access and verify that the PipeWire/Pulse audio server is reachable."
        }
        _ => "Check the default microphone and allow microphone access, then retry.",
    };
    Err(CaptureError {
        native_error,
        attempts,
        reason,
        remediation,
    })
}

pub struct Recorder {
    backend: Backend,
    path: TempPath,
}

enum Backend {
    Native(Native),
    External(External),
}

impl Recorder {
    pub fn start() -> anyhow::Result<Self> {
        let file = tempfile::Builder::new()
            .prefix("vis-speech-asr-")
            .suffix(".wav")
            .tempfile()?;
        let path = file.into_temp_path();
        let backend = fallback(
            env::consts::OS,
            || Native::start(&path).map(Backend::Native),
            |program| {
                let Some(executable) = executable_path(program.command) else {
                    return Err(Attempt {
                        backend: program.name,
                        reason: Reason::MissingExecutable,
                        error: format!("Capture program not found: {}", program.command),
                    });
                };
                External::start(program, &executable, &path)
                    .map(Backend::External)
                    .map_err(|error| {
                        let error = error.to_string();
                        Attempt {
                            backend: program.name,
                            reason: classify(&error),
                            error,
                        }
                    })
            },
        )?;
        Ok(Self { backend, path })
    }

    /// The file the backend writes. Read it while recording to stream chunks.
    pub fn path(&self) -> &Path {
        &self.path
    }

    pub fn stop(self) -> anyhow::Result<TempPath> {
        match self.backend {
            Backend::Native(native) => native.finish()?,
            Backend::External(external) => external.finish(&self.path)?,
        }
        Ok(self.path)
    }
}

struct External {
    child: Child,
    stderr: NamedTempFile,
}

impl External {
    fn start(program: Program, executable: &Path, path: &Path) -> anyhow::Result<Self> {
        match fs::remove_file(path) {
            Ok(()) => {}
            Err(error) if error.kind() == io::ErrorKind::NotFound => {}
            Err(error) => return Err(error.into()),
        }
        let stderr = tempfile::Builder::new()
            .prefix("vis-speech-recorder-")
            .suffix(".log")
            .tempfile()?;
        let child = Command::new(executable)
            .args(program.args)
            .arg(path)
            .stdin(Stdio::piped())
            .stdout(Stdio::null())
            .stderr(stderr.reopen()?)
            .spawn()?;
        let mut result = Self { child, stderr };
        thread::sleep(STARTUP);
        if result.child.try_wait()?.is_some() {
            anyhow::bail!(
                result.error_text().unwrap_or_else(|| format!(
                    "{} exited before recording started",
                    program.command
                ))
            );
        }
        Ok(result)
    }

    fn error_text(&self) -> Option<String> {
        let mut bytes = Vec::new();
        self.stderr
            .reopen()
            .ok()?
            .take(2048)
            .read_to_end(&mut bytes)
            .ok()?;
        let text: String = String::from_utf8_lossy(&bytes)
            .trim()
            .chars()
            .take(500)
            .collect();
        (!text.is_empty()).then_some(text)
    }

    fn finish(mut self, path: &Path) -> anyhow::Result<()> {
        if self.child.try_wait()?.is_none() {
            // Signal the recorder so it can write its final WAV header, then reap it.
            self.child.stdin.take();
            #[cfg(unix)]
            if let Some(pid) = rustix::process::Pid::from_raw(i32::try_from(self.child.id())?) {
                let _ = rustix::process::kill_process(pid, rustix::process::Signal::TERM);
            }
            let start = Instant::now();
            while self.child.try_wait()?.is_none() {
                if start.elapsed() >= Duration::from_secs(5) {
                    self.child.kill()?;
                    self.child.wait()?;
                    break;
                }
                thread::sleep(Duration::from_millis(20));
            }
        }
        if !path.metadata().is_ok_and(|m| m.is_file() && m.len() > 0) {
            anyhow::bail!(
                self.error_text()
                    .unwrap_or_else(|| "The microphone recorder produced no audio file".into())
            );
        }
        Ok(())
    }
}

impl Drop for External {
    fn drop(&mut self) {
        if !matches!(self.child.try_wait(), Ok(Some(_))) {
            let _ = self.child.kill();
            let _ = self.child.wait();
        }
    }
}

pub(super) fn input_config(device: &Device) -> Result<(StreamConfig, SampleFormat), cpal::Error> {
    let exact = device
        .supported_input_configs()
        .ok()
        .and_then(|mut ranges| {
            ranges
                .find(|range| {
                    range.channels() == 1
                        && range.sample_format() == SampleFormat::I16
                        && (range.min_sample_rate()..=range.max_sample_rate()).contains(&RATE)
                })
                .map(|range| range.with_sample_rate(RATE))
        });
    let config = match exact {
        Some(c) => c,
        None => device.default_input_config()?,
    };
    Ok((config.config(), config.sample_format()))
}

struct Native {
    stream: Option<Stream>,
    writer: Option<thread::JoinHandle<io::Result<u32>>>,
    error: Arc<Mutex<Option<String>>>,
}

impl Native {
    fn start(path: &Path) -> anyhow::Result<Self> {
        let device = cpal::default_host()
            .default_input_device()
            .ok_or_else(|| anyhow::anyhow!("no default input device"))?;
        let (config, format) = input_config(&device)?;
        let (sender, receiver) = mpsc::sync_channel(32);
        let error = Arc::new(Mutex::new(None));
        let stream = match_pcm!(format, build_capture(&device, &config, sender, &error))?;
        let writer = WaveWriter::new(fs::File::create(path)?)?;
        let writer = thread::Builder::new()
            .name("vis-voice-capture".into())
            .spawn(move || write_capture(writer, receiver, config.sample_rate))?;
        let result = Self {
            stream: Some(stream),
            writer: Some(writer),
            error,
        };
        result.stream.as_ref().expect("new stream").play()?;
        Ok(result)
    }

    fn finish(mut self) -> anyhow::Result<()> {
        drop(self.stream.take());
        let bytes = self
            .writer
            .take()
            .expect("capture writer")
            .join()
            .map_err(|_| anyhow::anyhow!("audio writer stopped"))??;
        if let Ok(mut error) = self.error.lock()
            && let Some(error) = error.take()
        {
            anyhow::bail!(error);
        }
        if bytes == 0 {
            anyhow::bail!("The microphone recorder produced no audio file");
        }
        Ok(())
    }
}

impl Drop for Native {
    fn drop(&mut self) {
        drop(self.stream.take());
        if let Some(writer) = self.writer.take() {
            let _ = writer.join();
        }
    }
}

fn build_capture<T: SizedSample>(
    device: &Device,
    config: &StreamConfig,
    sender: mpsc::SyncSender<Vec<f32>>,
    error: &Arc<Mutex<Option<String>>>,
) -> anyhow::Result<Stream>
where
    f32: FromSample<T>,
{
    let channels = usize::from(config.channels);
    anyhow::ensure!(
        channels > 0 && config.sample_rate > 0,
        "invalid microphone format"
    );
    let capture_error = error.clone();
    let stream_error = error.clone();
    Ok(device.build_input_stream(
        *config,
        move |data: &[T], _| {
            let samples = data
                .chunks_exact(channels)
                .map(|frame| {
                    frame.iter().map(|&s| f32::from_sample(s)).sum::<f32>() / channels as f32
                })
                .collect();
            if let Err(mpsc::TrySendError::Full(_)) = sender.try_send(samples)
                && let Ok(mut error) = capture_error.try_lock()
            {
                *error = Some("Microphone capture buffer overflowed".into());
            }
        },
        move |e| {
            if let Ok(mut error) = stream_error.try_lock() {
                *error = Some(e.to_string());
            }
        },
        None,
    )?)
}

fn write_capture(
    mut writer: WaveWriter,
    receiver: mpsc::Receiver<Vec<f32>>,
    input: u32,
) -> io::Result<u32> {
    let mut convert = super::sample::Resampler::new(input, RATE);
    for data in receiver {
        for sample in data {
            for _ in 0..convert.copies() {
                writer.sample(i16::from_sample(sample))?;
            }
        }
        // Keep an incremental reader close to the microphone, not to the write buffer.
        writer.flush()?;
    }
    writer.finish()
}

struct WaveWriter {
    out: BufWriter<fs::File>,
    size: u32,
}

impl WaveWriter {
    fn new(file: fs::File) -> io::Result<Self> {
        let mut writer = Self {
            out: BufWriter::new(file),
            size: 0,
        };
        writer.header()?;
        Ok(writer)
    }

    fn header(&mut self) -> io::Result<()> {
        self.out.write_all(b"RIFF")?;
        self.out.write_all(&(36 + self.size).to_le_bytes())?;
        self.out.write_all(b"WAVEfmt ")?;
        self.out.write_all(&[16, 0, 0, 0, 1, 0, 1, 0])?;
        self.out.write_all(&RATE.to_le_bytes())?;
        self.out.write_all(&(RATE * 2).to_le_bytes())?;
        self.out.write_all(&[2, 0, 16, 0])?;
        self.out.write_all(b"data")?;
        self.out.write_all(&self.size.to_le_bytes())
    }

    fn sample(&mut self, data: i16) -> io::Result<()> {
        if self.size > u32::MAX - 38 {
            return Err(io::Error::other("WAV recording exceeds its size limit"));
        }
        self.out.write_all(&data.to_le_bytes())?;
        self.size += 2;
        Ok(())
    }

    fn flush(&mut self) -> io::Result<()> {
        self.out.flush()
    }

    fn finish(mut self) -> io::Result<u32> {
        self.out.rewind()?;
        self.header()?;
        self.out.flush()?;
        Ok(self.size)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fail_native<T>() -> anyhow::Result<T> {
        anyhow::bail!("no capture line");
    }

    fn attempt(program: Program, reason: Reason, error: &str) -> Attempt {
        Attempt {
            backend: program.name,
            reason,
            error: error.into(),
        }
    }

    #[test]
    fn tries_native_then_the_platform_fallbacks_in_order() {
        use std::cell::RefCell;
        let seen = RefCell::new(Vec::new());
        let result = fallback(
            "linux",
            || {
                seen.borrow_mut().push("cpal");
                fail_native()
            },
            |program| {
                seen.borrow_mut().push(program.name);
                Ok(program.name)
            },
        )
        .unwrap();
        assert_eq!(result, "pipewire");
        assert_eq!(seen.into_inner(), ["cpal", "pipewire"]);
        let mut seen = Vec::new();
        let result = fallback("macos", fail_native, |program| {
            seen.push(program.name);
            if program.name == "sox" {
                Err(attempt(program, Reason::CaptureFailed, "SoX unavailable"))
            } else {
                Ok(program.name)
            }
        })
        .unwrap();
        assert_eq!(result, "ffmpeg");
        assert_eq!(seen, ["sox", "ffmpeg"]);
    }

    #[test]
    fn commands_keep_the_gateway_wav_format() {
        let mac = programs("macos");
        assert_eq!(
            mac[0].args,
            [
                "-q",
                "-d",
                "-r",
                "16000",
                "-c",
                "1",
                "-b",
                "16",
                "-e",
                "signed-integer"
            ]
        );
        assert_eq!(
            mac[1].args,
            [
                "-nostdin",
                "-f",
                "avfoundation",
                "-i",
                ":default",
                "-ar",
                "16000",
                "-ac",
                "1",
                "-c:a",
                "pcm_s16le",
                "-f",
                "wav"
            ]
        );
        let linux = programs("linux");
        assert_eq!(
            (linux[0].command, linux[0].args),
            (
                "pw-record",
                ["--format=s16", "--rate=16000", "--channels=1"].as_slice()
            )
        );
        assert_eq!(
            (linux[1].command, linux[1].args),
            (
                "parec",
                [
                    "--file-format=wav",
                    "--format=s16le",
                    "--rate=16000",
                    "--channels=1"
                ]
                .as_slice()
            )
        );
    }

    #[test]
    fn keeps_native_and_external_diagnostics_and_permission_remediation() {
        let error = fallback::<()>("macos", fail_native, |program| {
            let message = "microphone denied";
            Err(attempt(program, classify(message), message))
        })
        .unwrap_err();
        assert_eq!(error.native_error, "no capture line");
        assert_eq!(error.reason, Reason::PermissionDenied);
        assert_eq!(
            error.attempts.iter().map(|a| a.backend).collect::<Vec<_>>(),
            ["sox", "ffmpeg"]
        );
        assert!(
            error
                .attempts
                .iter()
                .all(|a| a.error == "microphone denied" && a.reason == Reason::PermissionDenied)
        );
        assert!(
            error
                .to_string()
                .contains("Privacy & Security > Microphone")
        );
    }

    #[test]
    fn separates_missing_tools_from_capture_failures() {
        let all_missing = fallback::<()>("macos", fail_native, |p| {
            Err(attempt(p, Reason::MissingExecutable, "missing"))
        })
        .unwrap_err();
        assert_eq!(all_missing.reason, Reason::MissingExecutable);
        assert!(all_missing.remediation.contains("brew install sox"));
        let mixed = fallback::<()>("macos", fail_native, |p| {
            if p.name == "sox" {
                Err(attempt(p, Reason::MissingExecutable, "missing"))
            } else {
                Err(attempt(p, Reason::CaptureFailed, "no input device"))
            }
        })
        .unwrap_err();
        assert_eq!(mixed.reason, Reason::CaptureFailed);
        assert!(!mixed.remediation.contains("brew install"));
        assert_eq!(mixed.native_error, "no capture line");
    }

    #[test]
    fn native_capture_downsamples_and_finalizes_the_wave_header() {
        let file = tempfile::NamedTempFile::new().unwrap();
        let writer = WaveWriter::new(file.reopen().unwrap()).unwrap();
        let (sender, receiver) = mpsc::sync_channel(2);
        sender.send(vec![0.0; 3200]).unwrap();
        sender.send(vec![0.0; 1600]).unwrap();
        drop(sender);
        assert_eq!(write_capture(writer, receiver, 48000).unwrap(), 3200);
        let bytes = fs::read(file.path()).unwrap();
        assert_eq!(
            &bytes[..22],
            b"RIFF\xa4\x0c\x00\x00WAVEfmt \x10\0\0\0\x01\0"
        );
        assert_eq!(u16::from_le_bytes(bytes[22..24].try_into().unwrap()), 1);
        assert_eq!(u32::from_le_bytes(bytes[24..28].try_into().unwrap()), 16000);
        assert_eq!(u16::from_le_bytes(bytes[34..36].try_into().unwrap()), 16);
        assert_eq!(&bytes[36..44], b"data\x80\x0c\0\0");
    }

    #[cfg(unix)]
    #[test]
    fn checks_homebrew_and_executes_a_resolved_program_outside_path() {
        use std::os::unix::fs::PermissionsExt;
        assert!(
            command_paths("macos")
                .ends_with(&["/opt/homebrew/bin".into(), "/usr/local/bin".into()])
        );
        let temp = tempfile::tempdir().unwrap();
        let normal = temp.path().join("path-bin");
        let brew = temp.path().join("brew-bin");
        fs::create_dir_all(normal.join("ffmpeg")).unwrap();
        fs::create_dir_all(&brew).unwrap();
        let disabled = normal.join("sox");
        fs::write(&disabled, "not executable").unwrap();
        let path = temp.path().join("capture with spaces.wav");
        let fixture = temp.path().join("fixture.wav");
        let mut writer = WaveWriter::new(fs::File::create(&fixture).unwrap()).unwrap();
        for _ in 0..1600 {
            writer.sample(0).unwrap();
        }
        writer.finish().unwrap();
        let command = brew.join("sox");
        fs::write(
            &command,
            br#"#!/bin/sh
for output; do :; done
/bin/cp "${0%/*}/../fixture.wav" "$output"
while IFS= read -r line; do :; done
"#,
        )
        .unwrap();
        fs::set_permissions(&command, fs::Permissions::from_mode(0o700)).unwrap();
        let dirs = [normal, brew];
        let resolved = executable_in("sox", &dirs).unwrap();
        assert_eq!(resolved, command);
        assert!(executable_in("ffmpeg", &dirs).is_none());
        let recorder = External::start(programs("macos")[0], &resolved, &path).unwrap();
        let deadline = Instant::now() + Duration::from_secs(5);
        while !path.metadata().is_ok_and(|m| m.len() == 3244) && Instant::now() < deadline {
            thread::sleep(Duration::from_millis(10));
        }
        recorder.finish(&path).unwrap();
        assert_eq!(fs::read(path).unwrap(), fs::read(fixture).unwrap());
        fs::set_permissions(&disabled, fs::Permissions::from_mode(0o700)).unwrap();
        assert_eq!(executable_in("sox", &dirs), Some(disabled));
    }
}
