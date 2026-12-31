//! One local MLX process per resident model. Never search PATH or pass prompts in argv.
use std::{path::Path, sync::atomic::AtomicBool};
#[cfg(unix)]
use vis_contract::env::Var;
use vis_contract::generation::Generation;
use vis_gateway_core::ports::LocalGeneration;

const UNAVAILABLE: &str = "MLX requires vis-mlx and Metal on Apple Silicon";

#[derive(Debug)]
pub(super) struct Worker {
    #[cfg(unix)]
    child: std::process::Child,
    #[cfg(unix)]
    socket: UnixStream,
}

pub(super) fn probe() -> Result<Vec<String>, String> {
    #[cfg(unix)]
    if cfg!(all(target_os = "macos", target_arch = "aarch64")) {
        return Worker::start(Path::new("--probe"))?.devices();
    }
    Err(UNAVAILABLE.into())
}

impl Worker {
    pub(super) fn open(dir: &Path) -> Result<Self, String> {
        if !dir.is_absolute() || !dir.is_dir() {
            return Err("Invalid MLX model directory".into());
        }
        #[cfg(unix)]
        if cfg!(all(target_os = "macos", target_arch = "aarch64")) {
            return Self::start(dir);
        }
        Err(UNAVAILABLE.into())
    }

    #[cfg(not(unix))]
    #[expect(
        clippy::unused_self,
        reason = "Unix and other targets share one Worker API; only Unix runs MLX"
    )]
    pub(super) fn generate(
        &mut self,
        input: &LocalGeneration,
        raw: bool,
        cancel: &AtomicBool,
    ) -> Result<Generation, String> {
        let _ = (input, raw, cancel);
        Err(UNAVAILABLE.into())
    }
}

#[cfg(unix)]
use serde::{Deserialize, Serialize};
#[cfg(unix)]
use std::{
    io::{self, Read, Write},
    net::Shutdown,
    os::{fd::OwnedFd, unix::net::UnixStream},
    process::{Command, Stdio},
    sync::atomic::Ordering,
    thread,
    time::{Duration, Instant},
};

#[cfg(unix)]
const FAILED: &str = "MLX helper failed";
#[cfg(unix)]
const INVALID: &str = "Invalid MLX response";
#[cfg(unix)]
const POLL: Duration = Duration::from_millis(10);
#[cfg(unix)]
const MAX_LINE: usize = 1024 * 1024;

/// What the helper reads for one text.
#[cfg(unix)]
#[derive(Serialize)]
struct Job<'a> {
    prompt: &'a str,
    max_tokens: i32,
    temperature: f32,
    raw: bool,
}

/// What the helper writes when it only looks for devices.
#[cfg(unix)]
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Devices {
    devices: Vec<String>,
}

/// What the helper writes in place of a text. The message may include a local path or a prompt.
#[cfg(unix)]
#[derive(Deserialize)]
struct Failure {
    #[serde(rename = "error")]
    _private: String,
}

#[cfg(unix)]
impl Drop for Worker {
    fn drop(&mut self) {
        self.stop();
    }
}

#[cfg(unix)]
impl Worker {
    fn start(arg: &Path) -> Result<Self, String> {
        let exe = std::env::current_exe().map_err(|_| UNAVAILABLE)?;
        let mut command = Command::new(exe.with_file_name("inference").join("vis-mlx"));
        command.env_clear().env(Var::HfHubOffline, "1").arg(arg);
        Self::spawn(command).map_err(|_| UNAVAILABLE.into())
    }

    fn spawn(mut command: Command) -> io::Result<Self> {
        vis_gateway_core::host_helpers::require()?;
        // Only our endpoint is nonblocking. A full input buffer must not defeat cancellation.
        let (socket, peer) = UnixStream::pair()?;
        socket.set_nonblocking(true)?;
        let child = command
            .stdin(OwnedFd::from(peer.try_clone()?))
            .stdout(OwnedFd::from(peer))
            .stderr(Stdio::null())
            .spawn()?;
        Ok(Self { child, socket })
    }

    fn stop(&mut self) {
        drop(self.child.kill());
        drop(self.child.wait());
    }

    fn devices(&mut self) -> Result<Vec<String>, String> {
        self.socket.shutdown(Shutdown::Write).map_err(|_| FAILED)?;
        let reply = self.exchange(&[], &AtomicBool::new(false), Duration::from_secs(5))?;
        let Devices { devices } = serde_json::from_slice(&reply).map_err(|_| UNAVAILABLE)?;
        if devices != ["metal"] {
            return Err(UNAVAILABLE.into());
        }
        Ok(devices)
    }

    pub(super) fn generate(
        &mut self,
        input: &LocalGeneration,
        raw: bool,
        cancel: &AtomicBool,
    ) -> Result<Generation, String> {
        if !input.media.is_empty()
            || input.audio
            || input.prompt.len() > 65536
            || input.prompt.trim().is_empty()
            || input.prompt.contains('\0')
            || !(1..=2048).contains(&input.max_tokens)
            || !(0.0..=2.0).contains(&input.temperature)
        {
            return Err("Invalid MLX text request".into());
        }
        let job = Job {
            prompt: &input.prompt,
            max_tokens: input.max_tokens,
            temperature: input.temperature,
            raw,
        };
        let mut line = vis_codec::json::to_vec(&job).map_err(|_| FAILED)?;
        line.push(b'\n');
        let result = self
            .exchange(&line, cancel, Duration::from_secs(300))
            .and_then(|line| read(&line, input.max_tokens));
        if result.is_err() {
            // A late response must never become the next request's answer.
            self.stop();
        }
        result
    }

    fn exchange(
        &mut self,
        mut request: &[u8],
        cancel: &AtomicBool,
        timeout: Duration,
    ) -> Result<Vec<u8>, String> {
        let probe = request.is_empty();
        let limit = if probe { 1024 } else { MAX_LINE };
        let deadline = Instant::now().checked_add(timeout).ok_or(FAILED)?;
        let mut line = Vec::new();
        let mut buf = [0; 8192];
        loop {
            if cancel.load(Ordering::Relaxed) {
                return Err("Generation cancelled".into());
            }
            if Instant::now() >= deadline {
                return Err("MLX helper timed out".into());
            }
            let reading = request.is_empty();
            // Reject any output queued before this request, including stale extra lines.
            let io = match self.socket.read(&mut buf) {
                Ok(_) if !reading => return Err(FAILED.into()),
                Err(e) if !reading && e.kind() == io::ErrorKind::WouldBlock => {
                    self.socket.write(request)
                }
                result => result,
            };
            let complete = match io {
                Ok(0) if probe => match self.child.try_wait().map_err(|_| FAILED)? {
                    Some(status) if status.success() => break,
                    Some(_) => return Err(FAILED.into()),
                    None => {
                        thread::sleep(POLL);
                        false
                    }
                },
                Ok(0) => return Err(FAILED.into()),
                Ok(n) if !reading => {
                    request = request.get(n..).ok_or(FAILED)?;
                    false
                }
                Ok(n) if line.len().saturating_add(n) > limit => return Err(INVALID.into()),
                Ok(n) => {
                    let chunk = buf.get(..n).ok_or(FAILED)?;
                    line.extend_from_slice(chunk);
                    !probe && chunk.contains(&b'\n')
                }
                Err(e) if e.kind() == io::ErrorKind::WouldBlock => {
                    thread::sleep(POLL);
                    false
                }
                Err(e) if e.kind() == io::ErrorKind::Interrupted => false,
                Err(_) => return Err(FAILED.into()),
            };
            if complete {
                break;
            }
        }
        if line.pop() != Some(b'\n') || line.contains(&b'\n') {
            return Err(INVALID.into());
        }
        Ok(line)
    }
}

#[cfg(unix)]
fn read(line: &[u8], max_tokens: i32) -> Result<Generation, String> {
    let answer: Generation =
        serde_json::from_slice(line).map_err(|_| {
            match serde_json::from_slice::<Failure>(line) {
                Ok(_) => "MLX generation failed",
                Err(_) => INVALID,
            }
        })?;
    let fits = answer.text.len() <= 256 * 1024
        && (1..=131_072).contains(&answer.prompt_tokens)
        && u64::try_from(max_tokens).is_ok_and(|max| answer.generated_tokens <= max);
    fits.then_some(answer).ok_or_else(|| INVALID.into())
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    /// A helper in `sh`: `mawk`, the awk of Debian and Ubuntu, reads no line until its input ends.
    fn mock(script: &str) -> Worker {
        let mut command = Command::new("/bin/sh");
        command.args(["-c", script]);
        Worker::spawn(command).unwrap()
    }

    #[test]
    fn identity_blocks_mlx_before_opening_a_channel() {
        const CHILD: &str = "VIS_TEST_MLX_HELPER_CHILD";
        if std::env::var_os(CHILD).is_none() {
            let output = Command::new(std::env::current_exe().unwrap())
                .arg("--exact")
                .arg(std::thread::current().name().unwrap())
                .env_clear()
                .env(CHILD, "1")
                .output()
                .unwrap();
            let report = String::from_utf8_lossy(&output.stdout);
            assert!(
                output.status.success() && report.contains("1 passed"),
                "{report}"
            );
            return;
        }
        vis_gateway_core::host_helpers::disable();
        let error = Worker::spawn(Command::new("/usr/bin/true")).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::PermissionDenied);
    }

    fn input() -> LocalGeneration {
        LocalGeneration {
            model: "local".into(),
            prompt: "one\ntwo".into(),
            max_tokens: 4,
            temperature: 0.0,
            media: vec![],
            audio: false,
        }
    }

    #[test]
    fn probe_requires_success_and_metal() {
        let valid = r#"echo '{"devices":["metal"]}'; exit"#;
        assert_eq!(mock(&format!("{valid} 0")).devices().unwrap(), ["metal"]);
        assert!(mock(&format!("{valid} 1")).devices().is_err());
        assert!(mock(r#"echo '{"devices":[]}'"#).devices().is_err());
        assert!(Worker::open(Path::new("--probe")).is_err());
    }

    #[test]
    fn one_line_per_request_and_reuse() {
        let mut process = mock(
            r#"while read -r _; do n=$((n+1)); echo '{"text":"'$n'","prompt_tokens":3,"generated_tokens":1}'; done"#,
        );
        for i in ["1", "2"] {
            let reply = process
                .generate(&input(), true, &AtomicBool::new(false))
                .unwrap();
            assert_eq!(reply.text, i);
        }
    }

    #[test]
    fn rejects_malformed_oversized_and_private_errors() {
        for program in [
            r#"read -r _; echo invalid"#,
            r#"read -r _; echo '{"error":"private"}'"#,
            "read -r _; /usr/bin/head -c 1280000 /dev/zero",
        ] {
            let mut process = mock(program);
            let err = process
                .generate(&input(), false, &AtomicBool::new(false))
                .unwrap_err();
            assert!(!err.contains("private"));
            assert!(process.child.try_wait().unwrap().is_some());
        }
        assert!(read(br#"{"text":"","prompt_tokens":3,"generated_tokens":5}"#, 4).is_err());
    }

    #[test]
    fn rejects_invalid_requests_before_io() {
        let mut process = mock("read -r _");
        for request in [
            LocalGeneration {
                audio: true,
                ..input()
            },
            LocalGeneration {
                temperature: f32::NAN,
                ..input()
            },
            LocalGeneration {
                max_tokens: 2049,
                ..input()
            },
            LocalGeneration {
                prompt: "x".repeat(65537),
                ..input()
            },
        ] {
            assert_eq!(
                process
                    .generate(&request, false, &AtomicBool::new(false))
                    .unwrap_err(),
                "Invalid MLX text request"
            );
        }
    }

    #[test]
    fn deadline_and_cancel_bound_blocked_io() {
        let mut command = Command::new("/bin/sleep");
        command.arg("10");
        let mut process = Worker::spawn(command).unwrap();
        let cancel = AtomicBool::new(false);
        assert_eq!(
            process
                .exchange(b"x", &cancel, Duration::from_millis(30))
                .unwrap_err(),
            "MLX helper timed out"
        );
        thread::scope(|s| {
            s.spawn(|| {
                thread::sleep(Duration::from_millis(30));
                cancel.store(true, Ordering::Relaxed);
            });
            let request = LocalGeneration {
                prompt: "\x01".repeat(65536),
                ..input()
            };
            assert_eq!(
                process.generate(&request, false, &cancel).unwrap_err(),
                "Generation cancelled"
            );
        });
        assert!(process.child.try_wait().unwrap().is_some());
    }
}
