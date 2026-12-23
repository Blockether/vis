//! Start a gateway in a private home with its own port and the loopback provider.

use std::fs;
use std::io::{self, BufRead, BufReader};
use std::net::{SocketAddr, TcpListener};
use std::os::unix::process::CommandExt;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::mpsc;
use std::thread;
use std::time::{Duration, Instant};

use super::http::Client;
use super::provider::MODEL;

/// The inputs that each gateway of one benchmark run shares.
#[derive(Debug, Clone)]
pub(crate) struct Setup {
    pub(crate) binary: PathBuf,
    pub(crate) runtimes: Option<PathBuf>,
    pub(crate) resources: Option<PathBuf>,
    pub(crate) provider: SocketAddr,
    /// Let the gateway log the times of its store jobs.
    pub(crate) store_metrics: bool,
}

/// A running gateway. Drop stops its process group.
#[derive(Debug)]
pub(crate) struct Gateway {
    child: Child,
    pub(crate) addr: SocketAddr,
    pub(crate) token: String,
    pub(crate) home: PathBuf,
    /// Time from spawn to the listening line on the console.
    pub(crate) listening: Duration,
    /// Time from spawn to the first successful `/healthz`.
    pub(crate) healthy: Duration,
    /// Time from spawn to the first successful `/readyz`: the store is open.
    pub(crate) ready: Duration,
}

impl Gateway {
    pub(crate) fn client(&self) -> Client {
        Client::new(self.addr, Some(&self.token))
    }

    pub(crate) fn pid(&self) -> u32 {
        self.child.id()
    }

    pub(crate) fn root(&self) -> PathBuf {
        self.home.join("w")
    }

    /// Stop the gateway and wait for the process to exit.
    pub(crate) fn stop(mut self) {
        self.halt();
    }

    fn halt(&mut self) {
        let group = self.child.id();
        signal_group(group, libc::SIGTERM);
        let until = later(Duration::from_secs(10));
        while Instant::now() < until {
            if matches!(self.child.try_wait(), Ok(Some(_))) {
                return;
            }
            thread::sleep(Duration::from_millis(5));
        }
        signal_group(group, libc::SIGKILL);
        let _ = self.child.wait();
    }
}

/// Signal the process group of the gateway, and only that group. An external `kill` program
/// can read `-<pid>` as an option. On the Linux CI runners the runner itself got the signal.
fn signal_group(group: u32, signal: libc::c_int) {
    // Never 0 or -1: those name the caller's group or each process of the user.
    let Some(target) = libc::pid_t::try_from(group)
        .ok()
        .filter(|&group| group > 1)
        .and_then(libc::pid_t::checked_neg)
    else {
        return;
    };
    // SAFETY: a negative PID names one process group. The child leads its own group.
    unsafe { libc::kill(target, signal) };
}

impl Drop for Gateway {
    fn drop(&mut self) {
        if matches!(self.child.try_wait(), Ok(None)) {
            self.halt();
        }
    }
}

fn free_port() -> io::Result<u16> {
    Ok(TcpListener::bind("127.0.0.1:0")?.local_addr()?.port())
}

/// Copy a directory tree. Use a copy-on-write clone where the file system has one.
pub(crate) fn clone_tree(from: &Path, to: &Path) -> io::Result<()> {
    let flags: &[&str] = if cfg!(target_os = "macos") {
        &["-Rc"]
    } else {
        &["-a", "--reflink=auto"]
    };
    let status = Command::new("cp").args(flags).arg(from).arg(to).status()?;
    if status.success() {
        Ok(())
    } else {
        Err(io::Error::other(format!("cp {} failed", from.display())))
    }
}

/// Make the private home folders and the configuration. Keep a store that is already there.
pub(crate) fn prepare(home: &Path, setup: &Setup) -> io::Result<String> {
    for name in ["s", "u", "w", "r", "t"] {
        fs::create_dir_all(home.join(name))?;
        set_private(&home.join(name))?;
    }
    let state = home.join("s");
    fs::write(
        state.join("config.yml"),
        format!(
            "providers:\n  - id: bench\n    base_url: http://{}/v1\n    api_style: openai-compatible-chat\n    api_key: loopback-fixture\n    models:\n      - name: {MODEL}\n        context: 1000000\n        is_tools_supported: true\n",
            setup.provider
        ),
    )?;
    let token_file = state.join("gateway.token");
    let token = if let Ok(token) = fs::read_to_string(&token_file) {
        token.trim().to_owned()
    } else {
        let token = format!("bench-{:x}-{}", std::process::id(), nanos());
        fs::write(&token_file, format!("{token}\n"))?;
        token
    };
    set_private(&token_file)?;
    if let Some(runtimes) = &setup.runtimes
        && !state.join("runtimes").exists()
    {
        clone_tree(runtimes, &state.join("runtimes"))?;
        // An installed package is older than a few seconds. The package review
        // does not trust a file stamp younger than 1 s, so a fresh copy would
        // time the first second after an install, not a normal session.
        thread::sleep(Duration::from_millis(1100));
    }
    Ok(token)
}

fn nanos() -> u128 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |d| d.as_nanos())
}

fn set_private(path: &Path) -> io::Result<()> {
    use std::os::unix::fs::PermissionsExt;
    let mode = if path.is_dir() { 0o700 } else { 0o600 };
    fs::set_permissions(path, fs::Permissions::from_mode(mode))
}

fn later(after: Duration) -> Instant {
    Instant::now()
        .checked_add(after)
        .unwrap_or_else(Instant::now)
}

fn command(home: &Path, setup: &Setup, port: u16) -> Command {
    let state = home.join("s");
    let mut command = Command::new(&setup.binary);
    command
        .args(["gateway", "start", "--host", "127.0.0.1", "--port"])
        .arg(port.to_string())
        .arg("--token-file")
        .arg(state.join("gateway.token"))
        .arg("--db")
        .arg(state.join("vis.mdb"))
        .arg("--require-token")
        .current_dir(home.join("w"))
        .env_clear()
        .env("HOME", home.join("u"))
        .env("TMPDIR", home.join("t"))
        .env("PATH", "/usr/bin:/bin")
        .env("VIS_HOME", &state)
        .env("VIS_RUNTIME_DIR", home.join("r"))
        .env("VIS_DB_PATH", state.join("vis.mdb"))
        .env("VIS_NO_AUTO_INSTALL", "1")
        .env("NO_PROXY", "127.0.0.1,localhost")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .process_group(0);
    if setup.store_metrics {
        command.env("VIS_STORE_METRICS", "1");
    }
    if let Some(resources) = &setup.resources {
        command.env("VIS_GATEWAY_RESOURCES", resources);
    }
    command
}

fn boxed(pipe: impl io::Read + Send + 'static) -> Box<dyn io::Read + Send> {
    Box::new(pipe)
}

/// Copy the output of the gateway to `log`. Send the time of the listening line.
fn copy_output(pipe: Box<dyn io::Read + Send>, log: PathBuf, sender: mpsc::Sender<Instant>) {
    thread::spawn(move || {
        let mut out = fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(log)
            .ok();
        for line in BufReader::new(pipe).lines().map_while(Result::ok) {
            if line.contains("gateway listening on") {
                let _ = sender.send(Instant::now());
            }
            if let Some(out) = out.as_mut() {
                use std::io::Write;
                let _ = writeln!(out, "{line}");
            }
        }
    });
}

/// Start the gateway on a prepared home and wait for its first `/healthz`.
pub(crate) fn start(home: &Path, setup: &Setup) -> io::Result<Gateway> {
    let token = prepare(home, setup)?;
    let port = free_port()?;
    let addr = SocketAddr::from(([127, 0, 0, 1], port));
    let began = Instant::now();
    let mut child = command(home, setup, port).spawn()?;
    let (sender, lines) = mpsc::channel::<Instant>();
    let log = home.join("gateway.log");
    let stdout = child.stdout.take().map(boxed);
    let stderr = child.stderr.take().map(boxed);
    for pipe in [stdout, stderr].into_iter().flatten() {
        copy_output(pipe, log.clone(), sender.clone());
    }
    let mut gateway = Gateway {
        child,
        addr,
        token,
        home: home.to_path_buf(),
        listening: Duration::ZERO,
        healthy: Duration::ZERO,
        ready: Duration::ZERO,
    };
    let until = began.checked_add(Duration::from_secs(120)).unwrap_or(began);
    wait_healthy(&mut gateway, until, &log)?;
    gateway.healthy = began.elapsed();
    let mut probe = gateway.client();
    while !probe
        .call("GET", "/readyz", None)
        .is_ok_and(|reply| reply.status == 200)
    {
        if Instant::now() > until {
            return Err(io::Error::other("the gateway store did not open"));
        }
        thread::sleep(Duration::from_micros(200));
    }
    gateway.ready = began.elapsed();
    if let Ok(at) = lines.recv_timeout(Duration::from_secs(5)) {
        gateway.listening = at.saturating_duration_since(began);
    }
    Ok(gateway)
}

fn wait_healthy(gateway: &mut Gateway, until: Instant, log: &Path) -> io::Result<()> {
    let mut probe = Client::new(gateway.addr, None);
    loop {
        if Instant::now() > until || matches!(gateway.child.try_wait(), Ok(Some(_))) {
            let text = fs::read_to_string(log).unwrap_or_default();
            return Err(io::Error::other(format!(
                "the gateway did not start:\n{text}"
            )));
        }
        if probe
            .call("GET", "/healthz", None)
            .is_ok_and(|reply| reply.status == 200)
        {
            return Ok(());
        }
        thread::sleep(Duration::from_micros(200));
    }
}
