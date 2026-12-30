use super::{Approved, CallbackCancel, HostValue, Value};
use crate::host::extensions::approval::{self, Program};
use serde::{Deserialize, Serialize};
use std::{
    collections::BTreeMap,
    fs::{self, File, OpenOptions},
    io::{self, Read, Write},
    os::unix::{fs::OpenOptionsExt, process::CommandExt},
    path::{Path, PathBuf},
    process::{Command, ExitStatus},
    sync::atomic::{AtomicU64, Ordering},
    time::{Duration, Instant},
};
use vis_codec::signal::{Signal, first};
use vis_tools::worker::host::{StopScope, WorkerProcess, exit};

const OUTPUT_BYTES: u64 = 512 * 1024;
/// How often a running program is held to `OUTPUT_BYTES`.
const SIZE_LOOK: Duration = Duration::from_millis(50);
/// The last output of a program that ended can still be on its way.
const DRAIN: Duration = Duration::from_millis(1);

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Request {
    name: String,
    #[serde(default)]
    args: Vec<String>,
    cwd: Option<PathBuf>,
    #[serde(default)]
    env: BTreeMap<String, String>,
    stdin: Option<String>,
    timeout_ms: Option<u64>,
}

/// The answer of `host-exec_service` in `extension-host.json`. The SDK reads it as
/// `ExecOutput`.
#[derive(Serialize)]
struct Answer {
    path: String,
    home_mode: vis_contract::extension::HomeMode,
    jailed: bool,
    exit_code: Option<i32>,
    stdout: String,
    stderr: String,
    duration_ms: u64,
}

fn short(text: &str, max: usize) -> bool {
    text.len() <= max && !text.contains('\0')
}

impl Request {
    fn bounds(&self) -> bool {
        self.args.len() <= 256
            && self.args.iter().all(|a| short(a, 16_384))
            && self
                .cwd
                .as_deref()
                .is_none_or(|p| p.is_absolute() && p.to_str().is_some_and(|s| short(s, 4096)))
            && self.env.len() <= 32
            && self.env.values().all(|v| short(v, 16_384))
            && self.stdin.as_ref().is_none_or(|s| s.len() <= 256 * 1024)
            && self.timeout_ms.is_none_or(|ms| (1..=910_000).contains(&ms))
    }
}

pub(super) fn run(
    approved: &Approved,
    payload: Value,
    cancel: &CallbackCancel,
) -> io::Result<HostValue> {
    let input: Request = serde_json::from_value(payload)?;
    if !input.bounds() {
        return Err(io::Error::other(
            "Invalid host-exec arguments, cwd, environment, stdin or timeout.",
        ));
    }
    let pin = approved.programs.get(&input.name).ok_or_else(|| {
        io::Error::other("The program is not declared in permissions.executables and approved.")
    })?;
    if let Some(key) = input
        .env
        .keys()
        .find(|key| !approval::allowed_host_env(key))
    {
        return Err(io::Error::other(format!(
            "Forbidden host-exec environment name {key:?}."
        )));
    }
    if cancel.is_cancelled() {
        return Err(cancelled());
    }
    let dirs = Dirs::open(approved, pin)?;
    tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?
        .block_on(execute(approved, pin, &dirs, input, cancel))
}

mod isolation;
mod jailed;
pub(super) use isolation::Dirs;
use isolation::command;
#[cfg(test)]
pub(super) use isolation::private_tmp;
#[cfg(test)]
pub(super) use jailed::profile;

fn verify_pin(pin: &Program) -> io::Result<()> {
    match approval::executable_pin(&pin.path) {
        Ok((path, sha256, size))
            if path == pin.path && sha256 == pin.sha256 && size == pin.size =>
        {
            Ok(())
        }
        _ => Err(io::Error::other(format!(
            "Approved host program {:?} changed or is missing. Reinstall the extension to review it again.",
            pin.name
        ))),
    }
}

fn cancelled() -> io::Error {
    io::Error::new(
        io::ErrorKind::Interrupted,
        "The host program was cancelled.",
    )
}

/// Host-only files for one call: the jail cannot see them, and a daemon that keeps
/// its output open cannot hold the call.
struct Io {
    paths: [PathBuf; 3],
}

impl Io {
    fn new(dir: &Path, stdin: Option<&str>) -> io::Result<Self> {
        static NEXT: AtomicU64 = AtomicU64::new(0);
        let stem = format!(
            "{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        );
        let io = Self {
            paths: ["stdin", "stdout", "stderr"].map(|kind| dir.join(format!("{stem}.{kind}"))),
        };
        for path in &io.paths {
            fs::remove_file(path).unwrap_or_default();
        }
        create(&io.paths[0])?.write_all(stdin.unwrap_or_default().as_bytes())?;
        Ok(io)
    }

    fn input(&self) -> io::Result<File> {
        File::open(&self.paths[0])
    }

    fn output(&self, stream: usize) -> io::Result<File> {
        create(self.path(stream)?)
    }

    fn path(&self, stream: usize) -> io::Result<&Path> {
        self.paths
            .get(stream)
            .map(PathBuf::as_path)
            .ok_or_else(|| io::Error::other("No such host program stream."))
    }

    fn too_large(&self) -> bool {
        self.paths[1..]
            .iter()
            .any(|path| fs::metadata(path).is_ok_and(|meta| meta.len() > OUTPUT_BYTES))
    }

    fn read(&self, stream: usize) -> io::Result<String> {
        let mut buffer = Vec::new();
        File::open(self.path(stream)?)?
            .take(OUTPUT_BYTES + 1)
            .read_to_end(&mut buffer)?;
        if u64::try_from(buffer.len()).unwrap_or(u64::MAX) > OUTPUT_BYTES {
            return Err(too_large());
        }
        Ok(String::from_utf8_lossy(&buffer).into_owned())
    }
}

impl Drop for Io {
    fn drop(&mut self) {
        for path in &self.paths {
            fs::remove_file(path).unwrap_or_default();
        }
    }
}

fn create(path: &Path) -> io::Result<File> {
    OpenOptions::new()
        .write(true)
        .create_new(true)
        .mode(0o600)
        .open(path)
}

fn too_large() -> io::Error {
    io::Error::other("Host program output exceeded 512 KiB on one stream.")
}

/// A started program: in its jail, or in its own process group on the host.
enum Running {
    Jailed(Box<dyn WorkerProcess>),
    Host {
        child: std::process::Child,
        group: i32,
    },
}

impl Running {
    fn id(&self) -> u32 {
        match self {
            Self::Jailed(child) => child.id(),
            Self::Host { child, .. } => child.id(),
        }
    }

    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        match self {
            Self::Jailed(child) => child.try_wait(),
            Self::Host { child, .. } => child.try_wait(),
        }
    }

    /// Stop the whole tree, after a failure, a timeout or a cancel.
    fn kill(self) {
        match self {
            Self::Jailed(mut child) => {
                child.signal(StopScope::Tree, true).unwrap_or_default();
            }
            Self::Host { mut child, group } => {
                // SAFETY: this child started its own process group. Signal that group, not the gateway's.
                unsafe { libc::killpg(group, libc::SIGKILL) };
                child.wait().map(drop).unwrap_or_default();
            }
        }
    }

    /// End the call. A background program keeps its descendants until the session ends.
    fn finish(self, approved: &Approved, background: bool) {
        match self {
            Self::Jailed(mut child) => {
                if background {
                    // The jail keeps the retired tree; its launcher stops it with the session.
                    child
                        .capture_descendants(StopScope::Worker)
                        .map(drop)
                        .unwrap_or_default();
                }
            }
            Self::Host { group, .. } if background => {
                if let Ok(mut groups) = approved.live.groups.lock() {
                    groups.push(group);
                }
            }
            Self::Host { group, .. } => {
                // SAFETY: this child started its own process group. Signal that group, not the gateway's.
                unsafe { libc::killpg(group, libc::SIGKILL) };
            }
        }
    }
}

fn start(
    approved: &Approved,
    pin: &Program,
    dirs: &Dirs,
    mut command: Command,
    io: &Io,
    network: &jailed::Network,
) -> io::Result<Running> {
    if pin.jail {
        return jailed::spawn(approved, pin, dirs, command, io, network).map(Running::Jailed);
    }
    command
        .process_group(0)
        .stdin(io.input()?)
        .stdout(io.output(1)?)
        .stderr(io.output(2)?);
    let child = command.spawn()?;
    let group =
        i32::try_from(child.id()).map_err(|_| io::Error::other("No host process group."))?;
    Ok(Running::Host { child, group })
}

async fn execute(
    approved: &Approved,
    pin: &Program,
    dirs: &Dirs,
    input: Request,
    cancel: &CallbackCancel,
) -> io::Result<HostValue> {
    let begin = Instant::now();
    verify_pin(pin)?;
    if cancel.is_cancelled() {
        return Err(cancelled());
    }
    let network = jailed::Network::start(approved, pin).await?;
    let command = command(approved, pin, dirs, &input, &network.environment())?;
    let io = Io::new(&dirs.io, input.stdin.as_deref())?;
    let timeout = Duration::from_millis(input.timeout_ms.unwrap_or(300_000));
    #[cfg(target_os = "linux")]
    if pin.jail && pin.background && vis_tools::jail::userns::proxy_available() {
        return background::execute(
            approved,
            pin,
            dirs,
            command,
            &io,
            &network,
            background::Limits {
                begin,
                timeout,
                cancel,
            },
        )
        .await;
    }
    let mut running = start(approved, pin, dirs, command, &io, &network)?;
    let ended = exit::watch(running.id()).ok();
    let status = loop {
        let failure = if cancel.is_cancelled() {
            Some(cancelled())
        } else if begin.elapsed() > timeout {
            Some(io::Error::new(
                io::ErrorKind::TimedOut,
                "The host program timed out.",
            ))
        } else if io.too_large() {
            Some(too_large())
        } else {
            None
        };
        if let Some(error) = failure {
            running.kill();
            return Err(error);
        }
        match running.try_wait() {
            Ok(Some(status)) => break status,
            Ok(None) => {
                let ended = ended.as_ref().filter(|ended| !ended.is_set());
                // Only the size of the output has no signal.
                let look = if ended.is_some() { SIZE_LOOK } else { DRAIN };
                let look = look.min(timeout.saturating_sub(begin.elapsed()));
                let wakes: Vec<_> = ended.map(Signal::wait).into_iter().collect();
                tokio::select! {
                    () = cancel.cancelled() => {},
                    () = first(wakes) => {},
                    () = tokio::time::sleep(look) => {},
                }
            }
            Err(error) => {
                running.kill();
                return Err(error);
            }
        }
    };
    running.finish(approved, pin.background);
    let output = [io.read(1)?, io.read(2)?];
    answer(pin, pin.jail, status, output, begin)
}

/// What the call gets after the program ended.
fn answer(
    pin: &Program,
    jailed: bool,
    status: ExitStatus,
    [stdout, stderr]: [String; 2],
    begin: Instant,
) -> io::Result<HostValue> {
    let path = pin.path.to_str();
    let path = path.ok_or_else(|| io::Error::other("The path of the host program is not text."))?;
    Ok(HostValue::new(Answer {
        path: path.to_owned(),
        home_mode: pin.home,
        jailed,
        exit_code: status.code(),
        stdout,
        stderr,
        duration_ms: u64::try_from(begin.elapsed().as_millis()).unwrap_or(u64::MAX),
    }))
}

#[cfg(target_os = "linux")]
pub(super) mod background {
    use super::*;
    use std::{
        os::unix::process::ExitStatusExt,
        sync::{Arc, Mutex},
    };

    struct Tree {
        child: Box<dyn WorkerProcess>,
        streams: [File; 2],
    }
    fn drain_stream(file: &mut File, mut capture: Option<&mut Vec<u8>>) -> io::Result<()> {
        let mut chunk = [0; 8192];
        let rounds = if capture.is_some() {
            OUTPUT_BYTES / 8192 + 1
        } else {
            4
        };
        for _ in 0..rounds {
            let n = match file.read(&mut chunk) {
                Ok(0) => break,
                Ok(n) => n,
                Err(e) if e.kind() == io::ErrorKind::WouldBlock => break,
                Err(e) => return Err(e),
            };
            let Some(out) = capture.as_mut() else {
                continue;
            };
            if out.len().saturating_add(n) > OUTPUT_BYTES as usize {
                return Err(too_large());
            }
            out.extend_from_slice(chunk.get(..n).ok_or_else(too_large)?);
        }
        Ok(())
    }
    impl Tree {
        // Bound each turn even when a descendant writes continuously.
        fn drain(
            &mut self,
            out: Option<&mut Vec<u8>>,
            err: Option<&mut Vec<u8>>,
        ) -> io::Result<()> {
            let [stdout, stderr] = &mut self.streams;
            drain_stream(stdout, out)?;
            drain_stream(stderr, err)
        }
    }
    type Slot = Arc<Mutex<Option<Tree>>>;
    #[derive(Default)]
    struct State {
        ended: bool,
        next: u64,
        pending: BTreeMap<u64, Slot>,
        retained: BTreeMap<u64, Slot>,
        watching: bool,
    }
    #[derive(Default)]
    pub(in super::super) struct Pool(Arc<Mutex<State>>, Mutex<()>);
    struct Pending<'a> {
        pool: &'a Pool,
        id: u64,
        slot: Slot,
        committed: bool,
    }
    // Never lock a slot while holding the registry. Cancellation keeps the
    // slot visible until the handle is reaped or passed to the ABI reaper.
    fn stop(slot: &Slot) {
        let mut guard = slot
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(mut tree) = guard.take() {
            let _ = tree.child.signal(StopScope::Tree, true);
        }
    }
    impl Drop for Pending<'_> {
        fn drop(&mut self) {
            if !self.committed {
                stop(&self.slot);
                self.pool
                    .0
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .pending
                    .remove(&self.id);
            }
        }
    }
    impl Pending<'_> {
        fn drain(&self, [out, err]: &mut [Vec<u8>; 2]) -> io::Result<()> {
            self.slot
                .lock()
                .map_err(|_| cancelled())?
                .as_mut()
                .ok_or_else(cancelled)?
                .drain(Some(out), Some(err))
        }
        fn commit(&mut self, check: impl Fn() -> io::Result<()>) -> io::Result<()> {
            let mut state = self.pool.active()?;
            check()?;
            if !state.watching {
                let pool = Arc::clone(&self.pool.0);
                std::thread::Builder::new()
                    .name("vis-programs".into())
                    .spawn(move || watch(&pool))?;
                state.watching = true;
            }
            check()?;
            let slot = state.pending.remove(&self.id).ok_or_else(cancelled)?;
            state.retained.insert(self.id, slot);
            self.committed = true;
            Ok(())
        }
    }
    impl State {
        fn batch(&mut self, cursor: u64) -> Vec<(u64, Slot)> {
            if self.retained.is_empty() {
                self.watching = false;
            }
            self.retained
                .range(cursor..)
                .chain(self.retained.range(..cursor))
                .take(8)
                .map(|(&id, slot)| (id, slot.clone()))
                .collect()
        }
    }
    fn poll_slot(pool: &Mutex<State>, id: u64, slot: &Slot) {
        let mut guard = slot
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(tree) = guard.as_mut()
            && tree.drain(None, None).is_ok()
            && matches!(tree.child.try_wait(), Ok(None))
        {
            return;
        }
        drop(guard.take());
        drop(guard);
        pool.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .retained
            .remove(&id);
    }
    fn watch(pool: &Mutex<State>) {
        let mut cursor = 0;
        loop {
            std::thread::sleep(Duration::from_millis(10));
            let batch = pool
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .batch(cursor);
            if batch.is_empty() {
                return;
            }
            for (id, slot) in batch {
                cursor = id.saturating_add(1);
                poll_slot(pool, id, &slot);
            }
        }
    }
    impl Pool {
        fn active(&self) -> io::Result<std::sync::MutexGuard<'_, State>> {
            let state = self.0.lock().map_err(|_| cancelled())?;
            if state.ended {
                return Err(cancelled());
            }
            Ok(state)
        }
        fn reserve(&self, slot: Slot) -> io::Result<Pending<'_>> {
            let mut state = self.active()?;
            state.next = state
                .next
                .checked_add(1)
                .ok_or_else(|| io::Error::other("Program slots exhausted"))?;
            let id = state.next;
            state.pending.insert(id, slot.clone());
            Ok(Pending {
                pool: self,
                id,
                slot,
                committed: false,
            })
        }
        pub(in super::super) fn end(&self) {
            let _closing = self
                .1
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let mut state = self
                .0
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            state.ended = true;
            let pending = std::mem::take(&mut state.pending);
            let retained = std::mem::take(&mut state.retained);
            drop(state);
            for slot in pending.values().chain(retained.values()) {
                stop(slot);
            }
        }
    }
    fn report_step(
        pool: &Pool,
        read: io::Result<usize>,
        used: &mut usize,
        check: impl FnOnce() -> io::Result<()>,
    ) -> io::Result<bool> {
        // Shutdown can close the writer after a successful stream drain.
        drop(pool.active()?);
        check()?;
        match read {
            Ok(0) if *used == 4 => Ok(true),
            Ok(n) if n > 0 && n <= 4usize.saturating_sub(*used) => {
                *used = used.saturating_add(n);
                Ok(false)
            }
            Ok(_) => Err(io::Error::other("Invalid principal status length")),
            Err(e) if e.kind() == io::ErrorKind::WouldBlock => Ok(false),
            Err(e) => Err(e),
        }
    }
    pub(super) struct Limits<'a> {
        pub begin: Instant,
        pub timeout: Duration,
        pub cancel: &'a CallbackCancel,
    }
    pub(super) async fn execute(
        approved: &Approved,
        pin: &Program,
        dirs: &Dirs,
        command: Command,
        io: &Io,
        network: &jailed::Network,

        limits: Limits<'_>,
    ) -> io::Result<HostValue> {
        let pool = &approved.live.background;
        let Limits {
            begin,
            timeout,
            cancel,
        } = limits;
        let check = || {
            if cancel.is_cancelled() {
                return Err(cancelled());
            }
            if begin.elapsed() >= timeout {
                return Err(io::Error::new(
                    io::ErrorKind::TimedOut,
                    "The host program timed out.",
                ));
            }
            Ok(())
        };
        let slot = Arc::new(Mutex::new(None));
        let mut pending = pool.reserve(slot.clone())?;
        let mut report = {
            let mut guard = slot.lock().map_err(|_| cancelled())?;
            drop(pool.active()?);
            check()?;
            let (child, report, streams) =
                jailed::background(approved, pin, dirs, command, io, network)?;
            *guard = Some(Tree { child, streams });
            report
        };
        let mut out = [Vec::new(), Vec::new()];
        let mut word = [0u8; 5];
        let mut used = 0;
        loop {
            check()?;
            pending.drain(&mut out)?;
            let read = report.read(
                word.get_mut(used..)
                    .ok_or_else(|| io::Error::other("Invalid principal status length"))?,
            );
            let blocked = matches!(&read,Err(e) if e.kind()==io::ErrorKind::WouldBlock);
            if report_step(pool, read, &mut used, check)? {
                break;
            }
            if !blocked {
                continue;
            }
            tokio::time::sleep(Duration::from_millis(5)).await;
        }
        drop(pool.active()?);
        let raw = i32::from_ne_bytes([word[0], word[1], word[2], word[3]]);
        if !(0..=65535).contains(&raw) || !(libc::WIFEXITED(raw) || libc::WIFSIGNALED(raw)) {
            return Err(io::Error::other("Invalid principal status"));
        }
        pending.drain(&mut out)?;
        let output = out.map(|bytes| String::from_utf8_lossy(&bytes).into_owned());
        let value = answer(pin, true, ExitStatus::from_raw(raw), output, begin)?;
        pending.commit(check)?;
        Ok(value)
    }

    #[cfg(test)]
    mod tests {
        use super::*;
        #[derive(Debug, Default)]
        struct Counts {
            killed: AtomicU64,
            polled: AtomicU64,
            dropped: AtomicU64,
        }
        #[derive(Debug)]
        struct Handle(Arc<Counts>);
        impl Drop for Handle {
            fn drop(&mut self) {
                self.0.dropped.fetch_add(1, Ordering::SeqCst);
            }
        }
        impl WorkerProcess for Handle {
            fn id(&self) -> u32 {
                1
            }
            fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
                self.0.polled.fetch_add(1, Ordering::SeqCst);
                Ok(None)
            }
            fn capture_descendants(&mut self, _: StopScope) -> io::Result<()> {
                unreachable!()
            }
            fn signal(&mut self, scope: StopScope, force: bool) -> io::Result<()> {
                assert!(force && scope == StopScope::Tree);
                self.0.killed.fetch_add(1, Ordering::SeqCst);
                Ok(())
            }
            fn wait(&mut self) -> io::Result<ExitStatus> {
                unreachable!()
            }
        }
        fn live(counts: &Arc<Counts>) -> Slot {
            Arc::new(Mutex::new(Some(Tree {
                child: Box::new(Handle(counts.clone())),
                streams: std::array::from_fn(|_| File::open("/dev/null").unwrap()),
            })))
        }
        fn stopped(c: &Counts) {
            assert_eq!(c.killed.load(Ordering::SeqCst), 1);
            assert_eq!(c.dropped.load(Ordering::SeqCst), 1);
        }
        #[test]
        fn background_watch_rotates_and_ends_once() {
            let pool = Pool::default();
            let handles: Vec<_> = (0..19).map(|_| Arc::new(Counts::default())).collect();
            for handle in &handles {
                pool.reserve(live(handle))
                    .unwrap()
                    .commit(|| Ok(()))
                    .unwrap();
            }
            let deadline = Instant::now() + Duration::from_secs(3);
            while handles.iter().any(|c| c.polled.load(Ordering::SeqCst) < 2) {
                assert!(Instant::now() < deadline);
                std::thread::sleep(Duration::from_millis(5));
            }
            pool.end();
            pool.end();
            for h in handles {
                stopped(&h);
            }
        }
        #[test]
        fn background_eof_after_drain_is_cancelled() {
            let pool = Pool::default();
            let counts = Arc::new(Counts::default());
            let pending = pool.reserve(live(&counts)).unwrap();
            let mut used = 1;
            let mut stream = io::empty();
            let mut buf = [0; 4];
            assert_eq!(
                report_step(&pool, stream.read(&mut buf), &mut used, || Ok(()))
                    .unwrap_err()
                    .kind(),
                io::ErrorKind::Other
            );
            pending.drain(&mut [vec![], vec![]]).unwrap();
            pool.end();
            assert_eq!(
                report_step(&pool, stream.read(&mut buf), &mut used, || Ok(()))
                    .unwrap_err()
                    .kind(),
                io::ErrorKind::Interrupted
            );
            drop(pending);
            stopped(&counts);
        }
        #[test]
        fn background_shutdown_during_spawn() {
            let pool = Pool::default();
            let counts = Arc::new(Counts::default());
            let slot = Arc::new(Mutex::new(None));
            let mut pending = pool.reserve(slot.clone()).unwrap();
            let mut guard = slot.lock().unwrap();
            std::thread::scope(|s| {
                let close = s.spawn(|| pool.end());
                let deadline = Instant::now() + Duration::from_secs(3);
                while pool.active().is_ok() {
                    assert!(Instant::now() < deadline);
                    std::thread::yield_now();
                }
                *guard = live(&counts).lock().unwrap().take();
                drop(guard);
                close.join().unwrap();
            });
            assert_eq!(
                pending.commit(|| Ok(())).unwrap_err().kind(),
                io::ErrorKind::Interrupted
            );
            drop(pending);
            stopped(&counts);
        }
        #[test]
        fn background_handoff_rechecks_and_releases() {
            for kind in [io::ErrorKind::Interrupted, io::ErrorKind::TimedOut] {
                let pool = Pool::default();
                let counts = Arc::new(Counts::default());
                let mut pending = pool.reserve(live(&counts)).unwrap();
                let calls = std::sync::atomic::AtomicUsize::new(0);
                let failed = pending.commit(|| {
                    if calls.fetch_add(1, Ordering::Relaxed) == 1 {
                        Err(io::Error::from(kind))
                    } else {
                        Ok(())
                    }
                });
                assert_eq!(failed.unwrap_err().kind(), kind);
                drop(pending);
                stopped(&counts);
                let state = pool.active().unwrap();
                assert!(state.pending.is_empty() && state.retained.is_empty());
            }
        }
        #[test]
        fn background_future_drop_and_close() {
            let pool = Pool::default();
            let counts = Arc::new(Counts::default());
            let mut work = Box::pin(async {
                let _pending = pool.reserve(live(&counts)).unwrap();
                std::future::pending::<()>().await;
            });
            let mut ctx = std::task::Context::from_waker(std::task::Waker::noop());
            assert!(std::future::Future::poll(work.as_mut(), &mut ctx).is_pending());
            assert_eq!(pool.active().unwrap().pending.len(), 1);
            drop(work);
            stopped(&counts);
            assert!(pool.active().unwrap().pending.is_empty());
            let mut pending = pool.reserve(Arc::new(Mutex::new(None))).unwrap();
            pool.end();
            assert_eq!(
                pending.commit(|| Ok(())).unwrap_err().kind(),
                io::ErrorKind::Interrupted
            );
            assert!(pool.reserve(Arc::new(Mutex::new(None))).is_err());
        }
    }
}
