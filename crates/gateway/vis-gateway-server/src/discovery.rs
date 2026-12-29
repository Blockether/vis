//! Stable credentials and the shared native daemon registry.

use crate::server::{NativeRandom, host_name};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use std::{
    fs::{self, File, OpenOptions},
    io::{self, Write},
    net::{TcpStream, ToSocketAddrs},
    path::{Path, PathBuf},
    sync::OnceLock,
    time::Duration,
};
use vis_codec::{etag::sha256_hex, wire::canonical_json_str};
use vis_gateway_core::ports::Random;
use vis_store::PendingOwner;
use vis_tools::worker::host::exit;

fn parent(path: &Path) -> &Path {
    path.parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or(Path::new("."))
}

fn private_file(path: &Path, new: bool) -> io::Result<File> {
    let mut options = OpenOptions::new();
    options.read(true).write(true);
    if new {
        options.create_new(true);
    } else {
        options.create(true);
    }
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    options.open(path)
}

pub(crate) fn write_atomic(path: &Path, bytes: &[u8]) -> io::Result<()> {
    let id = NativeRandom
        .uuid()
        .ok_or_else(|| io::Error::other("Cannot generate a file id"))?;
    let temp = parent(path).join(format!(".vis-{id}.tmp"));
    let mut file = private_file(&temp, true)?;
    let result = (|| {
        file.write_all(bytes)?;
        file.sync_all()?;
        drop(file);
        fs::rename(&temp, path)
    })();
    if result.is_err() {
        let _ = fs::remove_file(temp);
    }
    result
}

pub(crate) fn lock(path: &Path) -> io::Result<File> {
    lock_mode(path, true)?.ok_or_else(|| io::Error::other("The file lock is not available"))
}

pub(crate) fn try_lock(path: &Path) -> io::Result<Option<File>> {
    lock_mode(path, false)
}

#[cfg(unix)]
fn lock_mode(path: &Path, wait: bool) -> io::Result<Option<File>> {
    use std::os::fd::AsRawFd;
    let file = private_file(path, false)?;
    // Other Vis processes use a whole-file POSIX record lock, not flock(2).
    // SAFETY: this is a valid flock with all optional fields set to zero.
    let mut record: libc::flock = unsafe { std::mem::zeroed() };
    record.l_type = libc::F_WRLCK as _;
    record.l_whence = libc::SEEK_SET as _;
    let action = if wait { libc::F_SETLKW } else { libc::F_SETLK };
    loop {
        // SAFETY: fd stays open and record exists for the entire call.
        if unsafe { libc::fcntl(file.as_raw_fd(), action, &record) } != -1 {
            return Ok(Some(file));
        }
        let err = io::Error::last_os_error();
        if !wait && matches!(err.raw_os_error(), Some(libc::EACCES | libc::EAGAIN)) {
            return Ok(None);
        }
        if err.kind() != io::ErrorKind::Interrupted {
            return Err(err);
        }
    }
}

#[cfg(not(unix))]
fn lock_mode(path: &Path, wait: bool) -> io::Result<Option<File>> {
    let file = private_file(path, false)?;
    if wait {
        file.lock()?;
    } else {
        match file.try_lock() {
            Ok(()) => (),
            Err(std::fs::TryLockError::WouldBlock) => return Ok(None),
            Err(std::fs::TryLockError::Error(err)) => return Err(err),
        }
    }
    Ok(Some(file))
}

pub(crate) fn token(path: &Path) -> io::Result<String> {
    pub(crate) fn read(path: &Path) -> io::Result<Option<String>> {
        match fs::read_to_string(path) {
            Ok(text) => Ok((!text.trim().is_empty()).then(|| text.trim().into())),
            Err(err) if err.kind() == io::ErrorKind::NotFound => Ok(None),
            Err(err) => Err(err),
        }
    }
    if let Some(token) = read(path)? {
        return Ok(token);
    }
    fs::create_dir_all(parent(path))?;
    let mut lock_path = path.as_os_str().to_owned();
    lock_path.push(".lock");
    let _lock = lock(Path::new(&lock_path))?;
    if let Some(token) = read(path)? {
        return Ok(token);
    }
    let token = NativeRandom
        .uuid()
        .ok_or_else(|| io::Error::other("Cannot generate gateway credentials"))?;
    write_atomic(path, token.as_bytes())?;
    Ok(token)
}

pub(crate) fn canonical_db(path: &Path) -> io::Result<PathBuf> {
    let mut result = PathBuf::new();
    for component in std::path::absolute(path)?.components() {
        match component {
            std::path::Component::ParentDir => {
                if result.parent().is_some() {
                    result.pop();
                }
            }
            _ => {
                result.push(component);
                if let Ok(actual) = result.canonicalize() {
                    result = actual;
                }
            }
        }
    }
    #[cfg(windows)]
    let result = registry_windows_path(result);
    Ok(result)
}

#[cfg(windows)]
fn registry_windows_path(path: PathBuf) -> PathBuf {
    use std::{
        ffi::OsString,
        path::{Component, Prefix},
    };
    let mut parts = path.components();
    let Some(Component::Prefix(prefix)) = parts.next() else {
        return path;
    };
    let mut result = PathBuf::from(match prefix.kind() {
        Prefix::VerbatimDisk(letter) => OsString::from(format!("{}:\\", char::from(letter))),
        Prefix::VerbatimUNC(server, share) => {
            let mut unc = OsString::from(r"\\");
            unc.push(server);
            unc.push(r"\");
            unc.push(share);
            unc.push(r"\");
            unc
        }
        _ => return path,
    });
    for component in parts.filter(|c| !matches!(c, Component::RootDir)) {
        if !matches!(component, Component::Normal(_)) {
            return path;
        }
        result.push(component.as_os_str());
    }
    result
}

#[cfg(all(test, windows))]
mod tests {
    use super::*;

    #[test]
    fn registry_does_not_hash_the_win32_verbatim_prefix() {
        let local = PathBuf::from(r"\\?\C:\work\vis.db");
        let network = PathBuf::from(r"\\?\UNC\server\share\vis.db");
        assert_eq!(registry_windows_path(local).as_os_str(), r"C:\work\vis.db");
        assert_eq!(
            registry_windows_path(network).as_os_str(),
            r"\\server\share\vis.db"
        );
    }
}

#[cfg(unix)]
pub(crate) fn pid_alive(pid: i64) -> bool {
    let Ok(pid) = libc::pid_t::try_from(pid) else {
        return false;
    };
    if pid <= 0 {
        return false;
    }
    // SAFETY: signal zero tests for the process and does not send a signal.
    unsafe {
        libc::kill(pid, 0) == 0 || io::Error::last_os_error().raw_os_error() == Some(libc::EPERM)
    }
}

#[cfg(windows)]
pub(crate) use vis_tools::jail::pid_alive;

/// The start time of process `pid` in Unix milliseconds, when the system tells it.
/// A different start time shows that the system reused a process ID.
#[cfg(target_os = "linux")]
pub(crate) fn pid_started_ms(pid: i64) -> Option<i64> {
    let stat = std::fs::read_to_string(format!("/proc/{pid}/stat")).ok()?;
    // The command name can hold spaces and parentheses; field 22 is the start time.
    let rest = stat.get(stat.rfind(')')?.checked_add(2)?..)?;
    let ticks: i64 = rest.split(' ').nth(19)?.parse().ok()?;
    let boot: i64 = std::fs::read_to_string("/proc/stat")
        .ok()?
        .lines()
        .find_map(|line| line.strip_prefix("btime "))?
        .trim()
        .parse()
        .ok()?;
    // SAFETY: sysconf reads a system constant and has no other effect.
    let hz = i64::from(i32::try_from(unsafe { libc::sysconf(libc::_SC_CLK_TCK) }).ok()?);
    boot.checked_mul(1000)?
        .checked_add(ticks.checked_mul(1000)?.checked_div(hz)?)
}

/// The start time of process `pid` in Unix milliseconds, when the system tells it.
/// A different start time shows that the system reused a process ID.
#[cfg(target_os = "macos")]
pub(crate) fn pid_started_ms(pid: i64) -> Option<i64> {
    let pid = libc::c_int::try_from(pid).ok()?;
    let mut info = std::mem::MaybeUninit::<libc::proc_bsdinfo>::zeroed();
    let size = libc::c_int::try_from(size_of::<libc::proc_bsdinfo>()).ok()?;
    // SAFETY: the buffer has the size that PROC_PIDTBSDINFO writes, and the call
    // writes at most `size` bytes into it.
    let written = unsafe {
        libc::proc_pidinfo(
            pid,
            libc::PROC_PIDTBSDINFO,
            0,
            info.as_mut_ptr().cast(),
            size,
        )
    };
    if written != size {
        return None;
    }
    // SAFETY: proc_pidinfo filled the whole structure, as `written` shows.
    let info = unsafe { info.assume_init() };
    let seconds = i64::try_from(info.pbi_start_tvsec).ok()?;
    let micros = i64::try_from(info.pbi_start_tvusec).ok()?;
    seconds.checked_mul(1000)?.checked_add(micros / 1000)
}

#[cfg(not(any(target_os = "linux", target_os = "macos")))]
pub(crate) fn pid_started_ms(_pid: i64) -> Option<i64> {
    None
}

/// This process, as its receipts and its automation runs name it.
pub(crate) fn this_owner() -> PendingOwner {
    static THIS: OnceLock<PendingOwner> = OnceLock::new();
    *THIS.get_or_init(|| PendingOwner {
        owner_pid: Some(i64::from(std::process::id())),
        owner_started_at: i64::try_from(crate::server::wall_ms()).ok(),
    })
}

/// Whether another process still has the work that `owner` saved. The system can give the ID of
/// a gateway that ended to a new process, after a boot or in a container also to this one. An
/// owner saves after its start, so a process that started later is not it.
pub(crate) fn has_live_owner(owner: PendingOwner) -> bool {
    // Linux gives the time of the boot in whole seconds.
    const INEXACT: i64 = 2_000;
    owner.owner_pid.is_some_and(|pid| {
        let times = owner.owner_started_at.zip(pid_started_ms(pid));
        let is_newer = |(saved, started): (i64, i64)| started > saved.saturating_add(INEXACT);
        pid != i64::from(std::process::id()) && !has_ended(pid) && !times.is_some_and(is_newer)
    })
}

/// Whether process `pid` ended. A process whose parent did not read its status yet ended too.
fn has_ended(pid: i64) -> bool {
    let ended = u32::try_from(pid).map(|pid| exit::wait(pid, Duration::ZERO));
    matches!(ended, Ok(Ok(true))) || !pid_alive(pid)
}

/// Wait until no other process has the work of `owners`.
pub(crate) async fn owners_end(owners: Vec<PendingOwner>) {
    for owner in owners {
        while has_live_owner(owner) {
            let pid = owner.owner_pid.and_then(|pid| u32::try_from(pid).ok());
            if let Some(Ok(ended)) = pid.map(exit::watch) {
                ended.wait().await;
            }
            // Only where the system does not tell the end of this process.
            if has_live_owner(owner) {
                tokio::time::sleep(Duration::from_secs(1)).await;
            }
        }
    }
}

#[cfg(not(any(unix, windows)))]
compile_error!("This platform does not provide native gateway process observation");

/// How to reach a running gateway. It has the token, so it has no `Debug`.
#[derive(PartialEq, Serialize, Deserialize)]
pub(crate) struct Entry {
    pub pid: i64,
    pub port: Option<u16>,
    pub host: Option<String>,
    pub secret: Option<String>,
    pub db: Option<String>,
    pub created_at: Option<u64>,
}

/// A daemon that a launcher started and that is not in the registry yet.
#[derive(Serialize, Deserialize)]
pub(crate) struct Boot {
    pub pid: i64,
    pub started_at: Option<u64>,
}

/// The record in the file `path`. `None` when there is none, or when it has another shape.
pub(crate) fn read<T: DeserializeOwned>(path: &Path) -> Option<T> {
    serde_json::from_slice(&fs::read(path).ok()?).ok()
}

pub(crate) struct Registry {
    path: PathBuf,
    lock_path: PathBuf,
    boot_path: PathBuf,
    entry: Entry,
}

impl Registry {
    pub(crate) fn new(
        home: &Path,
        db: &str,
        host: &str,
        port: u16,
        token: &str,
        now: u64,
    ) -> io::Result<Option<Self>> {
        if crate::store::backend::is_memory(db) {
            return Ok(None);
        }
        let db = canonical_db(Path::new(db))?;
        let db = db.to_string_lossy();
        let dir = home.join("gateway/registry");
        fs::create_dir_all(&dir)?;
        let key = sha256_hex(db.as_bytes());
        let registry = Self {
            path: dir.join(format!("{key}.json")),
            lock_path: dir.join(format!("{key}.registry.lock")),
            boot_path: dir.join(format!("{key}.boot.json")),
            entry: Entry {
                pid: std::process::id().into(),
                port: Some(port),
                host: Some(host.into()),
                secret: Some(token.into()),
                db: Some(db.into()),
                created_at: Some(now),
            },
        };
        registry.publish()?;
        Ok(Some(registry))
    }

    fn is_live_other(&self, current: &Entry) -> bool {
        current.pid != self.entry.pid && pid_alive(current.pid)
    }

    fn publish(&self) -> io::Result<()> {
        let _lock = lock(&self.lock_path)?;
        let current: Option<Entry> = read(&self.path);
        if current.is_some_and(|entry| self.is_live_other(&entry) && endpoint_listening(&entry)) {
            return Err(io::Error::new(
                io::ErrorKind::AddrInUse,
                "A gateway already serves this DB",
            ));
        }
        self.write_entry()?;
        let boot: Option<Boot> = read(&self.boot_path);
        if boot.is_some_and(|boot| boot.pid == self.entry.pid) {
            let _ = fs::remove_file(&self.boot_path);
        }
        Ok(())
    }

    fn write_entry(&self) -> io::Result<()> {
        write_atomic(&self.path, canonical_json_str(&self.entry).as_bytes())
    }

    /// The file has this entry, or the one of another live gateway.
    fn is_settled(&self) -> bool {
        let current: Option<Entry> = read(&self.path);
        current.is_some_and(|entry| entry == self.entry || self.is_live_other(&entry))
    }

    pub(crate) fn repair(&self) -> io::Result<()> {
        if self.is_settled() {
            return Ok(());
        }
        // A probe must still answer if another process owns the mutation lock.
        // The next probe or reap tries again after that process releases it.
        let Some(_lock) = try_lock(&self.lock_path)? else {
            return Ok(());
        };
        if self.is_settled() {
            return Ok(());
        }
        self.write_entry()
    }
}

impl Drop for Registry {
    fn drop(&mut self) {
        if let Ok(_lock) = lock(&self.lock_path)
            && read(&self.path).as_ref() == Some(&self.entry)
        {
            let _ = fs::remove_file(&self.path);
        }
    }
}

fn endpoint_listening(entry: &Entry) -> bool {
    let Some(host) = entry.host.as_deref() else {
        return false;
    };
    let Some(port) = entry.port.filter(|port| *port != 0) else {
        return false;
    };
    let host = match host_name(host) {
        "" | "0.0.0.0" => "127.0.0.1",
        "::" => "::1",
        h => h,
    };
    (host, port).to_socket_addrs().is_ok_and(|mut addrs| {
        addrs.any(|addr| TcpStream::connect_timeout(&addr, Duration::from_millis(400)).is_ok())
    })
}

#[cfg(all(test, any(target_os = "linux", target_os = "macos")))]
mod owner_tests {
    use super::*;

    #[test]
    fn a_process_that_started_after_the_work_was_saved_has_no_work() {
        let mut other = std::process::Command::new("sleep")
            .arg("60")
            .spawn()
            .unwrap();
        let pid = i64::from(other.id());
        let started = pid_started_ms(pid).expect("start time of a child");
        let owner = |pid, saved| PendingOwner {
            owner_pid: Some(pid),
            owner_started_at: saved,
        };
        let found = [Some(started + 100), None, Some(started - 60_000)]
            .map(|saved| has_live_owner(owner(pid, saved)));
        other.kill().unwrap();
        assert!(exit::wait(other.id(), Duration::from_secs(60)).unwrap());
        // Its parent did not read its status yet.
        let is_left = has_live_owner(owner(pid, Some(started)));
        other.wait().unwrap();
        assert_eq!((found, is_left), ([true, true, false], false));
        assert!(!has_live_owner(owner(pid, None)));
        let own = i64::from(std::process::id());
        assert!(!has_live_owner(owner(own, Some(i64::MAX))));
    }

    #[tokio::test]
    async fn the_end_of_an_owner_wakes_its_wait() {
        let mut other = std::process::Command::new("sleep")
            .arg("60")
            .spawn()
            .unwrap();
        let owner = PendingOwner {
            owner_pid: Some(i64::from(other.id())),
            owner_started_at: i64::try_from(crate::server::wall_ms()).ok(),
        };
        let mut ends = std::pin::pin!(owners_end(vec![owner, this_owner()]));
        let mut context = std::task::Context::from_waker(std::task::Waker::noop());
        assert!(ends.as_mut().poll(&mut context).is_pending());
        other.kill().unwrap();
        ends.await;
        other.wait().unwrap();
    }

    #[test]
    fn the_system_tells_the_start_of_a_process() {
        let pid = i64::from(std::process::id());
        let started = pid_started_ms(pid).expect("own start time");
        assert_eq!(pid_started_ms(pid), Some(started));
        let now = i64::try_from(
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_millis(),
        )
        .unwrap();
        assert!(
            started <= now && started > now - 86_400_000,
            "{started} {now}"
        );
    }
}
