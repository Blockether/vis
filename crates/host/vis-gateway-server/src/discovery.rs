//! Stable credentials and the shared native daemon registry.

use crate::server::{NativeRandom, host_name};
use serde_json::{Value, json};
use std::{
    fs::{self, File, OpenOptions},
    io::{self, Write},
    net::{TcpStream, ToSocketAddrs},
    path::{Path, PathBuf},
    time::Duration,
};
use vis_codec::{
    etag::sha256_hex,
    wire::{canonical_json_str, parse_json},
};
use vis_gateway_core::ports::Random;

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
pub(crate) use vis_guest::jail::pid_alive;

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

/// Is the process that claimed work still the same running process? As in Vis
/// (`owner-alive?`), an unknown start time on either side does not count against it.
pub(crate) fn owner_alive(pid: i64, started_at: Option<i64>) -> bool {
    pid_alive(pid)
        && match (started_at, pid_started_ms(pid)) {
            (Some(saved), Some(now)) => saved == now,
            _ => true,
        }
}

#[cfg(not(any(unix, windows)))]
compile_error!("This platform does not provide native gateway process observation");

pub(crate) struct Registry {
    path: PathBuf,
    lock_path: PathBuf,
    boot_path: PathBuf,
    entry: Value,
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
            entry: json!({"db": db, "created_at": now, "pid": std::process::id(), "port": port, "host": host, "secret": token}),
        };
        registry.publish()?;
        Ok(Some(registry))
    }

    pub(crate) fn read(path: &Path) -> Value {
        fs::read_to_string(path)
            .ok()
            .and_then(|text| parse_json(&text))
            .unwrap_or_default()
    }

    fn owner_is_live(&self, current: &Value) -> bool {
        current["pid"] != self.entry["pid"] && current["pid"].as_i64().is_some_and(pid_alive)
    }

    fn publish(&self) -> io::Result<()> {
        let _lock = lock(&self.lock_path)?;
        let current = Self::read(&self.path);
        if self.owner_is_live(&current) && endpoint_listening(&current) {
            return Err(io::Error::new(
                io::ErrorKind::AddrInUse,
                "A gateway already serves this DB",
            ));
        }
        self.write_entry()?;
        if Self::read(&self.boot_path)["pid"] == self.entry["pid"] {
            let _ = fs::remove_file(&self.boot_path);
        }
        Ok(())
    }

    fn write_entry(&self) -> io::Result<()> {
        write_atomic(&self.path, canonical_json_str(&self.entry).as_bytes())
    }

    pub(crate) fn repair(&self) -> io::Result<()> {
        let current = Self::read(&self.path);
        if current == self.entry || self.owner_is_live(&current) {
            return Ok(());
        }
        // A probe must still answer if another process owns the mutation lock.
        // The next probe or reap tries again after that process releases it.
        let Some(_lock) = try_lock(&self.lock_path)? else {
            return Ok(());
        };
        let current = Self::read(&self.path);
        if current == self.entry || self.owner_is_live(&current) {
            return Ok(());
        }
        self.write_entry()
    }
}

impl Drop for Registry {
    fn drop(&mut self) {
        if let Ok(_lock) = lock(&self.lock_path)
            && Self::read(&self.path) == self.entry
        {
            let _ = fs::remove_file(&self.path);
        }
    }
}

fn endpoint_listening(value: &Value) -> bool {
    let Some(host) = value["host"].as_str() else {
        return false;
    };
    let Some(port) = value["port"]
        .as_u64()
        .and_then(|p| u16::try_from(p).ok())
        .filter(|p| *p != 0)
    else {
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
    fn a_reused_process_id_is_not_the_owner() {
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
        assert!(owner_alive(pid, Some(started)));
        assert!(owner_alive(pid, None));
        assert!(!owner_alive(pid, Some(started - 1000)));
    }
}
