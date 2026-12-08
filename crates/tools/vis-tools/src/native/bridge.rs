//! Local terminal input and output for a shell that the host already owns.

#[cfg(unix)]
use rustix::{
    event::{PollFd, PollFlags, poll},
    process::geteuid,
    termios::{OptionalActions, Termios, tcgetattr, tcsetattr},
};
use std::{
    fs::{self, File},
    io::{self, Read, Write},
    path::{Path, PathBuf},
};

#[cfg(windows)]
use std::os::windows::fs::FileExt;
#[cfg(unix)]
use std::{
    fs::DirBuilder,
    os::unix::{
        fs::{DirBuilderExt, FileExt, FileTypeExt, MetadataExt},
        net::{UnixListener, UnixStream},
    },
};
#[cfg(windows)]
use uds_windows::{UnixListener, UnixStream};
#[cfg(windows)]
mod terminal;
#[cfg(windows)]
pub use terminal::attach;

const REPLAY: u64 = 64 * 1024;
const MAX_CLIENTS: usize = 8;

pub fn directory(home: &Path) -> PathBuf {
    std::env::var_os("VIS_BRIDGE_DIR")
        .filter(|p| !p.is_empty())
        .map_or_else(|| home.join("bridge"), PathBuf::from)
}

fn suffix(id: &str) -> String {
    let slug: String = id
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || matches!(c, '_' | '-' | '.') {
                c
            } else {
                '_'
            }
        })
        .collect();
    format!("__{slug}.sock")
}

#[cfg(unix)]
fn owned_socket(path: &Path) -> Option<fs::Metadata> {
    let meta = path.symlink_metadata().ok()?;
    (meta.file_type().is_socket() && meta.uid() == geteuid().as_raw()).then_some(meta)
}

#[cfg(windows)]
fn owned_socket(path: &Path) -> Option<fs::Metadata> {
    let meta = path.symlink_metadata().ok()?;
    // Winsock creates an AF_UNIX reparse point. Connect checks the socket type.
    (!meta.is_dir() && !meta.file_type().is_symlink()).then_some(meta)
}

pub(super) struct Bridge {
    listener: UnixListener,
    #[cfg(unix)]
    path: PathBuf,
    log: File,
    clients: Vec<Client>,
    #[cfg(windows)]
    _socket: SocketPath,
}

struct Client {
    stream: UnixStream,
    cursor: u64,
    pending: Vec<u8>,
}

impl Bridge {
    pub(super) fn start(dir: &Path, generation: &str, id: &str, log: &Path) -> Option<Self> {
        // The displayed command must be safe to paste without shell quoting.
        if id.starts_with('-')
            || id.len() > 80
            || !id
                .bytes()
                .all(|c| c.is_ascii_alphanumeric() || b"_.-".contains(&c))
        {
            return None;
        }
        #[cfg(unix)]
        let log = {
            if !dir.exists() {
                DirBuilder::new().mode(0o700).create(dir).ok();
            }
            let meta = dir.symlink_metadata().ok()?;
            if !meta.is_dir() || meta.uid() != geteuid().as_raw() || meta.mode() & 0o077 != 0 {
                return None;
            }
            File::open(log).ok()?
        };
        #[cfg(windows)]
        let _dir = {
            let _parent = super::file_windows::open_dir(dir.parent()?).ok()?;
            if !dir.exists() {
                fs::create_dir(dir).ok();
            }
            super::file_windows::open_dir(dir).ok()?
        };
        #[cfg(windows)]
        let log = super::file_windows::read_regular(log).ok()?;
        let path = dir.join(format!("{generation}{}", suffix(id)));
        let listener = UnixListener::bind(&path).ok()?;
        let bridge = Self {
            listener,
            #[cfg(unix)]
            path,
            #[cfg(windows)]
            _socket: SocketPath(path),
            log,
            clients: Vec::new(),
        };
        bridge.listener.set_nonblocking(true).ok()?;
        Some(bridge)
    }

    pub(super) fn tick(&mut self, input: &mut dyn Write) {
        if let Ok((stream, _)) = self.listener.accept()
            && self.clients.len() < MAX_CLIENTS
            && stream.set_nonblocking(true).is_ok()
        {
            let cursor = self
                .log
                .metadata()
                .map_or(0, |meta| meta.len().saturating_sub(REPLAY));
            self.clients.push(Client {
                stream,
                cursor,
                pending: Vec::new(),
            });
        }
        self.clients
            .retain_mut(|client| client.transfer(&self.log, input).is_ok());
    }
}

#[cfg(unix)]
impl Drop for Bridge {
    fn drop(&mut self) {
        let _ = fs::remove_file(&self.path);
    }
}

#[cfg(windows)]
struct SocketPath(PathBuf);

#[cfg(windows)]
impl Drop for SocketPath {
    fn drop(&mut self) {
        // The listener has already closed by the time this field drops.
        let _ = fs::remove_file(&self.0);
    }
}

impl Client {
    fn transfer(&mut self, log: &File, input: &mut dyn Write) -> io::Result<()> {
        let mut bytes = [0; 4096];
        if self.pending.is_empty() {
            match self.stream.read(&mut bytes) {
                Ok(0) => return Err(io::ErrorKind::UnexpectedEof.into()),
                Ok(n) => self.pending.extend_from_slice(&bytes[..n]),
                Err(error) if transient(&error) => (),
                Err(error) => return Err(error),
            }
        }
        if !self.pending.is_empty() {
            match input.write(&self.pending) {
                Ok(n) => {
                    self.pending.drain(..n);
                }
                Err(error) if transient(&error) => (),
                Err(error) => return Err(error),
            }
        }
        #[cfg(unix)]
        let n = log.read_at(&mut bytes, self.cursor)?;
        #[cfg(windows)]
        let n = log.seek_read(&mut bytes, self.cursor)?;
        if n != 0 {
            match self.stream.write(&bytes[..n]) {
                Ok(sent) => self.cursor += sent as u64,
                Err(error) if transient(&error) => (),
                Err(error) => return Err(error),
            }
        }
        Ok(())
    }
}

fn transient(error: &io::Error) -> bool {
    matches!(
        error.kind(),
        io::ErrorKind::WouldBlock | io::ErrorKind::Interrupted
    )
}

fn find(dir: &Path, id: &str) -> Option<PathBuf> {
    let suffix = suffix(id);
    fs::read_dir(dir)
        .ok()?
        .filter_map(Result::ok)
        .filter(|entry| entry.file_name().to_string_lossy().ends_with(&suffix))
        .filter_map(|entry| {
            let path = entry.path();
            Some((owned_socket(&path)?.modified().ok()?, path))
        })
        .max()
        .map(|(_, path)| path)
}

#[cfg(unix)]
struct Terminal<'a>(&'a io::Stdin, Termios);

#[cfg(unix)]
impl Drop for Terminal<'_> {
    fn drop(&mut self) {
        let _ = tcsetattr(self.0, OptionalActions::Now, &self.1);
    }
}

/// The operator owns this terminal. Close only this socket on Ctrl-] or EOF.
#[cfg(unix)]
pub fn attach(dir: &Path, id: Option<&str>, socket: Option<&Path>) -> io::Result<bool> {
    let path = match socket {
        Some(path) => owned_socket(path).map(|_| path.to_owned()),
        None => id.and_then(|id| find(dir, id)),
    };
    let Some(path) = path else {
        return Ok(false);
    };
    let mut stream = match UnixStream::connect(&path) {
        Ok(stream) => stream,
        Err(error)
            if matches!(
                error.kind(),
                io::ErrorKind::NotFound | io::ErrorKind::ConnectionRefused
            ) =>
        {
            return Ok(false);
        }
        Err(error) => return Err(error),
    };
    let stdin = io::stdin();
    let mut out = io::stdout().lock();
    writeln!(
        out,
        "vis-agent: attached to {} — press Ctrl-] to detach (child keeps running).",
        path.display()
    )?;
    out.flush()?;
    let terminal = tcgetattr(&stdin).ok().map(|saved| {
        let mut raw = saved.clone();
        raw.make_raw();
        let _ = tcsetattr(&stdin, OptionalActions::Now, &raw);
        Terminal(&stdin, saved)
    });
    let mut input = stdin.lock();
    let mut bytes = [0; 4096];
    loop {
        let mut fds = [
            PollFd::new(&stream, PollFlags::IN),
            PollFd::new(&stdin, PollFlags::IN),
        ];
        match poll(&mut fds, None) {
            Err(rustix::io::Errno::INTR) => continue,
            result => {
                result?;
            }
        }
        let read_stream = !fds[0].revents().is_empty();
        let read_input = !fds[1].revents().is_empty();
        if read_stream {
            let n = stream.read(&mut bytes)?;
            if n == 0 {
                break;
            }
            out.write_all(&bytes[..n])?;
            out.flush()?;
        }
        if read_input {
            let n = input.read(&mut bytes)?;
            let end = bytes[..n].iter().position(|byte| *byte == 0x1d);
            stream.write_all(&bytes[..end.unwrap_or(n)])?;
            if n == 0 || end.is_some() {
                break;
            }
        }
    }
    drop(terminal);
    writeln!(out, "\r\nvis: detached.")?;
    Ok(true)
}
