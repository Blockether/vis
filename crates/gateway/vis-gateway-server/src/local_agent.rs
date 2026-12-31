//! One LOCAL installation, one private endpoint. The socket never carries a ticket.
mod peer;
use crate::client_proof::enrollment::Target;
use std::{
    fs, io,
    os::unix::fs::{FileTypeExt, MetadataExt, PermissionsExt},
    path::{Path, PathBuf},
};
use tokio::net::{UnixListener, UnixStream};
use vis_crypto::jws::SigningPair;

// The development HTTP gate alone is not evidence that every worker is isolated.
pub(crate) const ENABLED: bool = cfg!(test) && crate::DEVELOPMENT_IDENTITY;
const SOCKET: &str = "cli.sock";

pub(crate) struct Device {
    pub(crate) target: Target,
    pub(crate) keys: SigningPair,
}

fn denied() -> io::Error {
    io::ErrorKind::PermissionDenied.into()
}

fn path(root: &Path) -> io::Result<PathBuf> {
    if !ENABLED
        || crate::release_tag().is_some()
        || !root.is_absolute()
        || root.canonicalize()? != root
    {
        return Err(denied());
    }
    let meta = root.symlink_metadata()?;
    // SAFETY: geteuid has no preconditions.
    if !meta.is_dir() || meta.uid() != unsafe { libc::geteuid() } || meta.mode() & 0o077 != 0 {
        return Err(denied());
    }
    Ok(root.join(SOCKET))
}

fn identity(path: &Path) -> io::Result<(u64, u64)> {
    let meta = path.symlink_metadata()?;
    // SAFETY: geteuid has no preconditions.
    if !meta.file_type().is_socket()
        || meta.nlink() != 1
        || meta.uid() != unsafe { libc::geteuid() }
        || meta.mode() & 0o077 != 0
    {
        return Err(denied());
    }
    Ok((meta.dev(), meta.ino()))
}

pub(crate) async fn connect(root: &Path) -> io::Result<UnixStream> {
    let path = path(root)?;
    let before = identity(&path)?;
    let stream = UnixStream::connect(&path).await?;
    peer::verify(&stream)?;
    if identity(&path)? != before {
        return Err(denied());
    }
    Ok(stream)
}

pub(crate) struct Listener {
    socket: UnixListener,
    path: PathBuf,
    file: (u64, u64),
}
impl Drop for Listener {
    fn drop(&mut self) {
        if identity(&self.path).ok() == Some(self.file) {
            let _ = fs::remove_file(&self.path);
        }
    }
}
impl Listener {
    // Only the holder of the verified installation's exclusive lease may bind.
    pub(crate) fn bind(root: &Path) -> io::Result<Self> {
        let path = path(root)?;
        if path.try_exists()? {
            let file = identity(&path)?;
            match std::os::unix::net::UnixStream::connect(&path) {
                Err(error)
                    if error.kind() == io::ErrorKind::ConnectionRefused
                        && identity(&path)? == file =>
                {
                    fs::remove_file(&path)?
                }
                _ => return Err(denied()),
            }
        }
        let socket = UnixListener::bind(&path)?;
        fs::set_permissions(&path, fs::Permissions::from_mode(0o600))?;
        let file = identity(&path)?;
        Ok(Self { socket, path, file })
    }
    pub(crate) async fn accept(&self) -> io::Result<UnixStream> {
        loop {
            let (socket, _) = self.socket.accept().await?;
            if identity(&self.path)? != self.file {
                return Err(denied());
            }
            if peer::verify(&socket).is_ok() {
                return Ok(socket);
            }
        }
    }
}
