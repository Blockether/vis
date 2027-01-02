//! One LOCAL installation, one private endpoint. The socket never carries a ticket.
mod peer;
pub(crate) mod sdk;
use crate::client_proof::enrollment::Target;
use std::{
    fs, io,
    os::unix::fs::{FileTypeExt, MetadataExt, PermissionsExt},
    path::{Path, PathBuf},
};
use tokio::net::{UnixListener, UnixStream};
use vis_crypto::jws::SigningPair;

// Only the dedicated launcher and its matching CLI share this installation.
pub(crate) fn enabled(root: &Path) -> bool {
    let pin = option_env!("VIS_BUILD_IDENTITY_ROOT").map(Path::new);
    #[cfg(test)]
    let pin = pin.or(Some(root));
    admitted(root, pin, crate::DEVELOPMENT_IDENTITY, crate::release_tag())
}

fn admitted(root: &Path, pin: Option<&Path>, development: bool, tag: Option<&str>) -> bool {
    cfg!(any(target_arch = "x86_64", target_arch = "aarch64"))
        && development
        && tag.is_none()
        && root.is_absolute()
        && pin == Some(root)
}

#[cfg(any(target_arch = "x86_64", target_arch = "aarch64"))]
#[test]
fn only_the_pinned_development_installation_gets_an_agent() {
    let root = Path::new("/private/installation");
    let pin = Some(root);
    assert!(admitted(root, pin, true, None));
    assert!(!admitted(root, None, true, None));
    assert!(!admitted(Path::new("/other"), pin, true, None));
    assert!(!admitted(root, pin, false, None));
    assert!(!admitted(root, pin, true, Some("release")));
    let relative = Path::new("installation");
    assert!(!admitted(relative, Some(relative), true, None));
}
const SOCKET: &str = "cli.sock";

pub(crate) fn valid_alias(name: &str) -> bool {
    name != "local"
        && name.len() <= 31
        && name.as_bytes().first().is_some_and(u8::is_ascii_lowercase)
        && name
            .bytes()
            .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == b'-')
}

pub(crate) struct Device {
    pub(crate) remotes: crate::identity_files::protection::host::password::local::cli::RemoteVault,
    pub(crate) target: Target,
    pub(crate) keys: SigningPair,
}

fn denied() -> io::Error {
    io::ErrorKind::PermissionDenied.into()
}

fn path(root: &Path) -> io::Result<PathBuf> {
    if !enabled(root) || root.canonicalize()? != root {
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
