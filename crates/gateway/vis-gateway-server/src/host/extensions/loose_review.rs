//! Validate the source and grants of a discovered extension.

use super::approval;
use crate::server::Canonical;
use serde_json::Value;
use std::{
    collections::BTreeSet,
    fs,
    io::{self, Read},
    path::{Path, PathBuf},
    sync::Mutex,
};
use vis_codec::etag::sha256_hex;
use vis_contract::{
    env::{Var, is_own, is_refused},
    worker::DISCOVER_BYTES,
};

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Identity {
    pub path: PathBuf,
    pub source_digest: String,
    pub runtime_digest: String,
    pub extension: String,
}

type Request = (String, String);

fn refuse(message: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidInput, message)
}

pub(crate) mod worker;

impl Identity {
    pub fn source_current(&self) -> bool {
        self.path.canonical().is_ok_and(|path| path == self.path)
            && (|| {
                let mut bytes = vec![];
                approval::open_regular(&self.path)?
                    .take((DISCOVER_BYTES + 1) as u64)
                    .read_to_end(&mut bytes)?;
                Ok::<_, io::Error>(
                    bytes.len() <= DISCOVER_BYTES && sha256_hex(&bytes) == self.source_digest,
                )
            })()
            .unwrap_or(false)
    }

    pub fn checked(&self, user: &Path, home: &Path, kind: &str, name: &str) -> io::Result<Request> {
        let valid = !name.is_empty()
            && name.chars().count() <= 1024
            && !name.chars().any(|c| c.is_ascii_control())
            && match kind {
                "exec" => program_name(name),
                "env" => env_name(name),
                "network" | "proxy" => endpoint(name),
                "write" => self.write_path(user, home, name).is_ok(),
                _ => false,
            };
        if !valid {
            return Err(refuse("Invalid loose extension access request."));
        }
        Ok((kind.into(), name.into()))
    }

    pub fn write_path(&self, user: &Path, home: &Path, name: &str) -> io::Result<PathBuf> {
        let path = Path::new(name);
        let directory = self
            .path
            .parent()
            .ok_or_else(|| refuse("Use a loose extension directory."))?;
        let canonical = path.canonical()?;
        if canonical.as_os_str() != path.as_os_str()
            || path.starts_with(home)
            || path.starts_with(directory)
            || directory.starts_with(path)
            || !vis_policy::extension_grant_permitted(path, user, home)
            || !(path.is_file() || path.is_dir())
        {
            return Err(refuse(
                "Use an existing, canonical path outside the source directory and Vis home.",
            ));
        }
        Ok(canonical)
    }
}

pub(super) fn program_name(name: &str) -> bool {
    name.len() <= 128
        && name
            .bytes()
            .next()
            .is_some_and(|b| b.is_ascii_alphanumeric() || b == b'_')
        && name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"_.+-".contains(&b))
}

fn env_name(name: &str) -> bool {
    /// The names that the worker of an extension sets itself.
    const REFUSED: &[Var] = &[
        Var::Path,
        Var::Home,
        Var::User,
        Var::Shell,
        Var::TmpDir,
        Var::Pwd,
        Var::HttpProxy,
        Var::HttpsProxy,
        Var::AllProxy,
        Var::NoProxy,
    ];
    !is_own(name)
        && !vis_tools::worker::host::blocked_env(name.as_bytes())
        && !is_refused(REFUSED, name.as_bytes())
        && name.len() <= 128
        && name
            .bytes()
            .next()
            .is_some_and(|b| b.is_ascii_alphabetic() || b == b'_')
        && name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
}

fn endpoint(name: &str) -> bool {
    let Some((host, port)) = name.rsplit_once(':') else {
        return false;
    };
    if !(1..=5).contains(&port.len())
        || !port.bytes().all(|b| b.is_ascii_digit())
        || !port.parse::<u16>().is_ok_and(|port| port > 0)
    {
        return false;
    }
    if let Some(ip) = host
        .strip_prefix('[')
        .and_then(|host| host.strip_suffix(']'))
    {
        return (2..=45).contains(&ip.len())
            && ip.bytes().all(|b| b"0123456789abcdef:.".contains(&b));
    }
    let alnum = |b: u8| b.is_ascii_lowercase() || b.is_ascii_digit();
    host.len() <= 253
        && host.bytes().next().is_some_and(alnum)
        && host.bytes().all(|b| alnum(b) || matches!(b, b'.' | b'-'))
}

#[cfg(test)]
mod tests;
