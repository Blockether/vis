//! Host approval for descriptor environment requests.

use crate::runtime::package::EnvironmentRequest;
use std::{
    collections::BTreeMap,
    ffi::OsString,
    path::{Path, PathBuf},
    process::Command,
};

/// The host must give these paths read-only access and deny writes in its jail.
#[derive(Default)]
pub struct PackageEnvironment {
    values: BTreeMap<String, Option<OsString>>,
    read_only: Vec<PathBuf>,
}

impl std::fmt::Debug for PackageEnvironment {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("PackageEnvironment")
            .finish_non_exhaustive()
    }
}

impl PackageEnvironment {
    pub(crate) fn resolve(
        requests: &[EnvironmentRequest],
        home: &Path,
        vis_home: &Path,
        mut approved: impl FnMut(&str) -> Option<OsString>,
    ) -> Self {
        let mut requested = BTreeMap::new();
        for request in requests {
            *requested.entry(request.name.as_str()).or_insert(false) |= request.read == Some(true);
        }
        let mut grants = Self::default();
        for (name, read) in requested {
            let value = requestable(name).then(|| approved(name)).flatten();
            let value = if read {
                value.and_then(|value| {
                    let directory = read_directory(Path::new(&value), home, vis_home)?;
                    if !grants.read_only.contains(&directory) {
                        grants.read_only.push(directory.clone());
                    }
                    Some(directory.into_os_string())
                })
            } else {
                value
            };
            grants.values.insert(name.to_owned(), value);
        }
        grants
    }

    /// Apply only after the jail policy accepts every path in `read_only`.
    pub fn apply(&self, command: &mut Command) {
        for (name, value) in &self.values {
            if let Some(value) = value {
                command.env(name, value);
            } else {
                command.env_remove(name);
            }
        }
    }

    pub fn read_only(&self) -> &[PathBuf] {
        &self.read_only
    }
}

fn read_directory(value: &Path, home: &Path, vis_home: &Path) -> Option<PathBuf> {
    if !value.is_absolute() {
        return None;
    }
    let path = value.canonicalize().ok()?;
    let home = home.canonicalize().ok()?;
    let vis_home = vis_home.canonicalize().ok()?;
    (path.parent().is_some()
        && path.is_dir()
        && !home.starts_with(&path)
        && !vis_home.starts_with(&path)
        && !path.starts_with(&vis_home))
    .then_some(path)
}

pub(crate) use crate::runtime::package::environment_name as valid_name;

fn requestable(name: &str) -> bool {
    valid_name(name) && safe_request(name)
}

/// The package descriptor validates the syntax independently of the deny list.
pub fn requestable_worker_env(name: &str) -> bool {
    let name = name.to_ascii_uppercase();
    safe_request(&name)
        && !name.starts_with("VIS_")
        && !matches!(
            name.as_str(),
            "PATH"
                | "HOME"
                | "TMPDIR"
                | "TEMP"
                | "TMP"
                | "ALL_PROXY"
                | "HTTP_PROXY"
                | "HTTPS_PROXY"
                | "NO_PROXY"
        )
}

fn safe_request(name: &str) -> bool {
    !blocked_env(name.as_bytes())
        && !matches!(
            name,
            "NODE_OPTIONS" | "DATABASE_URL" | "SSH_AUTH_SOCK" | "GPG_AGENT_INFO"
        )
        && ![
            "PASSWORD",
            "PASSWD",
            "PASSPHRASE",
            "SECRET",
            "TOKEN",
            "AUTHORIZATION",
            "COOKIE",
            "OTP",
            "APIKEY",
            "API_KEY",
            "PRIVATEKEY",
            "PRIVATE_KEY",
            "ACCESSKEY",
            "ACCESS_KEY",
            "CREDENTIAL",
        ]
        .iter()
        .any(|part| name.contains(part))
}

pub fn blocked_env(name: &[u8]) -> bool {
    let key = name.to_ascii_uppercase();
    [b"DYLD_".as_slice(), b"LD_", b"BASH_FUNC_", b"PERL"]
        .iter()
        .any(|prefix| key.starts_with(prefix))
        || matches!(
            key.as_slice(),
            b"GCONV_PATH"
                | b"LOCPATH"
                | b"NLSPATH"
                | b"HOSTALIASES"
                | b"RESOLV_HOST_CONF"
                | b"BASH_ENV"
                | b"ENV"
                | b"SHELLOPTS"
                | b"BASHOPTS"
                | b"IFS"
                | b"VIS_PYTHON_INFO"
                | b"VIS_SEATBELT_ACTIVE"
        )
}
