//! Host approval for descriptor environment requests.

use std::{
    collections::BTreeMap,
    ffi::OsString,
    path::{Path, PathBuf},
    process::Command,
};
use vis_contract::{
    env::{Var, is_own, is_refused},
    package::EnvironmentRequest,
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

pub(crate) use vis_contract::package::environment_name as valid_name;

fn requestable(name: &str) -> bool {
    valid_name(name) && safe_request(name)
}

/// The package descriptor validates the syntax independently of the deny list.
pub fn requestable_worker_env(name: &str) -> bool {
    /// The host gives these to each worker.
    const GIVEN: &[Var] = &[
        Var::Path,
        Var::Home,
        Var::TmpDir,
        Var::Temp,
        Var::Tmp,
        Var::AllProxy,
        Var::HttpProxy,
        Var::HttpsProxy,
        Var::NoProxy,
    ];
    safe_request(&name.to_ascii_uppercase()) && !is_own(name) && !is_refused(GIVEN, name.as_bytes())
}

fn safe_request(name: &str) -> bool {
    /// They hold a secret or a way to one, or they change how a program starts.
    const REFUSED: &[Var] = &[
        Var::NodeOptions,
        Var::DatabaseUrl,
        Var::SshAuthSock,
        Var::GpgAgentInfo,
    ];
    !blocked_env(name.as_bytes())
        && !is_refused(REFUSED, name.as_bytes())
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
    /// They make a loader, a C library or a shell run or read a file of the caller.
    const BLOCKED: &[Var] = &[
        Var::GconvPath,
        Var::LocPath,
        Var::NlsPath,
        Var::HostAliases,
        Var::ResolvHostConf,
        Var::BashEnv,
        Var::ShellFile,
        Var::ShellOpts,
        Var::BashOpts,
        Var::Ifs,
    ];
    let starts = |prefix: &[u8]| {
        name.get(..prefix.len())
            .is_some_and(|start| start.eq_ignore_ascii_case(prefix))
    };
    [b"DYLD_".as_slice(), b"LD_", b"BASH_FUNC_", b"PERL"]
        .into_iter()
        .any(starts)
        || is_refused(BLOCKED, name)
}
