use crate::{Caller, Error};
use serde_json::Value;
use std::{collections::BTreeMap, path::Path};
use vis_contract::{
    env::Var,
    runtime::FileErrorKind,
    services::shell::{EnvSource, EnvValue},
};

/// The host resolves configured environment values and secrets. Never put
/// source results in Activity, errors or the turn transcript.
pub trait Environment: Send {
    fn base(&self, caller: &Caller, cwd: &Path) -> Result<BTreeMap<String, String>, Error>;
    /// The value that `source` gives for the variable `name`.
    ///
    /// # Errors
    /// The reason why it has no value. It never has a value of another variable.
    fn source(&self, caller: &Caller, name: &str, source: &EnvSource) -> Result<String, String>;
}

pub(crate) fn launch_error(error: &std::io::Error) -> Error {
    use std::io::ErrorKind;
    if error.kind() == ErrorKind::NotFound {
        Error::file(FileErrorKind::FileNotFoundError, error.to_string())
    } else if error.kind() == ErrorKind::PermissionDenied {
        Error::file(FileErrorKind::PermissionError, error.to_string())
    } else {
        Error::tool(error.to_string())
    }
}

/// Added niceness of each command, so builds and tests of agents yield to the gateway.
#[cfg(unix)]
pub(crate) const COMMAND_NICE: i32 = 10;

/// The jail requires an absolute executable. Search only the child PATH.
#[cfg(unix)]
fn program(
    name: &str,
    cwd: &Path,
    env: &BTreeMap<String, String>,
) -> Result<std::path::PathBuf, Error> {
    use std::os::unix::fs::PermissionsExt;
    let path = if name.contains('/') {
        // A single empty PATH component resolves relative to the child directory.
        ""
    } else {
        env.get(Var::Path.name())
            .map_or("/bin:/usr/bin", String::as_str)
    };
    let mut denied = false;
    for dir in std::env::split_paths(path) {
        let candidate = cwd.join(dir).join(name);
        if let Ok(meta) = candidate.metadata() {
            if meta.is_file() && meta.permissions().mode() & 0o111 != 0 {
                return Ok(candidate);
            }
            denied = true;
        }
    }
    Err(if denied {
        Error::file(FileErrorKind::PermissionError, "Program is not executable.")
    } else {
        Error::file(
            FileErrorKind::FileNotFoundError,
            crate::shell::PROGRAM_NOT_FOUND,
        )
    })
}

#[cfg(unix)]
pub(crate) fn command(
    request: &crate::ShellRequest,
    cwd: &Path,
    env: BTreeMap<String, String>,
) -> Result<std::process::Command, Error> {
    use std::process::Command;
    let mut cmd = if request.mode == crate::ShellMode::Program {
        let mut cmd = Command::new(program(&request.command, cwd, &env)?);
        cmd.args(&request.args);
        cmd
    } else {
        let mut cmd = Command::new("/bin/bash");
        cmd.args(bash_args(request));
        cmd
    };
    cmd.current_dir(cwd).env_clear().envs(env);
    Ok(cmd)
}

/// Bash arguments for a request. The words follow as `"$@"`, so no word is
/// quoted again; `$0` is `bash`.
#[cfg(unix)]
pub(crate) fn bash_args(request: &crate::ShellRequest) -> Vec<String> {
    let script = if request.args.is_empty() {
        request.command.clone()
    } else {
        format!("{} \"$@\"", request.command)
    };
    let mut args = vec!["--noprofile".into(), "--norc".into(), "-lc".into(), script];
    if !request.args.is_empty() {
        args.push("bash".into());
        args.extend(request.args.iter().cloned());
    }
    args
}

pub(crate) fn check_cwd(resolved: &str, expected: &str) -> Result<(), Error> {
    let changed = "The Bash working directory is no longer available.";
    if resolved != expected {
        return Err(Error::tool(changed));
    }
    match Path::new(resolved).metadata() {
        Ok(info) if info.is_dir() => Ok(()),
        Ok(_) => Err(Error::file(FileErrorKind::NotADirectoryError, changed)),
        Err(error) => Err(match error.kind() {
            std::io::ErrorKind::NotFound => Error::file(FileErrorKind::FileNotFoundError, changed),
            std::io::ErrorKind::NotADirectory => {
                Error::file(FileErrorKind::NotADirectoryError, changed)
            }
            _ => Error::tool(changed),
        }),
    }
}

pub(crate) fn resolve(
    port: &dyn Environment,
    caller: &Caller,
    cwd: &Path,
    request: &crate::ShellRequest,
    scratch: Option<&Path>,
) -> Result<BTreeMap<String, String>, Error> {
    let mut env = if request.environment == crate::ShellEnvironment::Inherit {
        port.base(caller, cwd)?
    } else {
        BTreeMap::new()
    };
    let refuse = |key: &str, reason: &str| Error::tool(format!("env {key}: {reason}"));
    let mut checked = Vec::new();
    for (name, value) in &request.env {
        let key = name.trim();
        let mut bytes = key.bytes();
        if !bytes
            .next()
            .is_some_and(|b| b.is_ascii_alphabetic() || b == b'_')
            || !bytes.all(|b| b.is_ascii_alphanumeric() || b == b'_')
        {
            return Err(refuse(
                &Value::String(key.into()).to_string(),
                "not an environment variable name.",
            ));
        }
        if crate::worker::host::blocked_env(key.as_bytes()) {
            return Err(refuse(
                key,
                "runs code before the process jail. No call may set it.",
            ));
        }
        checked.push((key, value));
    }
    for (key, value) in checked {
        let value = match value {
            EnvValue::Unset => {
                env.remove(key);
                continue;
            }
            EnvValue::Text(text) => text.clone(),
            EnvValue::From(source) => port
                .source(caller, key, source)
                .map_err(|reason| refuse(key, &reason))?,
        };
        env.insert(key.into(), value);
    }
    if request.environment == crate::ShellEnvironment::Replace {
        return Ok(env);
    }
    for (key, value) in [
        (Var::Term, "xterm-256color"),
        (Var::Pager, "cat"),
        (Var::GitPager, "cat"),
    ] {
        env.insert(key.into(), value.into());
    }
    if let Some(scratch) = scratch.and_then(Path::to_str) {
        let keys: &[Var] = if cfg!(windows) {
            &[Var::TmpDir, Var::SessionTmpDir, Var::Temp, Var::Tmp]
        } else {
            &[Var::TmpDir, Var::SessionTmpDir]
        };
        for &key in keys {
            env.insert(key.into(), scratch.into());
        }
    }
    Ok(env)
}
