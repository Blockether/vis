use crate::{Caller, Error};
use serde_json::{Map, Value};
use std::{collections::BTreeMap, path::Path};
use vis_contract::runtime::FileErrorKind;

/// The host resolves configured environment values and secrets. Never put
/// source results in Activity, errors or the turn transcript.
pub trait Environment: Send {
    fn base(&self, caller: &Caller, cwd: &Path) -> Result<BTreeMap<String, String>, Error>;
    fn source(
        &self,
        caller: &Caller,
        cwd: &Path,
        name: &str,
        source: &str,
        args: &Map<String, Value>,
    ) -> Option<String>;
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
        env.get("PATH").map_or("/bin:/usr/bin", String::as_str)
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
        if vis_guest::native::blocked_env(key.as_bytes()) {
            return Err(refuse(
                key,
                "runs code before the process jail. No call may set it.",
            ));
        }
        let source = if let Some(args) = value.as_object() {
            Some(validate(key, args, refuse)?)
        } else {
            if value.is_array() {
                return Err(refuse(
                    key,
                    "value must be a string, number, boolean, source map, or null.",
                ));
            }
            None
        };
        checked.push((key, value, source));
    }
    for (key, value, source) in checked {
        let value = match source {
            Some(Source::Literal(value)) => Some(value),
            Some(Source::Port(source, args)) => {
                Some(port.source(caller, cwd, key, source, args).ok_or_else(|| {
                    refuse(key, &format!("the {source}: source resolved to no value."))
                })?)
            }
            None => scalar(value),
        };
        if let Some(value) = value {
            env.insert(key.into(), value);
        } else {
            env.remove(key);
        }
    }
    if request.environment == crate::ShellEnvironment::Replace {
        return Ok(env);
    }
    for (key, value) in [
        ("TERM", "xterm-256color"),
        ("PAGER", "cat"),
        ("GIT_PAGER", "cat"),
    ] {
        env.insert(key.into(), value.into());
    }
    if let Some(scratch) = scratch.and_then(Path::to_str) {
        let keys: &[&str] = if cfg!(windows) {
            &["TMPDIR", "VIS_SESSION_TMPDIR", "TEMP", "TMP"]
        } else {
            &["TMPDIR", "VIS_SESSION_TMPDIR"]
        };
        for &key in keys {
            env.insert(key.into(), scratch.into());
        }
    }
    Ok(env)
}

fn scalar(value: &Value) -> Option<String> {
    match value {
        Value::String(value) => Some(value.clone()),
        Value::Number(_) | Value::Bool(_) => Some(value.to_string()),
        _ => None,
    }
}

/// Where the value of a variable comes from.
enum Source<'a> {
    Literal(String),
    /// The host finds the value by the name of the source.
    Port(&'static str, &'a Map<String, Value>),
}

fn validate<'a>(
    key: &str,
    args: &'a Map<String, Value>,
    refuse: impl Fn(&str, &str) -> Error,
) -> Result<Source<'a>, Error> {
    let mut sources = ["env", "dotenv", "keychain", "command", "literal"]
        .into_iter()
        .filter(|s| args.contains_key(*s));
    let source = sources.next().filter(|source| sources.next().is_none() &&
        args.keys().all(|key| key == source || (*source == "keychain" && key == "account")))
        .ok_or_else(|| refuse(key, "a map value must name its source: exactly one of env, dotenv, keychain, command, or literal."))?;
    let value = args.get(source).unwrap_or(&Value::Null);
    if source == "literal"
        && let Some(value) = scalar(value)
    {
        return Ok(Source::Literal(value));
    }
    let non_blank = |v: &Value| v.as_str().is_some_and(|v| !v.trim().is_empty());
    let valid = match source {
        "command" => value
            .as_array()
            .is_some_and(|values| !values.is_empty() && values.iter().all(non_blank)),
        "literal" => false,
        "keychain" => {
            non_blank(value)
                && args
                    .get("account")
                    .is_none_or(|a| a.is_null() || a.is_string())
        }
        _ => non_blank(value),
    };
    if !valid {
        let reason = match source {
            "command" if value.is_string() => "command source must be a non-empty argv list of non-blank strings, not a shell string.".into(),
            "command" => "command source must be a non-empty argv list of non-blank strings.".into(),
            _ => format!("invalid {source} source value."),
        };
        return Err(refuse(key, &reason));
    }
    Ok(Source::Port(source, args))
}
