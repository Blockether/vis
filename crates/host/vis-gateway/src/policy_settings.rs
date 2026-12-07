//! Resolve settings access checks against the native host policy ceiling.

#[cfg(windows)]
use crate::compat::fs::PermissionsExt;
use serde_json::Value;
#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;
use std::{
    env, fs, io,
    path::{Path, PathBuf},
};
use vis_core::{
    ApiError,
    services::{ApiFuture, SettingHost},
};
use vis_jail_native::files::{real_or_missing, resolve_rule};
use vis_policy::{HostPolicy, Network, Policy, Rule};

pub(crate) struct NativeSettingHost {
    state_home: PathBuf,
    user_home: Option<PathBuf>,
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    pub(crate) extensions: std::cell::RefCell<std::rc::Weak<crate::host::runtime::Installed>>,
}

impl NativeSettingHost {
    pub(crate) fn new(state_home: PathBuf) -> Self {
        Self {
            state_home,
            #[cfg(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            ))]
            extensions: Default::default(),
            user_home: env::var_os("HOME")
                .filter(|p| !p.is_empty())
                .map(PathBuf::from),
        }
    }
}

fn accepts(
    state: &Path,
    home: &Path,
    root: &str,
    host: &Value,
    desired: &Value,
) -> Result<(), HostPolicy> {
    let root = real_or_missing(Path::new(root)).map_err(|_| HostPolicy)?;
    let ceiling = policy(host, &root, home, state).map_err(|_| HostPolicy)?;
    let candidate = policy(desired, &root, home, state).map_err(|_| HostPolicy)?;
    if ceiling.enabled && host["jail"]["network"]["rules"] != desired["jail"]["network"]["rules"] {
        return Err(HostPolicy);
    }
    ceiling.require_bounded(&candidate, &root)
}

impl SettingHost for NativeSettingHost {
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn catalog<'a>(
        &'a self,
        target: vis_core::services::SettingTarget<'a>,
    ) -> ApiFuture<'a, vis_core::services::HostSettings> {
        let runtime = self.extensions.borrow().upgrade();
        Box::pin(async move {
            match runtime {
                Some(runtime) => Ok(runtime.setting_rows(target).await),
                None => Ok(Default::default()),
            }
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn write_external<'a>(
        &'a self,
        target: vis_core::services::SettingTarget<'a>,
        spec: &'a vis_config::SettingSpec,
        value: Option<Value>,
    ) -> ApiFuture<'a, ()> {
        let runtime = self.extensions.borrow().upgrade();
        Box::pin(async move {
            use serde_json::json;
            let unavailable = || {
                ApiError::new(
                    503,
                    "setting-unavailable",
                    "The setting owner is not available",
                )
            };
            let root = target
                .root
                .filter(|_| target.scope == "project")
                .ok_or_else(unavailable)?;
            let arguments = [
                ("root".into(), json!(root)),
                ("value".into(), value.unwrap_or_default()),
            ]
            .into_iter()
            .collect();
            runtime
                .ok_or_else(unavailable)?
                .setting_call(target, spec, "write", arguments)
                .await
                .map_err(|error| {
                    ApiError::new(
                        409,
                        "setting-not-saved",
                        format!(
                            "{} was not saved: {}",
                            spec.label,
                            error.envelope()["error"]["message"]
                                .as_str()
                                .unwrap_or_default()
                        ),
                    )
                    .extra("id", spec.id.as_str())
                })
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn changed<'a>(
        &'a self,
        target: vis_core::services::SettingTarget<'a>,
        spec: &'a vis_config::SettingSpec,
        old: &'a Value,
        new: &'a Value,
    ) -> ApiFuture<'a, ()> {
        let runtime = self.extensions.borrow().upgrade();
        Box::pin(async move {
            use serde_json::json;
            let Some(runtime) = runtime.filter(|_| spec.owner != "vis" && !spec.is_external) else {
                return Ok(());
            };
            let arguments = [
                ("id".into(), json!(spec.id)),
                ("scope".into(), json!(target.scope)),
                ("target_id".into(), json!(target.id)),
                ("old".into(), old.clone()),
                ("new".into(), new.clone()),
            ]
            .into_iter()
            .collect();
            runtime
                .setting_call(target, spec, "on_change", arguments)
                .await
        })
    }

    fn check_value<'a>(&'a self, id: &'a str, value: &'a Value) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            if id == "sound_presets" {
                crate::sound_settings::check_files(value)?;
            }
            Ok(())
        })
    }

    fn check_access<'a>(
        &'a self,
        root: &'a str,
        host: &'a Value,
        desired: &'a Value,
    ) -> ApiFuture<'a, ()> {
        let (state, home) = (self.state_home.clone(), self.user_home.clone());
        let (root, host, desired) = (root.to_owned(), host.clone(), desired.clone());
        Box::pin(async move {
            tokio::task::spawn_blocking(move || {
                accepts(
                    &state,
                    home.as_deref().ok_or(HostPolicy)?,
                    &root,
                    &host,
                    &desired,
                )
            })
            .await
            .unwrap_or(Err(HostPolicy))
            .map_err(|e| ApiError::new(400, "settings/host-policy", e.to_string()))
        })
    }
}

fn items(value: &Value) -> impl Iterator<Item = &Value> {
    value.as_array().into_iter().flatten()
}

fn strings(value: &Value) -> impl Iterator<Item = &str> {
    items(value).filter_map(Value::as_str)
}

fn host_os(os: &str, wsl: bool) -> bool {
    os == env::consts::OS || os == "wsl" && wsl
}

fn mounted(entry: &Value, root: &Path, home: &Path, wsl: bool) -> bool {
    let when = &entry["when"];
    if let Some(os) = when.get("os") {
        let applies = match os.as_str() {
            Some(os) => host_os(os, wsl),
            None => strings(os).any(|os| host_os(os, wsl)),
        };
        if !applies {
            return false;
        }
    }
    let exists = |path| expanded(path, root, home).exists();
    when["exists"].as_str().is_none_or(exists)
        && (entry["optional"] != true || entry["path"].as_str().is_some_and(exists))
}

fn expanded(value: &str, root: &Path, home: &Path) -> PathBuf {
    let path = Path::new(value.trim());
    if let Ok(tail) = path.strip_prefix("~") {
        home.join(tail)
    } else {
        root.join(path)
    }
}

fn denies_exec(value: &Value, root: &Path, home: &Path) -> io::Result<Vec<Rule>> {
    let is_executable = |p: &Path| {
        fs::metadata(p).is_ok_and(|m| m.is_file() && m.permissions().mode() & 0o111 != 0)
    };
    let path = env::var_os("PATH").unwrap_or_default();
    strings(value)
        .flat_map(|name| {
            if name.starts_with(['/', '~']) {
                vec![expanded(name, root, home)]
            } else {
                env::split_paths(&path)
                    .map(|p| root.join(p).join(name))
                    .filter(|p| is_executable(p))
                    .collect()
            }
        })
        .map(|p| Rule::literal(real_or_missing(&p)?).map_err(io::Error::other))
        .collect()
}

/// Extract the same configured host gate without loading filesystem grants.
pub(crate) fn network(raw: &Value) -> Network {
    let net = &raw["jail"]["network"];
    Network {
        inbound: items(&net["inbound_ports"])
            .filter_map(|v| u16::try_from(v.as_u64()?).ok())
            .collect(),
        allowed_domains: strings(&net["allowed_domains"])
            .map(str::to_owned)
            .collect(),
        denied_domains: strings(&net["denied_domains"]).map(str::to_owned).collect(),
        exclude_domains: strings(&net["exclude_domains"])
            .map(str::to_owned)
            .collect(),
        allow_private: net["allow_private"] == true,
        // Checked as raw config so even changes to an access preset are refused.
        rules: Vec::new(),
    }
}

pub(crate) fn policy(raw: &Value, root: &Path, home: &Path, state: &Path) -> io::Result<Policy> {
    let jail = &raw["jail"];
    let filesystem = &jail["filesystem"];
    let rules = |name| {
        strings(&filesystem[name])
            .map(|text| resolve_rule(text.trim(), root, home))
            .collect::<io::Result<Vec<_>>>()
    };
    let mut policy = Policy {
        enabled: jail["enabled"] == true,
        keychain: jail["keychain"] == true,
        deny_read: rules("deny_read")?,
        deny_write: rules("deny_write")?,
        deny_exec: denies_exec(&jail["deny_exec"], root, home)?,
        network: network(raw),
        ..Policy::default()
    };
    let entries = &raw["workspace"]["filesystem"];
    if policy.enabled
        && strings(&filesystem["allow"]).any(|id| !items(entries).any(|e| e["id"] == id))
    {
        return Err(io::ErrorKind::InvalidInput.into());
    }
    let wsl = cfg!(target_os = "linux")
        && fs::read_to_string("/proc/version")
            .is_ok_and(|s| s.to_ascii_lowercase().contains("microsoft"));
    let state = real_or_missing(state)?;
    for entry in items(entries) {
        if !mounted(entry, root, home, wsl)
            || policy.enabled && !strings(&filesystem["allow"]).any(|id| entry["id"] == id)
        {
            continue;
        }
        let path = entry["path"].as_str().ok_or(io::ErrorKind::InvalidInput)?;
        let path = real_or_missing(&expanded(path, root, home))?;
        let access = entry["access"]
            .as_str()
            .unwrap_or_default()
            .to_ascii_lowercase();
        if entry["search"] == false {
            policy.no_search.push(path.clone());
        }
        if matches!(access.as_str(), "read-only" | "readonly" | "ro") {
            policy.read_only.push(path);
        } else {
            policy.read_write.push(path);
        }
    }
    if !policy.read_only.contains(&state) && !policy.read_write.contains(&state) {
        policy.read_write.push(state);
    }
    Ok(policy)
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    #[test]
    fn a_root_with_search_off_is_marked_no_search() {
        let root = std::env::temp_dir();
        let raw = serde_json::json!({"workspace":{"filesystem":[
            {"id":"books","path":"/vis-books","access":"read-only","search":false},
            {"id":"notes","path":"/vis-notes"}
        ]}});
        let policy = policy(&raw, &root, &root, &root.join("vis-state")).unwrap();
        assert_eq!(policy.no_search, [PathBuf::from("/vis-books")]);
        assert_eq!(policy.read_write[0], PathBuf::from("/vis-notes"));
    }
}
