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
use vis_guest::jail::files::{real_or_missing, resolve_rule};
use vis_policy::{HostPolicy, Method, Network, NetworkRule, Policy, Rule};

mod tool_caches;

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
        rules: items(net.get("rules").unwrap_or(&Value::Null))
            .filter_map(network_rule)
            .collect(),
    }
}

/// A method name that no request has: `access: none` refuses each method.
const NO_METHOD: &str = "-";

/// One `jail.network.rules` entry. `methods` wins over `access`.
fn network_rule(rule: &Value) -> Option<NetworkRule> {
    let host = rule.get("host")?.as_str()?.trim().to_owned();
    let preset: &[&str] = match rule.get("access").and_then(Value::as_str) {
        Some("read-only" | "readonly" | "ro") => &["GET", "HEAD", "OPTIONS"],
        Some("none" | "deny" | "closed") => &[NO_METHOD],
        Some(_) => &["*"],
        None => &[],
    };
    let listed: Vec<String> = strings(rule.get("methods").unwrap_or(&Value::Null))
        .map(str::to_owned)
        .collect();
    let methods = if listed.is_empty() {
        preset.iter().map(|m| (*m).to_owned()).collect()
    } else {
        listed
    };
    let allow = items(rule.get("allow").unwrap_or(&Value::Null))
        .filter_map(|row| {
            Some(Method {
                method: row.get("method")?.as_str()?.to_owned(),
                path: row.get("path").and_then(Value::as_str).map(str::to_owned),
            })
        })
        .collect();
    let ports = items(rule.get("ports").unwrap_or(&Value::Null))
        .filter_map(|v| u16::try_from(v.as_u64()?).ok())
        .collect();
    Some(NetworkRule {
        host,
        methods,
        ports,
        allow,
    })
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
    let entries = &raw["filesystem"]["roots"];
    if policy.enabled
        && let Some(id) =
            strings(&filesystem["allow"]).find(|id| !items(entries).any(|e| e["id"] == *id))
    {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            format!("jail.filesystem.allow names {id}, but no filesystem.roots entry has this ID."),
        ));
    }
    let state = real_or_missing(state)?;
    for declared in declared_roots(raw, root, home, policy.enabled)? {
        if !declared.search {
            policy.no_search.push(declared.path.clone());
        }
        if declared.read_only {
            policy.read_only.push(declared.path);
        } else {
            policy.read_write.push(declared.path);
        }
    }
    grant_user_cache(&mut policy, home, &state, &|name| env::var_os(name));
    if filesystem["tool_caches"] != false {
        grant_tool_caches(&mut policy, home, &state, &|name| env::var_os(name));
    }
    if !policy.read_only.contains(&state) && !policy.read_write.contains(&state) {
        policy.read_write.push(state.clone());
    }
    if !policy.no_search.contains(&state) {
        policy.no_search.push(state);
    }
    Ok(policy)
}

/// One `filesystem.roots` entry that applies on this host.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Declared {
    pub id: String,
    pub path: PathBuf,
    pub read_only: bool,
    pub search: bool,
    pub description: Option<String>,
    pub runtime_settings: Value,
}

/// The declared roots that mount on this host. With the jail on, only the
/// roots that `jail.filesystem.allow` names apply.
pub(crate) fn declared_roots(
    raw: &Value,
    root: &Path,
    home: &Path,
    jailed: bool,
) -> io::Result<Vec<Declared>> {
    let at = |pointer| raw.pointer(pointer).unwrap_or(&Value::Null);
    let allow = at("/jail/filesystem/allow");
    let wsl = cfg!(target_os = "linux")
        && fs::read_to_string("/proc/version")
            .is_ok_and(|s| s.to_ascii_lowercase().contains("microsoft"));
    let mut out = Vec::new();
    for entry in items(at("/filesystem/roots")) {
        let id = entry.get("id").unwrap_or(&Value::Null);
        if !mounted(entry, root, home, wsl)
            || jailed && !strings(allow).any(|allowed| id == allowed)
        {
            continue;
        }
        let field = |key| entry.get(key).unwrap_or(&Value::Null);
        let path = field("path").as_str().ok_or(io::ErrorKind::InvalidInput)?;
        let access = field("access")
            .as_str()
            .unwrap_or_default()
            .to_ascii_lowercase();
        out.push(Declared {
            id: id.as_str().unwrap_or_default().trim().to_owned(),
            path: real_or_missing(&expanded(path, root, home))?,
            read_only: matches!(access.as_str(), "read-only" | "readonly" | "ro"),
            search: field("search") != false,
            description: field("description")
                .as_str()
                .map(str::trim)
                .filter(|d| !d.is_empty())
                .map(str::to_owned),
            runtime_settings: field("runtime_settings").clone(),
        });
    }
    Ok(out)
}

/// The `Path` name of a declared root in a runtime: its `root_alias`, or
/// `<directory>_path`. A root with search off has a name only from an alias.
pub(crate) fn root_name(declared: &Declared, runtime: &str) -> Option<String> {
    if let Some(alias) = declared
        .runtime_settings
        .get(runtime)
        .and_then(|settings| settings.get("root_alias"))
        .and_then(Value::as_str)
    {
        return vis_config::root_alias_valid(alias).then(|| alias.to_owned());
    }
    if !declared.search {
        return None;
    }
    let stem = declared
        .path
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .filter(|name| !name.is_empty())
        .unwrap_or_else(|| declared.id.clone());
    let chars: Vec<char> = stem.chars().collect();
    let before = std::iter::once(None).chain(chars.iter().copied().map(Some));
    let after = chars
        .iter()
        .copied()
        .skip(1)
        .map(Some)
        .chain(std::iter::once(None));
    let mut snake = String::new();
    for ((c, before), after) in chars.iter().copied().zip(before).zip(after) {
        // `fooBar` and `HTTPServer` split before the capital that starts a word.
        if c.is_ascii_uppercase()
            && (before.is_some_and(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
                || before.is_some_and(|b| b.is_ascii_uppercase())
                    && after.is_some_and(|a| a.is_ascii_lowercase()))
        {
            snake.push('_');
        }
        snake.push(if c.is_ascii_alphanumeric() {
            c.to_ascii_lowercase()
        } else {
            '_'
        });
    }
    let words: Vec<&str> = snake.split('_').filter(|w| !w.is_empty()).collect();
    if words.is_empty() {
        return None;
    }
    let joined = words.join("_");
    let prefix = if joined.starts_with(|c: char| c.is_ascii_digit()) {
        "project_"
    } else {
        ""
    };
    let name = format!("{prefix}{joined}_path");
    (name != "project_root_path").then_some(name)
}

/// The built-in cache roots that `policy` grants, for the session access view.
pub(crate) fn builtin_roots(policy: &Policy, home: &Path) -> Vec<Value> {
    let env = |name: &str| env::var_os(name);
    std::iter::once(tool_caches::user_cache(home, &env))
        .chain(tool_caches::candidates(home, tool_caches::Os::HOST, &env))
        .filter_map(|cache| {
            let path = real_or_missing(&cache.path).ok()?;
            let mode = if policy.read_write.contains(&path) {
                "read-write"
            } else if policy.read_only.contains(&path) {
                "read-only"
            } else {
                return None;
            };
            Some(serde_json::json!({"path":path,"mode":mode,"source":"built-in"}))
        })
        .collect()
}

/// Add each built-in cache root that exists. A declared root keeps its own
/// access, and a deny rule that covers a cache removes its grant.
fn grant_tool_caches(
    policy: &mut Policy,
    home: &Path,
    state: &Path,
    env: &dyn Fn(&str) -> Option<std::ffi::OsString>,
) {
    let Ok(home) = real_or_missing(home) else {
        return;
    };
    for cache in tool_caches::candidates(&home, tool_caches::Os::HOST, env) {
        grant_cache(policy, &home, state, &cache);
    }
}

/// Grant the user cache folder, made when missing, even with `tool_caches` off.
/// Tools that follow XDG write there. A deny rule or a declared root still wins.
fn grant_user_cache(
    policy: &mut Policy,
    home: &Path,
    state: &Path,
    env: &dyn Fn(&str) -> Option<std::ffi::OsString>,
) {
    let Ok(home) = real_or_missing(home) else {
        return;
    };
    let cache = tool_caches::user_cache(&home, env);
    if home.is_dir()
        && let Err(error) = fs::create_dir_all(&cache.path)
    {
        cache_not_made(&cache.path, &error);
    }
    grant_cache(policy, &home, state, &cache);
}

/// Tell the gateway log that the user cache folder could not be made.
#[expect(clippy::print_stderr, reason = "the gateway log is standard error")]
fn cache_not_made(path: &Path, error: &io::Error) {
    eprintln!(
        "Cannot make the user cache folder {}: {error}",
        path.display()
    );
}

/// Grant one cache folder that exists and that no root or deny rule covers.
fn grant_cache(policy: &mut Policy, home: &Path, state: &Path, cache: &tool_caches::Cache) {
    let Ok(path) = real_or_missing(&cache.path) else {
        return;
    };
    let declared = policy
        .read_write
        .iter()
        .chain(&policy.read_only)
        .any(|root| path.starts_with(root));
    let denied = policy
        .deny_read
        .iter()
        .chain(&policy.deny_write)
        .any(|rule| rule.covers(&path));
    if declared
        || denied
        || !path.is_dir()
        || !vis_policy::extension_grant_permitted(&path, home, state)
    {
        return;
    }
    policy.no_search.push(path.clone());
    if cache.read_only {
        policy.read_only.push(path);
    } else {
        policy.read_write.push(path);
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    #[test]
    fn a_root_with_search_off_is_marked_no_search() {
        let root = std::env::temp_dir();
        let raw = serde_json::json!({"filesystem":{"roots":[
            {"id":"books","path":"/vis-books","access":"read-only","search":false},
            {"id":"notes","path":"/vis-notes"}
        ]}});
        let policy = policy(&raw, &root, &root, &root.join("vis-state")).unwrap();
        assert_eq!(policy.no_search[0], PathBuf::from("/vis-books"));
        assert_eq!(policy.read_write[0], PathBuf::from("/vis-notes"));
    }

    fn temp_home(name: &str) -> PathBuf {
        let dir = std::env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(format!("vis-policy-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(dir.join("home")).unwrap();
        fs::create_dir_all(dir.join("state")).unwrap();
        fs::create_dir_all(dir.join("work")).unwrap();
        dir
    }

    #[test]
    fn the_state_directory_is_granted_and_skipped_by_default_search() {
        let dir = temp_home("state");
        let raw = serde_json::json!({"jail":{"enabled":true}});
        let policy = policy(
            &raw,
            &dir.join("work"),
            &dir.join("home"),
            &dir.join("state"),
        )
        .unwrap();
        assert!(policy.read_write.contains(&dir.join("state")));
        assert!(!policy.default_search(&dir.join("state/sessions")));
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn an_unknown_allow_id_names_the_id() {
        let dir = temp_home("allow");
        let raw = serde_json::json!({"jail":{"enabled":true,"filesystem":{"allow":["nope"]}}});
        let error = policy(
            &raw,
            &dir.join("work"),
            &dir.join("home"),
            &dir.join("state"),
        )
        .unwrap_err();
        assert!(error.to_string().contains("nope"), "{error}");
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn tool_caches_are_granted_only_when_they_exist_and_are_not_denied() {
        let dir = temp_home("caches");
        let (home, state, work) = (dir.join("home"), dir.join("state"), dir.join("work"));
        fs::create_dir_all(home.join(".npm")).unwrap();
        fs::create_dir_all(home.join(".rustup")).unwrap();
        fs::create_dir_all(dir.join("uv-cache")).unwrap();
        let env_uv = dir.join("uv-cache");
        let env = |name: &str| (name == "UV_CACHE_DIR").then(|| env_uv.clone().into_os_string());
        let granted = |raw: serde_json::Value| {
            let mut p = Policy {
                deny_read: strings(&raw["deny_read"])
                    .map(|t| resolve_rule(t, &work, &home).unwrap())
                    .collect(),
                deny_write: strings(&raw["deny_write"])
                    .map(|t| resolve_rule(t, &work, &home).unwrap())
                    .collect(),
                ..Policy::default()
            };
            grant_tool_caches(&mut p, &home, &state, &env);
            p
        };
        let p = granted(serde_json::json!({}));
        assert!(p.read_write.contains(&home.join(".npm")));
        assert!(
            p.read_write.contains(&env_uv),
            "UV_CACHE_DIR is a cache root"
        );
        assert!(p.read_only.contains(&home.join(".rustup")));
        assert!(
            !p.read_write.contains(&home.join(".cargo/registry")),
            "absent root"
        );
        assert!(
            !p.read_write.contains(&home.join(".cache/uv")),
            "the override replaces it"
        );
        for root in [home.join(".npm"), env_uv.clone(), home.join(".rustup")] {
            assert!(p.no_search.contains(&root));
        }
        let p = granted(serde_json::json!({"deny_read":["~/.npm"],"deny_write":["~/.rustup"]}));
        assert!(!p.read_write.contains(&home.join(".npm")));
        assert!(!p.read_only.contains(&home.join(".rustup")));
        assert!(p.read_write.contains(&env_uv));

        let raw = serde_json::json!({"jail":{"enabled":true}});
        let on = policy(&raw, &work, &home, &state).unwrap();
        assert!(on.read_write.contains(&home.join(".npm")));
        assert!(builtin_roots(&on, &home).contains(
            &serde_json::json!({"path":home.join(".npm"),"mode":"read-write","source":"built-in"})
        ));
        let raw = serde_json::json!({"jail":{"enabled":true,"filesystem":{"tool_caches":false}}});
        let off = policy(&raw, &work, &home, &state).unwrap();
        assert!(!off.read_write.contains(&home.join(".npm")));
        assert!(!off.read_only.contains(&home.join(".rustup")));
        let raw = serde_json::json!({
            "filesystem":{"roots":[{"id":"npm","path":"~/.npm","access":"read-only"}]},
            "jail":{"enabled":true,"filesystem":{"allow":["npm"]}}});
        let declared = policy(&raw, &work, &home, &state).unwrap();
        assert!(declared.read_only.contains(&home.join(".npm")));
        assert!(
            !declared.read_write.contains(&home.join(".npm")),
            "the declared access wins"
        );
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn the_user_cache_is_made_and_granted_even_with_tool_caches_off() {
        let dir = temp_home("user-cache");
        let (home, state, work) = (dir.join("home"), dir.join("state"), dir.join("work"));
        let raw = serde_json::json!({"jail":{"enabled":true,"filesystem":{"tool_caches":false}}});
        let p = policy(&raw, &work, &home, &state).unwrap();
        assert!(home.join(".cache").is_dir(), "made when missing");
        assert!(p.read_write.contains(&home.join(".cache")));
        assert!(p.no_search.contains(&home.join(".cache")));
        let mut p = Policy::default();
        let xdg = dir.join("xdg");
        let env = |name: &str| (name == "XDG_CACHE_HOME").then(|| xdg.clone().into_os_string());
        grant_user_cache(&mut p, &home, &state, &env);
        assert!(p.read_write.contains(&xdg), "XDG_CACHE_HOME moves it");
        let raw =
            serde_json::json!({"jail":{"enabled":true,"filesystem":{"deny_write":["~/.cache"]}}});
        let denied = policy(&raw, &work, &home, &state).unwrap();
        assert!(
            !denied.read_write.contains(&home.join(".cache")),
            "a deny rule wins"
        );
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn declared_roots_follow_when_optional_allow_and_name_rules() {
        let dir = temp_home("declared");
        let (home, work) = (dir.join("home"), dir.join("work"));
        for sub in ["MyLibrary", "reference", "npm-cache", "2024-data", "marker"] {
            fs::create_dir_all(home.join(sub)).unwrap();
        }
        let other_os = if cfg!(target_os = "macos") {
            "linux"
        } else {
            "macos"
        };
        let this_os = if cfg!(target_os = "macos") {
            "macos"
        } else {
            std::env::consts::OS
        };
        let raw = serde_json::json!({
            "filesystem":{"roots":[
                {"id":"lib","path":"~/MyLibrary","description":"Shared code."},
                {"id":"ref","path":"~/reference","access":"read-only",
                 "runtime_settings":{"demo":{"root_alias":"reference_path"}}},
                {"id":"npm","path":"~/npm-cache","search":false},
                {"id":"data","path":"~/2024-data"},
                {"id":"gated","path":"~/reference","when":{"exists":"~/no-marker"}},
                {"id":"here","path":"~/marker","when":{"exists":"~/marker","os":[this_os]}},
                {"id":"other","path":"~/marker","when":{"os":other_os}},
                {"id":"maybe","path":"~/absent","optional":true},
                {"id":"needed","path":"~/absent-too"},
                {"id":"unlisted","path":"~/reference"}
            ]},
            "jail":{"filesystem":{"allow":["lib","ref","npm","data","gated","here","other","maybe","needed"]}}
        });
        let roots = declared_roots(&raw, &work, &home, true).unwrap();
        let ids: Vec<_> = roots.iter().map(|r| r.id.as_str()).collect();
        assert_eq!(ids, ["lib", "ref", "npm", "data", "here", "needed"]);
        let names: Vec<_> = roots.iter().map(|r| root_name(r, "demo")).collect();
        assert_eq!(
            names,
            [
                Some("my_library_path".into()),
                Some("reference_path".into()),
                None,
                Some("project_2024_data_path".into()),
                Some("marker_path".into()),
                Some("absent_too_path".into()),
            ]
        );
        assert_eq!(
            root_name(&roots[1], "other-runtime"),
            Some("reference_path".into())
        );
        assert!(roots[1].read_only && !roots[0].read_only);
        assert_eq!(roots[0].description.as_deref(), Some("Shared code."));
        let unjailed = declared_roots(&raw, &work, &home, false).unwrap();
        assert!(unjailed.iter().any(|r| r.id == "unlisted"));
        let mut alias_on_hidden = roots[2].clone();
        alias_on_hidden.runtime_settings = serde_json::json!({"demo":{"root_alias":"npm_path"}});
        assert_eq!(root_name(&alias_on_hidden, "demo"), Some("npm_path".into()));
        alias_on_hidden.runtime_settings = serde_json::json!({"demo":{"root_alias":"Bad"}});
        assert_eq!(root_name(&alias_on_hidden, "demo"), None);
        fs::remove_dir_all(dir).unwrap();
    }

    /// Run `script` under the Seatbelt profile of `raw` and return its output.
    #[cfg(target_os = "macos")]
    fn jailed(raw: &serde_json::Value, dir: &Path, script: &str) -> String {
        use std::io::Read as _;
        let resources = std::env::var_os("VIS_JAIL_TEST_RESOURCES")
            .map(PathBuf::from)
            .expect("Set VIS_JAIL_TEST_RESOURCES to the pinned release resources.");
        let (home, work, state) = (dir.join("home"), dir.join("work"), dir.join("state"));
        let policy = policy(raw, &work, &home, &state).unwrap();
        let profile = policy
            .profile(std::slice::from_ref(&work), None, vis_policy::Egress::Off)
            .unwrap();
        let scratch = dir.join("jail");
        fs::create_dir_all(&scratch).unwrap();
        let jail = vis_guest::jail::Jail::load(&resources, &scratch).unwrap();
        let launcher = vis_guest::jail::Launcher::new(
            jail,
            {
                let profile = profile.clone();
                move |_: &vis_guest::native::LaunchPurpose| Ok(profile.clone())
            },
            dir.to_owned(),
            dir.to_owned(),
        );
        let mut command = std::process::Command::new("/bin/sh");
        command
            .current_dir(&work)
            .env("HOME", &home)
            .args(["-c", script]);
        let mut pipe = launcher.spawn_pipe(command, &profile).unwrap();
        pipe.child.wait().unwrap();
        let mut out = Vec::new();
        let mut chunk = [0; 4096];
        loop {
            match pipe.stdout.read(&mut chunk) {
                Ok(0) => break,
                Ok(n) => out.extend_from_slice(&chunk[..n]),
                Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => break,
                Err(e) => panic!("{e}"),
            }
        }
        String::from_utf8(out).unwrap()
    }

    #[test]
    #[cfg(target_os = "macos")]
    #[ignore = "needs the pinned macOS jail release resources"]
    fn seatbelt_children_get_tool_caches_and_obey_access_and_deny_rules() {
        let dir = temp_home("seatbelt");
        let home = dir.join("home");
        let work = dir.join("work");
        fs::create_dir_all(home.join(".npm")).unwrap();
        fs::create_dir_all(home.join("reference")).unwrap();
        fs::write(home.join("reference/book.txt"), "book").unwrap();
        fs::create_dir_all(work.join("deploy/production")).unwrap();
        fs::write(work.join("deploy/production/app.cfg"), "cfg").unwrap();
        fs::write(work.join(".env.local"), "SECRET=1").unwrap();
        let script = r#"
            try() { if ( eval "$1" ) >/dev/null 2>&1; then echo "$2=yes"; else echo "$2=no"; fi; }
            try 'printf x > "$HOME/.npm/cache-file"' npm_write
            try 'printf x > "$HOME/outside"' home_write
            try 'cat "$HOME/reference/book.txt"' reference_read
            try 'printf x > "$HOME/reference/new.txt"' reference_write
            try 'cat .env.local' env_read
            try 'cat deploy/production/app.cfg' production_read
            try 'printf x > deploy/production/new.cfg' production_write
            try 'printf x > ok.txt' root_write
        "#;
        let raw = serde_json::json!({
            "filesystem":{"roots":[
                {"id":"reference","path":"~/reference","access":"read-only"}
            ]},
            "jail":{"enabled":true,"filesystem":{
                "allow":["reference"],
                "deny_read":["**/.env*"],
                "deny_write":["deploy/production"]
            }}
        });
        let out = jailed(&raw, &dir, script);
        for line in [
            "npm_write=yes",
            "home_write=no",
            "reference_read=yes",
            "reference_write=no",
            "env_read=no",
            "production_read=yes",
            "production_write=no",
            "root_write=yes",
        ] {
            assert!(out.lines().any(|l| l == line), "{line}: {out}");
        }
        let mut off = raw.clone();
        off["jail"]["filesystem"]["tool_caches"] = false.into();
        let out = jailed(&off, &dir, script);
        assert!(out.lines().any(|l| l == "npm_write=no"), "{out}");
        let mut denied = raw.clone();
        denied["jail"]["filesystem"]["deny_write"] = serde_json::json!(["~/.npm"]);
        let out = jailed(&denied, &dir, script);
        assert!(out.lines().any(|l| l == "npm_write=no"), "{out}");
        fs::remove_dir_all(dir).unwrap();
    }
}
