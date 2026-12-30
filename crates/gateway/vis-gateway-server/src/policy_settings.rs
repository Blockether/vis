//! Resolve settings access checks against the native host policy ceiling.

#[cfg(windows)]
use crate::compat::fs::PermissionsExt;
use crate::host::extensions::package::SettingSlot;
use serde_json::Value;
#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;
use std::{
    env, fs, io,
    path::{Path, PathBuf},
};
use vis_contract::{
    config::{FilesystemRoot, NetworkAccess, RootAccess, Sandbox},
    env::Var,
};
use vis_gateway_core::{
    ApiError,
    services::{ApiFuture, SettingHost},
};
use vis_policy::{HostPolicy, Method, Network, NetworkRule, Policy, Rule};
use vis_tools::jail::files::{real_or_missing, resolve_rule};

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
    pub(crate) extensions: vis_codec::lock::Lock<std::sync::Weak<crate::host::runtime::Installed>>,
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
            user_home: vis_contract::env::home(),
        }
    }
}

fn accepts(
    state: &Path,
    home: &Path,
    root: &str,
    host: &Sandbox,
    desired: &Sandbox,
) -> Result<(), HostPolicy> {
    let root = real_or_missing(Path::new(root)).map_err(|_| HostPolicy)?;
    let ceiling = policy(host, &root, home, state).map_err(|_| HostPolicy)?;
    let candidate = policy(desired, &root, home, state).map_err(|_| HostPolicy)?;
    if ceiling.enabled && host.jail.network.rules != desired.jail.network.rules {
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
        target: vis_gateway_core::services::SettingTarget<'a>,
    ) -> ApiFuture<'a, vis_gateway_core::services::HostSettings> {
        let runtime = self.extensions.lock().upgrade();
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
        target: vis_gateway_core::services::SettingTarget<'a>,
        spec: &'a vis_config::SettingSpec,
        value: Option<Value>,
    ) -> ApiFuture<'a, ()> {
        #[derive(serde::Serialize)]
        struct WriteArguments<'a> {
            root: &'a str,
            value: Option<Value>,
        }
        let runtime = self.extensions.lock().upgrade();
        Box::pin(async move {
            let unavailable = || {
                ApiError::new(
                    503,
                    "setting-unavailable",
                    "The setting owner is not available",
                )
            };
            let root = target
                .root
                .filter(|_| target.scope == vis_contract::settings::SettingScope::Project)
                .ok_or_else(unavailable)?;
            let arguments = vis_contract::open::fields_of(WriteArguments { root, value });
            runtime
                .ok_or_else(unavailable)?
                .setting_call(target, spec, SettingSlot::Write, arguments)
                .await
                .map_err(|error| {
                    ApiError::new(
                        409,
                        "setting-not-saved",
                        format!("{} was not saved: {}", spec.label, error.message()),
                    )
                    .detail(|error| error.id = Some(spec.id.as_str().into()))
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
        target: vis_gateway_core::services::SettingTarget<'a>,
        spec: &'a vis_config::SettingSpec,
        old: &'a Value,
        new: &'a Value,
    ) -> ApiFuture<'a, ()> {
        #[derive(serde::Serialize)]
        struct ChangeArguments<'a> {
            id: &'a str,
            scope: vis_contract::settings::SettingScope,
            target_id: Option<&'a str>,
            old: &'a Value,
            new: &'a Value,
        }
        let runtime = self.extensions.lock().upgrade();
        Box::pin(async move {
            let Some(runtime) = runtime.filter(|_| spec.owner != "vis" && !spec.is_external) else {
                return Ok(());
            };
            let arguments = vis_contract::open::fields_of(ChangeArguments {
                id: &spec.id,
                scope: target.scope,
                target_id: target.id,
                old,
                new,
            });
            runtime
                .setting_call(target, spec, SettingSlot::OnChange, arguments)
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
        host: &'a Sandbox,
        desired: &'a Sandbox,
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

fn host_os(os: &str, wsl: bool) -> bool {
    os == env::consts::OS || os == "wsl" && wsl
}

fn mounted(entry: &FilesystemRoot, root: &Path, home: &Path, wsl: bool) -> bool {
    let exists = |path: &String| expanded(path, root, home).exists();
    let when = &entry.when;
    let systems = when.os.as_ref();
    systems.is_none_or(|systems| systems.iter().any(|os| host_os(os, wsl)))
        && when.exists.as_ref().is_none_or(exists)
        && (!entry.optional || entry.path.as_ref().is_some_and(exists))
}

fn expanded(value: &str, root: &Path, home: &Path) -> PathBuf {
    let path = Path::new(value.trim());
    if let Ok(tail) = path.strip_prefix("~") {
        home.join(tail)
    } else {
        root.join(path)
    }
}

fn denies_exec(
    names: &[String],
    root: &Path,
    home: &Path,
    env: &ReadVar<'_>,
) -> io::Result<Vec<Rule>> {
    let is_executable = |p: &Path| {
        fs::metadata(p).is_ok_and(|m| m.is_file() && m.permissions().mode() & 0o111 != 0)
    };
    // A list without a bare name does not wait for the `PATH` of the login shell.
    let path = std::cell::LazyCell::new(|| env(Var::Path).unwrap_or_default());
    names
        .iter()
        .flat_map(|name| {
            if name.starts_with(['/', '~']) {
                vec![expanded(name, root, home)]
            } else {
                env::split_paths(&*path)
                    .map(|p| root.join(p).join(name))
                    .filter(|p| is_executable(p))
                    .collect()
            }
        })
        .map(|p| Rule::literal(real_or_missing(&p)?).map_err(io::Error::other))
        .collect()
}

/// The network rules of `config`, without its filesystem grants.
fn network(config: &Sandbox) -> Network {
    let net = config.jail.network.clone();
    Network {
        inbound: net.inbound_ports,
        allowed_domains: net.allowed_domains,
        denied_domains: net.denied_domains,
        exclude_domains: net.exclude_domains,
        allow_private: net.allow_private,
        rules: net.rules.into_iter().map(network_rule).collect(),
    }
}

/// The network rules of the jailed extension workers, or `None` with the jail off. As for a
/// session, a project cannot relax the rules of the host.
#[cfg(unix)]
pub(crate) fn worker_network(
    config: &vis_config::Sandboxes,
) -> Result<Option<Network>, HostPolicy> {
    let gate = |config: &Sandbox| Policy {
        enabled: config.jail.enabled,
        network: network(config),
        ..Policy::default()
    };
    let session = gate(&config.session);
    gate(&config.host).require_bounded(&session, Path::new("/"))?;
    Ok(session.enabled.then_some(session.network))
}

/// A method name that no request has: `access: none` refuses each method.
const NO_METHOD: &str = "-";

/// One `jail.network.rules` entry. `methods` wins over `access`.
fn network_rule(rule: vis_contract::config::NetworkRule) -> NetworkRule {
    let preset: &[&str] = match rule.access {
        Some(NetworkAccess::ReadOnly) => &["GET", "HEAD", "OPTIONS"],
        Some(NetworkAccess::None) => &[NO_METHOD],
        Some(NetworkAccess::ReadWrite) => &["*"],
        None => &[],
    };
    let methods = if rule.methods.is_empty() {
        preset.iter().map(|m| (*m).to_owned()).collect()
    } else {
        rule.methods
    };
    let allow = rule.allow.into_iter().map(|row| Method {
        method: row.method,
        path: row.path,
    });
    NetworkRule {
        host: rule.host.trim().to_owned(),
        methods,
        ports: rule.ports,
        allow: allow.collect(),
    }
}

/// How a policy reads a variable of this process.
type ReadVar<'a> = dyn Fn(Var) -> Option<std::ffi::OsString> + 'a;

pub(crate) fn policy(
    config: &Sandbox,
    root: &Path,
    home: &Path,
    state: &Path,
) -> io::Result<Policy> {
    policy_with(config, root, home, state, &Var::os)
}

/// [`policy`] with the variables that `env` reads.
pub(crate) fn policy_with(
    config: &Sandbox,
    root: &Path,
    home: &Path,
    state: &Path,
    env: &ReadVar<'_>,
) -> io::Result<Policy> {
    let jail = &config.jail;
    let rules = |patterns: &[String]| {
        patterns
            .iter()
            .map(|text| resolve_rule(text.trim(), root, home))
            .collect::<io::Result<Vec<_>>>()
    };
    let mut policy = Policy {
        enabled: jail.enabled,
        keychain: jail.keychain,
        deny_read: rules(&jail.filesystem.deny_read)?,
        deny_write: rules(&jail.filesystem.deny_write)?,
        deny_exec: denies_exec(&jail.deny_exec, root, home, env)?,
        network: network(config),
        ..Policy::default()
    };
    let roots = &config.filesystem.roots;
    let mut allowed = jail.filesystem.allow.iter();
    if policy.enabled
        && let Some(id) = allowed.find(|id| !roots.iter().any(|root| root.id.as_ref() == Some(id)))
    {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            format!("jail.filesystem.allow names {id}, but no filesystem.roots entry has this ID."),
        ));
    }
    let state = real_or_missing(state)?;
    for declared in declared_roots(config, root, home, policy.enabled)? {
        if !declared.search {
            policy.no_search.push(declared.path.clone());
        }
        if declared.read_only {
            policy.read_only.push(declared.path);
        } else {
            policy.read_write.push(declared.path);
        }
    }
    grant_user_cache(&mut policy, home, &state, env);
    if jail.filesystem.tool_caches != Some(false) {
        grant_tool_caches(&mut policy, home, &state, env);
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
}

/// The declared roots that mount on this host. With the jail on, only the
/// roots that `jail.filesystem.allow` names apply.
pub(crate) fn declared_roots(
    config: &Sandbox,
    root: &Path,
    home: &Path,
    jailed: bool,
) -> io::Result<Vec<Declared>> {
    let allow = &config.jail.filesystem.allow;
    let wsl = cfg!(target_os = "linux")
        && fs::read_to_string("/proc/version")
            .is_ok_and(|s| s.to_ascii_lowercase().contains("microsoft"));
    let mut out = Vec::new();
    for entry in &config.filesystem.roots {
        let is_allowed = !jailed || entry.id.as_ref().is_some_and(|id| allow.contains(id));
        if !is_allowed || !mounted(entry, root, home, wsl) {
            continue;
        }
        let path = entry.path.as_ref().ok_or(io::ErrorKind::InvalidInput)?;
        let description = entry.description.as_deref().map(str::trim);
        out.push(Declared {
            id: entry.id.as_deref().unwrap_or_default().trim().to_owned(),
            path: real_or_missing(&expanded(path, root, home))?,
            read_only: entry.access == RootAccess::ReadOnly,
            search: entry.search != Some(false),
            description: description.filter(|d| !d.is_empty()).map(str::to_owned),
        });
    }
    Ok(out)
}

/// The built-in cache roots that `policy` grants, for the session access view.
pub(crate) fn builtin_roots(policy: &Policy, home: &Path) -> Vec<PathBuf> {
    tool_caches::user_caches(home, &Var::os)
        .into_iter()
        .chain(tool_caches::candidates(
            home,
            tool_caches::Os::HOST,
            &Var::os,
        ))
        .filter_map(|cache| {
            let path = real_or_missing(&cache.path).ok()?;
            let is_granted = policy.read_write.contains(&path) || policy.read_only.contains(&path);
            is_granted.then_some(path)
        })
        .collect()
}

/// Add each built-in cache root that exists. A declared root keeps its own
/// access, and a deny rule that covers a cache removes its grant.
fn grant_tool_caches(policy: &mut Policy, home: &Path, state: &Path, env: &ReadVar<'_>) {
    let Ok(home) = real_or_missing(home) else {
        return;
    };
    for cache in tool_caches::candidates(&home, tool_caches::Os::HOST, env) {
        let is_wanted = !cache.path.is_dir() && tool_caches::is_wanted(&cache, env);
        grant_cache(policy, &home, state, &cache, is_wanted);
    }
}

/// Grant the user cache folders, made when missing, even with `tool_caches` off.
/// Tools that follow XDG write there. A deny rule or a declared root still wins.
fn grant_user_cache(policy: &mut Policy, home: &Path, state: &Path, env: &ReadVar<'_>) {
    let Ok(home) = real_or_missing(home) else {
        return;
    };
    for cache in tool_caches::user_caches(&home, env) {
        if home.is_dir()
            && let Err(error) = fs::create_dir_all(&cache.path)
        {
            cache_not_made(&cache.path, &error);
        }
        grant_cache(policy, &home, state, &cache, false);
    }
}

/// Tell the gateway log that the user cache folder could not be made.
fn cache_not_made(path: &Path, error: &io::Error) {
    glog!(
        "Cannot make the user cache folder {}: {error}",
        path.display()
    );
}

/// Grant one cache folder that exists and that no root or deny rule covers. A missing folder
/// is made first when `is_wanted`.
fn grant_cache(
    policy: &mut Policy,
    home: &Path,
    state: &Path,
    cache: &tool_caches::Cache,
    is_wanted: bool,
) {
    // Most tools are not installed. Do not look for the parents of a folder that is not there.
    if !is_wanted && !cache.path.is_dir() {
        return;
    }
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
    if declared || denied || !vis_policy::extension_grant_permitted(&path, home, state) {
        return;
    }
    if is_wanted && let Err(error) = fs::create_dir_all(&path) {
        cache_not_made(&path, &error);
    }
    if !path.is_dir() {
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
    use serde_json::json;

    fn config(raw: Value) -> Sandbox {
        Sandbox::read(&raw).unwrap()
    }

    #[test]
    fn a_root_with_search_off_is_marked_no_search() {
        let root = std::env::temp_dir();
        let raw = config(json!({"filesystem":{"roots":[
            {"id":"books","path":"/vis-books","access":"read-only","search":false},
            {"id":"notes","path":"/vis-notes"}
        ]}}));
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
        let raw = config(json!({"jail":{"enabled":true}}));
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
        let raw = config(json!({"jail":{"enabled":true,"filesystem":{"allow":["nope"]}}}));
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
        let env = |var| (var == Var::UvCacheDir).then(|| env_uv.clone().into_os_string());
        let granted = |deny_read: &[&str], deny_write: &[&str]| {
            let rules = |texts: &[&str]| {
                let rules = texts.iter().map(|t| resolve_rule(t, &work, &home));
                rules.collect::<io::Result<_>>().unwrap()
            };
            let mut p = Policy {
                deny_read: rules(deny_read),
                deny_write: rules(deny_write),
                ..Policy::default()
            };
            grant_tool_caches(&mut p, &home, &state, &env);
            p
        };
        let p = granted(&[], &[]);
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
        let p = granted(&["~/.npm"], &["~/.rustup"]);
        assert!(!p.read_write.contains(&home.join(".npm")));
        assert!(!p.read_only.contains(&home.join(".rustup")));
        assert!(p.read_write.contains(&env_uv));

        let raw = config(json!({"jail":{"enabled":true}}));
        let on = policy(&raw, &work, &home, &state).unwrap();
        assert!(on.read_write.contains(&home.join(".npm")));
        assert!(builtin_roots(&on, &home).contains(&home.join(".npm")));
        let raw = config(json!({"jail":{"enabled":true,"filesystem":{"tool_caches":false}}}));
        let off = policy(&raw, &work, &home, &state).unwrap();
        assert!(!off.read_write.contains(&home.join(".npm")));
        assert!(!off.read_only.contains(&home.join(".rustup")));
        let raw = config(json!({
            "filesystem":{"roots":[{"id":"npm","path":"~/.npm","access":"read-only"}]},
            "jail":{"enabled":true,"filesystem":{"allow":["npm"]}}}));
        let declared = policy(&raw, &work, &home, &state).unwrap();
        assert!(declared.read_only.contains(&home.join(".npm")));
        assert!(
            !declared.read_write.contains(&home.join(".npm")),
            "the declared access wins"
        );
        fs::remove_dir_all(dir).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn the_cache_of_a_program_on_path_is_made_for_its_first_install() {
        let dir = temp_home("first-install");
        let (home, state, bin) = (dir.join("home"), dir.join("state"), dir.join("bin"));
        for folder in [&home, &state, &bin] {
            fs::create_dir_all(folder).unwrap();
        }
        for program in ["poetry", "lein"] {
            fs::write(bin.join(program), "").unwrap();
        }
        let env = |var| match var {
            Var::Path => Some(bin.clone().into_os_string()),
            Var::PoetryCacheDir => Some(home.join("poetry").into_os_string()),
            _ => None,
        };
        let mut p = Policy {
            deny_write: vec![resolve_rule("~/poetry", &dir, &home).unwrap()],
            ..Policy::default()
        };
        grant_tool_caches(&mut p, &home, &state, &env);
        let made = home.join(".lein/self-installs");
        assert!(made.is_dir() && p.read_write.contains(&made));
        assert!(p.read_only.contains(&home.join(".lein")));
        assert!(!home.join("poetry").exists(), "a deny rule makes nothing");
        assert!(!home.join(".npm").exists(), "npm is not on PATH");
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn the_user_cache_is_made_and_granted_even_with_tool_caches_off() {
        let dir = temp_home("user-cache");
        let (home, state, work) = (dir.join("home"), dir.join("state"), dir.join("work"));
        let raw = config(json!({"jail":{"enabled":true,"filesystem":{"tool_caches":false}}}));
        let p = policy(&raw, &work, &home, &state).unwrap();
        assert!(home.join(".cache").is_dir(), "made when missing");
        assert!(p.read_write.contains(&home.join(".cache")));
        assert!(p.no_search.contains(&home.join(".cache")));
        let mut p = Policy::default();
        let xdg = dir.join("xdg");
        let env = |var| (var == Var::XdgCacheHome).then(|| xdg.clone().into_os_string());
        grant_user_cache(&mut p, &home, &state, &env);
        assert!(p.read_write.contains(&xdg), "XDG_CACHE_HOME adds a folder");
        assert!(
            p.read_write.contains(&home.join(".cache")),
            "~/.cache stays granted beside XDG_CACHE_HOME"
        );
        let raw = config(json!({"jail":{"enabled":true,"filesystem":{"deny_write":["~/.cache"]}}}));
        let denied = policy(&raw, &work, &home, &state).unwrap();
        assert!(
            !denied.read_write.contains(&home.join(".cache")),
            "a deny rule wins"
        );
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn declared_roots_follow_when_optional_and_allow_rules() {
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
        let raw = config(json!({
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
        }));
        let roots = declared_roots(&raw, &work, &home, true).unwrap();
        let ids: Vec<_> = roots.iter().map(|r| r.id.as_str()).collect();
        assert_eq!(ids, ["lib", "ref", "npm", "data", "here", "needed"]);
        assert!(!roots[2].search);
        assert!(roots[1].read_only && !roots[0].read_only);
        assert_eq!(roots[0].description.as_deref(), Some("Shared code."));
        let unjailed = declared_roots(&raw, &work, &home, false).unwrap();
        assert!(unjailed.iter().any(|r| r.id == "unlisted"));
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn a_worker_keeps_the_network_rules_of_the_host() {
        let gate = |host: Value, session: Value| {
            let (host, session) = (config(host), config(session));
            worker_network(&vis_config::Sandboxes { host, session }).map_err(|_| "refused")
        };
        let closed =
            |domains: Value| json!({"jail":{"enabled":true,"network":{"denied_domains":domains}}});
        let network = gate(closed(json!(["a.example"])), closed(json!(["a.example"])));
        assert_eq!(network.unwrap().unwrap().denied_domains, ["a.example"]);
        // A project turns the jail off, or drops a rule of the host.
        let off = json!({"jail":{"enabled":false}});
        for session in [off.clone(), closed(json!([]))] {
            assert_eq!(gate(closed(json!(["a.example"])), session), Err("refused"));
        }
        assert_eq!(gate(json!({}), off), Ok(None));
    }

    #[test]
    fn an_access_word_expands_to_its_methods() {
        let raw = config(json!({"jail":{"network":{"rules":[
            {"host":" a.example ","access":"ro"},
            {"host":"b.example","access":"closed","allow":[{"method":"GET","path":"/x"}]},
            {"host":"c.example","access":"full"},
            {"host":"d.example","access":"none","methods":["PUT"]},
            {"host":"e.example"}
        ]}}}));
        let rules = network(&raw).rules;
        assert_eq!(rules[0].host, "a.example");
        let methods: Vec<_> = rules.iter().map(|rule| rule.methods.join(" ")).collect();
        assert_eq!(methods, ["GET HEAD OPTIONS", "-", "*", "PUT", ""]);
        assert_eq!(rules[1].allow[0].path.as_deref(), Some("/x"));
    }

    /// Run `script` under the Seatbelt profile of `raw` and return its output.
    #[cfg(target_os = "macos")]
    fn jailed(raw: &Value, dir: &Path, script: &str) -> String {
        use std::io::Read as _;
        let resources = std::env::var_os("VIS_JAIL_TEST_RESOURCES")
            .map(PathBuf::from)
            .expect("Set VIS_JAIL_TEST_RESOURCES to the pinned release resources.");
        let (home, work, state) = (dir.join("home"), dir.join("work"), dir.join("state"));
        let policy = policy(&config(raw.clone()), &work, &home, &state).unwrap();
        let profile = policy
            .profile(std::slice::from_ref(&work), None, vis_policy::Egress::Off)
            .unwrap();
        let scratch = dir.join("jail");
        fs::create_dir_all(&scratch).unwrap();
        let jail = vis_tools::jail::Jail::load(&resources, &scratch).unwrap();
        let launcher = vis_tools::jail::Launcher::new(
            jail,
            {
                let profile = profile.clone();
                move |_: &vis_tools::worker::host::LaunchPurpose| Ok(profile.clone())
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
        let raw = json!({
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
        denied["jail"]["filesystem"]["deny_write"] = json!(["~/.npm"]);
        let out = jailed(&denied, &dir, script);
        assert!(out.lines().any(|l| l == "npm_write=no"), "{out}");
        fs::remove_dir_all(dir).unwrap();
    }
}
