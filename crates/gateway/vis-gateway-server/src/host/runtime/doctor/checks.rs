//! The host checks: system, mounts, providers, speech and foundation.

use super::{Get, Level, Message};
use serde::Deserialize;
use serde_json::Value;
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet},
    io,
    path::{Path, PathBuf},
};
use vis_config::ProviderConfig;
use vis_contract::{
    config::{ConfiguredProvider, Sandbox},
    foreign,
    open::or_default,
};

/// Byte counts with a space: `441 B`, `1.2 KB`, `150 KB`, `2.4 GB`.
pub(super) fn format_bytes(n: u64) -> String {
    const K: f64 = 1024.0;
    let (amount, unit) = match n as f64 {
        x if x >= K * K * K => (x / (K * K * K), "GB"),
        x if x >= K * K => (x / (K * K), "MB"),
        x if x >= K => (x / K, "KB"),
        _ => return format!("{n} B"),
    };
    if amount < 10.0 {
        format!("{amount:.1} {unit}")
    } else {
        format!("{amount:.0} {unit}")
    }
}

fn vis(level: Level, check: &'static str, message: String) -> Message {
    Message::new(level, "vis", Some(check), message)
}

/// The operating system as `os.name os.arch os.version`.
fn os_line() -> String {
    let arch = match (std::env::consts::OS, std::env::consts::ARCH) {
        ("macos", arch) => arch,
        (_, "x86_64") => "amd64",
        (_, arch) => arch,
    };
    let command = |program: &str, args: &[&str]| {
        std::process::Command::new(program)
            .args(args)
            .output()
            .ok()
            .and_then(|out| String::from_utf8(out.stdout).ok())
            .map(|text| text.trim().to_owned())
            .unwrap_or_default()
    };
    let (name, version) = match std::env::consts::OS {
        "macos" => ("Mac OS X".to_owned(), macos_version()),
        "linux" => (
            "Linux".to_owned(),
            std::fs::read_to_string("/proc/sys/kernel/osrelease")
                .map(|text| text.trim().to_owned())
                .unwrap_or_default(),
        ),
        "windows" => {
            let ver = command("cmd", &["/c", "ver"]);
            let build = ver
                .rsplit('.')
                .nth(1)
                .and_then(|part| part.parse::<u32>().ok())
                .unwrap_or_default();
            let name = if build >= 22000 {
                "Windows 11"
            } else {
                "Windows 10"
            };
            (name.to_owned(), "10.0".to_owned())
        }
        other => (other.to_owned(), String::new()),
    };
    format!("OS: {name} {arch} {version}")
}

/// The macOS product version, read without a subprocess (`sysctl` is not on
/// each PATH).
#[cfg(target_os = "macos")]
fn macos_version() -> String {
    let mut buffer = [0_u8; 64];
    let mut size = buffer.len();
    // SAFETY: the name is a NUL-terminated string, and the buffer and its size
    // are valid for the call to write.
    let status = unsafe {
        libc::sysctlbyname(
            c"kern.osproductversion".as_ptr(),
            buffer.as_mut_ptr().cast(),
            &raw mut size,
            std::ptr::null_mut(),
            0,
        )
    };
    if status != 0 {
        return String::new();
    }
    let text = buffer.get(..size).unwrap_or_default();
    String::from_utf8_lossy(text)
        .trim_end_matches('\0')
        .trim()
        .to_owned()
}

#[cfg(not(target_os = "macos"))]
fn macos_version() -> String {
    String::new()
}

/// The `system` lines. The gateway names its own build.
pub(super) fn system(db: &str) -> Vec<Message> {
    vec![
        vis(Level::Info, "system", os_line()),
        vis(
            Level::Info,
            "system",
            format!("Gateway: Rust {}", crate::release_version()),
        ),
        vis(Level::Info, "system", format!("DB path: {db}")),
    ]
}

/// The Linux jail needs a user namespace. Report a refusal with its fix.
pub(super) fn jail(
    namespaces: &vis_guest::jail::userns::Namespaces,
    landlock: bool,
) -> Option<Message> {
    let found = vis_guest::jail::userns::diagnose(namespaces, landlock)?;
    Some(vis(Level::Error, "jail", found.problem).fix(found.fix))
}

#[cfg(unix)]
pub(super) fn rootless_jail(config: &Sandbox, cwd: &Path, home: &Path) -> Vec<Message> {
    use std::os::unix::fs::FileTypeExt;

    let mut messages = vec![vis(
        Level::Info,
        "jail",
        "Linux rootless shell: no AF_UNIX endpoints, no /proc reads (ps is unavailable), and no explicit bind.".into(),
    )];
    if !config.jail.enabled {
        return messages;
    }
    let roots = crate::policy_settings::declared_roots(config, cwd, home, true).unwrap_or_default();
    for root in roots {
        if root
            .path
            .metadata()
            .is_ok_and(|meta| meta.file_type().is_socket())
        {
            messages.push(
                vis(
                    Level::Warn,
                    "jail",
                    format!(
                        "Linux rootless jail cannot grant the Unix socket {}.",
                        root.path.display()
                    ),
                )
                .fix("Enable user namespaces or turn off the shell jail."),
            );
        }
    }
    messages
}

fn host_os() -> &'static str {
    match std::env::consts::OS {
        "macos" => "macos",
        "windows" => "windows",
        "linux" => {
            let wsl = std::fs::read_to_string("/proc/version")
                .is_ok_and(|text| text.to_lowercase().contains("microsoft"));
            if wsl { "wsl" } else { "linux" }
        }
        _ => "unknown",
    }
}

fn expand_home(path: &str, user: &Path) -> PathBuf {
    match path.strip_prefix('~') {
        Some("") => user.to_owned(),
        Some(tail) if let Some(rest) = tail.strip_prefix('/') => user.join(rest),
        _ => PathBuf::from(path),
    }
}

/// One message for each configuration value that Vis rejects or ignores.
pub(super) fn config(notices: &[vis_config::Notice]) -> Vec<Message> {
    notices
        .iter()
        .map(|notice| match notice.severity {
            vis_config::Severity::Error => vis(Level::Error, "config", notice.to_string())
                .fix("Correct or remove the key. Vis does not apply an invalid value."),
            vis_config::Severity::Warning => vis(Level::Warn, "config", notice.to_string())
                .fix("Remove the key, or move it to a file where Vis reads it."),
        })
        .collect()
}

/// One message for each `filesystem.roots` root that did not mount as written.
pub(super) fn mounts(config: &Sandbox, cwd: &Path, user: &Path) -> Vec<Message> {
    let os = host_os();
    let exists = |path: &str| !path.is_empty() && cwd.join(expand_home(path, user)).exists();
    let runs_here = |names: &[String]| {
        let has = |os: &str| names.iter().any(|name| name == os);
        has(os) || os == "wsl" && has("linux")
    };
    let mut out = Vec::new();
    for entry in &config.filesystem.roots {
        let id = entry.id.as_deref().unwrap_or_default();
        let path = entry.path.as_deref().unwrap_or_default();
        let systems = entry.when.os.as_deref().filter(|names| !runs_here(names));
        let marker = entry.when.exists.as_deref().filter(|path| !exists(path));
        let (level, message, fix) = if let Some(names) = systems {
            (
                Level::Info,
                format!(
                    "filesystem root '{id}' is not mounted: when.os is {} and this host is {os}.",
                    names.join(", ")
                ),
                "Nothing to do — the root is meant for another platform.",
            )
        } else if let Some(marker) = marker {
            (
                Level::Info,
                format!(
                    "filesystem root '{id}' is not mounted: when.exists path {marker} does not exist."
                ),
                "Create that path, or drop the when.exists clause.",
            )
        } else if exists(path) {
            continue;
        } else if entry.optional {
            (
                Level::Info,
                format!("optional filesystem root '{id}' is not mounted: {path} does not exist."),
                "Create the path to mount it, or leave it optional.",
            )
        } else {
            (
                Level::Warn,
                format!("filesystem root '{id}' points at {path}, which does not exist."),
                "Create it, mark the entry optional: true, or gate it with a when: clause.",
            )
        };
        out.push(vis(level, "mounts", message).fix(fix));
    }
    out
}

fn provider_id(text: &str) -> Option<String> {
    let text = text.trim().trim_start_matches(':');
    (!text.is_empty()).then(|| text.to_owned())
}

/// The provider rows of `/v1/router`, as far as the check reads them.
#[derive(Deserialize)]
struct Fleet {
    providers: Vec<FleetRow>,
}

#[derive(Deserialize)]
struct FleetRow {
    id: String,
    #[serde(default, deserialize_with = "or_default")]
    models: Vec<FleetModel>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum FleetModel {
    Name(String),
    Row { name: String },
}

/// The models of each provider that a model picker shows: the router fleet of the running
/// gateway, else the configured providers.
fn fleet(config: &ProviderConfig, gateway: Option<&Get<'_>>) -> BTreeMap<String, BTreeSet<String>> {
    let answer = gateway.and_then(|get| get("/v1/router?probe=changed").ok());
    let Some(fleet) = answer.and_then(|answer| Fleet::deserialize(answer).ok()) else {
        let rows = config.providers.iter();
        let names = |row: &ConfiguredProvider| row.models.iter().map(|m| m.name.clone()).collect();
        return rows.map(|row| (row.id.clone(), names(row))).collect();
    };
    let name = |model| match model {
        FleetModel::Name(name) | FleetModel::Row { name } => name,
    };
    let rows = fleet.providers.into_iter();
    rows.map(|row| (row.id, row.models.into_iter().map(name).collect()))
        .collect()
}

/// Check that each router root in the configuration names a provider the picker shows.
pub(super) fn providers(config: &ProviderConfig, gateway: Option<&Get<'_>>) -> Vec<Message> {
    let named = |text: &Option<String>| text.as_deref().and_then(provider_id);
    let defaults = &config.default_models;
    let default =
        named(&defaults.default_provider).map(|id| ("default", id, &defaults.default_model));
    let fallback =
        named(&defaults.fallback_provider).map(|id| ("fallback", id, &defaults.fallback_model));
    let roles: Vec<_> = default.into_iter().chain(fallback).collect();
    if roles.is_empty() {
        return vec![];
    }
    let fleet = fleet(config, gateway);
    // Built-in provider registrations always have a detection function.
    let registered: BTreeMap<String, bool> = vis_llm_providers::presets::registered_ids()
        .into_iter()
        .map(|id| (id.to_owned(), true))
        .collect();
    let configured: BTreeSet<&String> = config.providers.iter().map(|row| &row.id).collect();
    let mut out = Vec::new();
    for (role, pid, model) in roles {
        let model = named(model);
        let message = match (fleet.get(&pid), &model) {
            (Some(models), Some(model)) if !models.is_empty() && !models.contains(model) => {
                vis(
                    Level::Warn,
                    "providers",
                    format!("{role} model '{model}' is not in provider '{pid}' catalog"),
                )
                .fix(format!(
                    "Known models: {}. Declare the model under providers -> {pid} -> models.",
                    models.iter().cloned().collect::<Vec<_>>().join(", ")
                ))
            }
            (Some(_), _) => vis(
                Level::Info,
                "providers",
                format!(
                    "{role} provider '{pid}' resolves{}",
                    model
                        .as_ref()
                        .map(|m| format!(" (model '{m}')"))
                        .unwrap_or_default()
                ),
            ),
            _ => match registered.get(&pid) {
                Some(false) => vis(
                    Level::Error,
                    "providers",
                    format!(
                        "{role} provider '{pid}' is registered by an extension but has no :provider/detect-fn, so it never enters the picker fleet and cannot be selected"
                    ),
                )
                .fix(format!(
                    "Add a non-interactive detection function that returns a credential or None, or declare '{pid}' under providers: in vis.yml."
                )),
                Some(true) => vis(
                    Level::Warn,
                    "providers",
                    format!(
                        "{role} provider '{pid}' is registered but its detect-fn found no credential, so it is hidden from the picker"
                    ),
                )
                .fix(format!(
                    "Authenticate it (vis-agent auth / provider login) or declare '{pid}' under providers: in vis.yml."
                )),
                None => {
                    let known = configured.iter().copied().chain(registered.keys());
                    let known: BTreeSet<&str> = known.chain(fleet.keys()).map(String::as_str).collect();
                    let head = if known.is_empty() {
                        "No provider is currently available. ".to_owned()
                    } else {
                        format!(
                            "Available: {}. ",
                            known.into_iter().collect::<Vec<_>>().join(", ")
                        )
                    };
                    vis(
                        Level::Error,
                        "providers",
                        format!(
                            "{role} provider '{pid}' is unknown: not in providers:, no preset, no extension registered it"
                        ),
                    )
                    .fix(format!(
                        "{head}Fix default_provider / fallback_provider in ~/.vis/config.yml — never the committed vis.yml."
                    ))
                }
            },
        };
        out.push(message);
    }
    out
}

/// The speech runtime line and the state of each automatic speech model.
pub(super) fn speech(gateway: Option<&Get<'_>>) -> Vec<Message> {
    let targets = [
        (
            "gigaam",
            "gigaam",
            "GigaAM ASR model",
            "/v1/voice/model?engine=gigaam-local",
        ),
        (
            "speech",
            "zonos",
            "ZONOS3-Mini speech voice",
            "/v1/speech/model?engine=zonos3-local",
        ),
    ];
    // One failed read hides every model state.
    let states: Option<Vec<String>> = gateway.and_then(|get| {
        targets
            .iter()
            .map(|(.., path)| {
                let state = get(path).map(foreign::view::<ModelState>)?;
                Ok(state.status.unwrap_or_else(|| "unavailable".into()))
            })
            .collect::<io::Result<_>>()
            .ok()
    });
    let mut out = vec![vis(
        Level::Info,
        "runtime",
        "Speech runtime: one built-in gateway subsystem".into(),
    )];
    for (index, (check, family, label, _)) in targets.into_iter().enumerate() {
        let state = states
            .as_ref()
            .and_then(|rows| rows.get(index))
            .map(String::as_str);
        out.push(if state == Some("ready") {
            vis(Level::Info, check, format!("{label}: ready in gateway"))
        } else {
            vis(
                Level::Warn,
                check,
                format!("{label}: {}", state.unwrap_or("gateway unavailable")),
            )
            .fix(format!(
                "Run `vis-agent speech models download --{family}`."
            ))
        });
    }
    out
}

fn foundation(level: Level, check: &'static str, message: String) -> Message {
    Message::new(level, "foundation-core", Some(check), message)
}

/// Report the stacked project guidance.
pub(super) fn agents(home: &Path, root: &Path) -> Vec<Message> {
    use vis_engine::prompt::GuidanceScope;
    let files = super::super::prompt_inspector::guidance(Some(home), Some(root));
    let Some(innermost) = files.last() else {
        return vec![
            foundation(
                Level::Warn,
                "agents-md",
                "No project guidance found (no AGENTS.md / CLAUDE.md at the session root, its ancestors, or ~/.vis).".into(),
            )
            .fix("Add `AGENTS.md` to your repo root with the rules / conventions you want vis to follow every turn."),
        ];
    };
    let bytes = files.iter().map(|file| file.body.len() as u64).sum();
    let message = if files.len() > 1 {
        format!(
            "Project guidance loaded from {} stacked files (user-global → ancestors → session root), {} total; innermost: {}",
            files.len(),
            format_bytes(bytes),
            innermost.path
        )
    } else {
        let source = match (innermost.scope, innermost.name.as_str()) {
            (GuidanceScope::Project, "AGENTS.md") => "repo",
            (GuidanceScope::Project, "CLAUDE.md") => "repo:claude-md-fallback",
            (GuidanceScope::Project, "AGENTS.local.md") => "agents-local-md",
            (GuidanceScope::Project, _) => "claude-local-md",
            (GuidanceScope::Global, _) => "global",
            (GuidanceScope::Ancestor, _) => "ancestor",
        };
        format!(
            "Project guidance loaded from {} ({}, source: {source})",
            innermost.path,
            format_bytes(bytes)
        )
    };
    vec![foundation(Level::Info, "agents-md", message)]
}

fn env_refs(value: &Value, out: &mut BTreeSet<String>) {
    match value {
        Value::String(text) => {
            let mut rest = text.as_str();
            while let Some((_, after)) = rest.split_once("${") {
                rest = after;
                let Some((name, tail)) = rest.split_once('}') else {
                    break;
                };
                let mut chars = name.chars();
                if chars
                    .next()
                    .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
                    && chars.all(|c| c.is_ascii_alphanumeric() || c == '_')
                {
                    out.insert(name.to_owned());
                    rest = tail;
                }
            }
        }
        Value::Object(map) => map.values().for_each(|item| env_refs(item, out)),
        Value::Array(items) => items.iter().for_each(|item| env_refs(item, out)),
        _ => (),
    }
}

/// The state of a speech model, as the gateway tells it.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ModelState {
    #[serde(deserialize_with = "foreign::filled")]
    status: Option<String>,
}

/// The providers of a configuration. Any of their texts can name a variable.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Providers {
    #[serde(deserialize_with = "foreign::values")]
    providers: Vec<Value>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Provider<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    id: Option<Cow<'a, str>>,
}

/// Each provider that still names an unset `${NAME}` after interpolation.
pub(super) fn provider_env(config: &Value) -> Vec<Message> {
    let mut gaps = BTreeMap::new();
    for provider in foreign::view::<Providers>(config).providers {
        let mut names = BTreeSet::new();
        env_refs(&provider, &mut names);
        let id = foreign::view::<Provider<'_>>(&provider).id;
        if let (Some(id), false) = (id.as_deref().and_then(provider_id), names.is_empty()) {
            gaps.insert(id, names.into_iter().collect::<Vec<_>>());
        }
    }
    gaps.into_iter()
        .map(|(id, vars)| {
            let verb = if vars.len() > 1 {
                " are not set"
            } else {
                " is not set"
            };
            foundation(
                Level::Warn,
                "provider-env",
                format!(
                    "can't use {id}: {}{verb} — the provider is configured but stays unusable",
                    vars.join(", ")
                ),
            )
            .fix(format!(
                "export {}, or remove the '{id}' provider from your config.",
                vars.join(" and ")
            ))
        })
        .collect()
}

/// The gateway has no SVG rasterizer. It reports that state.
pub(super) fn image_render() -> Message {
    foundation(
        Level::Warn,
        "image-render",
        "Image rendering unavailable: this build cannot rasterize an SVG, so attached .svg files are dropped.".into(),
    )
    .fix("Report this build (`vis-agent --version`) — a native binary needs the bundled `imaging` native library (libimaging_c) for its platform.")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_refused_jail_namespace_is_an_error_with_its_cause() {
        use vis_guest::jail::userns::Namespaces;
        let unavailable = Namespaces::Unavailable("cannot make a user namespace".into());
        let message = jail(&unavailable, false).unwrap();
        assert_eq!(message.level, Level::Error);
        assert_eq!(message.check, Some("jail"));
        assert!(message.message.contains("cannot make a user namespace"));
        assert!(
            message
                .remediation
                .unwrap()
                .contains("Run Vis on a Linux host or VM")
        );
        assert_eq!(jail(&Namespaces::Available, false), None);
        assert_eq!(jail(&unavailable, true), None);
    }

    #[cfg(unix)]
    #[test]
    fn rootless_doctor_names_configured_unix_sockets() {
        let root = Path::new("/tmp").join(format!("vis-doctor-socket-{}", std::process::id()));
        std::fs::create_dir(&root).unwrap();
        let socket = root.join("agent.sock");
        let listener = std::os::unix::net::UnixListener::bind(&socket).unwrap();
        let config = json!({
            "jail": {"enabled": true, "filesystem": {"allow": ["agent"]}},
            "filesystem": {"roots": [{"id": "agent", "path": socket}]}
        });
        let config = Sandbox::read(&config).unwrap();
        let messages = rootless_jail(&config, &root, &root);
        drop(listener);
        std::fs::remove_dir_all(root).unwrap();
        assert_eq!(messages[0].level, Level::Info);
        assert!(messages[0].message.contains("AF_UNIX"));
        assert!(messages[0].message.contains("/proc"));
        assert_eq!(messages[1].level, Level::Warn);
        assert!(messages[1].message.contains("agent.sock"));
    }

    use serde_json::json;

    #[test]
    fn mount_messages_name_each_root_that_did_not_mount() {
        let base = std::env::temp_dir().canonicalize().unwrap();
        let config = json!({"filesystem":{"roots":[
            {"id":"here","path":"."},
            {"id":"other","path":"/x","when":{"os":["plan9"]}},
            {"id":"gated","path":".","when":{"exists":"/no/such/marker"}},
            {"id":"maybe","path":"/no/such/optional","optional":true},
            {"id":"gone","path":"/no/such/root"}
        ]}});
        let config = Sandbox::read(&config).unwrap();
        let rows: Vec<_> = mounts(&config, &base, &base)
            .into_iter()
            .map(|m| (m.level, m.message, m.remediation.unwrap()))
            .collect();
        let os = host_os();
        assert_eq!(rows, [
            (Level::Info, format!("filesystem root 'other' is not mounted: when.os is plan9 and this host is {os}."), "Nothing to do — the root is meant for another platform.".into()),
            (Level::Info, "filesystem root 'gated' is not mounted: when.exists path /no/such/marker does not exist.".into(), "Create that path, or drop the when.exists clause.".into()),
            (Level::Info, "optional filesystem root 'maybe' is not mounted: /no/such/optional does not exist.".into(), "Create the path to mount it, or leave it optional.".into()),
            (Level::Warn, "filesystem root 'gone' points at /no/such/root, which does not exist.".into(), "Create it, mark the entry optional: true, or gate it with a when: clause.".into()),
        ]);
    }

    #[test]
    fn router_roots_are_checked_against_the_picker_fleet() {
        let config = json!({
            "default_provider":"mine", "default_model":"missing",
            "fallback_provider":"nowhere",
            "providers":[{"id":"mine","models":["one",{"name":"two"}]}]
        });
        let rows: Vec<_> = providers(&ProviderConfig::read(&config), None)
            .into_iter()
            .map(|m| (m.level, m.message, m.remediation.unwrap()))
            .collect();
        assert_eq!(
            rows[0],
            (
                Level::Warn,
                "default model 'missing' is not in provider 'mine' catalog".into(),
                "Known models: one, two. Declare the model under providers -> mine -> models."
                    .into()
            )
        );
        assert_eq!(rows[1].0, Level::Error);
        assert_eq!(
            rows[1].1,
            "fallback provider 'nowhere' is unknown: not in providers:, no preset, no extension registered it"
        );
        assert!(rows[1].2.starts_with("Available: ") && rows[1].2.contains("mine, "));
        assert!(rows[1].2.ends_with(". Fix default_provider / fallback_provider in ~/.vis/config.yml — never the committed vis.yml."));
        let fleet = |path: &str| -> io::Result<Value> {
            assert_eq!(path, "/v1/router?probe=changed");
            Ok(json!({"providers":[{"id":"mine","models":["missing"]}]}))
        };
        let rows = providers(
            &ProviderConfig::read(&json!({"default_provider":"mine","default_model":"missing"})),
            Some(&fleet),
        );
        assert_eq!(
            rows[0].message,
            "default provider 'mine' resolves (model 'missing')"
        );
        assert!(providers(&ProviderConfig::read(&json!({})), None).is_empty());
    }

    #[test]
    fn speech_lines_follow_the_gateway_model_state() {
        let offline = speech(None);
        assert_eq!(
            offline[0].message,
            "Speech runtime: one built-in gateway subsystem"
        );
        assert_eq!(offline[1].message, "GigaAM ASR model: gateway unavailable");
        assert_eq!(
            offline[2].remediation.as_deref(),
            Some("Run `vis-agent speech models download --zonos`.")
        );
        let get = |path: &str| -> io::Result<Value> {
            Ok(if path.contains("zonos") {
                json!({"status":"ready"})
            } else {
                json!({"status":"missing"})
            })
        };
        let rows: Vec<_> = speech(Some(&get))
            .into_iter()
            .map(|m| (m.level, m.check, m.message))
            .collect();
        assert_eq!(
            rows[1],
            (
                Level::Warn,
                Some("gigaam"),
                "GigaAM ASR model: missing".into()
            )
        );
        assert_eq!(
            rows[2],
            (
                Level::Info,
                Some("speech"),
                "ZONOS3-Mini speech voice: ready in gateway".into()
            )
        );
        let broken = |_: &str| -> io::Result<Value> { Err(io::Error::other("503")) };
        assert_eq!(
            speech(Some(&broken))[2].message,
            "ZONOS3-Mini speech voice: gateway unavailable"
        );
    }

    #[test]
    fn unset_provider_variables_name_the_provider_and_the_names() {
        let config = json!({"providers":[
            {"id":"b","api_key":"${ONE}/${TWO}","base_url":"${bad-name}"},
            {"id":"a","headers":{"x":"${ONE}"}},
            {"id":"ok","api_key":"plain"}
        ]});
        let rows: Vec<_> = provider_env(&config)
            .into_iter()
            .map(|m| (m.message, m.remediation.unwrap()))
            .collect();
        assert_eq!(rows, [
            ("can't use a: ONE is not set — the provider is configured but stays unusable".into(),
             "export ONE, or remove the 'a' provider from your config.".into()),
            ("can't use b: ONE, TWO are not set — the provider is configured but stays unusable".into(),
             "export ONE and TWO, or remove the 'b' provider from your config.".into()),
        ]);
    }
}
