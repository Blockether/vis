//! The host checks: system, mounts, providers, speech and foundation.

use super::{Get, Level, Message};
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    io,
    path::{Path, PathBuf},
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
pub(super) fn rootless_jail(config: &Value, cwd: &Path, home: &Path) -> Vec<Message> {
    use std::os::unix::fs::FileTypeExt;

    let mut messages = vec![vis(
        Level::Info,
        "jail",
        "Linux rootless shell: no AF_UNIX endpoints, no /proc reads (ps is unavailable), and no explicit bind.".into(),
    )];
    if config.pointer("/jail/enabled").and_then(Value::as_bool) != Some(true) {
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

fn os_matches(declared: &Value, os: &str) -> bool {
    let wanted: Option<BTreeSet<String>> = match declared {
        Value::String(one) => Some([one.clone()].into()),
        Value::Array(rows) => Some(
            rows.iter()
                .map(|row| row.as_str().map_or_else(|| row.to_string(), str::to_owned))
                .collect(),
        ),
        _ => None,
    };
    wanted.is_none_or(|wanted| wanted.contains(os) || os == "wsl" && wanted.contains("linux"))
}

fn clause_text(declared: &Value) -> String {
    match declared {
        Value::String(one) => one.clone(),
        Value::Array(rows) => rows
            .iter()
            .map(|row| row.as_str().map_or_else(|| row.to_string(), str::to_owned))
            .collect::<Vec<_>>()
            .join(", "),
        other => other.to_string(),
    }
}

fn text(value: &Value) -> String {
    value
        .as_str()
        .map_or_else(|| value.to_string(), str::to_owned)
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
pub(super) fn mounts(config: &Value, cwd: &Path, user: &Path) -> Vec<Message> {
    let os = host_os();
    let exists = |value: &Value| {
        value
            .as_str()
            .filter(|path| !path.is_empty())
            .is_some_and(|path| {
                let path = expand_home(path, user);
                cwd.join(path).exists()
            })
    };
    let mut out = Vec::new();
    for entry in config["filesystem"]["roots"]
        .as_array()
        .into_iter()
        .flatten()
    {
        let (id, path) = (text(&entry["id"]), text(&entry["path"]));
        let clause = &entry["when"];
        let (level, message, fix) = if !os_matches(&clause["os"], os) {
            (
                Level::Info,
                format!(
                    "filesystem root '{id}' is not mounted: when.os is {} and this host is {os}.",
                    clause_text(&clause["os"])
                ),
                "Nothing to do — the root is meant for another platform.",
            )
        } else if clause.get("exists").is_some() && !exists(&clause["exists"]) {
            (
                Level::Info,
                format!(
                    "filesystem root '{id}' is not mounted: when.exists path {} does not exist.",
                    text(&clause["exists"])
                ),
                "Create that path, or drop the when.exists clause.",
            )
        } else if exists(&entry["path"]) {
            continue;
        } else if entry["optional"] == true {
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

fn provider_id(value: &Value) -> Option<String> {
    let text = match value {
        Value::String(text) => text.trim().trim_start_matches(':').to_owned(),
        Value::Null => return None,
        other => other.to_string(),
    };
    (!text.is_empty()).then_some(text)
}

fn model_names(models: &Value) -> BTreeSet<String> {
    models
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|model| model.as_str().or_else(|| model["name"].as_str()))
        .filter(|name| !name.is_empty())
        .map(str::to_owned)
        .collect()
}

/// The provider rows a model picker shows: the running gateway's router fleet, else the
/// configured providers.
fn fleet(config: &Value, gateway: Option<&Get<'_>>) -> Vec<Value> {
    if let Some(rows) = gateway
        .and_then(|get| get("/v1/router?probe=changed").ok())
        .and_then(|answer| answer["providers"].as_array().cloned())
    {
        return rows;
    }
    config["providers"].as_array().cloned().unwrap_or_default()
}

/// Check that each router root in the configuration names a provider the picker shows.
pub(super) fn providers(config: &Value, gateway: Option<&Get<'_>>) -> Vec<Message> {
    let roles = [
        ("default", "default_provider", "default_model"),
        ("fallback", "fallback_provider", "fallback_model"),
    ];
    if roles
        .iter()
        .all(|(_, key, _)| provider_id(&config[*key]).is_none())
    {
        return vec![];
    }
    let fleet = fleet(config, gateway);
    // Built-in provider registrations always have a detection function.
    let registered: BTreeMap<String, bool> = vis_providers::presets::registered_ids()
        .into_iter()
        .map(|id| (id.to_owned(), true))
        .collect();
    let configured: BTreeSet<String> = config["providers"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|row| provider_id(&row["id"]))
        .collect();
    let mut out = Vec::new();
    for (role, provider_key, model_key) in roles {
        let Some(pid) = provider_id(&config[provider_key]) else {
            continue;
        };
        let model = provider_id(&config[model_key]);
        let row = fleet
            .iter()
            .find(|row| provider_id(&row["id"]).as_deref() == Some(&pid));
        let models = row.map(|row| model_names(&row["models"]));
        let message = match (row, &model, &models) {
            (Some(_), Some(model), Some(models)) if !models.is_empty() && !models.contains(model) => {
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
            (Some(_), _, _) => vis(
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
                    let known: BTreeSet<String> = configured
                        .iter()
                        .cloned()
                        .chain(registered.keys().cloned())
                        .chain(fleet.iter().filter_map(|row| provider_id(&row["id"])))
                        .collect();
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
            "parakeet",
            "parakeet",
            "Parakeet ASR model",
            "/v1/voice/model?engine=parakeet-local",
        ),
        (
            "speech",
            "piper",
            "Piper speech voice",
            "/v1/speech/model?engine=piper-local",
        ),
        (
            "pocket-speech",
            "pocket-tts",
            "pocket-tts speech voice",
            "/v1/speech/model?engine=pocket-tts-local",
        ),
    ];
    // One failed read hides every model state.
    let states: Option<Vec<String>> = gateway.and_then(|get| {
        targets
            .iter()
            .map(|(.., path)| {
                get(path).map(|row| row["status"].as_str().unwrap_or("unavailable").to_owned())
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

/// Each provider that still names an unset `${NAME}` after interpolation.
pub(super) fn provider_env(config: &Value) -> Vec<Message> {
    let mut gaps = BTreeMap::new();
    for provider in config["providers"].as_array().into_iter().flatten() {
        let mut names = BTreeSet::new();
        env_refs(provider, &mut names);
        if let (Some(id), false) = (provider_id(&provider["id"]), names.is_empty()) {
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
    fn byte_counts_use_the_report_units() {
        for (bytes, expected) in [
            (441, "441 B"),
            (1229, "1.2 KB"),
            (150 * 1024, "150 KB"),
            (3 * 1024 * 1024 * 1024 / 2, "1.5 GB"),
        ] {
            assert_eq!(format_bytes(bytes), expected, "{bytes}");
        }
    }

    #[test]
    fn config_notices_are_errors_or_warnings_that_name_file_and_key() {
        let notices = [
            vis_config::Notice {
                severity: vis_config::Severity::Error,
                file: "/p/vis.yml".into(),
                key: "jail.filesytem".into(),
                message: "Unknown field. Did you mean filesystem?".into(),
            },
            vis_config::Notice {
                severity: vis_config::Severity::Warning,
                file: "/p/vis.yml".into(),
                key: "default_model".into(),
                message: "Ignored.".into(),
            },
        ];
        let rows: Vec<_> = config(&notices)
            .into_iter()
            .map(|m| (m.level, m.check, m.message))
            .collect();
        assert_eq!(
            rows,
            [
                (
                    Level::Error,
                    Some("config"),
                    "/p/vis.yml: jail.filesytem: Unknown field. Did you mean filesystem?".into()
                ),
                (
                    Level::Warn,
                    Some("config"),
                    "/p/vis.yml: default_model: Ignored.".into()
                ),
            ]
        );
    }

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
        let rows: Vec<_> = providers(&config, None)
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
            &json!({"default_provider":"mine","default_model":"missing"}),
            Some(&fleet),
        );
        assert_eq!(
            rows[0].message,
            "default provider 'mine' resolves (model 'missing')"
        );
        assert!(providers(&json!({}), None).is_empty());
    }

    #[test]
    fn speech_lines_follow_the_gateway_model_state() {
        let offline = speech(None);
        assert_eq!(
            offline[0].message,
            "Speech runtime: one built-in gateway subsystem"
        );
        assert_eq!(
            offline[1].message,
            "Parakeet ASR model: gateway unavailable"
        );
        assert_eq!(
            offline[3].remediation.as_deref(),
            Some("Run `vis-agent speech models download --pocket-tts`.")
        );
        let get = |path: &str| -> io::Result<Value> {
            Ok(if path.contains("piper") {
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
                Some("parakeet"),
                "Parakeet ASR model: missing".into()
            )
        );
        assert_eq!(
            rows[2],
            (
                Level::Info,
                Some("speech"),
                "Piper speech voice: ready in gateway".into()
            )
        );
        let broken = |_: &str| -> io::Result<Value> { Err(io::Error::other("503")) };
        assert_eq!(
            speech(Some(&broken))[2].message,
            "Piper speech voice: gateway unavailable"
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
