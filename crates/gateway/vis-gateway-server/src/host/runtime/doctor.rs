//! Run the host checks of `vis doctor` and format their report.

mod checks;
pub(crate) mod housekeeping;

use super::discover;
use crate::{config::NativeConfigFiles, host::extensions, store::NativeStore};
use std::{
    io,
    path::{Path, PathBuf},
    sync::{Arc, Weak},
};
use vis_config::{Config, ConfigPaths, ConfigSources};
use vis_contract::{provider::RouterFleet, voice::VoiceModel};
use vis_tools::worker::host::Package;

/// The level of one doctor message.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Level {
    Info,
    Warn,
    Error,
}

/// One doctor message. `ext` names the output section, `check` the line label.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Message {
    pub level: Level,
    pub ext: String,
    pub check: Option<&'static str>,
    pub message: String,
    pub remediation: Option<String>,
}

impl Message {
    fn new(level: Level, ext: &str, check: Option<&'static str>, message: String) -> Self {
        Self {
            level,
            ext: ext.into(),
            check,
            message,
            remediation: None,
        }
    }

    fn fix(mut self, remediation: impl Into<String>) -> Self {
        self.remediation = Some(remediation.into());
        self
    }
}

/// The running gateway, as far as the doctor reads it.
pub(crate) trait Served {
    fn fleet(&self, path: &str) -> io::Result<RouterFleet>;
    fn model(&self, path: &str) -> io::Result<VoiceModel>;
}

/// What the doctor reads from the command line and the running gateway.
pub(crate) struct Inputs<'a> {
    pub home: &'a Path,
    pub db: &'a str,
    pub root: &'a Path,
    pub days: Option<u64>,
    /// `None` when no gateway runs.
    pub gateway: Option<&'a dyn Served>,
}

/// Run every host check in the fixed report order.
pub(crate) fn run(inputs: &Inputs<'_>) -> Vec<Message> {
    let rt = match tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
    {
        Ok(rt) => rt,
        Err(error) => return vec![threw("vis", &error)],
    };
    let config = rt.block_on(read_config(inputs));
    // A gateway GET drives its own runtime, so it must not run inside this one.
    let gateway = Gateway {
        providers: config
            .as_ref()
            .map(|config| checks::providers(&config.providers(), inputs.gateway)),
        speech: checks::speech(inputs.gateway),
    };
    rt.block_on(run_async(inputs, config, gateway))
}

/// The checks that read the running gateway, done before the runtime starts.
struct Gateway {
    providers: Option<Vec<Message>>,
    speech: Vec<Message>,
}

async fn read_config(inputs: &Inputs<'_>) -> Option<Config> {
    Config::read(
        Arc::new(NativeConfigFiles::default()),
        ConfigPaths {
            home: inputs.home.to_string_lossy().into_owned(),
            root: Some(inputs.root.to_string_lossy().into_owned()),
        },
        ConfigSources::default(),
    )
    .await
    .ok()
}

async fn run_async(inputs: &Inputs<'_>, config: Option<Config>, gateway: Gateway) -> Vec<Message> {
    let user = std::env::var_os("HOME")
        .map(PathBuf::from)
        .unwrap_or_else(|| inputs.home.to_owned());
    // When the sandbox of a session does not read, the config notices say why.
    let sandbox = config.as_ref().and_then(|config| config.sandboxes().ok());
    let sandbox = sandbox.unwrap_or_default().session;
    let mut out = checks::system(inputs.db);
    if cfg!(target_os = "linux") {
        use vis_tools::jail::userns;
        let namespaces = userns::probe();
        let landlock = userns::landlock_available();
        out.extend(checks::jail(&namespaces, landlock));
        #[cfg(unix)]
        if landlock && matches!(namespaces, userns::Namespaces::Unavailable(_)) {
            out.extend(checks::rootless_jail(&sandbox, inputs.root, &user));
        }
    }
    if let Some(config) = &config {
        out.extend(checks::config(&crate::config::host_notices(config)));
        out.extend(checks::mounts(&sandbox, inputs.root, &user));
    }
    out.extend(gateway.providers.into_iter().flatten());
    out.extend(gateway.speech);
    out.extend(
        inspect(inputs.home, inputs.root, config.as_ref())
            .await
            .unwrap_or_else(|error| vec![threw("extensions", &error)]),
    );
    out.extend(checks::agents(inputs.home, inputs.root));
    if let Some(config) = &config {
        out.extend(checks::provider_env(&config.expanded()));
    }
    out.extend(housekeeping::messages(inputs.home, inputs.db, inputs.days).await);
    out.push(checks::image_render());
    out
}

/// `doctor --purge`: remove the stale state, or list it with `dry_run`. The error is the
/// stderr text when the session store cannot open, as nothing can be proved orphaned then.
pub(crate) fn purge(
    home: &Path,
    db: &str,
    days: Option<u64>,
    dry_run: bool,
) -> Result<String, String> {
    let refused = || {
        format!(
            "vis-agent: cannot open the database {}; nothing was purged.",
            crate::json_text(&db)
        )
    };
    let rt = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .map_err(|_| refused())?;
    rt.block_on(async {
        let store = housekeeping::open_store(home, db)
            .await
            .ok_or_else(refused)?;
        let report = housekeeping::scan(home, Some(&store), days).await;
        let done = if dry_run {
            report
                .sandbox
                .iter()
                .map(|item| (item.clone(), false))
                .collect()
        } else {
            housekeeping::purge(&report)
        };
        let logs = housekeeping::sweep_logs(home, days, dry_run);
        Ok(format!(
            "{}\n{logs}",
            housekeeping::purge_text(&report, &done, dry_run)
        ))
    })
}

fn threw(owner: &str, error: &dyn std::fmt::Display) -> Message {
    Message::new(
        Level::Error,
        owner,
        None,
        format!("Doctor check threw: {error}"),
    )
}

async fn inspect(home: &Path, root: &Path, config: Option<&Config>) -> io::Result<Vec<Message>> {
    let config = config.ok_or_else(|| io::Error::other("Cannot read the configuration."))?;
    let id = config.runtime().map_err(|rows| {
        let text: Vec<_> = rows
            .into_iter()
            .map(|row| format!("{}: {}", row.path, row.message))
            .collect();
        io::Error::other(text.join("; "))
    })?;
    let _runtime_store = super::store_cleanup::hold(home)?;
    let found = home.to_owned();
    let (packages, resources) = crate::host::spawn_blocking(move || discover(&found))
        .await
        .map_err(io::Error::other)?;
    let mut out = Vec::new();
    let Some(package) = packages.into_iter().find(|row| row.descriptor().id == id) else {
        return Ok(out);
    };
    let package = match super::interpreter::bind_scope(Arc::new(package), home).await {
        Ok(package) => package,
        Err(error) => {
            return Ok(vec![Message::new(
                Level::Warn,
                &id,
                Some("interpreter"),
                error.to_string(),
            )]);
        }
    };
    out.extend(interpreter_message(&package, &id));
    let Ok(resources) = resources else {
        return Ok(out);
    };
    // The doctor does not change saved state. A private store holds what a worker writes.
    let (store, opened, _worker) = NativeStore::start(":memory:".into(), home.to_owned())?;
    opened
        .await
        .map_err(io::Error::other)?
        .map_err(io::Error::other)?;
    let (_extensions, declarations, failed) = extensions::Installed::load_report(
        home.to_owned(),
        Some(root.to_owned()),
        &resources,
        ConfigSources::default(),
        package,
        extensions::InstalledContext {
            store,
            session: String::new(),
            attachments: Default::default(),
            gateway: Weak::new(),
        },
    )
    .await?;
    let loaded: Vec<_> = declarations.iter().map(|row| row.name.clone()).collect();
    out.extend(messages(&loaded, &failed));
    Ok(out)
}

fn interpreter_message(package: &Package, id: &str) -> Option<Message> {
    let info = package.interpreter()?;
    let [major, minor, patch] = info.version();
    let (name, suffix) =
        package
            .python()
            .map_or((package.descriptor().display_name.as_str(), ""), |python| {
                (
                    "Python",
                    if python.gil {
                        " (GIL on)"
                    } else {
                        " (GIL off)"
                    },
                )
            });
    Some(Message::new(
        Level::Info,
        id,
        Some("interpreter"),
        format!(
            "{name} {major}.{minor}.{patch} at {}{suffix}.",
            info.executable().display()
        ),
    ))
}

/// The doctor text for each loaded and each failed extension.
fn messages(loaded: &[String], failed: &[extensions::LoadFailure]) -> Vec<Message> {
    let quote = |text: &str| crate::json_text(&text);
    loaded
        .iter()
        .map(|name| (Level::Info, format!("Extension {} loaded.", quote(name))))
        .chain(failed.iter().map(|failure| {
            (
                Level::Warn,
                format!(
                    "Extension {} did not load: {}",
                    quote(&failure.label()),
                    failure.error
                ),
            )
        }))
        .map(|(level, text)| Message::new(level, "extensions", None, text))
        .collect()
}

/// 0 with only info lines, 1 with a warning, 2 with an error.
pub(crate) fn exit_code(messages: &[Message]) -> u8 {
    if messages.iter().any(|m| m.level == Level::Error) {
        2
    } else {
        u8::from(messages.iter().any(|m| m.level == Level::Warn))
    }
}

const RESET: &str = "\u{1b}[0m";
const DIM: &str = "\u{1b}[2m";
const BOLD: &str = "\u{1b}[1m";

fn format_message(m: &Message, ansi: bool) -> String {
    let (icon, color) = match m.level {
        Level::Info => ("ℹ", ""),
        Level::Warn => ("⚠", "\u{1b}[33m"),
        Level::Error => ("✗", "\u{1b}[31m"),
    };
    let (color, reset, dim) = if ansi {
        (color, RESET, DIM)
    } else {
        ("", "", "")
    };
    let mut line = format!(
        "  {color}{icon}{reset} {}: {}",
        m.check.unwrap_or("?"),
        m.message
    );
    if let Some(fix) = m
        .remediation
        .as_deref()
        .filter(|fix| !fix.trim().is_empty())
    {
        line.push_str(&format!("\n      {dim}-> {fix}{reset}"));
    }
    line
}

/// Format the messages as the doctor report, one section per owner.
pub(crate) fn format_output(messages: &[Message], ansi: bool) -> String {
    let (bold, reset) = if ansi { (BOLD, RESET) } else { ("", "") };
    if messages.is_empty() {
        return "vis-agent doctor\n\nNo diagnostic checks registered.".into();
    }
    let mut owners: Vec<&str> = Vec::new();
    for m in messages {
        if !owners.contains(&m.ext.as_str()) {
            owners.push(&m.ext);
        }
    }
    let sections: Vec<String> = owners
        .iter()
        .map(|owner| {
            let body: Vec<String> = messages
                .iter()
                .filter(|m| m.ext == *owner)
                .map(|m| format_message(m, ansi))
                .collect();
            format!(
                "  {bold}{owner}{reset}\n  {}\n{}",
                "─".repeat(owner.chars().count()),
                body.join("\n")
            )
        })
        .collect();
    let count = |level| messages.iter().filter(|m| m.level == level).count();
    format!(
        "{bold}vis-agent doctor{reset}\n\n{}\n\nSummary: {} errors, {} warnings, {} info",
        sections.join("\n\n"),
        count(Level::Error),
        count(Level::Warn),
        count(Level::Info)
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_contract::voice::SpeechModelStatus;

    #[test]
    fn a_gateway_read_runs_outside_the_doctor_runtime() {
        let dir = std::env::temp_dir().join(format!("vis-doctor-{}", std::process::id()));
        let (home, root) = (dir.join("home"), dir.join("root"));
        for path in [&home, &root] {
            std::fs::create_dir_all(path).unwrap();
        }
        /// The CLI client drives its own runtime for each request.
        struct Client;
        impl Served for Client {
            fn fleet(&self, _: &str) -> io::Result<RouterFleet> {
                Err(io::Error::other("no fleet"))
            }
            fn model(&self, _: &str) -> io::Result<VoiceModel> {
                let rt = tokio::runtime::Builder::new_current_thread()
                    .build()
                    .unwrap();
                Ok(
                    rt.block_on(async {
                        VoiceModel::new(SpeechModelStatus::Ready, "pokka".into())
                    }),
                )
            }
        }
        let db = home.join("vis.mdb").to_string_lossy().into_owned();
        let rows = run(&Inputs {
            home: &home,
            db: &db,
            root: &root,
            days: None,
            gateway: Some(&Client),
        });
        let _ = std::fs::remove_dir_all(&dir);
        assert!(
            rows.iter()
                .any(|m| m.message == "Pokka speech voice: ready in gateway"),
            "{:?}",
            rows.iter().map(|m| &m.message).collect::<Vec<_>>()
        );
    }

    #[test]
    fn a_failed_extension_is_a_warning_with_its_name_or_file_and_the_cause() {
        for (name, label) in [(Some("bad".to_owned()), "bad"), (None, "bad.ext")] {
            let failure =
                extensions::LoadFailure::new(name, Some("bad.ext".into()), &"Cannot bind tool.");
            let found = messages(&[], &[failure]);
            assert_eq!(found[0].level, Level::Warn);
            assert!(found[0].message.contains(&format!("\"{label}\"")));
            assert!(found[0].message.contains("Cannot bind tool."));
        }
    }

    #[test]
    fn the_output_has_the_sections_labels_and_summary() {
        let rows = [
            Message::new(Level::Info, "vis", Some("system"), "OS: x".into()),
            Message::new(Level::Warn, "vis", Some("mounts"), "gone".into()).fix("Create it."),
            Message::new(
                Level::Info,
                "extensions",
                None,
                "Extension \"a\" loaded.".into(),
            ),
            Message::new(
                Level::Error,
                "foundation-core",
                Some("image-render"),
                "bad".into(),
            ),
        ];
        assert_eq!(
            format_output(&rows, false),
            "vis-agent doctor\n\n  vis\n  ───\n  ℹ system: OS: x\n  ⚠ mounts: gone\n      -> Create it.\n\n  extensions\n  ──────────\n  ℹ ?: Extension \"a\" loaded.\n\n  foundation-core\n  ───────────────\n  ✗ image-render: bad\n\nSummary: 1 errors, 1 warnings, 2 info"
        );
        assert_eq!(
            format_output(&rows[..1], true),
            "\u{1b}[1mvis-agent doctor\u{1b}[0m\n\n  \u{1b}[1mvis\u{1b}[0m\n  ───\n  \u{1b}[0m system: OS: x\n\nSummary: 0 errors, 0 warnings, 1 info"
                .replace("\u{1b}[0m system", "ℹ\u{1b}[0m system")
        );
        assert_eq!(exit_code(&rows), 2);
        assert_eq!(exit_code(&rows[..2]), 1);
        assert_eq!(exit_code(&rows[..1]), 0);
    }
}
