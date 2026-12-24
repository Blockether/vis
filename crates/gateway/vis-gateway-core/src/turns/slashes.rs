//! Host commands of the turn host.

use crate::{
    ApiError, Gateway,
    extensions::{Channel, Reload},
    store::SessionFacts,
};
use serde::Deserialize;
use serde_json::{Value, json};
use std::borrow::Cow;
use vis_contract::{event::TurnProgress, foreign};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Command {
    Cd,
    Rename,
    Reload,
    Slashes,
    Usage,
}

impl Command {
    pub const fn name(self) -> &'static str {
        match self {
            Self::Cd => "/cd",
            Self::Rename => "/rename",
            Self::Reload => "/reload",
            Self::Slashes => "/slashes",
            Self::Usage => "/usage",
        }
    }
}

pub fn split(input: &str) -> (&str, &str) {
    let input = input.trim();
    let end = input.find(char::is_whitespace).unwrap_or(input.len());
    let (head, rest) = input.split_at_checked(end).unwrap_or((input, ""));
    (head, rest.trim())
}

/// Gateway and client verbs cannot be claimed by an extension.
pub fn reserved(name: &str) -> bool {
    parse(name).is_some()
        || matches!(
            name,
            "/goal" | "/help" | "/new-session" | "/sessions" | "/prompt-audit"
        )
        || name.starts_with(crate::skills::SLASH)
}

pub fn parse(input: &str) -> Option<(Command, &str)> {
    let (head, args) = split(input);
    let cmd = match head {
        "/cd" => Command::Cd,
        "/rename" => Command::Rename,
        "/reload" => Command::Reload,
        "/slashes" => Command::Slashes,
        "/usage" => Command::Usage,
        _ => return None,
    };
    Some((cmd, args))
}

pub async fn catalog(
    g: &Gateway,
    facts: &SessionFacts,
    channel: Channel,
) -> Result<Value, ApiError> {
    let mut commands = Vec::new();
    if channel == Channel::Web {
        for (name, doc) in [
            (
                "/new-session",
                "Create and open a new session. Optional text starts its first turn.",
            ),
            ("/sessions", "Return to the session list."),
        ] {
            commands.push(json!({"name":name,"doc":doc}));
        }
    }
    if g.services().turns.host_commands() {
        commands.extend([
            json!({"name":"/cd", "doc":"Show or change the session's filesystem root (the directory vis works in)."}),
            json!({"name":"/goal", "saveable":true,"doc":"Set a goal that Vis works on until it is done. /goal pause, /goal resume and /goal clear control it. --budget N limits its iterations."}),
            json!({"name":"/rename", "doc":"Rename this session's title."}),
            json!({"name":"/reload", "doc":"Reload configuration and context, and the extensions that changed; --all loads every extension again."}),
        ]);
    }
    // A skill read fault must not hide the other commands.
    let skills = crate::skills::available(g, facts).await.unwrap_or_default();
    let skills = crate::skills::slash_rows(&skills);
    let rows = g.services().extensions.commands(facts, channel).await?;
    for row in skills.into_iter().chain(rows) {
        if !commands.iter().any(|known| name(known) == name(&row)) {
            commands.push(row);
        }
    }
    Ok(json!({"commands":commands}))
}

/// The name in a command row. The rest goes to the clients as its owner wrote it.
fn name(row: &Value) -> Cow<'_, str> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Named<'a> {
        #[serde(borrow, deserialize_with = "foreign::text")]
        name: Cow<'a, str>,
    }
    foreign::view::<Named<'_>>(row).name
}

pub async fn read(
    g: &Gateway,
    facts: &SessionFacts,
    command: Command,
    args: &str,
) -> Result<String, ApiError> {
    if !args.is_empty() {
        return Ok(format!("**Usage: {}**", command.name()));
    }
    let reply = match command {
        Command::Slashes => catalog(g, facts, Channel::Web).await?,
        Command::Usage => crate::routes::session_usage(g, &facts.session.id).await?,
        _ => {
            return Err(ApiError::new(
                400,
                "invalid-request",
                "This is not a read command.",
            ));
        }
    };
    let json = serde_json::to_string_pretty(&reply)
        .map_err(|_| ApiError::new(500, "internal-error", "Cannot display the command result."))?;
    // Indent each line so a value containing a fence cannot end its block.
    Ok(json
        .lines()
        .map(|line| format!("    {line}"))
        .collect::<Vec<_>>()
        .join("\n"))
}

pub fn show_root(root: Option<&str>) -> String {
    format!(
        "**Root: {}**\n\n/cd <path> to work in a different directory.",
        root.unwrap_or("(none)")
    )
}

pub fn progress(
    turn_id: &str,
    position: Option<u64>,
    created_at: u64,
    command: &str,
) -> TurnProgress {
    TurnProgress {
        position,
        created_at: Some(created_at),
        iteration: Some(1),
        cmd: Some(command.to_owned()),
        ..TurnProgress::new(turn_id.into(), "slash".to_owned())
    }
}

pub async fn rename(g: &Gateway, sid: &str, title: &str) -> Result<Option<String>, ApiError> {
    let title = title.split_ascii_whitespace().collect::<Vec<_>>().join(" ");
    if title.is_empty() {
        return Ok(Some("**Name it: /rename <new title>**".into()));
    }
    let services = g.services();
    if services
        .store
        .session_patch(sid.into(), crate::store::SessionPatch::Title(title.clone()))
        .await?
        .is_none()
    {
        return Ok(None);
    }
    services.events.renamed(sid, &title).await;
    Ok(Some(format!("**Renamed session to '{title}'**")))
}

pub async fn reload(g: &Gateway, sid: &str, args: &str) -> Result<String, ApiError> {
    if !matches!(args, "" | "--all") {
        return Ok("**Usage: /reload [--all]**".into());
    }
    let started = g.ports().clock.wall_ms();
    let (_, report) =
        crate::extensions::reload(g, crate::extensions::ReloadTarget::Session(sid.into())).await?;
    let took = g.ports().clock.wall_ms().saturating_sub(started);
    Ok(reload_report(&report, args == "--all", took))
}

/// The extensions of one scope after a reload.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ScopeReport<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    scope: Cow<'a, str>,
    #[serde(deserialize_with = "foreign::count")]
    loaded: Option<u64>,
    #[serde(deserialize_with = "foreign::count")]
    failed: Option<u64>,
}

/// One short table: a row for each extension scope, then the configuration and the
/// prompt inputs that the reload reads again.
fn reload_report(report: &Reload, all: bool, took_ms: u64) -> String {
    use std::fmt::Write as _;
    let plural = if report.loaded == 1 { "" } else { "s" };
    let mut body = format!("**Reloaded {} extension{plural}**", report.loaded);
    if all {
        body.push_str(" · all loaded again");
    }
    if report.failed != 0 {
        let _ = write!(body, " · {} failed", report.failed);
    }
    let _ = write!(body, " · {}", seconds(took_ms));
    body.push_str("\n\n| Part | State |\n| --- | --- |");
    for scope in &report.scopes {
        let scope: ScopeReport<'_> = foreign::view(scope);
        let mut state = format!("{} loaded", scope.loaded.unwrap_or_default());
        if let Some(n) = scope.failed.filter(|n| *n != 0) {
            let _ = write!(state, ", {n} failed");
        }
        let _ = write!(body, "\n| Extensions, {} | {state} |", scope.scope);
    }
    body.push_str("\n| Configuration | read again |");
    body.push_str("\n| Skills and guidance | read again |");
    body
}

/// A short duration: milliseconds under one second, else seconds with one decimal.
fn seconds(ms: u64) -> String {
    if ms < 1000 {
        format!("{ms} ms")
    } else {
        format!("{}.{} s", ms / 1000, ms % 1000 / 100)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // Regression, user report (paraphrased): the reload answer looked ugly. It is one
    // short table, as the person chose from the pictures.
    #[test]
    fn reload_report_is_one_short_table() {
        let report = Reload {
            loaded: 10,
            failed: 1,
            scopes: vec![
                json!({"scope":"global","loaded":0,"failed":0,"extensions":[]}),
                json!({"scope":"project","loaded":10,"failed":1,"extensions":["gh"]}),
            ],
        };
        assert_eq!(
            reload_report(&report, false, 1432),
            "**Reloaded 10 extensions** · 1 failed · 1.4 s\n\n| Part | State |\n| --- | --- |\n| Extensions, global | 0 loaded |\n| Extensions, project | 10 loaded, 1 failed |\n| Configuration | read again |\n| Skills and guidance | read again |"
        );
        assert!(
            reload_report(&Reload::default(), true, 80)
                .starts_with("**Reloaded 0 extensions** · all loaded again · 80 ms\n")
        );
    }

    #[test]
    fn command_arguments_keep_spaces_in_paths_and_match_a_whole_word() {
        for (input, expected) in [
            (" /cd  child folder ", Some((Command::Cd, "child folder"))),
            (" /cd ", Some((Command::Cd, ""))),
            ("/cdir", None),
            ("Show /cd", None),
        ] {
            assert_eq!(parse(input), expected, "{input:?}");
        }
    }
}
