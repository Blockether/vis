//! Host commands of the turn host.

use crate::{
    ApiError, Gateway,
    extensions::{Channel, Reload},
    store::SessionFacts,
};
use serde_json::{Value, json};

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

pub fn parse(input: &str) -> Option<(Command, &str)> {
    let input = input.trim();
    let end = input.find(char::is_whitespace).unwrap_or(input.len());
    let (head, rest) = input.split_at_checked(end).unwrap_or((input, ""));
    let cmd = match head {
        "/cd" => Command::Cd,
        "/rename" => Command::Rename,
        "/reload" => Command::Reload,
        "/slashes" => Command::Slashes,
        "/usage" => Command::Usage,
        _ => return None,
    };
    Some((cmd, rest.trim()))
}

pub async fn catalog(
    g: &Gateway,
    facts: &SessionFacts,
    channel: Channel,
) -> Result<Value, ApiError> {
    let mut commands = Vec::new();
    if channel == Channel::Web {
        for (name, doc) in [
            ("/help", "Show the available slash commands."),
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
            json!({"name":"/goal", "saveable":true,"doc":"Set an explicit goal with an optional iteration budget, or pause, resume, cancel or forget it. --clear forgets the goal."}),
            json!({"name":"/rename", "doc":"Rename this session's title."}),
            json!({"name":"/reload", "doc":"Reload configuration and context, and the extensions that changed; --all loads every extension again."}),
        ]);
    }
    // A skill read fault must not hide the other commands.
    let skills = crate::skills::available(g, facts).await.unwrap_or_default();
    for row in crate::skills::slash_rows(&skills) {
        if !commands.iter().any(|local| local["name"] == row["name"]) {
            commands.push(row);
        }
    }
    for row in g.services().extensions.commands(facts, channel).await? {
        if !commands.iter().any(|local| local["name"] == row["name"]) {
            commands.push(row);
        }
    }
    Ok(json!({"commands":commands}))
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

pub fn progress(turn_id: &str, position: Option<u64>, created_at: u64, command: &str) -> Value {
    let mut payload = json!({"turn_id":turn_id,"iteration":1,"progress":"slash",
        "cmd":command,"created_at":created_at});
    if let Some(position) = position {
        payload["position"] = json!(position);
    }
    payload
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

pub async fn reload(g: &Gateway, root: Option<String>, args: &str) -> Result<String, ApiError> {
    if !matches!(args, "" | "--all") {
        return Ok("**Usage: /reload [--all]**".into());
    }
    let (_, report) = crate::extensions::reload(g, root).await?;
    Ok(reload_report(report, args == "--all"))
}

fn reload_report(report: Reload, all: bool) -> String {
    use std::fmt::Write as _;
    let plural = if report.loaded == 1 { "" } else { "s" };
    let mut body = format!("**Reloaded {} extension{plural}", report.loaded);
    if all {
        body.push_str(" · all loaded again");
    }
    if report.failed != 0 {
        let _ = write!(body, " · {} failed", report.failed);
    }
    body.push_str("**");
    // A scope reads as a short label, then its names as code: a name is one word, so
    // a justified line keeps natural gaps instead of stretching between short words.
    for scope in report.scopes {
        let name = scope["scope"].as_str().unwrap_or_default();
        let mut label = name.chars();
        let label = label
            .next()
            .map(|first| first.to_uppercase().chain(label).collect::<String>())
            .unwrap_or_default();
        let _ = write!(
            body,
            "\n- **{label}** · {}",
            scope["loaded"].as_u64().unwrap_or_default()
        );
        if let Some(n) = scope["failed"].as_u64().filter(|n| *n != 0) {
            let _ = write!(body, " · {n} failed");
        }
        if let Some(names) = scope["extensions"].as_array().filter(|a| !a.is_empty()) {
            let names = names
                .iter()
                .filter_map(Value::as_str)
                .map(|name| format!("`{name}`"))
                .collect::<Vec<_>>()
                .join(" ");
            let _ = write!(body, ": {names}");
        }
    }
    body
}

#[cfg(test)]
mod tests {
    use super::*;

    // Regression, user report (paraphrased): the reload answer looked ugly, a sentence of
    // short names that the Companion justified with wide holes between the words.
    #[test]
    fn reload_report_names_each_scope_and_shows_names_as_code() {
        let report = Reload {
            loaded: 3,
            scopes: vec![
                json!({"scope":"global","loaded":1,"extensions":["vis-music"]}),
                json!({"scope":"project","loaded":2,"failed":1,"extensions":["gh","uplink"]}),
            ],
            ..Reload::default()
        };
        assert_eq!(
            reload_report(report, false),
            "**Reloaded 3 extensions**\n- **Global** · 1: `vis-music`\n- **Project** · 2 · 1 failed: `gh` `uplink`"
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
