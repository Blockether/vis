//! Manage stored automations through the same authenticated client as status.
use super::{Endpoint, Method, Output, argument, fs, io, table, wire};
use serde::{Deserialize, Serialize, de::IgnoredAny};
use std::{borrow::Cow, fmt::Write, io::Read};
use vis_cli::{Arguments, AutomationAction, Automations, Name};
use vis_contract::{
    automations::{Automation, AutomationList, Run, Target, Trigger},
    foreign,
    open::Object,
};

const PATH: &str = "/v1/automations";

fn label(row: &Automation) -> String {
    format!("{} ({})", row.id, row.name)
}
const fn state(row: &Automation) -> &'static str {
    if row.enabled { "enabled" } else { "paused" }
}
fn time(at: Option<u64>) -> String {
    let at = at.and_then(|at| i64::try_from(at).ok());
    at.map_or_else(|| "-".into(), table::date)
}
fn extension(row: &Automation) -> &str {
    row.owner.as_ref().map_or("-", |owner| &owner.extension)
}
fn labels(rows: &[&Automation]) -> String {
    let rows: Vec<_> = rows.iter().map(|row| format!("  {}", label(row))).collect();
    rows.join("\n")
}

fn find<'a>(rows: &'a [Automation], needle: &str) -> io::Result<&'a Automation> {
    let input = needle.trim().to_ascii_lowercase();
    if let Some(exact) = rows.iter().find(|row| row.id.eq_ignore_ascii_case(&input)) {
        return Ok(exact);
    }
    let matches: Vec<_> = rows
        .iter()
        .filter(|row| !input.is_empty() && row.id.to_ascii_lowercase().starts_with(&input))
        .collect();
    match matches.as_slice() {
        [one] => Ok(one),
        [] => Err(argument(&format!(
            "Automation not found: {needle}. List them with: vis-agent automations list"
        ))),
        _ => Err(argument(&format!(
            "Ambiguous automation id: {needle} ({} matches)\n{}",
            matches.len(),
            labels(&matches)
        ))),
    }
}

/// The definition that a person wrote. The gateway checks its fields.
fn source(args: &Arguments) -> io::Result<Object> {
    let name = args.value(Name::File).ok_or_else(|| {
        argument("Name the definition file, or - for stdin: vis-agent automations create FILE")
    })?;
    let bytes = if name == "-" {
        let mut buf = Vec::new();
        io::stdin().take(1_048_577).read_to_end(&mut buf)?;
        buf
    } else {
        fs::read(name).map_err(|_| argument(&format!("No definition file at {name}")))?
    };
    serde_json::from_slice(&bytes)
        .map_err(|_| argument(&format!("The definition in {name} is not a JSON object")))
}

/// The part of a definition file that the command needs.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Named<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    name: Option<Cow<'a, str>>,
}

fn create(endpoint: &Endpoint, rows: &[Automation], args: &Arguments) -> io::Result<String> {
    let definition = source(args)?;
    let Named { name } = foreign::view(&definition);
    let name = name.as_deref();
    let same: Vec<_> = rows
        .iter()
        .filter(|row| row.owner.is_none() && name == Some(&row.name))
        .collect();
    let (method, path, verb) = match same.as_slice() {
        [] => (Method::POST, PATH.to_owned(), "Created"),
        [row] => (Method::PATCH, format!("{PATH}/{}", row.id), "Updated"),
        _ => {
            return Err(argument(&format!(
                "{} automations have the name {:?}. Delete or rename all but one:\n{}",
                same.len(),
                name.unwrap_or_default(),
                labels(&same)
            )));
        }
    };
    let row: Automation = endpoint.request(method, &path, Some(wire(&definition)))?;
    Ok(format!("{verb} {}\n", row.id))
}

fn list(rows: &[Automation]) -> String {
    if rows.is_empty() {
        return "No automations.\n".into();
    }
    let mut out = "\n  Automations\n\n".to_owned();
    let cells: Vec<_> = rows
        .iter()
        .map(|row| {
            vec![
                row.id.clone(),
                row.name.clone(),
                state(row).to_owned(),
                extension(row).to_owned(),
                time(row.next_run_at),
            ]
        })
        .collect();
    table::render(
        &mut out,
        &[
            table::Column::left("ID", 36),
            table::Column::left("Name", 24).grow(),
            table::Column::left("State", 8),
            table::Column::left("Extension", 12),
            table::Column::left("Next run", 16),
        ],
        &cells,
    );
    let _ = writeln!(out, "\n  {} automation(s)\n", rows.len());
    out
}

fn trigger(trigger: &Trigger) -> String {
    match trigger {
        Trigger::Every { seconds } => format!("every {seconds}s"),
        Trigger::Cron(cron) => {
            let zone = cron.timezone.as_ref().map(|zone| format!(" {zone}"));
            format!("cron {}{}", cron.expression, zone.unwrap_or_default())
        }
        Trigger::Once { at } => format!("once at {}", time(Some(*at))),
        Trigger::Webhook(_) => trigger.kind().wire().into(),
    }
}

fn show(row: &Automation) -> String {
    let triggers: Vec<_> = row.triggers.iter().map(trigger).collect();
    let target = match row.target {
        Target::Session { .. } => "session",
        Target::New(_) => "new",
        Target::Temporary(_) => "temporary",
        Target::Persistent(_) => "persistent",
    };
    let last = row.last_run.as_ref().map_or_else(
        || "-".into(),
        |run| format!("{} {}", run.status.wire(), time(Some(run.created_at))),
    );
    format!(
        "  ID: {}\n  Name: {}\n  State: {}\n  Extension: {}\n  Triggers: {}\n  Target: {target}\n  Next run: {}\n  Last run: {last}\n",
        row.id,
        row.name,
        state(row),
        extension(row),
        triggers.join(", "),
        time(row.next_run_at)
    )
}

/// Turn an automation on or off.
#[derive(Serialize)]
struct Switch {
    enabled: bool,
}

pub(super) fn call(
    endpoint: &Endpoint,
    command: Automations,
    args: &Arguments,
) -> io::Result<Output> {
    let is_json = args.flag(Name::Json);
    let answer: AutomationList = endpoint.get(PATH)?;
    if command == Automations::List && is_json {
        return Ok(Output::stdout(format!("{}\n", crate::json_text(&answer))));
    }
    let rows = answer.automations;
    let command = match command {
        Automations::List => return Ok(Output::stdout(list(&rows))),
        Automations::Create => return Ok(Output::stdout(create(endpoint, &rows, args)?)),
        Automations::On(command) => command,
    };
    let row = find(&rows, args.value(Name::Id).unwrap_or_default())?;
    let name = label(row);
    let path = format!("{PATH}/{}", row.id);
    let out = match command {
        AutomationAction::Show if is_json => format!("{}\n", crate::json_text(row)),
        AutomationAction::Show => show(row),
        AutomationAction::Run => {
            let run: Run = endpoint.request(Method::POST, &format!("{path}/run"), None)?;
            format!("Started run {} of {name}: {}\n", run.id, run.status.wire())
        }
        AutomationAction::Pause | AutomationAction::Resume => {
            let enabled = command == AutomationAction::Resume;
            let change = Some(wire(&Switch { enabled }));
            endpoint.request::<IgnoredAny>(Method::PATCH, &path, change)?;
            format!("{} {name}\n", if enabled { "Resumed" } else { "Paused" })
        }
        AutomationAction::Delete => {
            endpoint.request::<IgnoredAny>(Method::DELETE, &path, None)?;
            format!("Deleted {name}\n")
        }
    };
    Ok(Output::stdout(out))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn row(id: &str, name: &str) -> Automation {
        serde_json::from_value(json!({
            "id":id, "name":name, "enabled":true, "prompt":"Go",
            "triggers":[{"kind":"every","seconds":60},{"kind":"cron","expression":"@daily","timezone":"UTC"}],
            "target":{"mode":"new"}, "delivery":{"push":true,"callback":null}, "model":null,
            "deliver_only":false, "created_at":1, "updated_at":1, "next_run_at":null,
            "webhook":null, "secrets":{"webhook":false,"callback":false}, "owner":null, "last_run":null,
        }))
        .unwrap()
    }

    #[test]
    fn prefix_is_case_insensitive_and_resolves_only_one_id() {
        let rows = [row("a1bc", "Build"), row("a1dd", "Review")];
        assert_eq!(find(&rows, "A1B").unwrap().name, "Build");
        assert!(
            find(&rows, "a1")
                .unwrap_err()
                .to_string()
                .contains("Ambiguous")
        );
        assert!(find(&rows, " ").is_err());
    }

    #[test]
    fn an_automation_shows_its_triggers_in_words() {
        let shown = show(&row("a1", "Build"));
        assert!(shown.contains("  Triggers: every 60s, cron @daily UTC\n  Target: new\n"));
        assert!(shown.ends_with("  Next run: -\n  Last run: -\n"));
    }
}
