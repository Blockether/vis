//! Manage stored automations through the same authenticated client as status.
use super::{Endpoint, Method, Output, argument, fs, io};
use serde_json::{Value, json};
use std::io::Read;
use vis_cli::Arguments;

const PATH: &str = "/v1/automations";
fn text<'a>(v: &'a Value, key: &str) -> &'a str {
    v[key].as_str().unwrap_or("-")
}
fn label(v: &Value) -> String {
    format!("{} ({})", text(v, "id"), text(v, "name"))
}
fn state(v: &Value) -> &str {
    if v["enabled"] == true {
        "enabled"
    } else {
        "paused"
    }
}
fn time(v: &Value) -> String {
    v.as_i64().map_or_else(|| "-".into(), super::table::date)
}

fn find(items: &[Value], needle: &str) -> io::Result<Value> {
    let input = needle.trim().to_ascii_lowercase();
    if let Some(exact) = items
        .iter()
        .find(|a| text(a, "id").eq_ignore_ascii_case(&input))
    {
        return Ok(exact.clone());
    }
    let matches = items
        .iter()
        .filter(|a| !input.is_empty() && text(a, "id").to_ascii_lowercase().starts_with(&input))
        .collect::<Vec<_>>();
    match matches.as_slice() {
        [one] => Ok((*one).clone()),
        [] => Err(argument(&format!(
            "Automation not found: {needle}. List them with: vis-agent automations list"
        ))),
        _ => Err(argument(&format!(
            "Ambiguous automation id: {needle} ({} matches)\n{}",
            matches.len(),
            matches
                .iter()
                .map(|a| format!("  {}", label(a)))
                .collect::<Vec<_>>()
                .join("\n")
        ))),
    }
}

fn source(args: &Arguments) -> io::Result<Value> {
    let name = args.value("file").ok_or_else(|| {
        argument("Name the definition file, or - for stdin: vis-agent automations create FILE")
    })?;
    let bytes = if name == "-" {
        let mut buf = Vec::new();
        io::stdin().take(1_048_577).read_to_end(&mut buf)?;
        buf
    } else {
        fs::read(name).map_err(|_| argument(&format!("No definition file at {name}")))?
    };
    let object = serde_json::from_slice::<Value>(&bytes)
        .ok()
        .filter(Value::is_object);
    object.ok_or_else(|| argument(&format!("The definition in {name} is not a JSON object")))
}

pub(super) fn call(endpoint: &Endpoint, command: &str, args: &Arguments) -> io::Result<Output> {
    let all = endpoint.request(Method::GET, PATH, None)?;
    let items = all["automations"]
        .as_array()
        .map(Vec::as_slice)
        .unwrap_or_default();
    let out = match command {
        "list" if args.flag("json") => format!("{all}\n"),
        "list" if items.is_empty() => "No automations.\n".into(),
        "list" => {
            let mut out = "\n  Automations\n\n".to_owned();
            let rows: Vec<Vec<String>> = items
                .iter()
                .map(|a| {
                    vec![
                        text(a, "id").to_string(),
                        text(a, "name").to_string(),
                        state(a).to_string(),
                        text(&a["owner"], "extension").to_string(),
                        time(&a["next_run_at"]),
                    ]
                })
                .collect();
            super::table::render(
                &mut out,
                &[
                    super::table::Column::left("ID", 36),
                    super::table::Column::left("Name", 24).grow(),
                    super::table::Column::left("State", 8),
                    super::table::Column::left("Extension", 12),
                    super::table::Column::left("Next run", 16),
                ],
                &rows,
            );
            use std::fmt::Write;
            let _ = writeln!(out, "\n  {} automation(s)\n", items.len());
            out
        }
        "create" => {
            let definition = source(args)?;
            let same = items
                .iter()
                .filter(|a| a["owner"].is_null() && a["name"] == definition["name"])
                .collect::<Vec<_>>();
            let (method, path, verb) = match same.as_slice() {
                [] => (Method::POST, PATH.to_owned(), "Created"),
                [a] => (
                    Method::PATCH,
                    format!("{PATH}/{}", text(a, "id")),
                    "Updated",
                ),
                _ => {
                    return Err(argument(&format!(
                        "{} automations have the name {}. Delete or rename all but one:\n{}",
                        same.len(),
                        definition["name"],
                        same.iter()
                            .map(|a| format!("  {}", label(a)))
                            .collect::<Vec<_>>()
                            .join("\n")
                    )));
                }
            };
            let result = endpoint.request(method, &path, Some(definition))?;
            format!("{verb} {}\n", text(&result, "id"))
        }
        _ => {
            let a = find(items, args.value("id").unwrap_or_default())?;
            let name = label(&a);
            let path = format!("{PATH}/{}", text(&a, "id"));
            match command {
                "show" if args.flag("json") => {
                    format!("{}\n", endpoint.request(Method::GET, &path, None)?)
                }
                "show" => {
                    let triggers = a["triggers"]
                        .as_array()
                        .into_iter()
                        .flatten()
                        .map(|t| match text(t, "kind") {
                            "every" => format!("every {}s", t["seconds"]),
                            "cron" => format!(
                                "cron {}{}",
                                text(t, "expression"),
                                t["timezone"]
                                    .as_str()
                                    .map_or_else(String::new, |tz| format!(" {tz}"))
                            ),
                            "once" => format!("once at {}", time(&t["at"])),
                            other => other.into(),
                        })
                        .collect::<Vec<_>>()
                        .join(", ");
                    let last = if a["last_run"].is_null() {
                        "-".into()
                    } else {
                        format!(
                            "{} {}",
                            text(&a["last_run"], "status"),
                            time(&a["last_run"]["created_at"])
                        )
                    };
                    format!(
                        "  ID: {}\n  Name: {}\n  State: {}\n  Extension: {}\n  Triggers: {triggers}\n  Target: {}\n  Next run: {}\n  Last run: {last}\n",
                        text(&a, "id"),
                        text(&a, "name"),
                        state(&a),
                        text(&a["owner"], "extension"),
                        text(&a["target"], "mode"),
                        time(&a["next_run_at"])
                    )
                }
                "run" => {
                    let run = endpoint.request(Method::POST, &format!("{path}/run"), None)?;
                    format!(
                        "Started run {} of {name}: {}\n",
                        text(&run, "id"),
                        text(&run, "status")
                    )
                }
                "pause" | "resume" => {
                    let enabled = command == "resume";
                    endpoint.request(Method::PATCH, &path, Some(json!({"enabled":enabled})))?;
                    format!("{} {name}\n", if enabled { "Resumed" } else { "Paused" })
                }
                "delete" => {
                    endpoint.request(Method::DELETE, &path, None)?;
                    format!("Deleted {name}\n")
                }
                _ => return Ok(Output::unimplemented()),
            }
        }
    };
    Ok(Output::stdout(out))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn prefix_is_case_insensitive_and_resolves_only_one_id() {
        let rows = [
            json!({"id":"a1bc","name":"Build"}),
            json!({"id":"a1dd","name":"Review"}),
        ];
        assert_eq!(find(&rows, "A1B").unwrap()["name"], "Build");
        assert!(
            find(&rows, "a1")
                .unwrap_err()
                .to_string()
                .contains("Ambiguous")
        );
        assert!(find(&rows, " ").is_err());
    }
}
