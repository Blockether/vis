//! Project automation records into picker items and details.

use super::{catalog::text, presets::list};
use serde_json::Value;
use time::{OffsetDateTime, UtcOffset};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Verb {
    Details,
    Run,
    Toggle,
    Runs,
    WebhookSecret,
    CallbackSecret,
    Delete,
}

pub fn actions(row: &Value) -> Vec<(Verb, String)> {
    use Verb::*;
    let mut out = vec![
        (Details, "Details".into()),
        (Run, "Run now".into()),
        (
            Toggle,
            if row["enabled"] == true {
                "Pause"
            } else {
                "Resume"
            }
            .into(),
        ),
        (Runs, "Runs".into()),
    ];
    let mut add_secret = |id, kind: &str| {
        let change = if row["secrets"][kind] == true {
            "Replace"
        } else {
            "Create"
        };
        out.push((id, format!("{change} {kind} secret")));
    };
    if list(row, "triggers").iter().any(|r| r["kind"] == "webhook") {
        add_secret(WebhookSecret, "webhook");
    }
    if !row["delivery"]["callback"].is_null() {
        add_secret(CallbackSecret, "callback");
    }
    out.push((Delete, "Delete".into()));
    out
}

pub fn time_label(ms: &Value, offset: UtcOffset) -> Option<String> {
    let time = OffsetDateTime::from_unix_timestamp(ms.as_i64()?.div_euclid(1000))
        .ok()?
        .checked_to_offset(offset)?;
    Some(format!(
        "{:04}-{:02}-{:02} {:02}:{:02}",
        time.year(),
        u8::from(time.month()),
        time.day(),
        time.hour(),
        time.minute()
    ))
}

fn state(row: &Value) -> &'static str {
    if row["enabled"] == true {
        "On"
    } else {
        "Paused"
    }
}

pub fn hint(row: &Value, offset: UtcOffset) -> String {
    let mut parts = vec![state(row).to_owned()];
    if let Some(owner) = row["owner"]["extension"].as_str() {
        parts.push(format!("extension {owner}"));
    }
    if let Some(time) = time_label(&row["next_run_at"], offset) {
        parts.push(format!("next {time}"));
    }
    parts.join(" · ")
}

pub fn trigger_label(row: &Value, offset: UtcOffset) -> String {
    match text(row, "kind") {
        "cron" => [
            Some("cron"),
            row["expression"].as_str(),
            row["timezone"].as_str(),
        ]
        .into_iter()
        .flatten()
        .collect::<Vec<_>>()
        .join(" "),
        "every" => {
            let seconds = row["seconds"].as_i64().unwrap_or(0);
            let (n, unit) = [(86400, "d"), (3600, "h"), (60, "min"), (1, "s")]
                .into_iter()
                .find(|(n, _)| seconds % n == 0)
                .expect("one divides any integer");
            format!("every {} {unit}", seconds / n)
        }
        "once" => format!(
            "once at {}",
            time_label(&row["at"], offset).unwrap_or_default()
        ),
        "webhook" => format!("{} webhook", text(row, "signature")),
        other => other.into(),
    }
}

pub fn detail_markdown(row: &Value, offset: UtcOffset) -> String {
    let mut parts = vec![format!("- State: {}", state(row))];
    if let Some(extension) = row["owner"]["extension"].as_str() {
        parts.push(format!(
            "- From extension: `{extension}`, key `{}`. The extension owns the definition.",
            text(&row["owner"], "key")
        ));
    }
    parts.push(format!(
        "- Triggers: {}",
        list(row, "triggers")
            .iter()
            .map(|r| trigger_label(r, offset))
            .collect::<Vec<_>>()
            .join(", ")
    ));
    let target = &row["target"];
    let target = match text(target, "mode") {
        "session" => format!("the session `{}`", text(target, "session_id")),
        "new" => "a new session for each run".into(),
        "temporary" => "a temporary session for each run".into(),
        "persistent" => "one session that Vis keeps for all runs".into(),
        _ => "unknown".into(),
    };
    parts.push(format!("- Target: {target}"));
    let mut delivery = vec!["the session".to_owned()];
    if row["delivery"]["push"] == true {
        delivery.push("Push".into());
    }
    if let Some(url) = row["delivery"]["callback"]["url"].as_str() {
        delivery.push(format!("a callback to {url}"));
    }
    parts.push(format!("- Delivery: {}", delivery.join(", ")));
    if row["deliver_only"] == true {
        parts.push("- Sends the prompt text without a model".into());
    }
    let next = time_label(&row["next_run_at"], offset).unwrap_or_else(|| "none".into());
    parts.push(format!("- Next run: {next}"));
    let last = &row["last_run"];
    let last = if last.is_null() {
        "none".into()
    } else {
        format!(
            "{} at {}",
            text(last, "status"),
            time_label(&last["created_at"], offset).unwrap_or_default()
        )
    };
    parts.push(format!("- Last run: {last}"));
    if let Some(path) = row["webhook"]["path"].as_str() {
        parts.push(format!("- Webhook path: `{path}`"));
    }
    format!(
        "{}\n\n```text\n{}\n```\n",
        parts.join("\n"),
        text(row, "prompt")
    )
}

pub fn runs_markdown(rows: &[Value], offset: UtcOffset) -> String {
    if rows.is_empty() {
        return "No runs yet.".into();
    }
    let mut out = String::from("| Created | Trigger | Status | Result |\n|---|---|---|---|\n");
    for row in rows {
        use std::fmt::Write as _;
        let created = time_label(&row["created_at"], offset).unwrap_or_default();
        let result = ["error", "answer", "reason"]
            .into_iter()
            .find_map(|k| row[k].as_str())
            .unwrap_or_default();
        let result = result.split_whitespace().collect::<Vec<_>>().join(" ");
        let result = vis_tui_width::ellipsize(&result, 80).replace('|', "\\|");
        let _ = writeln!(
            out,
            "| {created} | {} | {} | {result} |",
            text(row, "trigger"),
            text(row, "status")
        );
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    #[test]
    fn actions_follow_the_definition_and_run_table_keeps_cells_on_one_line() {
        let row = json!({"enabled":true,"owner":{"extension":"sample"},"next_run_at":0,"triggers":[{"kind":"webhook","signature":"hmac"}],"secrets":{"webhook":true}});
        assert_eq!(
            hint(&row, UtcOffset::UTC),
            "On · extension sample · next 1970-01-01 00:00"
        );
        assert!(actions(&row).contains(&(Verb::WebhookSecret, "Replace webhook secret".into())));
        assert!(
            !actions(&row)
                .iter()
                .any(|(id, _)| *id == Verb::CallbackSecret)
        );
        assert_eq!(actions(&row)[2], (Verb::Toggle, "Pause".into()));
        assert_eq!(
            trigger_label(&json!({"kind":"every","seconds":3600}), UtcOffset::UTC),
            "every 1 h"
        );
        assert!(
            runs_markdown(
                &[json!({"created_at":0,"answer":"a\n | b"})],
                UtcOffset::UTC
            )
            .ends_with("a \\| b |\n")
        );
    }
}
