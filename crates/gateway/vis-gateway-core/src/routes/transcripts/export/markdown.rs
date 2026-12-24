use super::*;

pub(super) fn markdown(data: &Value) -> String {
    let session = &data["session"];
    let turns = array(&data["turns"]);
    let title = nonblank(&session["title"]).unwrap_or("Session");
    let agent = nonblank(&session["agent_name"]).unwrap_or("Vis");
    let id = string(&session["id"]);
    let mut out = format!(
        "# {title}

_Session `{id}` · {}_

",
        noun(turns.len(), "turn")
    );
    metrics(&mut out, session, &data["usage"]);
    let failed = failed_tools(turns);
    if !failed.is_empty() {
        let _ = write!(
            out,
            "<details>
<summary>Failed tools ({})</summary>

",
            failed.len()
        );
        for form in failed {
            let _ = write!(
                out,
                "**{}** · {}

",
                string(&form["scope"]),
                escape(string(&form["message"]))
            );
            let code = string(&form["code"]);
            if !code.is_empty() {
                fenced(&mut out, code, string(&form["language"]));
            }
        }
        out.push_str(
            "</details>

",
        );
    }
    if turns.is_empty() {
        out.push_str(
            "_This session has no turns._
",
        );
    }
    for (i, turn) in turns.iter().enumerate() {
        if i > 0 {
            out.push_str(
                "---

",
            );
        }
        turn_markdown(&mut out, agent, turn);
    }
    out
}

fn noun(n: usize, word: &str) -> String {
    format!("{n} {word}{}", if n == 1 { "" } else { "s" })
}

fn numbering(v: &Value) -> String {
    let n = v.as_f64().unwrap_or_default();
    if n < 1000.0 {
        return n.to_string();
    }
    if n < 1_000_000.0 {
        let d = usize::from(n < 10_000.0);
        return format!("{:.d$}k", n / 1000.0);
    }
    if n < 1_000_000_000.0 {
        let d = usize::from(n < 10_000_000.0);
        return format!("{:.d$}M", n / 1_000_000.0);
    }
    format!("{:.1}B", n / 1_000_000_000.0)
}

fn usd(value: &Value) -> String {
    let n = value.as_f64().unwrap_or_default();
    if n <= 0.0 {
        return "$0".into();
    }
    if n < 0.01 {
        return "<$0.01".into();
    }
    if n < 1000.0 {
        return format!("${n:.2}");
    }
    let text = format!("{:.0}", n.round());
    let mut out = String::from("$");
    for (i, c) in text.chars().enumerate() {
        if i != 0 && (text.len() - i).is_multiple_of(3) {
            out.push(',');
        }
        out.push(c);
    }
    out
}

fn active_duration(value: &Value) -> String {
    let n = value.as_f64().unwrap_or_default();
    let sec = (n.max(0.0) / 1000.0).round();
    if sec < 60.0 {
        format!("{sec:.0}s")
    } else if sec < 3600.0 {
        format!("{:.0}m", (sec / 60.0).round())
    } else if sec < 86400.0 {
        format!("{:.1}h", sec / 3600.0)
    } else {
        format!("{:.1}d", sec / 86400.0)
    }
}

fn duration(value: &Value) -> Option<String> {
    let ms = value.as_i64().filter(|n| *n >= 0)?;
    Some(if ms == 0 {
        "<1ms".into()
    } else if ms < 1000 {
        format!("{ms}ms")
    } else if ms < 60_000 {
        format!("{:.1}s", ms as f64 / 1000.0)
    } else {
        format!("{}m {}s", ms / 60_000, ms / 1000 % 60)
    })
}

fn metrics(out: &mut String, session: &Value, usage: &Value) {
    out.push_str(
        "<details>
<summary>Metrics</summary>

",
    );
    if usage.is_null() {
        out.push_str(
            "_No measured calls yet._

</details>

",
        );
        return;
    }
    out.push_str(
        "| Metric | Value |
| --- | --- |
",
    );
    let sub = &usage["subagents"];
    let row = |out: &mut String, label, value: &str| {
        let _ = writeln!(out, "| {label} | {} |", value.replace('|', r"\|"));
    };
    row(out, "Total input", &numbering(&usage["input_tokens"]));
    row(out, "Total output", &numbering(&usage["output_tokens"]));
    row(
        out,
        if sub.is_null() {
            "Cost"
        } else {
            "Session cost"
        },
        &usd(&usage["cost_usd"]),
    );
    for (label, key) in [
        ("Folds", "fold_count"),
        ("Turns", "turn_count"),
        ("Calls", "iteration_count"),
        ("Tools", "tool_call_count"),
        ("Tool failures", "tool_failure_count"),
    ] {
        row(out, label, &numbering(&usage[key]));
    }
    if !sub.is_null() {
        row(
            out,
            "Subagents",
            &format!(
                "{} · {} active",
                numbering(&sub["agent_count"]),
                numbering(&sub["active_count"])
            ),
        );
        for (label, key) in [
            ("Subagent calls", "iteration_count"),
            ("Subagent input", "input_tokens"),
            ("Subagent output", "output_tokens"),
        ] {
            row(out, label, &numbering(&sub[key]));
        }
        row(out, "Subagent cost", &usd(&sub["cost_usd"]));
        row(out, "Total cost", &usd(&usage["total_cost_usd"]));
    }
    let pct = |key| usage[key].as_i64().map(|n| format!("{n}%"));
    row(
        out,
        "Cached input",
        &pct("cache_read_share_percent").unwrap_or_else(|| "—".into()),
    );
    let mut reuse = pct("reusable_prefix_coverage_percent").unwrap_or_else(|| "—".into());
    if reuse != "—" && usage["reusable_prefix_estimated"] == true {
        reuse.insert(0, '≈');
    }
    row(out, "Reuse coverage", &reuse);
    row(
        out,
        "Model",
        [
            &usage["model"],
            &session["model_pref"]["model"],
            &session["model"],
        ]
        .into_iter()
        .find_map(nonblank)
        .unwrap_or("—"),
    );
    row(out, "Active", &active_duration(&usage["duration_ms"]));
    out.push_str(
        "
</details>

",
    );
}

fn escape(text: &str) -> String {
    text.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
}

fn plain(text: &str) -> String {
    let mut escaped = String::new();
    for c in text.chars() {
        if c.is_ascii_punctuation() && c != '-' && c != ':' {
            escaped.push('\\');
        }
        escaped.push(c);
    }
    escaped
}

fn fenced(out: &mut String, value: &str, language: &str) {
    let n = value
        .split(|c| c != '`')
        .map(str::len)
        .max()
        .unwrap_or_default();
    let ticks = "`".repeat(3.max(n + 1));
    let language = if language
        .bytes()
        .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-' | b'+'))
    {
        language
    } else {
        "text"
    };
    let _ = write!(
        out,
        "{ticks}{language}
{value}
{ticks}

"
    );
}

fn strip_ansi(value: &str) -> String {
    let mut out = String::new();
    let mut chars = value.chars().peekable();
    while let Some(c) = chars.next() {
        if c == '\u{001b}' && chars.peek() == Some(&'[') {
            chars.next();
            for b in chars.by_ref() {
                if ('@'..='~').contains(&b) {
                    break;
                }
            }
        } else {
            out.push(c);
        }
    }
    out
}

fn attachments(out: &mut String, rows: impl IntoIterator<Item = Value>) {
    let mut any = false;
    for row in rows {
        any = true;
        let filename = nonblank(&row["filename"])
            .or_else(|| nonblank(&row["kind"]))
            .unwrap_or("file");
        let _ = write!(out, "- Attachment: `{filename}`");
        if let Some(media) = row["media_type"].as_str() {
            let _ = write!(out, " · {media}");
        }
        out.push('\n');
    }
    if any {
        out.push('\n');
    }
}

fn state<'a>(form: &Value, row: &'a Value) -> &'a str {
    let status = string(&row["state"]);
    if status != "running" {
        return status;
    }
    let error = &form["error"];
    let interrupted = matches!(
        error["type"].as_str(),
        Some("vis/interrupted" | ":vis/interrupted")
    );
    if error.is_null() || interrupted {
        "cancelled"
    } else {
        "failed"
    }
}

fn digest_summary(forms: &[&Value]) -> String {
    let mut signals = BTreeMap::<&str, usize>::new();
    let mut errors = BTreeMap::<&str, usize>::new();
    let mut measured = 0_i64;
    for form in forms {
        let mut reported = false;
        for row in array(&form["activity"]["rows"]) {
            *signals.entry(string(&row["signal"])).or_default() += 1;
            let status = state(form, row);
            reported |= matches!(status, "failed" | "cancelled");
            *errors.entry(status).or_default() += 1;
        }
        if !reported && !form["error"].is_null() {
            *errors.entry("failed").or_default() += 1;
        }
        measured = measured.saturating_add(form["duration_ms"].as_i64().unwrap_or_default().max(0));
    }
    let mut parts = Vec::new();
    for (key, label) in [
        ("mutation", "mutation"),
        ("observation", "observation"),
        ("verification", "verification"),
        ("external", "external action"),
    ] {
        if let Some(&n) = signals.get(key) {
            parts.push(noun(n, label));
        }
    }
    for key in ["failed", "cancelled"] {
        if let Some(n) = errors.get(key) {
            parts.push(format!("{n} {key}"));
        }
    }
    if parts.is_empty() {
        parts.push(
            if forms.is_empty() {
                "THINKING"
            } else {
                "RAW EXECUTION"
            }
            .into(),
        );
    }
    if measured > 0
        && let Some(time) = duration(&json!(measured))
    {
        parts.push(time);
    }
    parts.join(" · ")
}

fn form_markdown(out: &mut String, form: &Value) {
    let code = form_code(form);
    if !code.is_empty() {
        let language = nonblank(&form["display_language"]).unwrap_or("text");
        fenced(out, code, language);
    }
    let rows = array(&form["activity"]["rows"]);
    for row in rows {
        let headline = row_headline(row);
        let _ = write!(out, "- {headline}");
        if let Some(detail) = [&row["error_summary"], &row["presentation"]["summary"]]
            .into_iter()
            .find_map(nonblank)
            .filter(|s| *s != headline)
        {
            let _ = write!(out, " — {detail}");
        }
        let status = state(form, row);
        if matches!(status, "failed" | "cancelled") {
            let _ = write!(out, " _({status})_");
        }
        out.push('\n');
    }
    if !rows.is_empty() {
        out.push('\n');
    } else if let Some(stdout) = nonblank(&form["stdout"]) {
        fenced(out, strip_ansi(stdout).trim_end(), "text");
    }
    if !form["error"].is_null() {
        out.push_str(
            "**Error**

",
        );
        fenced(out, &error_text(&form["error"]), "text");
    }
}

/// The headline of an Activity row. A quiet row, without a presentation, reads `verb · object`.
fn row_headline(row: &Value) -> String {
    let fallback = |key: &str| {
        row.get("fallback")
            .and_then(|f| f.get(key))
            .and_then(nonblank)
    };
    let quiet = row.get("presentation").is_none_or(Value::is_null).then(|| {
        let verb = fallback("headline")?;
        Some(
            fallback("object")
                .map_or_else(|| verb.to_owned(), |object| format!("{verb} · {object}")),
        )
    });
    quiet.flatten().unwrap_or_else(|| {
        [
            &row["presentation"]["headline"],
            &row["summary"],
            &row["operation"],
        ]
        .into_iter()
        .find_map(nonblank)
        .unwrap_or_default()
        .to_owned()
    })
}

fn run_markdown(out: &mut String, run: &[(&str, &Value)]) {
    let Some(&(prose, step)) = run.first() else {
        return;
    };
    for user in array(&step["user_input"]) {
        let message =
            nonblank(&user["display_request"]).unwrap_or_else(|| string(&user["request"]));
        let _ = write!(
            out,
            "**You →** {message}

"
        );
    }
    if !prose.is_empty() {
        let _ = write!(
            out,
            "{prose}

"
        );
    }
    let forms: Vec<_> = run.iter().flat_map(|(_, s)| array(&s["blocks"])).collect();
    let thinking: Vec<_> = run
        .iter()
        .filter_map(|(_, s)| nonblank(&s["thinking"]))
        .map(str::trim)
        .collect();
    if !forms.is_empty() || !thinking.is_empty() {
        let _ = write!(
            out,
            "<details>
<summary>▸ {}</summary>

",
            escape(&digest_summary(&forms))
        );
        if !thinking.is_empty() {
            for line in thinking
                .join(
                    "

",
                )
                .lines()
            {
                let _ = writeln!(out, "> {line}");
            }
            out.push('\n');
        }
        for form in forms {
            form_markdown(out, form);
        }
        out.push_str(
            "</details>

",
        );
    }
    attachments(
        out,
        run.iter()
            .flat_map(|(_, s)| array(&s["attachments"]).iter().cloned()),
    );
}

fn turn_markdown(out: &mut String, agent: &str, turn: &Value) {
    let request = nonblank(&turn["display_request"])
        .unwrap_or_else(|| string(&turn["request"]))
        .trim();
    if turn["request_kind"] == "council" {
        let council = &turn["council"];
        out.push_str(
            "## Council

",
        );
        let entries = array(&council["entries"]);
        if entries.is_empty() {
            if let Some(note) = nonblank(&council["note"]) {
                out.push_str(&plain(note));
            } else {
                out.push_str(council["content"].as_str().unwrap_or(request));
            }
        } else {
            let body = entries
                .iter()
                .map(|e| nonblank(&e["note"]).map_or_else(|| string(&e["content"]).into(), plain))
                .collect::<Vec<_>>()
                .join(
                    "

",
                );
            out.push_str(&body);
        }
        out.push_str(
            "

",
        );
    } else {
        let _ = write!(
            out,
            "## You

{}

",
            if request.is_empty() {
                "_(empty)_"
            } else {
                request
            }
        );
        attachments(out, array(&turn["attachments"]).iter().cloned());
    }
    let _ = write!(
        out,
        "## {agent}

"
    );
    let answer: Vec<_> = array(&turn["content"])
        .iter()
        .filter(|b| b["type"] == "prose")
        .filter_map(|b| nonblank(&b["markdown"]).or_else(|| nonblank(&b["text"])))
        .map(str::trim)
        .collect();
    let mut run = Vec::new();
    for step in array(&turn["steps"]) {
        let prose = string(&step["assistant_prose"]).trim();
        let prose = if answer.contains(&prose) { "" } else { prose };
        let inputs = !array(&step["user_input"]).is_empty();
        if !prose.is_empty() || inputs {
            if !run.is_empty() {
                run_markdown(out, &run);
                run.clear();
            }
        } else if nonblank(&step["thinking"]).is_none()
            && array(&step["blocks"]).is_empty()
            && array(&step["attachments"]).is_empty()
        {
            continue;
        }
        run.push((prose, step));
    }
    if !run.is_empty() {
        run_markdown(out, &run);
    }
    if !answer.is_empty() {
        let _ = write!(
            out,
            "{}

",
            answer.join(
                "

"
            )
        );
    }
    let time = duration(&turn["duration_ms"]).unwrap_or_default();
    let footer = [string(&turn["meta_summary"]), &time]
        .into_iter()
        .filter(|s| !s.trim().is_empty())
        .collect::<Vec<_>>()
        .join(" · ");
    if !footer.is_empty() {
        let _ = write!(
            out,
            "_{footer}_

"
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_code_of_a_block_is_in_the_export() {
        let step = json!({"blocks": [
            {"code": "show()", "stdout": "one"},
            {"code": "wrapped", "display_code": "show()", "display_language": "echo"},
        ]});
        let mut out = String::new();
        run_markdown(&mut out, &[("", &step)]);
        assert!(
            out.contains("```text\nshow()\n```\n\n```text\none"),
            "{out}"
        );
        assert!(out.contains("```echo\nshow()"), "{out}");
    }

    #[test]
    fn a_quiet_activity_row_reads_verb_and_object() {
        let form = json!({"activity": {"rows": [
            {"fallback": {"headline": "Read", "object": "src/main.rs"}, "summary": "read_file"},
            {"fallback": {"headline": "Searched"}, "operation": "grep"},
            {"presentation": {"headline": "Edited app.rs"}, "fallback": {"headline": "Edit"}},
        ]}});
        let mut out = String::new();
        form_markdown(&mut out, &form);
        assert!(out.contains("- Read · src/main.rs"), "{out}");
        assert!(out.contains("- Searched\n"), "{out}");
        assert!(out.contains("- Edited app.rs"), "{out}");
    }
}
