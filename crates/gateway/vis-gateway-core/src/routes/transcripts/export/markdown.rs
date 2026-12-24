use super::*;
use vis_contract::{
    activity::{Row, Signal, State},
    gateway::{RequestKind, TurnCouncil},
};

pub(super) fn markdown(document: &Document) -> String {
    let session = &document.session;
    let turns = &document.turns;
    let title = session.title.as_deref().and_then(nonblank);
    let title = title.unwrap_or("Session");
    let id = &session.id;
    let mut out = format!(
        "# {title}

_Session `{id}` · {}_

",
        noun(turns.len(), "turn")
    );
    metrics(&mut out, document);
    let failed = failed_tools(turns);
    if !failed.is_empty() {
        let _ = write!(
            out,
            "<details>
<summary>Failed tools ({})</summary>

",
            failed.len()
        );
        for tool in failed {
            let _ = write!(
                out,
                "**{}** · {}

",
                tool.scope,
                escape(&tool.message)
            );
            if !tool.code.is_empty() {
                fenced(&mut out, &tool.code, &tool.language);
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
        turn_markdown(&mut out, session.agent_name, turn);
    }
    out
}

fn noun(n: usize, word: &str) -> String {
    format!("{n} {word}{}", if n == 1 { "" } else { "s" })
}

fn rounded(n: i64) -> String {
    if n < 1000 {
        return n.to_string();
    }
    let n = n as f64;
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

fn usd(n: f64) -> String {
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

fn active_duration(ms: i64) -> String {
    let sec = (ms.max(0) as f64 / 1000.0).round();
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

/// The usage that the metrics show, from the usage that the clients get.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Usage {
    input_tokens: i64,
    output_tokens: i64,
    cost_usd: f64,
    total_cost_usd: f64,
    fold_count: i64,
    turn_count: i64,
    iteration_count: i64,
    tool_call_count: i64,
    tool_failure_count: i64,
    subagents: Option<SubagentUsage>,
    cache_read_share_percent: Option<i64>,
    reusable_prefix_coverage_percent: Option<i64>,
    reusable_prefix_estimated: bool,
    model: Option<String>,
    duration_ms: i64,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct SubagentUsage {
    agent_count: i64,
    active_count: i64,
    iteration_count: i64,
    input_tokens: i64,
    output_tokens: i64,
    cost_usd: f64,
}

fn metrics(out: &mut String, document: &Document) {
    out.push_str(
        "<details>
<summary>Metrics</summary>

",
    );
    let Some(usage) = &document.usage else {
        out.push_str(
            "_No measured calls yet._

</details>

",
        );
        return;
    };
    let usage = Usage::deserialize(usage).unwrap_or_default();
    out.push_str(
        "| Metric | Value |
| --- | --- |
",
    );
    for (label, value) in metric_rows(&document.session, usage) {
        let _ = writeln!(out, "| {label} | {} |", value.replace('|', r"\|"));
    }
    out.push_str(
        "
</details>

",
    );
}

fn metric_rows(session: &ExportedSession, usage: Usage) -> Vec<(&'static str, String)> {
    let cost = if usage.subagents.is_some() {
        "Session cost"
    } else {
        "Cost"
    };
    let mut rows = vec![
        ("Total input", rounded(usage.input_tokens)),
        ("Total output", rounded(usage.output_tokens)),
        (cost, usd(usage.cost_usd)),
        ("Folds", rounded(usage.fold_count)),
        ("Turns", rounded(usage.turn_count)),
        ("Calls", rounded(usage.iteration_count)),
        ("Tools", rounded(usage.tool_call_count)),
        ("Tool failures", rounded(usage.tool_failure_count)),
    ];
    if let Some(team) = usage.subagents {
        let (count, active) = (rounded(team.agent_count), rounded(team.active_count));
        rows.extend([
            ("Subagents", format!("{count} · {active} active")),
            ("Subagent calls", rounded(team.iteration_count)),
            ("Subagent input", rounded(team.input_tokens)),
            ("Subagent output", rounded(team.output_tokens)),
            ("Subagent cost", usd(team.cost_usd)),
            ("Total cost", usd(usage.total_cost_usd)),
        ]);
    }
    let percent = |n: Option<i64>| n.map(|n| format!("{n}%"));
    let unknown = || "—".to_owned();
    let cached = percent(usage.cache_read_share_percent);
    let reused = percent(usage.reusable_prefix_coverage_percent).map(|reused| {
        let about = if usage.reusable_prefix_estimated {
            "≈"
        } else {
            ""
        };
        format!("{about}{reused}")
    });
    let pinned = session.model_pref.as_ref().map(|pin| pin.model.clone());
    let models = [usage.model, pinned, session.model.clone()];
    let mut models = models.into_iter().flatten();
    let model = models.find(|model| nonblank(model).is_some());
    rows.extend([
        ("Cached input", cached.unwrap_or_else(unknown)),
        ("Reuse coverage", reused.unwrap_or_else(unknown)),
        ("Model", model.unwrap_or_else(unknown)),
        ("Active", active_duration(usage.duration_ms)),
    ]);
    rows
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

/// A file in a list: its name, its kind and its media type.
#[derive(Deserialize)]
struct File {
    filename: Option<String>,
    kind: Option<String>,
    media_type: Option<String>,
}

fn attachments(out: &mut String, files: impl IntoIterator<Item = File>) {
    let mut any = false;
    for file in files {
        any = true;
        let mut names = [&file.filename, &file.kind].into_iter().flatten();
        let name = names.find_map(|name| nonblank(name));
        out.push_str("- Attachment: `");
        out.push_str(name.unwrap_or("file"));
        out.push('`');
        if let Some(media) = file.media_type {
            let _ = write!(out, " · {media}");
        }
        out.push('\n');
    }
    if any {
        out.push('\n');
    }
}

fn rows(block: &StepBlock) -> &[Row] {
    block
        .activity
        .as_ref()
        .map_or(&[], |activity| &activity.rows)
}

/// The state of a row in a turn that does not run any more.
fn state(block: &StepBlock, row: &Row) -> State {
    match (row.state, &block.error) {
        (State::Running, None) => State::Cancelled,
        (State::Running, Some(_)) => State::Failed,
        (state, _) => state,
    }
}

fn stopped(state: State) -> Option<&'static str> {
    matches!(state, State::Failed | State::Cancelled).then(|| state.wire())
}

fn digest_summary(blocks: &[&StepBlock]) -> String {
    let all = || blocks.iter().flat_map(|block| rows(block));
    let mut parts = Vec::new();
    for (signal, label) in [
        (Signal::Mutation, "mutation"),
        (Signal::Observation, "observation"),
        (Signal::Verification, "verification"),
        (Signal::External, "external action"),
    ] {
        let count = all().filter(|row| row.signal == signal).count();
        if count > 0 {
            parts.push(noun(count, label));
        }
    }
    let mut ends = Vec::new();
    for block in blocks {
        let before = ends.len();
        ends.extend(
            rows(block)
                .iter()
                .filter_map(|row| stopped(state(block, row))),
        );
        // An error that no row reports is a failure of its own.
        if ends.len() == before && block.error.is_some() {
            ends.push(State::Failed.wire());
        }
    }
    for word in [State::Failed.wire(), State::Cancelled.wire()] {
        let count = ends.iter().filter(|end| **end == word).count();
        if count > 0 {
            parts.push(format!("{count} {word}"));
        }
    }
    if parts.is_empty() {
        let title = if blocks.is_empty() {
            "THINKING"
        } else {
            "RAW EXECUTION"
        };
        parts.push(title.into());
    }
    let measured = blocks.iter().filter_map(|block| block.duration_ms);
    let measured = measured.fold(0, u64::saturating_add);
    if measured > 0 {
        parts.push(duration(measured));
    }
    parts.join(" · ")
}

fn block_markdown(out: &mut String, block: &StepBlock) {
    let code = code(block);
    if !code.is_empty() {
        fenced(out, code, language(block));
    }
    let rows = rows(block);
    for row in rows {
        let headline = headline(row);
        let _ = write!(out, "- {headline}");
        let summary = row.presentation.as_ref().map(|view| &view.summary);
        let details = [row.error_summary.as_ref(), summary];
        let detail = details
            .into_iter()
            .flatten()
            .find_map(|text| nonblank(text));
        if let Some(detail) = detail.filter(|detail| *detail != headline) {
            let _ = write!(out, " — {detail}");
        }
        if let Some(end) = stopped(state(block, row)) {
            let _ = write!(out, " _({end})_");
        }
        out.push('\n');
    }
    if !rows.is_empty() {
        out.push('\n');
    } else if let Some(stdout) = block.stdout.as_deref().and_then(nonblank) {
        fenced(out, strip_ansi(stdout).trim_end(), "text");
    }
    if let Some(error) = &block.error {
        out.push_str(
            "**Error**

",
        );
        fenced(out, error, "text");
    }
}

/// The headline of an Activity row. A quiet row, without a presentation, reads `verb · object`.
fn headline(row: &Row) -> String {
    let quiet = row.fallback.as_ref();
    if row.presentation.is_none()
        && let Some(quiet) = quiet.filter(|quiet| nonblank(&quiet.headline).is_some())
    {
        let object = quiet.object.as_deref().and_then(nonblank);
        let object = object.map(|object| format!(" · {object}"));
        return format!("{}{}", quiet.headline, object.unwrap_or_default());
    }
    let shown = row.presentation.as_ref().map(|view| &view.headline);
    let names = [shown, Some(&row.summary), Some(&row.operation)];
    let mut names = names.into_iter().flatten();
    let name = names.find_map(|name| nonblank(name));
    name.unwrap_or_default().to_owned()
}

fn run_markdown(out: &mut String, run: &[(&str, &Step)]) {
    let Some(&(prose, step)) = run.first() else {
        return;
    };
    for input in step.user_input.iter().flatten() {
        let message = input.display_request.as_deref().and_then(nonblank);
        let _ = write!(
            out,
            "**You →** {}

",
            message.unwrap_or(&input.request)
        );
    }
    if !prose.is_empty() {
        let _ = write!(
            out,
            "{prose}

"
        );
    }
    let blocks: Vec<_> = run.iter().flat_map(|(_, step)| &step.blocks).collect();
    let thinking: Vec<_> = run
        .iter()
        .filter_map(|(_, step)| nonblank(step.thinking.as_deref()?))
        .map(str::trim)
        .collect();
    if !blocks.is_empty() || !thinking.is_empty() {
        let _ = write!(
            out,
            "<details>
<summary>▸ {}</summary>

",
            escape(&digest_summary(&blocks))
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
        for block in blocks {
            block_markdown(out, block);
        }
        out.push_str(
            "</details>

",
        );
    }
    let files = run.iter().flat_map(|(_, step)| &step.attachments).flatten();
    attachments(
        out,
        files.map(|file| File {
            filename: file.filename.clone(),
            kind: Some(file.kind.clone()),
            media_type: Some(file.media_type.clone()),
        }),
    );
}

/// What the Markdown says of a turn beside its steps.
#[derive(Default, Deserialize)]
#[serde(default)]
struct TurnText {
    request: Option<String>,
    display_request: Option<String>,
    #[serde(deserialize_with = "or_default")]
    request_kind: Option<RequestKind>,
    #[serde(deserialize_with = "or_default")]
    council: Option<TurnCouncil>,
    #[serde(deserialize_with = "or_default")]
    attachments: Vec<File>,
    #[serde(deserialize_with = "content::stored")]
    content: Vec<Block>,
    #[serde(deserialize_with = "or_default")]
    duration_ms: Option<u64>,
    meta_summary: Option<String>,
}

fn council_text(council: Option<&TurnCouncil>, request: &str) -> String {
    let Some(council) = council else {
        return request.to_owned();
    };
    let text = |note: &Option<String>, content: &str| {
        let note = note.as_deref().and_then(nonblank);
        note.map_or_else(|| content.to_owned(), plain)
    };
    let entries = council.entries.iter().flatten();
    let entries: Vec<_> = entries
        .map(|entry| text(&entry.note, &entry.content))
        .collect();
    if entries.is_empty() {
        return text(&council.note, &council.content);
    }
    entries.join(
        "

",
    )
}

fn turn_markdown(out: &mut String, agent: &str, turn: &Turn) {
    let text = TurnText::deserialize(&turn.fields).unwrap_or_default();
    let request = text.display_request.as_deref().and_then(nonblank);
    let request = request.or(text.request.as_deref()).unwrap_or("").trim();
    if text.request_kind == Some(RequestKind::Council) {
        let _ = write!(
            out,
            "## Council

{}

",
            council_text(text.council.as_ref(), request)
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
        attachments(out, text.attachments);
    }
    let _ = write!(
        out,
        "## {agent}

"
    );
    let answer: Vec<_> = text
        .content
        .iter()
        .filter_map(|block| nonblank(block.prose()?))
        .map(str::trim)
        .collect();
    steps_markdown(out, &turn.steps, &answer);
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
    let time = text.duration_ms.map(duration);
    let footer = [text.meta_summary, time].into_iter().flatten();
    let footer: Vec<_> = footer.filter(|part| nonblank(part).is_some()).collect();
    if !footer.is_empty() {
        let _ = write!(
            out,
            "_{}_

",
            footer.join(" · ")
        );
    }
}

/// The steps in runs. A run starts at a step with prose or with a message of the user. Prose that
/// is also in the answer shows only there.
fn steps_markdown(out: &mut String, steps: &[Step], answer: &[&str]) {
    let mut run = Vec::new();
    for step in steps {
        let prose = step.assistant_prose.as_deref().unwrap_or("").trim();
        let prose = if answer.contains(&prose) { "" } else { prose };
        let is_thinking = step.thinking.as_deref().and_then(nonblank).is_some();
        if !prose.is_empty() || step.user_input.iter().flatten().next().is_some() {
            run_markdown(out, &run);
            run.clear();
        } else if !is_thinking
            && step.blocks.is_empty()
            && step.attachments.iter().flatten().next().is_none()
        {
            continue;
        }
        run.push((prose, step));
    }
    run_markdown(out, &run);
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_contract::{
        activity::{Fallback, Presentation, Projection},
        gateway::StepStatus,
        ids::{BlockId, StepId},
    };

    fn block(index: u64) -> StepBlock {
        let id = BlockId::at(&StepId::at("a", 1), index);
        StepBlock::new(id, index, StepStatus::Done)
    }

    #[test]
    fn the_code_of_a_block_is_in_the_export() {
        let blocks = vec![
            StepBlock {
                code: Nullable::Value("show()".into()),
                stdout: Some("one".into()),
                ..block(0)
            },
            StepBlock {
                code: Nullable::Value("wrapped".into()),
                display_code: Some("show()".into()),
                display_language: Some("echo".into()),
                ..block(1)
            },
        ];
        let step = Step::new(StepId::at("a", 1), 1, 1, StepStatus::Done, blocks);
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
        let row = |operation: &str, summary: &str, verb: &str| Row {
            fallback: Some(Fallback::new(verb.into())),
            ..Row::quiet(operation.into(), Signal::Generic, summary.into())
        };
        let mut read = row("cat", "read_file", "Read");
        read.fallback.as_mut().unwrap().object = Some("src/main.rs".into());
        let mut edited = row("patch", "", "Edit");
        edited.presentation = Some(Presentation::new(
            "Edited app.rs".into(),
            String::new(),
            Vec::new(),
        ));
        let form = StepBlock {
            activity: Projection::of(vec![read, row("grep", "", "Searched"), edited]),
            ..block(0)
        };
        let mut out = String::new();
        block_markdown(&mut out, &form);
        assert!(out.contains("- Read · src/main.rs"), "{out}");
        assert!(out.contains("- Searched\n"), "{out}");
        assert!(out.contains("- Edited app.rs"), "{out}");
    }
}
