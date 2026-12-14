//! Group and paint the ordered receipts in an Activity record.

use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::LazyLock,
};
use vis_tui_text::{Style, ellipsize, fold_columns, width, word_wrap};

use super::{
    Disclosure, Target,
    model::{duration, list, nonblank, text},
    paint::{BUTTON, CODE, Row, bold, ink},
    prose::{self, LayoutKind},
    rich,
};

static LABELS: LazyLock<Value> = LazyLock::new(|| {
    let schema: Value = serde_json::from_str(include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../../../contract/schema/activity.json"
    )))
    .expect("Activity schema");
    schema["$defs"]["row"]["properties"]["operation"]["x-vis-group-labels"].clone()
});

pub(super) fn cost(rows: &[Value]) -> Vec<String> {
    [
        ("mutation", "mutation"),
        ("observation", "observation"),
        ("verification", "verification"),
        ("external", "external action"),
    ]
    .into_iter()
    .filter_map(|(signal, word)| {
        let n = rows
            .iter()
            .filter(|row| text(row, "signal") == signal)
            .count();
        (n != 0).then(|| format!("{n} {word}{}", if n == 1 { "" } else { "s" }))
    })
    .collect()
}

pub(super) fn counts(rows: &[Value]) -> [usize; 3] {
    ["running", "failed", "cancelled"]
        .map(|state| rows.iter().filter(|r| text(r, "state") == state).count())
}

pub(super) fn summary(counts: [usize; 3]) -> impl Iterator<Item = String> {
    ["running", "failed", "cancelled"]
        .into_iter()
        .zip(counts)
        .filter(|&(_, n)| n != 0)
        .map(|(state, n)| format!("{n} {state}"))
}

fn headline(row: &Value) -> &str {
    nonblank(text(&row["presentation"], "headline"))
        .or_else(|| nonblank(text(&row["fallback"], "headline")))
        .unwrap_or_else(|| text(row, "operation"))
}

/// What a row without a presentation touched, as Companion's `activityStepObject`.
fn plain_object(row: &Value) -> Option<&str> {
    if !row["presentation"].is_null() {
        return None;
    }
    nonblank(text(&row["fallback"], "object"))
        .or_else(|| nonblank(text(row, "summary")).filter(|s| *s != text(row, "operation")))
}

fn is_shell(row: &Value) -> bool {
    text(row, "presenter") == "shell"
}

/// Whether a command row carries its exit code, so it ended.
fn has_exit(row: &Value) -> bool {
    list(&row["presentation"], "content")
        .iter()
        .any(|block| block["exit"].is_i64())
}

fn group_row(label: &str, members: &[Value], nested: Vec<Value>, id: String) -> Value {
    let [running, failed, cancelled] = counts(members);
    let files: BTreeSet<_> = members
        .iter()
        .flat_map(|r| list(r, "resources"))
        .filter(|r| text(r, "type") == "file")
        .map(|r| text(r, "id"))
        .collect();
    let complete = members.iter().all(|r| {
        r["is_truncated"].as_bool() != Some(true)
            && list(r, "resources")
                .iter()
                .any(|r| text(r, "type") == "file")
    });
    let totals = |key| {
        members
            .iter()
            .flat_map(|row| list(row, "evidence"))
            .filter(|e| text(e, "kind") == "diff")
            .map(|e| e[key].as_u64().unwrap_or_default())
            .sum::<u64>()
    };
    let (add, del) = (totals("additions"), totals("deletions"));
    let mut facts = Vec::new();
    if !files.is_empty() {
        facts.push(format!(
            "{} {}file{}",
            files.len(),
            if complete { "" } else { "known " },
            if files.len() == 1 { "" } else { "s" }
        ));
    }
    if add.saturating_add(del) > 0 {
        facts.push(format!("+{add} -{del}"));
    }
    facts.extend(summary([running, failed, cancelled]));
    serde_json::json!({"id": id, "operation": label, "children": nested,
        "state": if failed > 0 { "failed" } else if running > 0 { "running" } else if cancelled > 0 { "cancelled" } else { "succeeded" },
        "presentation": {"headline": format!("{label} x{}", members.len()), "summary":facts.join(" · ")}})
}

fn ordered_groups<'a, K: Ord>(
    rows: impl IntoIterator<Item = &'a Value>,
    key: impl Fn(&'a Value) -> K,
) -> Vec<Vec<Value>> {
    let mut index = BTreeMap::new();
    let mut groups: Vec<Vec<Value>> = Vec::new();
    for row in rows {
        let at = *index.entry(key(row)).or_insert(groups.len());
        if at == groups.len() {
            groups.push(Vec::new());
        }
        groups[at].push(row.clone());
    }
    groups
}

fn groups(rows: &[Value]) -> Vec<Value> {
    let mut ordered: Vec<_> = rows.iter().collect();
    ordered.sort_by_key(|r| r["sequence"].as_u64().unwrap_or_default());
    ordered_groups(ordered, |r| {
        if is_shell(r) {
            "shell"
        } else {
            text(r, "operation")
        }
    })
    .into_iter()
    .map(|mut members| {
        if members.len() == 1 {
            return members.remove(0);
        }
        let first = &members[0];
        let operation = if is_shell(first) {
            "shell"
        } else {
            text(first, "operation")
        };
        let label = LABELS[operation]
            .as_str()
            .or_else(|| {
                members
                    .iter()
                    .find_map(|r| nonblank(text(&r["presentation"], "headline")))
            })
            .unwrap_or(operation);
        let mut nested: Vec<_> = ordered_groups(&members, |r| match r["argument_key"].as_str() {
            Some(key) => (true, text(r, "operation"), key),
            None if operation == "patch"
                && r.get("fallback")
                    .is_some_and(|f| text(f, "headline") == "Edited")
                && text(r, "state") == "succeeded"
                && !text(r, "summary").is_empty() =>
            {
                (false, "edit", text(r, "summary"))
            }
            None => (false, "", text(r, "id")),
        })
        .into_iter()
        .map(|mut args| {
            if args.len() == 1 {
                return args.remove(0);
            }
            let first = &args[0];
            let title = nonblank(text(&first["fallback"], "object"))
                .or_else(|| nonblank(text(first, "summary")))
                .unwrap_or(label);
            let mut r = group_row(
                title,
                &args,
                args.clone(),
                format!("{}#arguments", text(first, "id")),
            );
            r["presentation"]["headline"] = Value::String(title.to_owned());
            r["repeat_count"] = Value::from(args.len());
            r
        })
        .collect();
        if nested.len() > 1 {
            for (i, r) in nested.iter_mut().enumerate() {
                if !is_shell(r) && nonblank(text(&r["presentation"], "headline")).is_some() {
                    r["presentation"]["headline"] =
                        Value::String(format!("{}: {}", i + 1, headline(r)));
                }
            }
        }
        group_row(
            label,
            &members,
            nested,
            format!("{}#group", text(first, "id")),
        )
    })
    .collect()
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Tone {
    Ok,
    Error,
    Running,
    Cancelled,
    Idle,
}

impl Tone {
    fn of(row: &Value) -> Self {
        match text(row, "state") {
            "failed" => Self::Error,
            "running" => Self::Running,
            "cancelled" => Self::Cancelled,
            "succeeded" => match text(&row["presentation"], "verdict") {
                "failed" => Self::Error,
                // A command with an exit code ended, whatever the code: no mark.
                "" if is_shell(row) && !has_exit(row) => Self::Idle,
                _ => Self::Ok,
            },
            _ => Self::Idle,
        }
    }
    fn mark(self) -> (&'static str, &'static str) {
        match self {
            Self::Ok => ("✓ ", "status-ok"),
            Self::Error => ("✗ ", "footer-error-fg"),
            Self::Running => ("◉ ", "header-active-tab-accent"),
            Self::Cancelled => ("! ", "footer-warning-fg"),
            Self::Idle => ("◌ ", "dialog-hint"),
        }
    }
    fn headline_role(self) -> &'static str {
        match self {
            Self::Error => "status-bad",
            Self::Running => "warning-fg",
            _ => "result-highlight-fg",
        }
    }
}

pub(super) fn suffix(
    row: &mut Row,
    col: usize,
    prefix: &str,
    tail: &str,
    cols: usize,
    style: Style,
) {
    let end = cols.saturating_sub(2 + width(tail));
    let fitted = if tail.is_empty() {
        ellipsize(prefix, cols.saturating_sub(col))
    } else {
        ellipsize(prefix, end.saturating_sub(col + 1))
    };
    if !tail.is_empty() && cols.saturating_sub(2) >= width(tail) {
        let padding = end.saturating_sub(col + width(&fitted));
        row.push(col, format!("{fitted}{}{tail}", " ".repeat(padding)), style);
    } else {
        row.push(col, fitted, style);
    }
}

fn plain_content(
    rows: &mut Vec<Row>,
    text: &str,
    cols: usize,
    start: usize,
    initial_ink: &'static str,
) {
    for (i, line) in word_wrap(text, cols.saturating_sub(start + 5).max(1))
        .iter()
        .enumerate()
    {
        let fill = ink(CODE, if i == 0 { initial_ink } else { CODE.fg });
        let mut row = Row::band(cols, fill);
        row.activity_ink_carry = (i == 0 && initial_ink != CODE.fg).then_some(CODE.fg);
        row.push(start, line, CODE);
        rows.push(row);
    }
}

fn terminal(rows: &mut Vec<Row>, block: &Value, cols: usize, col: usize, tail: bool) {
    let start = col + 2;
    let room = cols.saturating_sub(start + 7).max(1);
    let mut emit = |prefix: &str, prefix_style: Style, body: &str, style: Style| {
        let n = width(prefix);
        for (i, line) in fold_columns(&body.replace('\t', "    "), room.saturating_sub(n).max(1))
            .iter()
            .enumerate()
        {
            let mut row = Row::band(cols, CODE);
            row.push(
                start,
                if i == 0 {
                    prefix.to_owned()
                } else {
                    " ".repeat(n)
                },
                prefix_style,
            );
            row.push(start + n, line.as_ref(), style);
            rows.push(row);
        }
    };
    let muted = ink(CODE, "dialog-hint");
    if !tail {
        for (i, stage) in list(block, "command")
            .iter()
            .filter_map(Value::as_str)
            .enumerate()
        {
            let mut lines = stage.lines();
            let first = lines.next().unwrap_or_default();
            if i == 0 {
                emit("$ ", muted, first, bold(CODE));
            } else if let Some((op, rest)) = ["&&", "||", "|", ";"]
                .into_iter()
                .find_map(|op| first.strip_prefix(op).map(|s| (op, s.trim_start())))
            {
                emit(
                    &format!("  {op} "),
                    ink(CODE, "code-syntax-keyword-fg"),
                    rest,
                    CODE,
                );
            } else {
                emit("  ", muted, first, CODE);
            }
            for line in lines {
                emit("    ", muted, line, CODE);
            }
        }
        if let Some(n) = block["omitted_lines"].as_u64().filter(|&n| n > 0) {
            emit("", muted, &format!("… {n} earlier lines"), muted);
        }
    }
    let lines = list(block, "lines");
    let start_at = if tail {
        lines.len().saturating_sub(3)
    } else {
        0
    };
    for line in &lines[start_at..] {
        let body = text(line, "text");
        let style = if text(line, "stream") == "stderr" {
            ink(CODE, "code-error-fg")
        } else {
            CODE
        };
        if tail {
            emit("", CODE, &ellipsize(body, room), style);
        } else {
            emit("", CODE, body, style);
        }
    }
}

fn mark_for(kind: &str) -> (&'static str, Style) {
    match kind {
        "add" | "addition" => ("+", Style::new("code-success-fg", "code-ok-bg")),
        "del" | "deletion" | "remove" => ("-", Style::new("code-error-fg", "code-err-bg")),
        "hunk" | "header" => (" ", ink(CODE, "code-syntax-keyword-fg")),
        _ => (" ", CODE),
    }
}

struct Activity<'a> {
    rows: &'a mut Vec<Row>,
    cols: usize,
    disclosure: &'a Disclosure,
    node: &'a str,
}

fn rich_receipt(row: &Value) -> bool {
    let p = &row["presentation"];
    list(p, "content").iter().any(rich::shared)
        || list(p, "sections")
            .iter()
            .any(|s| list(s, "content").iter().any(rich::shared))
}

fn fit_tail(s: &str, room: usize) -> String {
    if width(s) <= room {
        return s.into();
    }
    if room == 0 {
        return String::new();
    }
    let mut last = s;
    for (pos, _) in s.match_indices(' ') {
        last = &s[pos + 1..];
        if width(last) + 2 <= room && !last.is_empty() {
            return format!("… {last}");
        }
    }
    for (pos, _) in last.char_indices() {
        if width(&last[pos..]) < room {
            return format!("…{}", &last[pos..]);
        }
    }
    "…".into()
}

fn fit_section_name(name: &str, room: usize) -> String {
    if width(name) <= room {
        return name.into();
    }
    let mut last = name;
    for (pos, _) in name.match_indices(" › ") {
        if width(&name[pos..]) < room {
            return format!("…{}", &name[pos..]);
        }
        last = &name[pos + " › ".len()..];
    }
    fit_tail(last, room)
}

fn flat(s: &str) -> String {
    vis_tui_text::expand_tabs(&s.replace(['\r', '\n'], " ")).into_owned()
}

impl Activity<'_> {
    fn room(&self, col: usize) -> usize {
        self.cols.saturating_sub(col + 7)
    }

    fn component(&mut self, col: usize, component: rich::ComponentRow) {
        let mut row = Row::band(self.cols, CODE);
        row.component = Some((col, component));
        self.rows.push(row);
    }

    fn block(&mut self, block: &Value, col: usize, previous_ink: &'static str) {
        if let Some(rows) = rich::layout(block, self.room(col + 2), &BTreeSet::new()) {
            for row in rows {
                self.component(col + 2, row);
            }
            return;
        }
        let raw = text(block, "text");
        match text(block, "type") {
            "terminal" => terminal(self.rows, block, self.cols, col, false),
            "text" => plain_content(self.rows, raw, self.cols, col + 2, previous_ink),
            "markdown" | "heading" | "code" | "diff" => {
                let content = match text(block, "type") {
                    "heading" => format!("### {raw}"),
                    "code" => prose::fence(raw, text(block, "language")),
                    "diff" => prose::fence(raw, "diff"),
                    _ => raw.to_owned(),
                };
                self.rows.extend(prose::rows(
                    &content,
                    self.cols,
                    col + 2,
                    LayoutKind::Activity,
                ));
            }
            "progress" => plain_content(
                self.rows,
                &format!(
                    "{} · {}",
                    text(block, "label"),
                    block["total"].as_u64().map_or_else(
                        || "Stopped".to_owned(),
                        |total| format!("{} / {total}", block["value"])
                    )
                ),
                self.cols,
                col + 2,
                previous_ink,
            ),
            "table" => self.rows.extend(prose::rows(
                &prose::table(block),
                self.cols,
                col + 2,
                LayoutKind::Activity,
            )),
            _ => {
                if let Some(label) = nonblank(text(block, "label")) {
                    plain_content(self.rows, label, self.cols, col + 2, previous_ink);
                }
            }
        }
    }

    fn card_section(&mut self, section: &Value, col: usize, id: String) {
        let room = self.room(col).max(1);
        let content = list(section, "content");
        let openable = content.iter().any(|b| b["attachment_id"].is_null());
        let open = openable && self.disclosure.open(&id, false);
        let mark = if !openable {
            ""
        } else if open {
            " ▾"
        } else {
            " ▸"
        };
        let headline = flat(text(section, "headline"));
        let mut trail = list(section, "trail")
            .iter()
            .filter_map(Value::as_str)
            .map(flat)
            .collect::<Vec<_>>()
            .join(" › ");
        let summary = text(section, "summary");
        let gap = if summary.is_empty() { 0 } else { 2 };
        let occupied = if trail.is_empty() {
            width(&headline) + width(mark)
        } else {
            trail.push_str(" ›");
            width(&trail)
        };
        let summary_w =
            width(summary).min(room.saturating_sub(gap + occupied).max(room * 42 / 100));
        let extra = if trail.is_empty() { gap + summary_w } else { 0 };
        let name = fit_section_name(&headline, room.saturating_sub(width(mark) + extra).max(1));
        self.component(col, rich::rule(room));
        let mut head = |label: &str, role, show_summary: bool, toggle: &str| {
            let mut row = Row::band(self.cols, CODE);
            let end = row.push(col, label, ink(CODE, role));
            row.push(end, toggle, CODE);
            if show_summary && !summary.is_empty() {
                let shown = ellipsize(
                    summary,
                    (col + room).saturating_sub(end + width(toggle) + gap),
                );
                row.push(col + room - width(&shown), shown, CODE);
            }
            if openable {
                row.hit(2, self.cols.saturating_sub(2), Target::Toggle(id.clone()));
            }
            self.rows.push(row);
        };
        if !trail.is_empty() {
            head(
                &fit_tail(&trail, room.saturating_sub(gap + summary_w).max(1)),
                "dialog-hint",
                true,
                "",
            );
        }
        head(&name, "dialog-fg", trail.is_empty(), mark);
        if open {
            for block in content.iter().filter(|b| b["attachment_id"].is_null()) {
                self.block(block, col.saturating_sub(2), CODE.fg);
            }
        }
    }

    fn receipt(&mut self, r: &Value, depth: usize) {
        let presentation = &r["presentation"];
        let tone = Tone::of(r);
        let id = format!("{}:{}", self.node, text(r, "id"));
        let col = 2 + depth * 2;
        let w = self.cols;
        let layout_w = w.saturating_sub(5);
        let content: Vec<_> = list(presentation, "content")
            .iter()
            .filter(|b| {
                b["attachment_id"].is_null()
                    && !matches!(
                        text(b, "type"),
                        "image" | "file" | "audio" | "video" | "document"
                    )
            })
            .collect();
        let tally = content
            .iter()
            .find(|block| text(block, "type") == "tally")
            .copied();
        let rich = rich_receipt(r);
        let sections = if matches!(
            text(r, "operation"),
            "council.run" | "council.wait" | "council.resume"
        ) {
            &[][..]
        } else {
            list(presentation, "sections")
        };
        let nested = list(r, "children");
        let evidence = list(r, "evidence");
        let error = if tone == Tone::Cancelled {
            None
        } else {
            evidence.iter().find(|e| text(e, "kind") == "error")
        };
        let diffs: Vec<_> = evidence
            .iter()
            .filter(|e| text(e, "kind") == "diff")
            .collect();
        let files: Vec<_> = list(r, "resources")
            .iter()
            .filter(|e| text(e, "type") == "file" && text(e, "id") != text(r, "summary"))
            .collect();
        let openable = !content.is_empty()
            || !sections.is_empty()
            || !nested.is_empty()
            || error.is_some()
            || !diffs.is_empty()
            || !files.is_empty();
        let open = openable && self.disclosure.open(&id, false);
        let mark = if !openable {
            ""
        } else if open {
            " ▾"
        } else {
            " ▸"
        };
        let aside = text(presentation, "aside").trim();
        let duration = if let Some(n) = r["repeat_count"].as_u64() {
            format!("x{n}")
        } else if let Some(n) = r["duration_ms"].as_u64().filter(|n| *n > 0) {
            duration(n)
        } else if tone == Tone::Running {
            "…".into()
        } else {
            String::new()
        };
        let aside = if aside.chars().count() > 28 {
            format!(
                "…{}",
                aside
                    .chars()
                    .skip(aside.chars().count() - 27)
                    .collect::<String>()
            )
        } else {
            aside.to_owned()
        };
        let delta = if let [diff] = diffs.as_slice()
            && r.get("fallback")
                .is_some_and(|f| text(f, "headline") == "Edited")
        {
            let count = |key: &str| diff.get(key).and_then(Value::as_u64).unwrap_or_default();
            format!("+{} -{}", count("additions"), count("deletions"))
        } else {
            String::new()
        };
        let tail = [delta.as_str(), aside.as_str(), duration.as_str()]
            .into_iter()
            .filter(|s| !s.is_empty())
            .collect::<Vec<_>>()
            .join("  ");
        let caption = if tone != Tone::Cancelled {
            nonblank(text(r, "error_summary"))
        } else {
            None
        }
        .or_else(|| nonblank(text(presentation, "summary")))
        .or_else(|| plain_object(r));
        let outcome = caption
            .is_none()
            .then(|| nonblank(text(presentation, "outcome")))
            .flatten();
        let command_error = (is_shell(r) && tone == Tone::Error)
            .then_some(outcome)
            .flatten();
        let caption = caption.or_else(|| {
            if command_error.is_none() {
                outcome
            } else {
                None
            }
        });
        let card_caption = if rich && tally.is_none() {
            caption.map(|s| {
                if outcome.is_some() {
                    format!("→ {s}")
                } else {
                    s.to_owned()
                }
            })
        } else {
            None
        };
        let caption = if rich { None } else { caption };
        let title = headline(r);
        let title = if caption.is_some() {
            ellipsize(
                title,
                layout_w.saturating_sub(col + width(&tail)).max(1) * 3 / 5,
            )
        } else {
            title.into()
        };
        // A command row draws no mark in any state. Elsewhere only a stop draws one.
        let state_mark = (!is_shell(r) && tone == Tone::Cancelled).then(|| tone.mark());
        let lead = state_mark.map_or("", |(mark, _)| mark);
        let raw = format!(
            "{lead}{title}{mark}{}{}",
            if caption.is_none() {
                ""
            } else if outcome.is_some() {
                " → "
            } else {
                " · "
            },
            caption.unwrap_or_default()
        );
        let mut row = Row::band(w, CODE);
        let fit = if tail.is_empty() {
            ellipsize(&raw, layout_w.saturating_sub(col))
        } else {
            raw.as_str().into()
        };
        suffix(&mut row, col, &fit, &tail, w, CODE);
        let last_ink = if let Some((mark, role)) = state_mark {
            let at = row.push(col, mark, ink(CODE, role));
            row.push(
                at,
                ellipsize(&title, w.saturating_sub(at)),
                bold(ink(CODE, "dialog-fg")),
            );
            "dialog-fg"
        } else {
            let role = tone.headline_role();
            row.push(
                col,
                ellipsize(&title, w.saturating_sub(col)),
                bold(ink(CODE, role)),
            );
            role
        };
        if openable {
            row.hit(2, w.saturating_sub(2), Target::Toggle(id.clone()));
        }
        self.rows.push(row);
        if let Some(caption) = card_caption {
            let mut row = Row::band(w, ink(CODE, "dialog-fg"));
            row.push(0, " ".repeat(col), CODE);
            row.push(
                col,
                ellipsize(&caption, self.room(col)),
                ink(CODE, "dialog-hint"),
            );
            self.rows.push(row);
        }
        if let Some(tally) = tally {
            self.rows.push(Row::band(w, CODE));
            if let Some(rows) = rich::layout(tally, self.room(col), &BTreeSet::new()) {
                for row in rows {
                    self.component(col, row);
                }
            }
            if open && content.len() > 1 {
                self.rows.push(Row::band(w, CODE));
            }
        }
        if !open {
            if let Some(error) = command_error {
                let mut row = Row::band(w, ink(CODE, "dialog-fg"));
                row.push(0, " ".repeat(col + 2), CODE);
                row.push(
                    col + 2,
                    ellipsize(error, layout_w.saturating_sub(col + 2)),
                    ink(CODE, "dialog-hint"),
                );
                self.rows.push(row);
            }
            if tone == Tone::Running
                && let Some(term) = content
                    .iter()
                    .copied()
                    .find(|b| text(b, "type") == "terminal")
            {
                terminal(self.rows, term, w, col, true);
            }
            return;
        }
        let body_col = if rich { col.saturating_sub(2) } else { col };
        for (i, block) in content.iter().enumerate() {
            if !tally.is_some_and(|t| std::ptr::eq(t, *block))
                && !error.is_some_and(|e| {
                    nonblank(text(block, "text")).is_some_and(|s| text(e, "text").contains(s))
                })
            {
                self.block(block, body_col, if i == 0 { last_ink } else { CODE.fg });
            }
        }
        for (i, section) in sections.iter().enumerate() {
            let id = format!("{id}#section-{i}");
            if rich {
                self.card_section(section, col, id);
                continue;
            }
            let expanded = self.disclosure.open(&id, false);
            let mut h = Row::band(w, CODE);
            let end = h.push(
                col + 2,
                headline(section),
                bold(ink(CODE, "result-highlight-fg")),
            );
            h.push(end, if expanded { " ▾" } else { " ▸" }, CODE);
            h.hit(col, w.saturating_sub(col), Target::Toggle(id));
            self.rows.push(h);
            if expanded {
                for block in list(section, "content") {
                    self.block(block, col + 2, CODE.fg);
                }
            }
        }
        if nested.is_empty() {
            for file in files {
                let mut row = Row::band(w, CODE);
                let label = ellipsize(text(file, "id"), w.saturating_sub(col + 4));
                row.push(col + 2, "· ", ink(CODE, "code-duration-fg"));
                row.push(col + 4, label.as_ref(), CODE);
                row.hit(
                    col + 4,
                    width(&label),
                    Target::Path(text(file, "id").to_owned()),
                );
                self.rows.push(row);
            }
        }
        for diff in diffs {
            for line in list(diff, "lines")
                .iter()
                .filter(|l| l["is_redacted"].as_bool() != Some(true))
            {
                let (mark, style) = mark_for(text(line, "kind"));
                let mut row = Row::band(w, CODE);
                row.push(
                    col + 2,
                    ellipsize(
                        &format!("{mark} {}", text(line, "text")),
                        w.saturating_sub(col + 2),
                    ),
                    style,
                );
                self.rows.push(row);
            }
            if diff.get("is_truncated").and_then(Value::as_bool) == Some(true) {
                let mut row = Row::band(w, CODE);
                row.push(col + 2, "… Preview only", ink(CODE, "dialog-hint"));
                self.rows.push(row);
            }
        }
        if let Some(e) = error {
            for line in text(e, "text").lines() {
                let style = ink(CODE, "dialog-hint");
                let mut row = Row::band(w, CODE);
                row.push(
                    col,
                    vis_tui_text::pad_right(line, w.saturating_sub(col)),
                    style,
                );
                self.rows.push(row);
            }
        }
        if !(is_shell(r) && !r["handle_id"].is_null()) {
            for child in nested {
                self.receipt(child, depth + 1);
            }
        }
    }
}

pub(super) fn band(
    rows: &mut Vec<Row>,
    activity: &Value,
    cols: usize,
    disclosure: &Disclosure,
    node: &str,
) {
    let receipts = list(activity, "rows");
    let sources = activity["sources"]
        .as_array()
        .map(Vec::as_slice)
        .unwrap_or_else(|| std::slice::from_ref(activity));
    if receipts.is_empty() && sources.iter().all(|a| a["history"].is_null()) {
        return;
    }
    let node_id = format!("{node}:#band");
    let open = disclosure.open(&node_id, false);
    let copy = cols >= 25;
    let mut head = Row::band(cols, CODE);
    let prefix = if open { "ACTIVITY ▾" } else { "ACTIVITY ▸" };
    let shown = receipts.iter().map(leaf_count).sum::<usize>();
    let retained = sources
        .iter()
        .map(|a| {
            a["history"]["total"]
                .as_u64()
                .unwrap_or_else(|| list(a, "rows").iter().map(leaf_count).sum::<usize>() as u64)
                as usize
        })
        .sum::<usize>();
    let mut tail = if shown < retained {
        format!("{shown} of {retained} operations")
    } else {
        String::new()
    };
    if copy {
        if !tail.is_empty() {
            tail.push_str("  ");
        }
        tail.push_str(" COPY ");
    }
    suffix(&mut head, 2, prefix, &tail, cols, CODE);
    head.push(2, "ACTIVITY", bold(CODE));
    head.hit(
        2,
        cols.saturating_sub(if copy { 10 } else { 2 }),
        Target::Toggle(node_id),
    );
    if copy {
        let pos = cols - 8;
        head.push(pos, " COPY ", BUTTON);
        head.hit(pos, 6, Target::CopyActivity(node.to_owned()));
    }
    rows.push(head);
    if open {
        rows.push(Row::band(cols, CODE));
        let mut activity = Activity {
            rows,
            cols,
            disclosure,
            node,
        };
        let grouped = groups(receipts);
        for (i, receipt) in grouped.iter().enumerate() {
            activity.receipt(receipt, 0);
            if grouped
                .get(i + 1)
                .is_some_and(|next| rich_receipt(receipt) || rich_receipt(next))
            {
                activity.rows.push(Row::band(cols, CODE));
            }
        }
        for activity_value in sources {
            let history = &activity_value["history"];
            let retained = history["total"].as_u64().unwrap_or_default() as usize;
            let searched = activity_value["query"]
                .as_str()
                .is_some_and(|q| !q.is_empty());
            let id = || text(history, "id").to_owned();
            let next = history["next_after"].as_u64();
            let after = history["after"].as_u64().unwrap_or_default();
            let mut page_rule = |label: &str, target| {
                let mut row = Row::band(cols, CODE);
                let rule = rule(label, cols.saturating_sub(7));
                let hint = ink(CODE, "dialog-hint");
                if let Some((before, after)) = rule.split_once(label) {
                    let col = row.push(2, before, CODE);
                    let col = row.push(col, label, hint);
                    row.push(col, after, CODE);
                } else {
                    row.push(2, rule, hint);
                }
                if let Some(target) = target {
                    row.hit(2, cols.saturating_sub(2), target);
                }
                rows.push(row);
            };
            if let Some(status) = activity_value["read_status"].as_str() {
                page_rule(
                    if status == "search" {
                        "searching every operation"
                    } else {
                        "loading more operations"
                    },
                    None,
                );
                rows.push(Row::band(cols, CODE));
                continue;
            }
            if let Some(after) = activity_value["read_failure"].as_u64() {
                page_rule(
                    "could not load · show again",
                    Some(Target::ActivityPage {
                        id: id(),
                        after,
                        revision: history["revision"].as_u64(),
                    }),
                );
                rows.push(Row::band(cols, CODE));
                continue;
            }
            if let Some(next) = next {
                let count = retained.saturating_sub(next as usize);
                let noun = if count == 1 {
                    "operation"
                } else {
                    "operations"
                };
                let label = if searched {
                    "show more matching operations".into()
                } else {
                    format!("show {count} more {noun}")
                };
                page_rule(
                    &label,
                    Some(Target::ActivityPage {
                        id: id(),
                        after: next,
                        revision: history["revision"].as_u64(),
                    }),
                );
            }
            if after > 0 {
                page_rule(
                    "show the earliest operations again",
                    Some(Target::ActivityPage {
                        id: id(),
                        after: 0,
                        revision: None,
                    }),
                );
            }
            if searched {
                page_rule(
                    "clear search · show every operation",
                    Some(Target::ClearActivitySearch(id())),
                );
            } else if next.is_some() || after > 0 {
                page_rule("search every operation", Some(Target::ActivitySearch(id())));
            }
        }
    }
    rows.push(Row::band(cols, CODE));
}

fn leaf_count(r: &Value) -> usize {
    let kids = list(r, "children");
    if kids.is_empty() {
        1
    } else {
        kids.iter().map(leaf_count).sum()
    }
}

fn rule(label: &str, room: usize) -> String {
    let gap = room.saturating_sub(width(label) + 2);
    if gap < 4 {
        return ellipsize(label, room).into_owned();
    }
    format!(
        "{} {label} {}",
        "─".repeat(gap / 2),
        "─".repeat(gap - gap / 2)
    )
}
