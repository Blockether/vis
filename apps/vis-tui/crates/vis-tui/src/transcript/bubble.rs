mod output;
pub(super) use output::PlainOutput;

use pulldown_cmark::{CodeBlockKind, Event, Parser, Tag, TagEnd};
use serde_json::Value;
use vis_tui_text::{Style, ellipsize, width, word_wrap};

use super::{
    Bubble, Disclosure, Role, Target, activity, artifact,
    model::{duration, error_message, error_text, language, list, nonblank, source, text},
    paint::{BUTTON, CODE, PAPER, Row, bold, ink},
    prose::{self, LayoutKind},
};

pub(super) fn layout(
    bubble: &Bubble,
    cols: usize,
    folds: &Disclosure,
    answer_band: bool,
    native: bool,
) -> Vec<Row> {
    layout_with_output(bubble, cols, folds, answer_band, native, None)
}

pub(super) fn layout_with_output(
    bubble: &Bubble,
    cols: usize,
    folds: &Disclosure,
    answer_band: bool,
    native: bool,
    mut output: Option<&mut Vec<PlainOutput>>,
) -> Vec<Row> {
    let mut rows = Vec::new();
    let user = bubble.role == Role::User;
    let cancelled = !user && bubble.status == "cancelled";
    let queued = user && bubble.status == "queued";
    let error = !user
        && !cancelled
        && (!bubble.error.is_null() || (bubble.status == "failed" && bubble.text.is_empty()));
    let mut header = Row::new();
    let role_ink = if cancelled || queued {
        "dialog-hint"
    } else if error {
        "footer-error-fg"
    } else if user {
        "user-role-fg"
    } else {
        "ai-role-fg"
    };
    let label = if queued {
        "Queued"
    } else if user {
        "You"
    } else {
        &bubble.agent_name
    };
    let turn = bubble
        .position
        .map_or_else(String::new, |n| format!("T{n}"));
    let fork = if !user
        && bubble.session.is_some()
        && !bubble.status.is_empty()
        && bubble.status != "running"
    {
        if cols.saturating_sub(width(&turn) + 12) >= 21 {
            " Fork from this turn "
        } else if cols.saturating_sub(width(&turn) + 12) >= 6 {
            " Fork "
        } else {
            ""
        }
    } else {
        ""
    };
    let right = cols.saturating_sub(width(fork));
    let meta = match (bubble.time.as_deref(), turn.is_empty()) {
        (Some(t), false) => format!("{t} / {turn}"),
        (Some(t), true) => t.to_owned(),
        (None, _) => turn,
    };
    let meta = if !meta.is_empty() && !fork.is_empty() {
        format!("{meta} / ")
    } else {
        meta
    };
    let room = right.saturating_sub(width(&meta));
    let has_meta = !meta.is_empty();
    if user && !queued && bubble.request_kind == "council" {
        rows.extend(council_rows(bubble, cols, folds, &meta));
        rows.push(Row::new());
        return rows;
    }
    let end = header.push(0, ellipsize(label, room), bold(ink(PAPER, role_ink)));
    if !user
        && bubble.request_kind == "council"
        && let Some(sender) = council_sender(&bubble.council)
    {
        let sender = short_title(&sender);
        let reply = " in reply to ";
        if end + width(reply) + width(&sender) < room {
            let at = header.push(end, reply, ink(PAPER, "user-role-fg"));
            header.push(
                at,
                sender,
                Style {
                    italic: true,
                    ..ink(PAPER, "link-chrome-fg")
                },
            );
        }
    }
    if has_meta {
        header.push(room, meta, ink(PAPER, "dialog-hint"));
    }
    if !fork.is_empty() {
        header.push(right, fork, BUTTON);
        if let Some(session) = &bubble.session {
            header.hit(
                right,
                width(fork),
                Target::Fork {
                    session: session.clone(),
                    turn: bubble.id.clone(),
                },
            );
        }
    }
    let header_ink = header.runs.last().map(|(_, run)| run.style.fg);
    rows.push(header);
    if user {
        user_body(&mut rows, bubble, cols, queued, folds, native);
    } else if error {
        trace_rows(&mut rows, bubble, cols, folds, &mut output);
        let error = if bubble.error.is_null() {
            Value::String(bubble.text.clone())
        } else {
            bubble.error.clone()
        };
        if error["type"] == "error" {
            // The card fill sets only the background.
            let pad_fg = if !fork.is_empty() {
                BUTTON.fg
            } else if has_meta {
                "dialog-hint"
            } else {
                role_ink
            };
            error_card(&mut rows, &bubble.text, cols, pad_fg);
        } else {
            error_body(&mut rows, &error, cols);
        }
    } else {
        assistant_body(
            &mut rows,
            bubble,
            cols,
            folds,
            answer_band,
            cancelled,
            native,
            &mut output,
        );
        for row in rows
            .iter_mut()
            .filter(|row| row.activity_ink_carry.is_some())
        {
            row.activity_ink_carry = header_ink;
        }
    }
    if !user {
        bubble.team.append(&mut rows, &bubble.id, cols, folds);
    }
    if !user && !cancelled && !bubble.meta.is_empty() {
        rows.push(Row::new());
        let mut row = Row::new();
        let body = ellipsize(&bubble.meta, cols);
        row.push(
            cols.saturating_sub(width(&body)),
            body,
            ink(PAPER, "dialog-hint"),
        );
        rows.push(row);
    }
    rows.push(Row::new());
    rows
}

/// The paper of a message from another session.
const MESSAGE_BG: &str = "panel-bg";

/// The sender of a Council message: the title of its session, or its short id.
pub(super) fn council_sender(council: &Value) -> Option<String> {
    let title = council["author_title"]
        .as_str()
        .map(str::trim)
        .filter(|title| !title.is_empty())
        .map(str::to_owned);
    let id = council["author_session_id"]
        .as_str()
        .map(|id| id.chars().take(8).collect::<String>());
    title.or(id).filter(|sender| !sender.is_empty())
}

/// At most 20 columns, cut after a whole word when the title is longer.
pub(super) fn short_title(title: &str) -> String {
    const MAX: usize = 20;
    if width(title) <= MAX {
        return title.to_owned();
    }
    let mut cut = String::new();
    for word in title.split_whitespace() {
        let next = if cut.is_empty() {
            word.to_owned()
        } else {
            format!("{cut} {word}")
        };
        if width(&next) > MAX - 1 {
            break;
        }
        cut = next;
    }
    if cut.is_empty() {
        return ellipsize(title, MAX).to_string();
    }
    format!("{cut}…")
}

/// A message from another session: its own paper, a header that folds it, and the
/// whole text, open until the user folds it. One empty row of paper sits above and below.
fn council_rows(bubble: &Bubble, cols: usize, folds: &Disclosure, meta: &str) -> Vec<Row> {
    let band = Style::new("text-fg", MESSAGE_BG);
    let id = format!("{}:council", bubble.id);
    let opened = folds.open(&id, true);
    let meta_width = width(meta);
    let room = cols.saturating_sub(2 + meta_width + usize::from(meta_width > 0));
    let mut parts = vec![("Message".to_owned(), bold(ink(band, "user-role-fg")))];
    if let Some(sender) = council_sender(&bubble.council) {
        parts.push((" from ".to_owned(), ink(band, "dialog-hint")));
        parts.push((
            short_title(&sender),
            Style {
                italic: true,
                ..ink(band, "link-chrome-fg")
            },
        ));
    }
    let chevron = if opened { " ▾" } else { " ▸" };
    parts.push((chevron.to_owned(), ink(band, "user-role-fg")));
    let mut header = Row::band(cols, band);
    let mut col = 1;
    for (text, style) in parts {
        let left = (1 + room).saturating_sub(col);
        if left == 0 {
            break;
        }
        col = header.push(col, ellipsize(&text, left), style);
    }
    if meta_width > 0 {
        header.push(
            cols.saturating_sub(1 + meta_width),
            meta,
            ink(band, "dialog-hint"),
        );
    }
    header.hit(0, cols, Target::Toggle(id));
    let mut rows = vec![Row::band(cols, band), header];
    if opened {
        rows.push(Row::band(cols, band));
        for mut row in prose::rows(&council_text(bubble), cols, 0, LayoutKind::Council) {
            for (col, run) in &mut row.runs {
                *col += 1;
                if matches!(run.style.bg, "answer-bg" | "terminal-bg") {
                    run.style.bg = MESSAGE_BG;
                }
            }
            for hit in &mut row.hits {
                hit.0 += 1;
            }
            if row.selection.1 > 0 {
                row.selection.0 += 1;
            }
            row.fill = match row.fill {
                Some((col, w, style)) if !matches!(style.bg, "answer-bg" | "terminal-bg") => {
                    Some((col + 1, w.min(cols.saturating_sub(col + 2)), style))
                }
                _ => Some((0, cols, band)),
            };
            rows.push(row);
        }
    }
    rows.push(Row::band(cols, band));
    rows
}

/// The full text of every Council entry that the turn took, in arrival order.
fn council_text(bubble: &Bubble) -> String {
    match bubble.council["entries"].as_array() {
        Some(entries) if !entries.is_empty() => entries
            .iter()
            .filter_map(|entry| entry["content"].as_str())
            .collect::<Vec<_>>()
            .join("\n\n"),
        _ => bubble.council["content"]
            .as_str()
            .unwrap_or(&bubble.text)
            .to_owned(),
    }
}

fn user_body(
    rows: &mut Vec<Row>,
    bubble: &Bubble,
    cols: usize,
    queued: bool,
    folds: &Disclosure,
    native: bool,
) {
    let body = if queued {
        word_wrap(&bubble.text, cols.saturating_sub(4))
            .into_iter()
            .map(|line| {
                let mut row = Row::new();
                row.push(
                    0,
                    line,
                    Style {
                        italic: true,
                        ..ink(PAPER, "dialog-hint")
                    },
                );
                row
            })
            .collect()
    } else {
        user_chips(bubble, cols, folds).unwrap_or_else(|| {
            prose::rows_with_images(&bubble.text, cols, 0, LayoutKind::User, native)
        })
    };
    if !body.is_empty() {
        rows.push(Row::new());
    }
    rows.extend(body);
}

/// A paste or picture that the person sent, shown as one chip in their words.
struct Chip {
    label: String,
    target: Option<Target>,
    /// The pasted text and its fold key; a picture has none.
    paste: Option<(String, String)>,
}

/// The chip of one top-level `vis-paste` or `vis-image` fence.
fn chip(kind: &str, body: &str, key: String) -> Option<Chip> {
    let (summary, rest) = body.split_once('\n').unwrap_or((body, ""));
    let name = summary.trim().trim_start_matches('[').trim_end_matches(']');
    let name = name.replace(": ", " · ").replace(", ", " · ");
    if kind == "vis-paste" {
        let payload = rest.strip_suffix('\n').unwrap_or(rest);
        return Some(Chip {
            label: name,
            target: Some(Target::Toggle(key.clone())),
            paste: Some((payload.to_owned(), key)),
        });
    }
    let mut lines = rest.lines().map(str::trim);
    let path = lines.next().unwrap_or("");
    let dims = lines.nth(1).filter(|dims| {
        dims.split_once('x')
            .is_some_and(|(w, h)| w.parse::<u32>().is_ok() && h.parse::<u32>().is_ok())
    });
    let label = match dims {
        Some(dims) if !name.ends_with(dims) => format!("{name} · {dims}"),
        _ => name,
    };
    Some(Chip {
        label,
        target: (!path.is_empty()).then(|| Target::Path(path.to_owned())),
        paste: None,
    })
}

/// User request: a paste or a picture that the person sent stays a chip in the line of
/// their words. The person already saw it; a paste opens below the line, a picture opens
/// in the viewer.
fn user_chips(bubble: &Bubble, cols: usize, folds: &Disclosure) -> Option<Vec<Row>> {
    if !bubble.text.contains("````vis-paste") && !bubble.text.contains("````vis-image") {
        return None;
    }
    let mut text = String::new();
    let mut chips = Vec::new();
    let join = |text: &mut String, part: &str| {
        let part = part.trim_matches(|c: char| c == '\n' || c == '\r' || c == ' ');
        if part.is_empty() {
            return;
        }
        if !text.is_empty() {
            text.push(' ');
        }
        text.push_str(part);
    };
    let mut events = Parser::new(&bubble.text).into_offset_iter();
    let (mut start, mut depth, mut pastes) = (0, 0, 0);
    while let Some((event, range)) = events.next() {
        let kind = match event {
            Event::Start(Tag::CodeBlock(CodeBlockKind::Fenced(info)))
                if depth == 0 && matches!(info.as_ref(), "vis-paste" | "vis-image") =>
            {
                info.into_string()
            }
            Event::Start(_) => {
                depth += 1;
                continue;
            }
            Event::End(_) => {
                depth -= 1;
                continue;
            }
            _ => continue,
        };
        let mut body = String::new();
        let mut end = range.end;
        for (event, range) in events.by_ref() {
            if event == Event::End(TagEnd::CodeBlock) {
                end = range.end;
                break;
            }
            if let Event::Text(part) = event {
                body.push_str(&part);
            }
        }
        if kind == "vis-paste" {
            pastes += 1;
        }
        let Some(chip) = chip(&kind, &body, format!("{}:paste:{pastes}", bubble.id)) else {
            continue;
        };
        join(&mut text, &bubble.text[start..range.start]);
        // No-break spaces keep the chip on one line.
        join(
            &mut text,
            &format!("\u{a0}{}\u{a0}", chip.label.replace(' ', "\u{a0}")),
        );
        chips.push(chip);
        start = end;
    }
    if chips.is_empty() {
        return None;
    }
    join(&mut text, &bubble.text[start..]);
    let style = Style::new("md-summary-fg", "md-summary-bg");
    let room = cols.saturating_sub(4).max(1);
    let mut rows = Vec::new();
    let mut chips = chips.into_iter().peekable();
    for mut row in prose::rows(&text, cols, 0, LayoutKind::User) {
        let mut opened = Vec::new();
        let mut from = 0;
        while let Some(chip) = chips.peek() {
            // The line can drop the padding at its edges, so find the label itself.
            let core = chip.label.replace(' ', "\u{a0}");
            let line = row.text();
            let Some(at) = line
                .get(from..)
                .and_then(|rest| rest.find(&core))
                .map(|at| from + at)
            else {
                break;
            };
            let chip = chips.next().expect("peeked chip");
            let lead = line[..at].ends_with('\u{a0}');
            let trail = line[at + core.len()..].starts_with('\u{a0}');
            let col = width(&line[..at]) - usize::from(lead);
            let shown = format!(
                "{}{core}{}",
                if lead { "\u{a0}" } else { "" },
                if trail { "\u{a0}" } else { "" }
            );
            // Paint the chip with plain spaces; the no-break spaces only kept it on one line.
            let end = row.push(col, shown.replace('\u{a0}', " "), bold(style));
            if let Some(target) = chip.target {
                row.hit(col, end - col, target);
            }
            if let Some((payload, key)) = chip.paste
                && folds.open(&key, false)
            {
                opened.push(payload);
            }
            from = at + core.len() + if trail { '\u{a0}'.len_utf8() } else { 0 };
        }
        rows.push(row);
        for payload in opened {
            rows.extend(paste_rows(&payload, cols, room));
        }
    }
    Some(rows)
}

/// The text of an open paste, below the line of its chip. A click copies it.
fn paste_rows(payload: &str, cols: usize, room: usize) -> Vec<Row> {
    let gap = || Row::band(cols, vis_tui_text::ANSWER);
    let copy: std::sync::Arc<str> = payload.into();
    let code = |line: &str| {
        let mut row = prose::code_line(cols, line, 4);
        row.fill = Some((1, cols.saturating_sub(1), CODE));
        row.hit(1, room, Target::Copy(copy.clone()));
        row
    };
    let mut rows = vec![gap(), code("")];
    for line in prose::code_rows(payload, "text", room.saturating_sub(2)) {
        rows.push(code(&line));
    }
    rows.extend([code(""), gap()]);
    rows
}

fn error_card(rows: &mut Vec<Row>, markdown: &str, cols: usize, pad_fg: &'static str) {
    let style = Style::new(pad_fg, "warning-bg");
    let rail = ink(style, "warning-border");
    rows.push(Row::new());
    let mut pad = Row::band(cols, style);
    pad.push(0, "│", rail);
    rows.push(pad.clone());
    for mut row in prose::rows(markdown, cols, 2, LayoutKind::Error) {
        row.push(0, "│", rail);
        rows.push(row);
    }
    rows.push(pad);
}

fn error_body(rows: &mut Vec<Row>, error: &Value, cols: usize) {
    let style = Style::new("footer-error-fg", "warning-bg");
    let rail = ink(style, "warning-border");
    rows.push(Row::new());
    let p = &error["provider_error_info"];
    let generic = error_text(error);
    let mut lines = Vec::new();
    if let Some(title) = nonblank(text(p, "title")) {
        lines.push(title.to_owned());
        lines.extend(
            [text(p, "explanation"), text(p, "next_step")]
                .into_iter()
                .filter(|s| !s.is_empty())
                .map(str::to_owned),
        );
        lines.extend(list(p, "facts").iter().filter_map(|f| {
            f.as_str().map(str::to_owned).or_else(|| {
                let label = text(f, "label");
                let value = text(f, "value");
                (!value.is_empty()).then(|| {
                    if label.is_empty() {
                        value.to_owned()
                    } else {
                        format!("{label}: {value}")
                    }
                })
            })
        }));
    } else {
        lines.push(generic);
    }
    for line in lines {
        for piece in word_wrap(&line, cols.saturating_sub(4)) {
            let mut row = Row::band(cols, style);
            row.push(0, "│", rail);
            if let Some((label, body)) = piece
                .split_once(':')
                .filter(|(label, _)| label.chars().all(|c| c.is_ascii_uppercase() || c == ' '))
            {
                let at = row.push(2, format!("{label}:"), bold(style));
                row.push(at, body, style);
            } else {
                row.push(2, piece, style);
            }
            rows.push(row);
        }
    }
    let mut bottom = Row::band(cols, style);
    bottom.push(0, "│", rail);
    rows.push(bottom);
}

#[expect(
    clippy::too_many_arguments,
    reason = "paint and compact output share the same answer layout"
)]
fn assistant_body(
    rows: &mut Vec<Row>,
    bubble: &Bubble,
    cols: usize,
    folds: &Disclosure,
    answer_band: bool,
    cancelled: bool,
    native: bool,
    output: &mut Option<&mut Vec<PlainOutput>>,
) {
    trace_rows(rows, bubble, cols, folds, output);
    if let Some(progress) = &bubble.progress {
        while rows.len() > 1
            && rows
                .last()
                .is_some_and(|r| r.fill.is_none() && r.runs.is_empty())
        {
            rows.pop();
        }
        rows.push(Row::new());
        let mut row = Row::new();
        row.spinner = Some((cols.saturating_sub(4), progress.clone()));
        rows.push(row);
        return;
    }
    let has_trace = rows.len() > 1;
    if cancelled && bubble.text.trim().is_empty() {
        if answer_band {
            rows.push(Row::new());
        }
        let mut row = Row::new();
        row.push(
            0,
            "Cancelled by user.",
            Style {
                italic: true,
                ..ink(PAPER, "cancelled-fg")
            },
        );
        rows.push(row);
        return;
    }
    if !has_trace || (answer_band && rows.last().is_some_and(|r| r.fill.is_some())) {
        rows.push(Row::new());
    }
    if has_trace {
        // An empty answer pad changes only the background.
        let (inherited, fill_width) = match rows.last() {
            Some(row)
                if row.hits.iter().any(|(_, _, target)| {
                    matches!(target, Target::LiveArtifact { receipt: true, .. })
                }) =>
            {
                (BUTTON.fg, cols)
            }
            Some(row) => row.fill.map_or((CODE.fg, cols), |(_, n, s)| {
                (s.fg, if s.fg == "turn-separator-fg" { n } else { cols })
            }),
            None => (CODE.fg, cols),
        };
        rows.push(Row::band(fill_width, ink(vis_tui_text::ANSWER, inherited)));
    }
    if !bubble.text.trim().is_empty() {
        // The reference leaves three more cells beside traced answers.
        let kind = if bubble.iterations.is_empty() {
            LayoutKind::Answer
        } else {
            LayoutKind::TracedAnswer
        };
        rows.extend(prose::rows_with_images(&bubble.text, cols, 0, kind, native));
    }
    if has_trace && !bubble.text.trim().is_empty() {
        // Keep the card's frame ink when the fill reaches the answer pad below it.
        let style = match rows.last().and_then(|row| row.fill) {
            Some((_, _, style)) if style.fg == "turn-separator-fg" => {
                ink(vis_tui_text::ANSWER, style.fg)
            }
            _ => vis_tui_text::ANSWER,
        };
        rows.push(Row::band(cols, style));
    }
}

/// The gateway puts the steps into runs (`run: {head, kind}` on each step). Adjacent steps
/// with the same head are one run with one digest. A run of kind `error` is one error card,
/// with a count when the error repeats. A step without `run` is a run of its own.
fn trace_rows(
    rows: &mut Vec<Row>,
    bubble: &Bubble,
    cols: usize,
    folds: &Disclosure,
    output: &mut Option<&mut Vec<PlainOutput>>,
) {
    if !bubble.show_iterations {
        return;
    }
    for run in runs(&bubble.iterations) {
        let step = run[0].1;
        let error = Some(&step["run"]["error"])
            .filter(|error| error.is_object())
            .or_else(|| step_error(step));
        match (step["run"]["kind"].as_str(), error) {
            (Some("error"), Some(error)) => trace_error(rows, error, run.len(), cols),
            _ => iteration(rows, bubble, &run, cols, folds, output),
        }
    }
}

/// The runs of `steps`, as shown: adjacent steps with the same head, and a run whose first
/// step paints nothing above its digest joins the run before it. The head step of a run can
/// be missing from a page of the transcript; two digests with nothing between them read as
/// one. Error runs and steps without a gateway run never join.
pub(super) fn runs(steps: &[Value]) -> Vec<Vec<(usize, &Value)>> {
    let mut runs: Vec<Vec<(usize, &Value)>> = Vec::new();
    for (index, step) in steps.iter().enumerate() {
        let head = run_head(step, index);
        let joins = runs.last().is_some_and(|run| {
            let (last, prev) = run[run.len() - 1];
            run_head(prev, last) == head
                || (digested(run) && digested(&[(index, step)]) && !opens_view(step))
        });
        match runs.last_mut() {
            Some(run) if joins => run.push((index, step)),
            _ => runs.push(vec![(index, step)]),
        }
    }
    runs
}

/// Whether a run shows a digest row: a gateway run of steps with code or errors.
fn digested(run: &[(usize, &Value)]) -> bool {
    run.iter()
        .all(|(_, s)| s["run"]["kind"].as_str() == Some("steps"))
        && run
            .iter()
            .any(|(_, s)| !list(s, "forms").is_empty() || !list(s, "errors").is_empty())
}

/// Whether a step paints something above its digest: prose or delivered user input.
fn opens_view(step: &Value) -> bool {
    !text(step, "assistant_prose").trim().is_empty() || !list(step, "user_input").is_empty()
}

/// The position of the step that opens the run of `step`. A step without `run` is alone.
pub(super) fn run_head(step: &Value, index: usize) -> u64 {
    step["run"]["head"]
        .as_u64()
        .unwrap_or(u64::MAX - index as u64)
}

/// The error that an error run shows.
fn step_error(step: &Value) -> Option<&Value> {
    list(step, "errors").first().or_else(|| {
        list(step, "forms")
            .iter()
            .map(|f| &f["error"])
            .find(|e| !e.is_null())
    })
}

pub(super) fn copy_trace(bubble: &Bubble, cols: usize) -> String {
    // The exported body has no role, footer, or selection gutters.
    fn clipboard_line(row: &Row) -> String {
        let line = row.text();
        match line.strip_prefix("  ") {
            Some(text) => text.to_owned(),
            None => line,
        }
    }

    let mut folds = Disclosure::default();
    folds.set_all(true);
    // Clipboard content is narrower than the visible transcript band.
    let mut trace = Vec::new();
    trace_rows(
        &mut trace,
        bubble,
        cols.saturating_sub(7).max(12),
        &folds,
        &mut None,
    );
    let mut lines: Vec<_> = trace.iter().map(clipboard_line).collect();
    if !trace.is_empty() {
        // Keep the outside margin and inside answer pad as separate blank lines.
        if lines.last().is_none_or(|line| !line.is_empty()) {
            lines.push(String::new());
        }
        lines.push(String::new());
    }
    let answer = if bubble.status == "cancelled" && bubble.text.trim().is_empty() {
        "Cancelled by user."
    } else {
        &bubble.text
    };
    lines.extend(
        prose::rows(
            answer,
            cols.saturating_sub(5).max(14),
            0,
            LayoutKind::TracedAnswer,
        )
        .iter()
        .map(clipboard_line),
    );
    if !trace.is_empty() {
        lines.push(String::new());
    }
    lines.join("\n")
}

fn trace_error(rows: &mut Vec<Row>, error: &Value, repeat: usize, cols: usize) {
    let pad = Style::new("code-block-fg", "code-err-bg");
    let style = ink(pad, "code-error-result-fg");
    rows.push(Row::new());
    rows.push(Row::band(cols, pad));
    let data = &error["data"];
    let info = &error["provider_error_info"];
    let provider = ["status", "body", "request_id"]
        .into_iter()
        .any(|key| !data[key].is_null())
        || !matches!(text(info, "kind"), "" | "generic");
    let mut lines = Vec::new();
    if repeat > 1 || !provider {
        let message = error_message(error);
        let headline = message.lines().next().unwrap_or_default().trim();
        lines.push(if repeat > 1 {
            format!("ERROR x {repeat}: {headline}")
        } else {
            headline.to_owned()
        });
    }
    if provider {
        lines.extend(["explanation", "next_step"].into_iter().filter_map(|key| {
            let line = nonblank(text(info, key))?;
            Some(
                line.split_once(':')
                    .map_or(line, |(label, body)| {
                        if label.chars().all(|c| c.is_ascii_uppercase() || c == ' ') {
                            body.trim_start()
                        } else {
                            line
                        }
                    })
                    .to_owned(),
            )
        }));
        lines.extend(list(info, "facts").iter().filter_map(|fact| {
            let [label, value] = fact.as_array()?.as_slice() else {
                return None;
            };
            Some(format!(
                "{}: {}",
                super::model::display_value(label),
                super::model::display_value(value)
            ))
        }));
        if let Some(body) = nonblank(text(info, "body")) {
            lines.extend(["Provider response:".to_owned(), body.to_owned()]);
        }
    }
    if let Some(raw) = nonblank(text(data, "raw_data")).map(str::trim) {
        append_trace_error_rows(rows, lines, cols, style);
        rows.push(Row::band(cols, pad));
        let received = nonblank(text(data, "received_type"));
        let heading = received.map_or_else(
            || "provider returned:".into(),
            |kind| format!("provider returned ({kind}):"),
        );
        let body = if raw.chars().nth(600).is_some() {
            format!("{}...", raw.chars().take(600).collect::<String>())
        } else {
            raw.into()
        };
        lines = vec![heading, body];
    }
    append_trace_error_rows(rows, lines, cols, style);
    rows.push(Row::band(cols, pad));
}

fn append_trace_error_rows(rows: &mut Vec<Row>, lines: Vec<String>, cols: usize, style: Style) {
    let wrap = cols.saturating_sub(4).max(10) - 1;
    for line in lines.into_iter().flat_map(|line| word_wrap(&line, wrap)) {
        let mut row = Row::band(cols, style);
        row.push(0, line, style);
        rows.push(row);
    }
}

/// Queued messages sent into the running turn with Send now. As in Companion, they paint
/// above the step that took them, like the request, under one `Queued` header.
fn delivered(rows: &mut Vec<Row>, step: &Value, index: usize, cols: usize, folds: &Disclosure) {
    let messages = list(step, "user_input");
    if messages.is_empty() {
        return;
    }
    // The projection keeps the zero-based step place; the wire `iter` is one-based.
    let iteration = step["position"].as_u64().unwrap_or(index as u64) + 1;
    gap(rows);
    let mut header = Row::new();
    let hint = ink(PAPER, "dialog-hint");
    let x = header.push(0, "You", bold(ink(PAPER, "user-role-fg")));
    let x = header.push(x, " · ", hint);
    let x = header.push(x, "Queued", bold(ink(PAPER, "header-active-tab-accent")));
    header.push(x, format!(" · sent now · iter {iteration}"), hint);
    rows.push(header);
    let body = messages
        .iter()
        .map(|message| {
            let words = nonblank(text(message, "display_request"))
                .unwrap_or_else(|| text(message, "request"))
                .trim_end();
            let chips = list(message, "attachment_previews")
                .iter()
                .map(|chip| format!("🖼 {}", nonblank(text(chip, "filename")).unwrap_or("image")))
                .collect::<Vec<_>>();
            std::iter::once(words.to_owned())
                .chain(chips)
                .filter(|part| !part.is_empty())
                .collect::<Vec<_>>()
                .join("\n\n")
        })
        .collect::<Vec<_>>()
        .join("\n\n");
    let id = format!("{}:input", text(step, "id"));
    user_body(rows, &Bubble::user(id, body), cols, false, folds, false);
}

/// Exactly one blank row before a note or a queued message. The filled bottom row of an open
/// panel stays: it belongs to the panel, and the blank row lies outside it.
fn gap(rows: &mut Vec<Row>) {
    while rows
        .last()
        .is_some_and(|row| row.is_padding() && row.fill.is_none())
    {
        rows.pop();
    }
    rows.push(Row::new());
}

fn iteration(
    rows: &mut Vec<Row>,
    bubble: &Bubble,
    run: &[(usize, &Value)],
    cols: usize,
    folds: &Disclosure,
    output: &mut Option<&mut Vec<PlainOutput>>,
) {
    let Some(&(head, first)) = run.first() else {
        return;
    };
    delivered(rows, first, head, cols, folds);
    let forms: Vec<&Value> = run.iter().flat_map(|(_, s)| list(s, "forms")).collect();
    let errors: Vec<&Value> = run.iter().flat_map(|(_, s)| list(s, "errors")).collect();
    let prose_text = text(first, "assistant_prose");
    if !prose_text.trim().is_empty() {
        gap(rows);
        rows.extend(prose::rows(prose_text, cols, 0, LayoutKind::Answer));
    }
    // A run reads the reasoning of all its steps as one band.
    let thinking = run
        .iter()
        .filter_map(|(_, s)| nonblank(text(s, "thinking")))
        .collect::<Vec<_>>()
        .join("\n\n");
    if forms.is_empty() && errors.is_empty() {
        // Thinking without code is its own THINKING band, with no digest row above it that
        // would repeat the label. Mirrors the Companion (`TraceSegment`).
        if !thinking.is_empty() {
            rows.extend(super::thinking::rows(
                &thinking,
                cols,
                folds,
                &format!("{}:{}:thinking", bubble.id, head + 1),
            ));
        }
        for &(index, step) in run {
            artifact::recorded_rows(rows, step, cols);
            artifact::files(rows, bubble, step, index, cols, folds);
        }
        return;
    }
    let id = format!("{}:{}:digest", bubble.id, head + 1);
    let open = folds.open(&id, false);
    let receipts: Vec<_> = forms
        .iter()
        .flat_map(|f| list(&f["activity"], "rows"))
        .cloned()
        .collect();
    let mut states = activity::counts(&receipts);
    states[1] += errors.len();
    for f in &forms {
        if (!f["error"].is_null() || f["is_success"].as_bool() == Some(false))
            && !list(&f["activity"], "rows")
                .iter()
                .any(|a| matches!(text(a, "state"), "failed" | "cancelled"))
        {
            states[1] += 1;
        }
        if f["is_running"].as_bool() == Some(true)
            && !matches!(
                text(&f["activity"], "state"),
                "succeeded" | "failed" | "cancelled"
            )
            && !list(&f["activity"], "rows")
                .iter()
                .any(|a| text(a, "state") == "running")
        {
            states[0] += 1;
        }
    }
    let mut parts = activity::cost(&receipts);
    parts.extend(activity::summary(states));
    let caption = if parts.is_empty() {
        if forms.is_empty() {
            "THINKING".into()
        } else {
            "RAW EXECUTION".into()
        }
    } else {
        parts.join(" · ")
    };
    let stamp = forms
        .iter()
        .filter_map(|f| f["duration_ms"].as_u64())
        .fold(0, u64::saturating_add);
    let tail = if stamp > 0 {
        duration(stamp)
    } else {
        String::new()
    };
    let (latest, count) = run
        .iter()
        .flat_map(|(_, s)| artifact::recordings(s))
        .fold((None, 0), |(_, count), value| (Some(value), count + 1));
    let live_label = if count <= 1 {
        "live".to_owned()
    } else {
        format!("{count} live")
    };
    let style = ink(
        PAPER,
        if states[1] > 0 || states[2] > 0 {
            "status-bad"
        } else if states[0] > 0 {
            "warning-fg"
        } else {
            "text-fg"
        },
    );
    rows.push(Row::new());
    let mut digest = Row::band(cols, style);
    let mut summary = format!("{} {caption}", if open { "▾" } else { "▸" });
    if latest.is_some() {
        let room = cols.saturating_sub(
            width(&live_label) + 4 + if tail.is_empty() { 0 } else { width(&tail) + 2 },
        );
        summary = format!("{} · {live_label}", ellipsize(&summary, room));
    }
    activity::suffix(&mut digest, 0, &summary, &tail, cols, bold(style));
    digest.hit(0, cols, Target::Toggle(id.clone()));
    if let Some(value) = latest {
        digest.hit(
            width(&summary) - width(&live_label),
            width(&live_label),
            Target::LiveArtifact {
                value: value.clone(),
                receipt: false,
            },
        );
    }
    rows.push(digest);
    if !open {
        for &(index, step) in run {
            artifact::files(rows, bubble, step, index, cols, folds);
        }
        return;
    }
    if !thinking.is_empty() {
        rows.extend(super::thinking::rows(
            &thinking,
            cols,
            folds,
            &format!("{}:{}:thinking", bubble.id, head + 1),
        ));
    }
    if !forms.is_empty() && thinking.is_empty() {
        rows.push(Row::new());
    }
    for group in super::execution::groups(run) {
        let node = format!("{}:{}:{}", bubble.id, group.step + 1, group.form + 1);
        form_rows(rows, &group.value, cols, folds, &node, output);
    }
    for &(index, step) in run {
        for error in list(step, "errors") {
            trace_error(rows, error, 1, cols);
        }
        artifact::recorded_rows(rows, step, cols);
        artifact::files(rows, bubble, step, index, cols, folds);
    }
}

fn form_rows(
    rows: &mut Vec<Row>,
    form: &Value,
    cols: usize,
    folds: &Disclosure,
    node: &str,
    output: &mut Option<&mut Vec<PlainOutput>>,
) {
    let source = source(form);
    let code_id = format!("{node}:code");
    let expanded = folds.open(&code_id, false);
    if let Some(comment) = nonblank(text(form, "comment")) {
        rows.extend(prose::rows(comment, cols, 2, LayoutKind::Thinking));
    }
    if !source.is_empty() {
        let code = prose::code_rows(source, language(form), cols.saturating_sub(9));
        let header = if expanded {
            "CODE ▾".to_owned()
        } else {
            format!("CODE  +{} more ▸", code.len())
        };
        let copy = cols >= 25;
        let mut tail = form["duration_ms"]
            .as_u64()
            .map(duration)
            .unwrap_or_default();
        if copy {
            if !tail.is_empty() {
                tail.push_str("  ");
            }
            tail.push_str(" COPY ");
        }
        rows.push(Row::band(cols, CODE));
        let mut row = Row::band(cols, CODE);
        activity::suffix(&mut row, 2, &header, &tail, cols, CODE);
        prose::labelled(&mut row, 2, "CODE", CODE, cols.saturating_sub(2));
        row.hit(
            2,
            cols.saturating_sub(if copy { 10 } else { 2 }),
            Target::Toggle(code_id),
        );
        if copy {
            row.push(cols - 8, " COPY ", BUTTON);
            row.hit(cols - 8, 6, Target::Copy(source.into()));
        }
        rows.push(row);
        rows.push(Row::band(cols, CODE));
        if expanded {
            let location = &form["error"]["block"];
            let row = location["row"].as_u64().unwrap_or_default() as usize;
            let col = location["col"].as_u64().unwrap_or_default() as usize;
            for (i, line) in code.iter().enumerate() {
                rows.push(prose::code_line(cols, line, 2));
                if i + 1 == row && col > 0 {
                    let mut caret = Row::band(cols, CODE);
                    caret.push(
                        col.saturating_add(1).min(cols.saturating_sub(4)),
                        "^---",
                        CODE,
                    );
                    rows.push(caret);
                }
            }
            rows.push(Row::band(cols, CODE));
        }
    }
    let failed = !form["error"].is_null();
    let errors = if let Some(errors) = form["group_errors"].as_array() {
        errors.clone()
    } else {
        vec![form["error"].clone()]
    };
    for error in errors.iter().filter(|error| !error.is_null()) {
        let style = Style::new("code-error-result-fg", "code-err-bg");
        result_band(
            rows,
            &error_message(error),
            cols,
            folds,
            node,
            "FAILED",
            style,
            2,
            true,
            output,
        );
    }
    let stdout = text(form, "stdout").trim_end();
    let has_result = !stdout.trim().is_empty() && (source.is_empty() || expanded);
    if has_result {
        result_band(
            rows, stdout, cols, folds, node, "RESULT", CODE, 4, false, output,
        );
    }
    let activity = &form["activity"];
    if !has_result
        && (source.is_empty() || failed)
        && (!list(activity, "rows").is_empty() || !activity["history"].is_null())
    {
        rows.push(Row::band(cols, CODE));
    }
    activity::band(rows, activity, cols, folds, node);
}

#[expect(
    clippy::too_many_arguments,
    reason = "both output modes use the same band chrome"
)]
fn result_band(
    rows: &mut Vec<Row>,
    body: &str,
    cols: usize,
    folds: &Disclosure,
    node: &str,
    label: &str,
    style: Style,
    inset: usize,
    error: bool,
    output: &mut Option<&mut Vec<PlainOutput>>,
) {
    let key = format!("{node}:{}", if error { "failed" } else { "result" });
    let open = folds.open(&key, false);
    let room = cols.saturating_sub(inset + 2).max(1);
    let plain = if open && output.is_some() {
        PlainOutput::new(body, room, cols, inset, style)
    } else {
        None
    };
    let lines = if plain.is_none() {
        prose::code_rows(body, "", room)
    } else {
        Vec::new()
    };
    let fill = ink(style, CODE.fg);
    if error
        || rows
            .last()
            .is_none_or(|row| row.fill != Some((0, cols, fill)) || !row.runs.is_empty())
    {
        rows.push(Row::band(cols, fill));
    }
    let mut row = Row::band(cols, style);
    let mut at = row.push(2, label, bold(style));
    if !open {
        let count = lines.iter().filter(|line| !line.trim().is_empty()).count();
        if count > 0 {
            at = row.push(at, format!("  +{count} more"), style);
        }
    }
    row.push(at, if open { " ▾" } else { " ▸" }, style);
    row.hit(2, cols.saturating_sub(4), Target::Toggle(key));
    rows.push(row);
    rows.push(Row::band(cols, fill));
    if open {
        if let Some((mut plain, output)) = plain.zip(output.as_deref_mut()) {
            plain.at = rows.len();
            output.push(plain);
        }
        for line in lines {
            let mut row = Row::band(cols, style);
            let mut at = inset;
            for run in vis_tui_text::ansi::styled_runs(&line, style, CODE) {
                at = row.push(at, run.text, run.style);
            }
            rows.push(row);
        }
        rows.push(Row::band(cols, style));
    }
}
