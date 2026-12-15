//! Session usage values and disclosure state.

use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
use ratatui::{
    buffer::Buffer,
    layout::Rect,
    style::{Color, Modifier},
};
use serde_json::Value;
use vis_tui_theme::Palette;
use vis_tui_width::{ellipsize, width, word_wrap};

use super::{
    model::{text, yes},
    paint::{Paint, plain},
};

#[derive(Clone, Debug, Default)]
pub enum Phase {
    #[default]
    Loading,
    Error,
    Ready(Value),
}

#[derive(Clone, Debug, Default)]
pub struct MetricsState {
    pub model: Option<String>,
    pub provider: Option<String>,
    pub phase: Phase,
    pub parts: bool,
    pub roots: bool,
    pub scroll: usize,
    pub closed: bool,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Tone {
    #[default]
    Normal,
    Heading,
    Hint,
    Warning,
    Error,
}

impl Tone {
    fn role(self) -> &'static str {
        match self {
            Self::Normal => "dialog-fg",
            Self::Heading => "dialog-hint-key",
            Self::Hint => "dialog-hint",
            Self::Warning => "footer-warning-fg",
            Self::Error => "footer-error-fg",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Toggle {
    Parts,
    Roots,
}

#[derive(Clone, Debug, Default)]
pub struct Line {
    pub text: String,
    pub label: Option<String>,
    pub value: Option<String>,
    pub value_col: Option<usize>,
    pub toggle: Option<Toggle>,
    pub meter: Option<f64>,
    pub fill: usize,
    pub indent: usize,
    pub tone: Tone,
    pub value_tone: Tone,
    pub italic: bool,
}

fn row(s: impl Into<String>) -> Line {
    Line {
        text: s.into(),
        ..Line::default()
    }
}
fn tone(s: impl Into<String>, tone: Tone) -> Line {
    Line { tone, ..row(s) }
}
fn hint(s: impl Into<String>) -> Line {
    tone(s, Tone::Hint)
}
fn head(s: impl Into<String>) -> Line {
    tone(s, Tone::Heading)
}
fn explain(s: impl Into<String>) -> Line {
    Line {
        italic: true,
        ..hint(s)
    }
}
fn stat(label: &str, value: impl Into<String>) -> Line {
    let value = value.into();
    Line {
        label: Some(label.into()),
        text: format!("{label}  {value}"),
        value: Some(value),
        ..Line::default()
    }
}
fn nested(rows: impl IntoIterator<Item = Line>) -> impl Iterator<Item = Line> {
    rows.into_iter().map(|line| Line { indent: 2, ..line })
}

fn integer(n: i64, force_sign: bool) -> String {
    let mut result = String::new();
    if n < 0 {
        result.push('-');
    } else if force_sign {
        result.push('+');
    }
    let digits = n.unsigned_abs().to_string();
    for (i, ch) in digits.bytes().enumerate() {
        if i > 0 && (digits.len() - i).is_multiple_of(3) {
            result.push(',');
        }
        result.push(char::from(ch));
    }
    result
}

fn count(n: &Value) -> String {
    n.as_i64()
        .or_else(|| n.as_f64().map(|n| n as i64))
        .map_or_else(|| "—".into(), |n| integer(n, false))
}
fn usd(n: &Value) -> String {
    n.as_f64()
        .map_or_else(|| "—".into(), |n| format!("${n:.4}"))
}
fn percent(n: &Value) -> String {
    if n.is_number() {
        format!("{n}%")
    } else {
        "—".into()
    }
}
fn tokens(n: &Value) -> String {
    if n.is_number() {
        format!("{} tokens", count(n))
    } else {
        "—".into()
    }
}
fn breakdown(state: &MetricsState, h: &Value) -> Vec<Line> {
    if h["breakdown"].as_array().is_none_or(Vec::is_empty) {
        return vec![hint("Prompt breakdown unavailable")];
    }
    let arrow = if state.parts { '▾' } else { '▸' };
    let request = if text(h, "counted_projection") == "prepared-request" {
        "Prepared request"
    } else {
        "Logical request"
    };
    let mut detail = vec![hint(format!("{request} · split of reported input"))];
    if state.parts {
        detail.extend([
            stat("Provider-reported input", tokens(&h["last_request_tokens"])),
            row(""),
        ]);
        for part in h["breakdown"].as_array().into_iter().flatten() {
            detail.push(stat(
                text(part, "label"),
                format!("~{}", count(&part["tokens"])),
            ));
            if let Some(path) = part["path"].as_str() {
                detail.push(hint(path));
            }
        }
    }
    [Line {
        toggle: Some(Toggle::Parts),
        ..head(format!("{arrow} Context breakdown [b]"))
    }]
    .into_iter()
    .chain(nested(detail))
    .collect()
}

fn roots(state: &MetricsState, h: &Value) -> Vec<Line> {
    let Some(roots) = h["roots"].as_array() else {
        return vec![hint("Linked filesystem details unavailable")];
    };
    let arrow = if state.roots { '▾' } else { '▸' };
    let mut detail = vec![hint(format!(
        "{} available · {} with guidance estimates",
        count(&h["root_count"]),
        count(&h["estimated_root_count"])
    ))];
    if state.roots {
        for root in roots {
            let g = &root["guidance"];
            let caption = match text(g, "status") {
                "available" => format!(
                    "{} · ~{} tokens on disk",
                    text(g, "path"),
                    count(&g["tokens"])
                ),
                "missing" => "No AGENTS.md or CLAUDE.md".into(),
                "error" => "Could not read guidance · check file access".into(),
                _ => "Guidance estimate unavailable".into(),
            };
            detail.extend([row(""), row(text(root, "path")), hint(caption)]);
        }
        detail.push(explain("Disk estimates do not add to context usage or imply that the agent loaded the file. Main guidance is listed above."));
    }
    [Line {
        toggle: Some(Toggle::Roots),
        ..head(format!("{arrow} Linked filesystems [f]"))
    }]
    .into_iter()
    .chain(nested(detail))
    .collect()
}

fn health(state: &MetricsState, h: &Value) -> Vec<Line> {
    if h.is_null() {
        return vec![
            head("Session health"),
            hint("Context measurement unavailable"),
            explain("Session totals below do not measure context size."),
        ];
    }
    let (pressure, ink) = match text(h, "budget_state") {
        "input-limit" => ("Input limit reached", Tone::Error),
        "over-budget" => ("Over budget", Tone::Error),
        "fold-reminder" => ("Fold reminder", Tone::Warning),
        "within-budget" => ("Within budget", Tone::Heading),
        _ => ("Budget not reported", Tone::Heading),
    };
    let budget = if h["budget_used_percent"].is_null() {
        "Not reported".into()
    } else {
        format!(
            "{}  {}",
            count(&h["budget_tokens"]),
            percent(&h["budget_used_percent"])
        )
    };
    let call = h["call"]
        .as_i64()
        .map(|n| n.to_string())
        .unwrap_or_default();
    let stale = yes(h, "stale");
    let stamp = if stale {
        format!("Earlier measurement · #{call} · awaiting the next measurement")
    } else {
        format!("Last measured call · #{call}")
    };
    let mut rows = vec![
        Line {
            tone: Tone::Heading,
            value_tone: ink,
            ..stat("Session health", pressure)
        },
        hint(stamp),
        row(""),
        stat(
            "Context / working budget",
            format!("{} / {budget}", count(&h["last_request_tokens"])),
        ),
    ];
    if let Some(meter) = h["budget_used_ratio"].as_f64() {
        rows.push(Line {
            meter: Some(meter),
            tone: ink,
            ..Line::default()
        });
    }
    if let Some(projected) = h["projected_input_tokens"].as_i64().filter(|n| *n > 0) {
        rows.push(stat(
            "Projected after fold",
            format!("~{} tokens", integer(projected, false)),
        ));
    }
    if let Some(before) = h["before_fold_input_tokens"]
        .as_i64()
        .filter(|n| *n > 0)
        .filter(|_| !stale)
    {
        let after = h["last_request_tokens"].as_i64().unwrap_or(0);
        rows.push(stat(
            "Fold change",
            format!(
                "{} → {} · net {}",
                integer(before, false),
                integer(after, false),
                integer(after.saturating_sub(before), after != before)
            ),
        ));
    }
    let reminder = if h["reminder_tokens"].is_null() {
        "Reminder not reported".into()
    } else {
        format!("Reminder at {}", count(&h["reminder_tokens"]))
    };
    let remain = if !h["budget_remaining_tokens"].is_null() {
        format!("{} budget left", count(&h["budget_remaining_tokens"]))
    } else if !h["budget_overage_tokens"].is_null() {
        format!("{} over budget", count(&h["budget_overage_tokens"]))
    } else {
        "Working budget was not recorded".into()
    };
    rows.extend([
        Line {
            tone: Tone::Hint,
            ..stat(&reminder, remain)
        },
        row(""),
        stat("Model input limit", count(&h["model_input_limit"])),
        explain("Percentages use the working budget, not the model window"),
        row(""),
    ]);
    rows.extend(breakdown(state, h));
    rows.push(row(""));
    rows.extend(roots(state, h));
    rows
}

fn counts(value: &Value, fields: &[(&str, &str)]) -> Vec<Line> {
    fields
        .iter()
        .map(|(label, field)| stat(label, count(&value[*field])))
        .collect()
}

pub fn lines(state: &MetricsState) -> Vec<Line> {
    let usage = match &state.phase {
        Phase::Loading => return vec![hint("Reading session metrics…")],
        Phase::Error => {
            return vec![tone(
                "Session metrics unavailable. Close and reopen to retry.",
                Tone::Error,
            )];
        }
        Phase::Ready(v) if v.is_null() => {
            return vec![hint(
                "No measured calls yet. Metrics appear after the first model response.",
            )];
        }
        Phase::Ready(v) => v,
    };
    let mut rows = health(state, &usage["health"]);
    let agents = &usage["subagents"];
    let ext = &usage["extensions"];
    let split = !agents.is_null() || !ext.is_null();
    rows.extend([
        row(""),
        head("Session totals"),
        explain("Across all calls, including repeated context."),
    ]);
    rows.extend(counts(
        usage,
        &[
            ("Total input", "input_tokens"),
            ("Total output", "output_tokens"),
        ],
    ));
    rows.push(stat(
        if split { "Session cost" } else { "Cost" },
        usd(&usage["cost_usd"]),
    ));
    rows.extend(counts(
        usage,
        &[
            ("Folds", "fold_count"),
            ("Turns", "turn_count"),
            ("Calls", "iteration_count"),
            ("Tools", "tool_call_count"),
        ],
    ));
    let active = usage["duration_ms"].as_f64().map_or_else(
        || "—".into(),
        |ms| vis_tui_text::format::format_duration(ms).unwrap_or_else(|| "0s".into()),
    );
    rows.extend([
        row(""),
        stat("Active", active),
        explain("Time spent inside turns"),
    ]);
    let totals = [
        ("Calls", "iteration_count"),
        ("Total input", "input_tokens"),
        ("Total output", "output_tokens"),
    ];
    if !agents.is_null() {
        rows.extend([
            row(""),
            head("Subagents"),
            explain("Every subagent below this session, at any depth."),
            stat(
                "Subagents",
                format!(
                    "{} · {} active",
                    count(&agents["agent_count"]),
                    count(&agents["active_count"])
                ),
            ),
        ]);
        rows.extend(counts(agents, &totals));
        rows.push(stat("Subagent cost", usd(&agents["cost_usd"])));
    }
    if !ext.is_null() {
        rows.extend([
            row(""),
            head("Extensions"),
            explain("Every extension child session below this session, at any depth."),
            stat("Sessions", count(&ext["session_count"])),
        ]);
        rows.extend(counts(ext, &totals));
        rows.push(stat("Extension cost", usd(&ext["cost_usd"])));
    }
    if split {
        rows.extend([
            row(""),
            stat("Total cost", usd(&usage["total_cost_usd"])),
            explain("Session cost plus child session costs"),
        ]);
    }
    let estimated = yes(usage, "reusable_prefix_estimated");
    let coverage = &usage["reusable_prefix_coverage_percent"];
    let samples = if usage["prompt_cache_sample_count"].is_number() {
        format!(
            " · {} of {} calls",
            count(&usage["prompt_cache_sample_count"]),
            count(&usage["iteration_count"])
        )
    } else {
        String::new()
    };
    let name = usage["model"]
        .as_str()
        .filter(|s| !s.is_empty())
        .or(state.model.as_deref())
        .unwrap_or("—");
    let provider = usage["provider"]
        .as_str()
        .filter(|s| !s.is_empty())
        .or(state.provider.as_deref())
        .unwrap_or("—");
    rows.extend([
        row(""),
        head("Prompt cache"),
        stat("Cached input", percent(&usage["cache_read_share_percent"])),
        explain("Share of all input served from provider cache"),
        row(""),
        stat(
            "Reuse coverage",
            format!(
                "{}{}",
                if estimated && coverage.is_number() {
                    "~"
                } else {
                    ""
                },
                percent(coverage)
            ),
        ),
        explain(format!(
            "{} of reusable prior input recovered from cache{samples}",
            if estimated {
                "Estimated share"
            } else {
                "Share"
            }
        )),
        row(""),
        head("Model"),
        stat("Name", name),
        stat("Provider", provider),
    ]);
    rows
}

pub fn measure(state: &MetricsState, columns: usize) -> Vec<Line> {
    let mut painted = Vec::new();
    for mut line in lines(state) {
        let room = columns.saturating_sub(line.indent).max(1);
        if let Some(ratio) = line.meter {
            line.text = "▀".repeat(room);
            line.fill = (ratio * room as f64).round().clamp(0.0, room as f64) as usize;
        } else if let Some((label, value)) = line
            .label
            .as_ref()
            .zip(line.value.as_ref())
            .filter(|(l, v)| width(l) + 2 + width(v) <= room)
        {
            let label_w = width(label);
            let value_col = room - width(value);
            line.text = format!("{label}{}{value}", " ".repeat(value_col - label_w));
            line.value_col = Some(value_col);
        } else if !line.text.trim().is_empty() && width(&line.text) > room {
            painted.extend(word_wrap(&line.text, room).into_iter().map(|text| Line {
                text,
                ..line.clone()
            }));
            continue;
        }
        painted.push(line);
    }
    painted
}

pub fn content_width(cols: u16) -> u16 {
    cols.saturating_sub(12).clamp(1, 120)
}
pub fn text_width(cols: u16) -> usize {
    usize::from(
        (content_width(cols) + 4)
            .max(40)
            .min(cols.saturating_sub(8).max(3))
            .saturating_sub(5)
            .max(1),
    )
}
pub fn content_height(state: &MetricsState, cols: u16, rows: u16) -> u16 {
    let max = rows.saturating_sub(4).clamp(8, 80).saturating_sub(6).max(1);
    u16::try_from(measure(state, text_width(cols)).len())
        .unwrap_or(max)
        .clamp(3.min(max), max)
}

#[derive(Clone, Debug)]
pub enum MetricsMsg {
    Key(KeyEvent),
    Wheel(isize),
    Click(usize),
    Loaded(Result<Value, String>),
    Resize,
}

fn toggle(state: &mut MetricsState, which: Toggle) {
    let flag = match which {
        Toggle::Parts => &mut state.parts,
        Toggle::Roots => &mut state.roots,
    };
    *flag = !*flag;
}

pub fn update(state: &mut MetricsState, message: MetricsMsg, columns: usize, height: usize) {
    let current = measure(state, columns);
    let max = current.len().saturating_sub(height);
    let mut move_by = |step: isize| {
        state.scroll = state.scroll.saturating_add_signed(step).min(max);
    };
    match message {
        MetricsMsg::Key(key) => match (key.code, key.modifiers) {
            (KeyCode::Esc, _) | (KeyCode::Char('g'), KeyModifiers::CONTROL) => state.closed = true,
            (KeyCode::Up, _) => move_by(-1),
            (KeyCode::Down, _) => move_by(1),
            (KeyCode::PageUp, _) => move_by(-(height as isize)),
            (KeyCode::PageDown, _) => move_by(height as isize),
            (KeyCode::Home, _) => state.scroll = 0,
            (KeyCode::End, _) => state.scroll = max,
            (KeyCode::Char('b'), KeyModifiers::NONE) => toggle(state, Toggle::Parts),
            (KeyCode::Char('f'), KeyModifiers::NONE) => toggle(state, Toggle::Roots),
            _ => (),
        },
        MetricsMsg::Wheel(step) => move_by(step),
        MetricsMsg::Click(row) if row < height => {
            if let Some(which) = current.get(state.scroll + row).and_then(|line| line.toggle) {
                toggle(state, which);
            }
        }
        MetricsMsg::Loaded(result) => {
            state.phase = result.map_or(Phase::Error, |v| Phase::Ready(v["usage"].clone()));
        }
        _ => (),
    }
    state.scroll = state
        .scroll
        .min(measure(state, columns).len().saturating_sub(height));
}

/// Draw inside the shared dialog frame, including the scrollbar column.
pub fn render(
    area: Rect,
    buffer: &mut Buffer,
    state: &MetricsState,
    columns: usize,
    theme: &dyn Palette,
) {
    if area.is_empty() {
        return;
    }
    let height = usize::from(area.height);
    let cols = columns
        .min(usize::from(area.width.saturating_sub(3)))
        .max(1);
    let lines = measure(state, cols);
    let scroll = state.scroll.min(lines.len().saturating_sub(height));
    let mut p = Paint {
        area,
        buffer,
        theme,
    };
    let bg = p.color("dialog-bg");
    let fg = p.color("dialog-fg");
    let border = p.color("dialog-border");
    let key_ink = p.color("dialog-hint-key");
    for y in 0..height {
        p.fill(0, y, usize::from(area.width), plain(Color::Reset, bg));
    }
    for (y, line) in lines.iter().skip(scroll).take(height).enumerate() {
        let x = line.indent + 1;
        if let Some(_meter) = line.meter {
            p.put(
                x,
                y,
                &"▀".repeat(line.fill),
                plain(p.color(line.tone.role()), bg),
            );
            p.put(
                x + line.fill,
                y,
                &"▀".repeat(cols - line.fill),
                plain(p.color("border-fg"), bg),
            );
            continue;
        }
        let mut style = plain(p.color(line.tone.role()), bg);
        if line.toggle.is_some() {
            p.fill(
                0,
                y,
                usize::from(area.width).saturating_sub(1),
                plain(fg, bg),
            );
            p.fill(
                x,
                y,
                usize::from(area.width).saturating_sub(x + 4),
                plain(p.color("dialog-hint"), bg),
            );
        }
        if line.tone == Tone::Heading {
            style = style.add_modifier(Modifier::BOLD);
        } else if line.italic {
            style = style.add_modifier(Modifier::ITALIC);
        }
        p.put(
            x,
            y,
            &ellipsize(&line.text, cols.saturating_sub(line.indent).max(1)),
            style,
        );
        if let Some((col, value)) = line.value_col.zip(line.value.as_deref()) {
            let ink = match line.value_tone {
                Tone::Error | Tone::Warning => p.color(line.value_tone.role()),
                _ => fg,
            };
            let style = if line.tone == Tone::Hint {
                style
            } else {
                plain(ink, bg).add_modifier(Modifier::BOLD)
            };
            p.put(x + col, y, value, style);
        }
    }
    if lines.len() > height {
        let thumb = (height - 1) * scroll / (lines.len() - height);
        let x = usize::from(area.width - 1);
        for y in 0..height {
            let active = y == thumb;
            p.put(
                x,
                y,
                if active { "█" } else { "│" },
                plain(if active { key_ink } else { border }, bg),
            );
        }
    }
}
