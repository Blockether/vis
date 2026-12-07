use std::sync::LazyLock;

use crate::composer::keymap::Keymap;
use ratatui::{buffer::Buffer, layout::Rect};
use serde::Deserialize;
use serde_json::Value;
use vis_tui_text::format::{self, Tokens};
use vis_tui_width::{truncate_columns, width};

use super::{
    header::button,
    hit::Action,
    paint::{Chrome, bold, fill, ink, row, text},
};

pub const HEIGHT: u16 = 2;

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub struct Footer {
    pub provider: Option<String>,
    pub model: Option<String>,
    pub cycle: Option<[usize; 2]>,
    pub reasoning: Option<String>,
    pub verbosity: Option<String>,
    pub thinking_summary: Option<bool>,
    pub speed: Option<String>,
    pub git: Option<Git>,
    /// The version-control state is not read yet.
    pub git_pending: bool,
    pub goal: Option<Goal>,
    pub limits: Option<Value>,
    pub zone_offset: i32,
    pub background_tasks: usize,
    pub apps_marker: Option<String>,
    pub usage: Usage,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub struct Goal {
    pub status: String,
    pub time_used_ms: u64,
    pub updated_at: u64,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub struct Git {
    pub is_workspace: bool,
    pub repo: Option<String>,
    pub branch: Option<String>,
    pub is_upstream: Option<bool>,
    pub modified: u64,
    pub created: u64,
    pub deleted: u64,
    pub ahead: u64,
    pub behind: u64,
}

#[derive(Clone, Copy, Debug, Default, Deserialize)]
#[serde(default)]
pub struct Usage {
    pub input: i64,
    pub output: i64,
    pub cached: i64,
    pub cost: f64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Lane {
    Left,
    Center,
    Right,
}
const LANES: [Lane; 3] = [Lane::Left, Lane::Center, Lane::Right];

#[derive(Clone, Debug)]
struct Span {
    label: String,
    fg: &'static str,
    priority: u8,
    lane: Lane,
    action: Option<Action>,
    bold: bool,
    join_left: bool,
    join_right: bool,
}

impl Span {
    fn new(label: impl Into<String>, lane: Lane, priority: u8) -> Self {
        Self {
            label: label.into(),
            fg: "footer-fg",
            priority,
            lane,
            action: None,
            bold: false,
            join_left: false,
            join_right: false,
        }
    }
    fn ink(mut self, fg: &'static str, bold: bool) -> Self {
        self.fg = fg;
        self.bold = bold;
        self
    }
    fn chip(mut self, action: Action) -> Self {
        self.action = Some(action);
        self
    }
    fn joined(mut self) -> Self {
        self.join_left = true;
        self
    }
}

fn model(s: &Footer, chord: &impl Fn(&str) -> String) -> Option<Span> {
    let model = format::display_model_name(s.model.as_deref()?)?;
    let display = match &s.provider {
        Some(p) => format!("{p}/{model}"),
        None => model,
    };
    let position = s
        .cycle
        .map(|[n, total]| format!("{n}/{total} "))
        .unwrap_or_default();
    Some(
        Span::new(
            format!(
                " {display} ({}) (cycle {position}{}) ",
                chord("pick-model"),
                chord("cycle-model")
            ),
            Lane::Left,
            2,
        )
        .chip(Action::Model),
    )
}

fn model_row(s: &Footer, model_only: bool, keymap: &Keymap) -> Vec<Span> {
    let chord = |verb: &str| keymap.chord(verb).unwrap_or_default();
    let mut spans: Vec<_> = model(s, &chord).into_iter().collect();
    if model_only {
        return spans;
    }
    if s.background_tasks > 0 {
        spans.push(
            Span::new(
                format!(
                    "■ {} background ({})",
                    s.background_tasks,
                    chord("background-tasks")
                ),
                Lane::Right,
                2,
            )
            .ink("footer-fg-strong", true)
            .chip(Action::Background),
        );
    }
    spans.push(if s.git_pending {
        Span::new(" git …", Lane::Right, 2).ink("footer-fg-muted", false)
    } else {
        git_span(s.git.as_ref())
    });
    if let Some(reasoning) = &s.reasoning {
        spans.push(
            Span::new(
                format!(" reasoning: {reasoning} ({}) ", chord("pick-reasoning")),
                Lane::Left,
                3,
            )
            .chip(Action::Reasoning),
        );
    }
    if let Some(verbosity) = &s.verbosity {
        spans.push(
            Span::new(format!("verbosity: {verbosity}"), Lane::Left, 3)
                .ink("footer-fg-muted", false),
        );
        spans.push(
            Span::new(format!("({})", chord("cycle-verbosity")), Lane::Left, 5)
                .ink("footer-fg-muted", false)
                .joined(),
        );
    }
    if let Some(summary) = s.thinking_summary {
        let summary = if summary { "summarized" } else { "omitted" };
        spans.push(
            Span::new(
                format!(
                    " thinking: {summary} ({}) ",
                    chord("toggle-thinking-summary")
                ),
                Lane::Left,
                3,
            )
            .chip(Action::ThinkingSummary),
        );
    }
    if let Some(speed) = s
        .speed
        .as_ref()
        .filter(|s| matches!(s.as_str(), "fast" | "ultrafast"))
        && s.provider.as_deref() == Some("openai-codex")
    {
        spans.push(
            Span::new(format!("speed: {speed}"), Lane::Left, 2).ink("footer-fg-strong", true),
        );
        spans.push(
            Span::new(format!("({})", chord("cycle-codex-speed")), Lane::Left, 5)
                .ink("footer-fg-muted", false)
                .joined(),
        );
    }
    spans
}

fn git_span(git: Option<&Git>) -> Span {
    let Some(git) = git.filter(|g| g.is_workspace) else {
        return Span::new("No git", Lane::Right, 2).ink("footer-error-fg", true);
    };
    let mut bits = String::new();
    for (n, prefix) in [
        (git.modified, '~'),
        (git.created, '+'),
        (git.deleted, '-'),
        (git.ahead, '↑'),
        (git.behind, '↓'),
    ] {
        if n > 0 {
            bits.push_str(&format!(" {prefix}{n}"));
        }
    }
    if git.is_upstream == Some(false) {
        bits.push_str(" —");
    }
    let repo = git.repo.as_deref().unwrap_or("?");
    let branch = git.branch.as_deref().unwrap_or("?");
    Span::new(format!(" git ~/{repo} ({branch}{bits})"), Lane::Right, 2)
        .ink("footer-fg-strong", true)
}

static GOAL_STATUSES: LazyLock<Value> = LazyLock::new(|| {
    let schema: Value = serde_json::from_str(include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../../../contract/schema/gateway.json"
    )))
    .expect("valid gateway schema");
    schema["$defs"]["session_goal"]["properties"]["status"]["oneOf"].clone()
});

fn goal_label(g: &Goal, now: u64) -> Option<String> {
    if matches!(g.status.as_str(), "complete" | "cleared") {
        return None;
    }
    let status = GOAL_STATUSES
        .as_array()?
        .iter()
        .find(|e| e["const"] == g.status)?["title"]
        .as_str()?;
    let elapsed = if g.status == "active" {
        now.saturating_sub(g.updated_at)
    } else {
        0
    };
    let duration = format::format_duration(g.time_used_ms.saturating_add(elapsed) as f64)?;
    Some(format!("Goal: {status} - {duration}"))
}

fn legacy_quota(cell: &Value) -> Option<(String, bool)> {
    let label = cell["label"].as_str()?;
    let suffix = if cell["limit"].is_number() {
        format!("/{}", cell["limit"])
    } else {
        String::new()
    };
    let is_number = cell["remaining"].is_number() || cell["used"].is_number();
    let unlimited = cell["is_unlimited"] == true;
    let value = if unlimited {
        Some("unlimited".into())
    } else if cell["remaining"].is_number() {
        Some(
            if cell["kind"] == "rate" && cell["limit"].as_f64() == Some(100.0) {
                format!("{}% left", cell["remaining"])
            } else {
                format!("{}{suffix} left", cell["remaining"])
            },
        )
    } else if cell["used"].is_number() {
        Some(format!("{}{suffix} used", cell["used"]))
    } else {
        None
    };
    let note = cell["note"]
        .as_str()
        .map(str::trim)
        .filter(|n| (1..=24).contains(&n.encode_utf16().count()));
    let pieces: Vec<_> = value.as_deref().into_iter().chain(note).collect();
    (!pieces.is_empty()).then(|| {
        (
            format!("{label} {}", pieces.join(" · ")),
            !unlimited && is_number,
        )
    })
}

fn reset_label(now: u64, row: &Value, zone: i32) -> Option<String> {
    let reset = row["window"]["resets_at_ms"].as_u64()?;
    let sec = reset.saturating_sub(now) / 1000;
    let relative = match sec {
        86_400.. => format!("{}d{}h", sec / 86_400, sec % 86_400 / 3_600),
        3_600.. => format!("{}h{}m", sec / 3_600, sec % 3_600 / 60),
        60.. => format!("{}m", sec / 60),
        _ => format!("{sec}s"),
    };
    let time = time::OffsetDateTime::from_unix_timestamp_nanos(i128::from(reset) * 1_000_000)
        .ok()?
        .to_offset(time::UtcOffset::from_whole_seconds(zone).ok()?);
    let stamp = if reset >= now && reset - now < 604_800_000 {
        time.format(time::macros::format_description!(
            "[weekday repr:short] [hour repr:12 padding:none]:[minute] [period]"
        ))
    } else {
        time.format(time::macros::format_description!(
            "[month repr:short] [day padding:none] [hour repr:12 padding:none]:[minute] [period]"
        ))
    }
    .ok()?;
    Some(format!("⟳{relative}@{stamp}"))
}

fn grouped_label<'a>(rows: &[(&'a Value, &'a Value)]) -> Option<&'a str> {
    if rows.len() < 2 {
        return None;
    }
    let label = rows[0].1["group_label"].as_str()?;
    rows.iter()
        .all(|(_, cell)| cell["group_label"] == label)
        .then_some(label)
}

fn reported_limits(s: &Footer, now: u64) -> Vec<Span> {
    let cells = s
        .limits
        .as_ref()
        .and_then(|report| report["dynamic"]["limits"].as_array());
    if let Some(cells) = cells {
        if cells.iter().all(|row| row["presentation"].is_null()) {
            let legacy: Vec<_> = cells
                .iter()
                .filter_map(|row| legacy_quota(row).map(|quota| (row, quota)))
                .collect();
            if !legacy.is_empty() {
                let mut start = Span::new("Limits:", Lane::Left, 1);
                start.join_right = true;
                let mut spans = vec![start];
                let has_quota = legacy.iter().any(|(_, (_, number))| *number);
                let mut reset_written = false;
                for (i, (row, (mut label, number))) in legacy.into_iter().enumerate() {
                    if !reset_written && let Some(reset) = reset_label(now, row, s.zone_offset) {
                        label.push(' ');
                        label.push_str(&reset);
                        reset_written = true;
                    }
                    spans.push(Span::new(
                        label,
                        Lane::Left,
                        if number || (!has_quota && i == 0) {
                            1
                        } else {
                            2
                        },
                    ));
                }
                return spans;
            }
        }
        let mut presented: Vec<_> = cells
            .iter()
            .filter_map(|row| {
                let footer = row["presentation"].get("footer")?;
                Some((row, footer))
            })
            .collect();
        presented.sort_by_key(|(_, cell)| cell["rank"].as_i64());
        presented.truncate(3);
        if grouped_label(&presented).is_none() {
            presented.truncate(2);
        }
        let group = grouped_label(&presented);
        let mut reset_written = false;
        let labels: Vec<_> = presented
            .into_iter()
            .map(|(row, cell)| {
                let field = if group.is_some() {
                    "grouped_text"
                } else {
                    "text"
                };
                let mut label = cell[field].as_str().unwrap_or_default().to_owned();
                if !reset_written && let Some(reset) = reset_label(now, row, s.zone_offset) {
                    label.push(' ');
                    label.push_str(&reset);
                    reset_written = true;
                }
                label
            })
            .collect();
        if !labels.is_empty() {
            let label = labels.join(" / ");
            return vec![Span::new(
                match group {
                    Some(g) => format!("Limits: {g} {label} "),
                    None => format!("Limits: {label} "),
                },
                Lane::Left,
                1,
            )];
        }
    }
    let label = match s.limits.as_ref() {
        None if s.provider.is_some() => "Limits: loading… ".into(),
        Some(report) if report["status"] == "error" => format!(
            "Limits: error ({}) ",
            report["error"]["message"].as_str().unwrap_or("unavailable")
        ),
        Some(report) if report["status"] == "unauthenticated" => "Limits: sign in required ".into(),
        _ => "Limits ".into(),
    };
    vec![Span::new(label, Lane::Left, 1)]
}

fn limits_row(s: &Footer, now: u64) -> Vec<Span> {
    let mut spans = reported_limits(s, now);
    if let Some(apps) = &s.apps_marker {
        spans.push(Span::new(apps, Lane::Right, 2).ink("footer-fg-muted", false));
    }
    if let Some(label) = s.goal.as_ref().and_then(|g| goal_label(g, now)) {
        spans.push(Span::new(label, Lane::Left, 1).joined());
    }
    let Usage {
        input,
        output,
        cached,
        cost,
    } = s.usage;
    if let Some(tokens) = format::meta_tokens(Tokens {
        input,
        output,
        cached,
    }) {
        let label = if let Some((counts, cached)) = tokens.split_once(" (cached ") {
            format!("{counts} ⟳ {}", cached.trim_end_matches(')'))
        } else {
            tokens
        };
        spans.push(Span::new(label, Lane::Right, 2).ink("footer-fg-muted", false));
    }
    if let Some(cost) = format::meta_cost(cost) {
        spans.push(Span::new(cost, Lane::Right, 3).ink("footer-fg-muted", false));
    }
    spans
}

fn separator<'a>(previous: &Span, next: &Span, sep: &'a str) -> &'a str {
    if next.join_left || previous.join_right {
        " "
    } else {
        sep
    }
}

fn span_width<'a>(items: impl Iterator<Item = &'a Span>, sep: &str) -> usize {
    let mut prev = None;
    let mut total = 0;
    for span in items {
        total += width(&span.label) + prev.map_or(0, |p| width(separator(p, span, sep)));
        prev = Some(span);
    }
    total
}

fn total_width(items: &[Span], sep: &str) -> usize {
    let lanes = LANES.map(|lane| span_width(items.iter().filter(|span| span.lane == lane), sep));
    let gap_count = lanes.iter().filter(|w| **w > 0).count().saturating_sub(1);
    2 + gap_count * 2 + lanes.iter().sum::<usize>()
}

fn fit(spans: &mut Vec<Span>, cols: usize) -> &'static str {
    let normal = "  /  ";
    let narrow = " / ";
    if total_width(spans, normal) <= cols {
        return normal;
    }
    while !spans.is_empty() {
        let occupied = total_width(spans, narrow);
        if occupied <= cols {
            break;
        }
        let minimum = spans.iter().map(|s| s.priority).min().expect("not empty");
        let maximum = spans.iter().map(|s| s.priority).max().expect("not empty");
        let first = spans
            .iter()
            .position(|s| s.priority == maximum)
            .expect("priority present");
        if minimum == maximum {
            let item = spans
                .iter_mut()
                .max_by_key(|s| width(&s.label))
                .expect("not empty");
            let current = width(&item.label);
            let budget = current.saturating_sub(1 + occupied - cols).max(1);
            let clipped = format!("{}…", truncate_columns(&item.label, budget).trim_end());
            if width(&clipped) < current {
                item.label = clipped;
                continue;
            }
        }
        spans.remove(first);
    }
    narrow
}

fn draw_lane(
    buf: &mut Buffer,
    area: Rect,
    mut x: usize,
    items: &[&Span],
    sep: &str,
    ctx: &mut Chrome<'_>,
) {
    let mut previous = None;
    for span in items {
        if let Some(p) = previous {
            let sep = separator(p, span, sep);
            text(buf, area, x, sep, ink(ctx.palette, "footer-fg-muted"));
            x += width(sep);
        }
        if let Some(action) = &span.action
            && !matches!(action, Action::Background)
        {
            button(buf, area, x, &span.label, action.clone(), ctx);
        } else {
            let style = ink(ctx.palette, span.fg);
            text(
                buf,
                area,
                x,
                &span.label,
                if span.bold { bold(style) } else { style },
            );
            if let Some(action) = &span.action {
                let bounds = Rect::new(
                    area.x.saturating_add(x as u16),
                    area.y,
                    width(&span.label) as u16,
                    area.height,
                );
                ctx.hits.register(bounds.intersection(area), action.clone());
            }
        }
        x += width(&span.label);
        previous = Some(*span);
    }
}

fn draw_row(
    buf: &mut Buffer,
    area: Rect,
    mut spans: Vec<Span>,
    left_aligned: bool,
    ctx: &mut Chrome<'_>,
) {
    if area.height == 0 {
        return;
    }
    let cols = usize::from(area.width);
    let sep = fit(&mut spans, cols);
    let [l, c, r] = LANES.map(|lane| spans.iter().filter(|s| s.lane == lane).collect::<Vec<_>>());
    let [lw, cw, rw] = [&l, &c, &r].map(|v| span_width(v.iter().copied(), sep));
    let left_end = 2 + lw;
    let right = (left_end + 2).max(cols.saturating_sub(2 + rw));
    let center = if left_aligned {
        2
    } else {
        (left_end + usize::from(lw > 0) * 2).max(((left_end + right) / 2).saturating_sub(cw / 2))
    };
    for (x, lane) in [(2, l), (center, c), (right, r)] {
        draw_lane(buf, area, x, &lane, sep, ctx);
    }
}

pub fn render(
    buf: &mut Buffer,
    area: Rect,
    values: &Footer,
    now: u64,
    model_only: bool,
    ctx: &mut Chrome<'_>,
) {
    fill(buf, area, " ", ink(ctx.palette, "footer-fg"));
    draw_row(
        buf,
        row(area, 0),
        model_row(values, model_only, ctx.keymap),
        false,
        ctx,
    );
    if !model_only {
        draw_row(buf, row(area, 1), limits_row(values, now), false, ctx);
    }
}

pub fn render_echo(buf: &mut Buffer, area: Rect, label: Option<&str>, ctx: &mut Chrome<'_>) {
    fill(buf, area, " ", ink(ctx.palette, "footer-fg"));
    if let Some(label) = label.map(str::trim).filter(|s| !s.is_empty()) {
        draw_row(
            buf,
            area,
            vec![Span::new(label, Lane::Center, 1).ink("footer-fg-muted", false)],
            true,
            ctx,
        );
    }
}
