use std::sync::LazyLock;

use ratatui::{buffer::Buffer, layout::Rect};
use serde::Deserialize;
use serde_json::Value;
use vis_tui_text::format::{self, Tokens};
use vis_tui_width::{ellipsize, truncate_columns, width};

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
    pub configure_provider: Option<String>,
    pub model: Option<String>,
    /// The label of the account the session runs on, for a provider with several.
    pub account: Option<String>,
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
    pub is_repo: bool,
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

/// Drop order when a row is too narrow. `fit` takes away the span with the
/// highest rank first. When all spans have the same rank, `fit` cuts the
/// longest label with "…".
///
/// Model row, first to go:
/// 1. `Extra`: verbosity, thinking summary.
/// 2. `State`: the git state.
/// 3. `Setting`: reasoning, Codex speed, background tasks.
/// 4. `Name`: the provider/model chip. It is cut, not dropped.
///
/// Limits row, first to go: the cost (`State`), then the token counts,
/// and the second limit (`Setting`). The first limit and
/// the goal (`Name`) stay.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Rank {
    Name,
    Setting,
    State,
    Extra,
}

#[derive(Clone, Debug)]
struct Span {
    label: String,
    fg: &'static str,
    rank: Rank,
    lane: Lane,
    action: Option<Action>,
    bold: bool,
    join_left: bool,
    join_right: bool,
}

impl Span {
    fn new(label: impl Into<String>, lane: Lane, rank: Rank) -> Self {
        Self {
            label: label.into(),
            fg: "footer-fg",
            rank,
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
    /// A chip has one blank cell of padding on each side of its text.
    fn is_chip(&self) -> bool {
        self.action
            .as_ref()
            .is_some_and(|action| !matches!(action, Action::Background))
    }
}

fn model(s: &Footer) -> Option<Span> {
    let model = s.model.as_deref()?.trim();
    if model.is_empty() {
        return None;
    }
    let label = match s
        .provider
        .as_deref()
        .map(str::trim)
        .filter(|p| !p.is_empty())
    {
        Some(provider) => {
            let pin = vis_tui_wire::settings::Pin {
                provider: provider.into(),
                label: s.account.clone().filter(|a| !a.trim().is_empty()),
                model: model.into(),
            };
            format!(" {pin} ")
        }
        None => format!(" {model} "),
    };
    Some(Span::new(label, Lane::Left, Rank::Name).chip(Action::Model))
}

fn model_row(s: &Footer, model_only: bool) -> Vec<Span> {
    let mut spans: Vec<_> = model(s).into_iter().collect();
    if model_only {
        return spans;
    }
    if let Some(reasoning) = &s.reasoning {
        spans.push(
            Span::new(
                format!(" reasoning: {reasoning} "),
                Lane::Left,
                Rank::Setting,
            )
            .chip(Action::Reasoning),
        );
    }
    if let Some(speed) = s
        .speed
        .as_ref()
        .filter(|s| matches!(s.as_str(), "fast" | "ultrafast"))
        && s.provider.as_deref() == Some("openai-codex")
    {
        spans.push(
            Span::new(format!("speed: {speed}"), Lane::Left, Rank::Setting)
                .ink("footer-fg-strong", true),
        );
    }
    if let Some(verbosity) = &s.verbosity {
        spans.push(
            Span::new(format!("verbosity: {verbosity}"), Lane::Left, Rank::Extra)
                .ink("footer-fg-muted", false),
        );
    }
    if let Some(summary) = s.thinking_summary {
        let summary = if summary { "summarized" } else { "omitted" };
        spans.push(
            Span::new(format!(" thinking: {summary} "), Lane::Left, Rank::Extra)
                .chip(Action::ThinkingSummary),
        );
    }
    if s.background_tasks > 0 {
        spans.push(
            Span::new(
                format!("■ {} background", s.background_tasks),
                Lane::Right,
                Rank::Setting,
            )
            .ink("footer-fg-strong", true)
            .chip(Action::Background),
        );
    }
    spans.push(if s.git_pending {
        Span::new("git …", Lane::Right, Rank::State).ink("footer-fg-muted", false)
    } else {
        git_span(s.git.as_ref())
    });
    spans
}

fn git_span(git: Option<&Git>) -> Span {
    let Some(git) = git.filter(|g| g.is_repo) else {
        return Span::new("No git", Lane::Right, Rank::State).ink("footer-error-fg", true);
    };
    let repo = git.repo.as_deref().unwrap_or("?");
    let branch = git.branch.as_deref().unwrap_or("?");
    let mut label = format!("{repo} ({branch}");
    for (n, prefix) in [
        (git.modified, '~'),
        (git.created, '+'),
        (git.deleted, '-'),
        (git.ahead, '↑'),
        (git.behind, '↓'),
    ] {
        if n > 0 {
            label.push_str(&format!(" {prefix}{n}"));
        }
    }
    if git.is_upstream == Some(false) {
        label.push_str(" —");
    }
    label.push(')');
    Span::new(label, Lane::Right, Rank::State).ink("footer-fg-strong", true)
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
    if let Some(key) = &s.configure_provider {
        let hint = if key.is_empty() {
            "Open Settings > Providers".into()
        } else {
            format!("Press {key}")
        };
        return vec![Span::new(
            format!("No provider configured. {hint} to add one."),
            Lane::Left,
            Rank::Name,
        )];
    }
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
                let mut start = Span::new("Limits:", Lane::Left, Rank::Name);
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
                            Rank::Name
                        } else {
                            Rank::Setting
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
                Rank::Name,
            )];
        }
    }
    let label = match s.limits.as_ref() {
        None => "Loading limits… ".into(),
        Some(report) if report["status"] == "error" => format!(
            "Limits: error ({}) ",
            report["error"]["message"].as_str().unwrap_or("unavailable")
        ),
        Some(report) if report["status"] == "unauthenticated" => "Limits: sign in required ".into(),
        _ => "Limits unavailable ".into(),
    };
    vec![Span::new(label, Lane::Left, Rank::Name)]
}

fn limits_row(s: &Footer, now: u64) -> Vec<Span> {
    let mut spans = reported_limits(s, now);
    if s.limits.as_ref().is_some_and(|r| r["last_reading"] == true)
        && let Some(first) = spans.first_mut()
    {
        first.label = first.label.replacen("Limits:", "Last limits:", 1);
    }
    if let Some(label) = s.goal.as_ref().and_then(|g| goal_label(g, now)) {
        spans.push(Span::new(label, Lane::Left, Rank::Name).joined());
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
        spans.push(Span::new(label, Lane::Right, Rank::Setting).ink("footer-fg-muted", false));
    }
    if let Some(cost) = format::meta_cost(cost) {
        spans.push(Span::new(cost, Lane::Right, Rank::State).ink("footer-fg-muted", false));
    }
    spans
}

/// A chip pads its own side of the separator, so the separator gives up one
/// blank cell on that side.
fn separator<'a>(previous: &Span, next: &Span, sep: &'a str) -> &'a str {
    if next.join_left || previous.join_right || (previous.is_chip() && next.is_chip()) {
        return " ";
    }
    let sep = if previous.is_chip() {
        sep.strip_prefix(' ').unwrap_or(sep)
    } else {
        sep
    };
    if next.is_chip() {
        sep.strip_suffix(' ').unwrap_or(sep)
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

/// The first and last cells of the row stay blank. A chip starts in the
/// second cell, so its text lines up with the transcript in the third cell.
/// Plain text also starts in the third cell. The right lane ends in the
/// second to last cell, the column of the transcript scrollbar.
fn left_start(items: &[&Span], left_aligned: bool) -> usize {
    if !left_aligned && items.first().is_some_and(|span| span.is_chip()) {
        1
    } else {
        2
    }
}

fn total_width(items: &[Span], sep: &str) -> usize {
    let lanes = LANES.map(|lane| span_width(items.iter().filter(|span| span.lane == lane), sep));
    let gap_count = lanes.iter().filter(|w| **w > 0).count().saturating_sub(1);
    let first: Vec<_> = items
        .iter()
        .filter(|s| s.lane == Lane::Left)
        .take(1)
        .collect();
    left_start(&first, false) + 1 + gap_count * 2 + lanes.iter().sum::<usize>()
}

fn fit(spans: &mut Vec<Span>, cols: usize) -> &'static str {
    let normal = "  /  ";
    let narrow = " / ";
    if total_width(spans, normal) <= cols {
        return normal;
    }
    while let Some(highest) = spans.iter().map(|s| s.rank).max() {
        let occupied = total_width(spans, narrow);
        if occupied <= cols {
            break;
        }
        let lowest = spans.iter().map(|s| s.rank).min().unwrap_or(highest);
        if lowest == highest
            && let Some(item) = spans.iter_mut().max_by_key(|s| width(&s.label))
        {
            let current = width(&item.label);
            let budget = current.saturating_sub(1 + occupied - cols).max(1);
            let room = current.saturating_sub(occupied - cols).saturating_sub(2);
            let route = (item.action == Some(Action::Model) && room >= 5)
                .then(|| item.label.trim().split_once('/'))
                .flatten();
            let clipped = if let Some((provider, model)) = route {
                let left = width(provider).min(room - 1 - width(model).min(room / 2));
                let right = room - 1 - left;
                format!(
                    " {}/{} ",
                    ellipsize(provider, left),
                    ellipsize(model, right)
                )
            } else if item.is_chip() {
                format!("{}… ", truncate_columns(&item.label, budget).trim_end())
            } else {
                format!("{}…", truncate_columns(&item.label, budget).trim_end())
            };
            if width(&clipped) < current {
                item.label = clipped;
                continue;
            }
        }
        let Some(first) = spans.iter().position(|s| s.rank == highest) else {
            break;
        };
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
    let start = left_start(&l, left_aligned);
    let left_end = start + lw;
    let right = (left_end + 2).max(cols.saturating_sub(1 + rw));
    let center = if left_aligned {
        start
    } else {
        (left_end + usize::from(lw > 0) * 2).max(((left_end + right) / 2).saturating_sub(cw / 2))
    };
    for (x, lane) in [(start, l), (center, c), (right, r)] {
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
    draw_row(buf, row(area, 0), model_row(values, model_only), false, ctx);
    if !model_only {
        if area.height >= 2
            && values
                .limits
                .as_ref()
                .and_then(|report| report["dynamic"]["limits"].as_array())
                .is_some_and(|cells| !cells.is_empty())
        {
            crate::diagnostic::limits_painted();
        }
        draw_row(buf, row(area, 1), limits_row(values, now), false, ctx);
    }
}

pub fn render_echo(buf: &mut Buffer, area: Rect, label: Option<&str>, ctx: &mut Chrome<'_>) {
    fill(buf, area, " ", ink(ctx.palette, "footer-fg"));
    if let Some(label) = label.map(str::trim).filter(|s| !s.is_empty()) {
        draw_row(
            buf,
            area,
            vec![Span::new(label, Lane::Center, Rank::Name).ink("footer-fg-muted", false)],
            true,
            ctx,
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::shell::hit::HitMap;
    use serde_json::json;
    use vis_tui_theme::Theme;

    /// The footer of the assessment screen: a long model, a provider and git.
    fn assessed() -> Footer {
        Footer {
            provider: Some("anthropic-coding-plan".into()),
            model: Some("claude-opus-5-5".into()),
            reasoning: Some("balanced".into()),
            git: Some(Git {
                is_repo: true,
                repo: Some("vis".into()),
                branch: Some("main".into()),
                modified: 3,
                behind: 1,
                ..Git::default()
            }),
            limits: Some(json!({"dynamic": {"limits": [
                {"label": "Claude 7d", "kind": "rate", "used": 20, "limit": 100}
            ]}})),
            ..Footer::default()
        }
    }

    fn paint(footer: &Footer, cols: u16, theme: &Theme) -> [String; 2] {
        let area = Rect::new(0, 0, cols, HEIGHT);
        let mut buf = Buffer::empty(area);
        let mut hits = HitMap::default();
        render(
            &mut buf,
            area,
            footer,
            0,
            false,
            &mut Chrome {
                palette: theme,
                keymap: &crate::composer::keymap::BUILTIN,
                pointer: None,
                hits: &mut hits,
            },
        );
        [0, 1].map(|y| {
            (0..cols)
                .map(|x| buf[(x, y)].symbol().to_owned())
                .collect::<String>()
        })
    }

    #[test]
    fn missing_provider_overrides_the_last_reading_and_shows_the_configured_shortcut() {
        let mut footer = Footer::default();
        assert_eq!(
            reported_limits(&footer, 0)[0].label.trim(),
            "Loading limits…"
        );
        footer.limits = Some(
            json!({"dynamic":{"limits":[{"kind":"rate","label":"old","used":20,"limit":100}]}}),
        );
        footer.configure_provider = Some("C-x m p".into());
        assert_eq!(
            reported_limits(&footer, 0)[0].label,
            "No provider configured. Press C-x m p to add one."
        );
    }

    #[test]
    fn footer_text_sits_between_the_transcript_margin_and_the_scrollbar() {
        for (cols, expected) in [
            (
                120,
                [
                    "  anthropic-coding-plan/claude-opus-5-5   reasoning: balanced                                          vis (main ~3 ↓1)",
                    "  Limits: Claude 7d 20/100 used",
                ],
            ),
            (
                80,
                [
                    "  anthropic-coding-plan/claude-opus-5-5   reasoning: balanced",
                    "  Limits: Claude 7d 20/100 used",
                ],
            ),
            (
                44,
                [
                    "  anthropic-coding-plan/claude-opus-5-5",
                    "  Limits: Claude 7d 20/100 used",
                ],
            ),
        ] {
            for id in ["vis-dark", "vis-light"] {
                let rows = paint(&assessed(), cols, Theme::by_id(id).unwrap());
                assert_eq!(
                    rows.each_ref().map(|row| row.trim_end()),
                    expected,
                    "{id} at {cols}"
                );
                for row in &rows {
                    let mut cells = row.chars();
                    assert_eq!(cells.by_ref().take_while(|c| *c == ' ').count(), 2);
                    assert!(vis_tui_text::width(row.trim_end()) <= usize::from(cols - 1));
                    if row.contains("vis (main") {
                        assert_eq!(
                            vis_tui_text::width(row.trim_end()) - 1,
                            usize::from(cols - 2)
                        );
                    }
                }
            }
        }
    }

    #[test]
    fn git_formats_the_branch_and_changes_inside_parentheses() {
        let mut git = Git {
            is_repo: true,
            repo: Some("vis".into()),
            branch: Some("main".into()),
            ..Git::default()
        };
        assert_eq!(git_span(Some(&git)).label, "vis (main)");
        git.modified = 3;
        git.behind = 1;
        assert_eq!(git_span(Some(&git)).label, "vis (main ~3 ↓1)");
    }

    #[test]
    fn the_model_chip_keeps_both_parts_at_narrow_widths() {
        let footer = Footer {
            provider: Some("fixture-provider".into()),
            model: Some("family/model".into()),
            ..assessed()
        };
        let theme = Theme::by_id("vis-dark").unwrap();
        let [wide, _] = paint(&footer, 80, theme);
        assert!(wide.contains("fixture-provider/family/model"), "{wide}");
        let [narrow, _] = paint(&footer, 20, theme);
        let (provider, model) = narrow.trim().split_once('/').unwrap();
        assert!(
            provider.starts_with("fixt") && model.starts_with("fam"),
            "{narrow}"
        );
    }

    #[test]
    fn the_model_chip_names_the_account_the_session_runs_on() {
        let footer = Footer {
            provider: Some("openai-codex".into()),
            model: Some("gpt-5".into()),
            account: Some("work".into()),
            ..assessed()
        };
        let theme = Theme::by_id("vis-dark").unwrap();
        let [wide, _] = paint(&footer, 80, theme);
        assert!(wide.contains("openai-codex@work/gpt-5"), "{wide}");
    }

    #[test]
    fn narrow_footers_keep_the_route_before_git_and_reasoning() {
        let footer = Footer {
            verbosity: Some("low".into()),
            ..assessed()
        };
        let theme = Theme::by_id("vis-dark").unwrap();
        for (cols, visible) in [
            (120, [true, true, true]),
            (100, [true, true, true]),
            (86, [false, true, true]),
            (80, [false, false, true]),
            (60, [false, false, false]),
            (44, [false, false, false]),
        ] {
            let [model, _] = paint(&footer, cols, theme);
            assert!(
                model.contains("anthropic-coding-plan/claude-opus-5-5"),
                "{cols}: {model}"
            );
            for (chip, show) in ["verbosity: low", "vis (main", "reasoning: balanced"]
                .into_iter()
                .zip(visible)
            {
                assert_eq!(model.contains(chip), show, "{cols}: {model}");
            }
        }
    }

    #[test]
    fn narrow_limit_rows_keep_tokens_and_never_show_the_model_menu_hint() {
        let footer = Footer {
            usage: Usage {
                input: 12_000,
                output: 3_000,
                cached: 0,
                cost: 0.42,
            },
            ..assessed()
        };
        let theme = Theme::by_id("vis-dark").unwrap();
        for cols in [120, 80, 50] {
            let [_, limits] = paint(&footer, cols, theme);
            assert!(limits.contains("Limits: Claude 7d 20/100 used"));
            assert!(limits.contains("12k→3k"));
            assert_eq!(limits.contains("~$0.4200"), cols >= 80);
            assert!(!limits.contains("model menu"));
        }
    }
}
