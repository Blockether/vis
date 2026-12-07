//! Shared Activity and Live View component rows.

use ratatui::{buffer::Buffer, layout::Rect, style::Color};
use serde_json::Value;
use std::collections::BTreeSet;
use vis_tui_text::{Style, ansi, ellipsize, expand_tabs, fold_columns, markdown, pad_left, width};
use vis_tui_theme::{Palette, contrast_ratio, mix_color};

use super::{
    model::{list, text},
    paint::Painter,
};

const BASE: Style = Style::new("dialog-fg", "code-block-bg");
const HINT: Ink = Ink::Role("dialog-hint");
const INK: Ink = Ink::Role("dialog-fg");
const ACCENT: Ink = Ink::Role("header-active-tab-accent");

fn color(palette: &dyn Palette, role: &str) -> Color {
    palette.color(role).unwrap_or(Color::Reset)
}

fn legible(palette: &dyn Palette, ink: Color, bg: Color) -> Color {
    let theme_ink = color(palette, "text-fg");
    let black = Color::Rgb(0, 0, 0);
    let white = Color::Rgb(255, 255, 255);
    let target = if contrast_ratio(theme_ink, bg) >= 4.5 {
        theme_ink
    } else if contrast_ratio(black, bg) > contrast_ratio(white, bg) {
        black
    } else {
        white
    };
    (0..20)
        .map(|step| mix_color(ink, target, 0.05 * f64::from(step)))
        .find(|ink| contrast_ratio(*ink, bg) >= 4.5)
        .unwrap_or(target)
}

#[derive(Clone, Copy, Debug)]
struct Tint(&'static str, f64);
impl Tint {
    fn color(self, palette: &dyn Palette, paper: Color) -> Color {
        mix_color(paper, color(palette, self.0), self.1)
    }
}

#[derive(Clone, Copy, Debug)]
enum Ink {
    Role(&'static str),
    Legible(&'static str),
    Mix(Tint),
}
impl Ink {
    fn color(self, palette: &dyn Palette, paper: Color, bg: Color) -> Color {
        match self {
            Self::Role(role) => color(palette, role),
            Self::Legible(role) => legible(palette, color(palette, role), bg),
            Self::Mix(tint) => tint.color(palette, paper),
        }
    }
}

fn tone_role(tone: &str) -> &'static str {
    match tone {
        "ok" => "status-ok",
        "warn" => "footer-warning-fg",
        "error" => "footer-error-fg",
        "running" => "header-active-tab-accent",
        "idle" => "dialog-hint",
        _ => "dialog-fg",
    }
}

fn tint(tone: &str) -> Option<Tint> {
    matches!(tone, "ok" | "error" | "warn").then(|| Tint(tone_role(tone), 0.18))
}

#[derive(Clone, Debug)]
struct Segment {
    text: String,
    ink: Ink,
    tint: Option<Tint>,
    style: Style,
}
impl Segment {
    fn new(text: impl Into<String>, ink: Ink) -> Self {
        Self {
            text: text.into(),
            ink,
            tint: None,
            style: BASE,
        }
    }
    fn styled(mut self, bold: bool, italic: bool) -> Self {
        self.style.bold = bold;
        self.style.italic = italic;
        self
    }
    fn shaded(mut self, tint: Option<Tint>) -> Self {
        self.tint = tint;
        self
    }
}

#[derive(Clone, Debug)]
struct Source {
    text: String,
    col: usize,
    tint: Option<Tint>,
    band_from: usize,
}

/// One styled line. The paper extends to the end of the component rail.
#[derive(Clone, Debug)]
pub struct ComponentRow {
    cols: usize,
    segments: Vec<Segment>,
    source: Option<Source>,
    pub item_id: Option<String>,
}
impl ComponentRow {
    fn line(cols: usize, segments: Vec<Segment>) -> Self {
        Self {
            cols,
            segments,
            source: None,
            item_id: None,
        }
    }
    fn source(
        cols: usize,
        segments: Vec<Segment>,
        text: String,
        col: usize,
        tint: Option<Tint>,
        band_from: usize,
    ) -> Self {
        Self {
            source: Some(Source {
                text,
                col,
                tint,
                band_from,
            }),
            ..Self::line(cols, segments)
        }
    }
    pub fn text(&self) -> String {
        let mut text: String = self.segments.iter().map(|s| s.text.as_str()).collect();
        if let Some(source) = &self.source {
            text.push_str(&" ".repeat(source.col.saturating_sub(width(&text))));
            text.push_str(&ansi::strip_sgr(&source.text));
        }
        text
    }
    pub fn render(&self, area: Rect, buffer: &mut Buffer, palette: &dyn Palette) {
        if area.is_empty() {
            return;
        }
        self.paint(
            &mut Painter::new(area, buffer, palette),
            usize::from(area.x),
            usize::from(area.y),
            palette,
        );
    }
    pub(super) fn paint(
        &self,
        painter: &mut Painter<'_>,
        x: usize,
        y: usize,
        palette: &dyn Palette,
    ) {
        let paper = color(palette, BASE.bg);
        let base = color(palette, BASE.fg);
        painter.put_colors(x, y, &" ".repeat(self.cols), base, paper, BASE);
        if let Some(source) = &self.source
            && let Some(tint) = source.tint
        {
            painter.put_colors(
                x + source.band_from,
                y,
                &" ".repeat(self.cols.saturating_sub(source.band_from)),
                base,
                tint.color(palette, paper),
                BASE,
            );
        }
        let mut at = 0;
        for seg in &self.segments {
            let shown =
                ellipsize(&expand_tabs(&seg.text), self.cols.saturating_sub(at)).into_owned();
            let bg = seg.tint.map_or(paper, |t| t.color(palette, paper));
            painter.put_colors(
                x + at,
                y,
                &shown,
                seg.ink.color(palette, paper, bg),
                bg,
                seg.style,
            );
            at += width(&shown);
        }
        if let Some(source) = &self.source
            && source.col < self.cols
        {
            let body = ansi::truncate(&source.text, self.cols - source.col);
            let bg = source.tint.map_or(paper, |t| t.color(palette, paper));
            let mut at = source.col;
            for run in ansi::styled_runs(&body, BASE, BASE) {
                painter.put_colors(
                    x + at,
                    y,
                    &run.text,
                    color(palette, run.style.fg),
                    bg,
                    run.style,
                );
                at += width(&run.text);
            }
        }
    }
}

/// True for the component variants shared with Live View.
pub fn shared(block: &Value) -> bool {
    match text(block, "type") {
        "tally" | "compare" | "steps" | "badge" => true,
        "code" => !block["start_line"].is_null() || !list(block, "marks").is_empty(),
        _ => false,
    }
}

/// Lay out the block, or return None for a block rendered by the caller.
pub fn layout(block: &Value, cols: usize, fresh: &BTreeSet<String>) -> Option<Vec<ComponentRow>> {
    let cols = cols.max(1);
    Some(match text(block, "type") {
        "tally" => tally(block, cols),
        "compare" => compare(block, cols),
        "code" if shared(block) => numbered(block, cols),
        "steps" => steps(block, cols, fresh),
        "badge" => badges(block, cols, fresh),
        _ => return None,
    })
}

/// One section rule, shaded like the border on the shared web card.
pub fn rule(cols: usize) -> ComponentRow {
    let cols = cols.max(1);
    ComponentRow::line(
        cols,
        vec![Segment::new(
            "─".repeat(cols),
            Ink::Mix(Tint("dialog-fg", 0.18)),
        )],
    )
}

fn flat(text: &str) -> String {
    text.split('\n')
        .map(str::trim)
        .filter(|part| !part.is_empty())
        .collect::<Vec<_>>()
        .join(" ")
}

fn md(text: &str, ink: Ink, bold: bool) -> Vec<Segment> {
    let text = flat(text);
    if !text.contains(['*', '_', '`', '[']) {
        return vec![Segment::new(text, ink).styled(bold, false)];
    }
    markdown::layout(&text, 4096, markdown::Options::default())
        .into_iter()
        .flat_map(|line| line.runs)
        .map(|run| {
            Segment::new(
                run.text,
                if run.style.code || run.style.link {
                    ACCENT
                } else {
                    ink
                },
            )
            .styled(bold || run.style.bold, run.style.italic)
        })
        .collect()
}

fn segment_width(segments: &[Segment]) -> usize {
    segments.iter().map(|s| width(&s.text)).sum()
}

fn cut(segments: Vec<Segment>, cols: usize) -> Vec<Segment> {
    let mut left = cols;
    segments
        .into_iter()
        .map_while(|mut s| {
            if left == 0 {
                return None;
            }
            s.text = ellipsize(&s.text, left).into_owned();
            left -= width(&s.text);
            Some(s)
        })
        .filter(|s| !s.text.is_empty())
        .collect()
}

fn pack(
    groups: impl IntoIterator<Item = Vec<Segment>>,
    cols: usize,
    gap: usize,
) -> Vec<ComponentRow> {
    let mut rows: Vec<ComponentRow> = Vec::new();
    for group in groups {
        let group = cut(group, cols);
        if let Some(last) = rows.last_mut()
            && segment_width(&last.segments) + gap + segment_width(&group) <= cols
        {
            last.segments.push(Segment::new(" ".repeat(gap), INK));
            last.segments.extend(group);
        } else {
            rows.push(ComponentRow::line(cols, group));
        }
    }
    rows
}

fn bar_widths(counts: &[u128], cols: usize) -> Vec<usize> {
    let sum = counts.iter().sum::<u128>() as i128;
    let quotas: Vec<_> = counts.iter().map(|n| (n * cols as u128) as i128).collect();
    let mut widths: Vec<_> = quotas.iter().map(|n| (n / sum).max(1) as usize).collect();
    let mut used = widths.iter().sum::<usize>();
    while cols != used {
        let add = cols > used;
        let index = widths
            .iter()
            .enumerate()
            .filter(|(_, n)| add || **n > 1)
            .max_by_key(|(i, n)| {
                let distance = quotas[*i] - **n as i128 * sum;
                (
                    if add { distance } else { -distance },
                    std::cmp::Reverse(*i),
                )
            })
            .expect("at least one share")
            .0;
        if add {
            widths[index] += 1;
            used += 1;
        } else {
            widths[index] -= 1;
            used -= 1;
        }
    }
    widths
}

fn tally(block: &Value, cols: usize) -> Vec<ComponentRow> {
    let segments = list(block, "segments");
    let count = |s: &Value| s["count"].as_u64().unwrap_or_default();
    let active: Vec<_> = segments.iter().filter(|s| count(s) > 0).collect();
    let seen = active.iter().map(|s| u128::from(count(s))).sum::<u128>();
    let total = block["total"].as_u64().map(u128::from);
    let left = total.unwrap_or(seen).saturating_sub(seen);
    let shares: Vec<_> = active
        .iter()
        .map(|s| {
            (
                u128::from(count(s)),
                Ink::Legible(tone_role(text(s, "tone"))),
            )
        })
        .chain(
            (left > 0 || active.is_empty()).then_some((left.max(1), Ink::Role("code-border-fg"))),
        )
        .take(cols)
        .collect();
    let widths = bar_widths(&shares.iter().map(|(n, _)| *n).collect::<Vec<_>>(), cols);
    let bar = ComponentRow::line(
        cols,
        shares
            .into_iter()
            .zip(widths)
            .map(|((_, ink), n)| Segment::new("━".repeat(n), ink))
            .collect(),
    );
    let counts = if active.is_empty() {
        segments.first().into_iter().collect()
    } else {
        active
    };
    let groups = total
        .map(|total| {
            vec![Segment::new(
                format!("{seen} / {total}"),
                Ink::Role("code-result-fg"),
            )]
        })
        .into_iter()
        .chain(counts.into_iter().map(|s| {
            vec![
                Segment::new(
                    count(s).to_string(),
                    Ink::Legible(tone_role(text(s, "tone"))),
                ),
                Segment::new(format!(" {}", expand_tabs(&flat(text(s, "label")))), HINT),
            ]
        }));
    std::iter::once(bar).chain(pack(groups, cols, 2)).collect()
}

fn code_lines(text: &str, language: &str) -> Vec<String> {
    let text = expand_tabs(text);
    vis_tui_syntax::highlight(&text, language)
        .replace("\r\n", "\n")
        .split(['\n', '\r'])
        .map(str::to_owned)
        .collect()
}

fn compare(block: &Value, cols: usize) -> Vec<ComponentRow> {
    let entries = list(block, "rows");
    let labels: Vec<_> = entries
        .iter()
        .map(|r| expand_tabs(&flat(text(r, "label"))).into_owned())
        .collect();
    let label_cols = labels.iter().map(|s| width(s)).max().unwrap_or_default();
    let stacked = cols.saturating_sub(label_cols + 1) < 16.max(label_cols);
    let body_col = if stacked {
        2.min(cols - 1)
    } else {
        label_cols + 1
    };
    let mut rows = Vec::new();
    for (entry, label) in entries.iter().zip(labels) {
        if stacked {
            rows.extend(
                fold_columns(&label, cols)
                    .into_iter()
                    .map(|s| ComponentRow::line(cols, vec![Segment::new(s, HINT)])),
            );
        }
        let mut start = !stacked;
        let tint = tint(text(entry, "tone"));
        for line in code_lines(text(entry, "text"), text(entry, "language")) {
            for part in ansi::fold(&line, cols - body_col) {
                let left = if start {
                    vec![Segment::new(label.clone(), HINT)]
                } else {
                    vec![]
                };
                rows.push(ComponentRow::source(
                    cols,
                    left,
                    part.into_owned(),
                    body_col,
                    tint,
                    body_col,
                ));
                start = false;
            }
        }
    }
    rows
}

fn numbered(block: &Value, cols: usize) -> Vec<ComponentRow> {
    let lines = code_lines(text(block, "text"), text(block, "language"));
    let start = block["start_line"].as_u64();
    let first = u128::from(start.unwrap_or(1));
    let num_cols = start
        .map(|_| {
            (first + lines.len().saturating_sub(1) as u128)
                .to_string()
                .len()
        })
        .unwrap_or_default();
    let gutter = if num_cols != 0 && num_cols + 4 < cols {
        num_cols + 3
    } else {
        0
    };
    let mut rows = Vec::new();
    for (i, line) in lines.iter().enumerate() {
        let number = first + i as u128;
        let marked = list(block, "marks")
            .iter()
            .any(|m| m.as_u64().is_some_and(|n| u128::from(n) == number));
        let tint = if marked { tint("error") } else { None };
        for (part, body) in ansi::fold(line, cols - gutter).into_iter().enumerate() {
            let segments = match (gutter, part) {
                (0, _) => vec![],
                (_, 0) => vec![
                    Segment::new(
                        pad_left(&number.to_string(), num_cols),
                        if marked {
                            Ink::Legible(tone_role("error"))
                        } else {
                            HINT
                        },
                    )
                    .shaded(tint),
                    Segment::new(" │ ", HINT).shaded(tint),
                ],
                _ => vec![Segment::new(" ".repeat(gutter), INK).shaded(tint)],
            };
            rows.push(ComponentRow::source(
                cols,
                segments,
                body.into_owned(),
                gutter,
                tint,
                0,
            ));
        }
    }
    rows
}

fn steps(block: &Value, cols: usize, fresh: &BTreeSet<String>) -> Vec<ComponentRow> {
    list(block, "steps")
        .iter()
        .map(|step| {
            let id = text(step, "id");
            let bold = fresh.contains(id);
            let tone = text(step, "tone");
            let ink = Ink::Legible(tone_role(tone));
            let mark = match tone {
                "ok" => "✓ ",
                "running" => "◉ ",
                "warn" => "! ",
                "error" => "✕ ",
                _ => "· ",
            };
            let label = expand_tabs(text(step, "label"));
            let detail = expand_tabs(text(step, "detail"));
            let mut said = vec![Segment::new(mark, ink).styled(bold, false)];
            said.extend(md(&label, ink, bold));
            if !flat(&detail).is_empty() {
                said.push(Segment::new(" — ", HINT));
                said.extend(md(&detail, HINT, false));
            }
            let reported = cut(md(text(step, "value"), HINT, false), cols.saturating_sub(2));
            let value_cols = segment_width(&reported);
            let mut fitted = cut(said, cols - if value_cols > 0 { 1 + value_cols } else { 0 });
            if value_cols > 0 {
                fitted.push(Segment::new(
                    " ".repeat(cols - segment_width(&fitted) - value_cols),
                    INK,
                ));
                fitted.extend(reported);
            }
            ComponentRow {
                item_id: Some(id.to_owned()),
                ..ComponentRow::line(cols, fitted)
            }
        })
        .collect()
}

fn badges(block: &Value, cols: usize, fresh: &BTreeSet<String>) -> Vec<ComponentRow> {
    let groups = list(block, "badges").iter().map(|badge| {
        let tone = text(badge, "tone");
        let role = tone_role(tone);
        let tint = tint(tone).or(Some(Tint(role, 0.14)));
        let label = flat(text(badge, "label"));
        vec![
            Segment::new(
                format!(
                    " {} ",
                    ellipsize(&expand_tabs(&label), cols.saturating_sub(2))
                ),
                Ink::Legible(role),
            )
            .shaded(tint)
            .styled(fresh.contains(text(badge, "id")), false),
        ]
    });
    pack(groups, cols, 1)
}
