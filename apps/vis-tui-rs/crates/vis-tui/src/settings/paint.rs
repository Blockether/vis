//! Settings paint within the shared dialog host's content area.

use super::{Fold, Kind, Metrics, Part, Row, SettingsState, Shown, normalized_selection, plan};
use ratatui::{
    buffer::Buffer,
    layout::Rect,
    style::{Color, Modifier, Style},
};
use vis_tui_theme::{Palette, contrast_ratio, mix_color};
use vis_tui_width::{ellipsize, graphemes, text_index, width};

const NARROW_HINTS: &[(&str, &str)] = &[
    ("↑/↓", "scroll"),
    ("Enter", "change"),
    ("Esc", "clear/close"),
];
const WIDE_HINTS: &[(&str, &str)] = &[
    ("↑/↓", "scroll"),
    ("PgUp/PgDn", "scroll"),
    ("Enter", "change"),
    ("←/→", "fold"),
    ("Esc", "clear/close"),
];

/// Feed these chords to the dialog host's hint painter.
pub fn hints(width: u16) -> &'static [(&'static str, &'static str)] {
    if width < 50 { NARROW_HINTS } else { WIDE_HINTS }
}

struct Paint<'a> {
    buffer: &'a mut Buffer,
    area: Rect,
    palette: &'a dyn Palette,
}

impl Paint<'_> {
    fn color(&self, role: &str) -> Color {
        self.palette.color(role).unwrap_or(Color::Reset)
    }
    fn ink(&self, fg: &str) -> Style {
        Style::default()
            .fg(self.color(fg))
            .bg(self.color("dialog-bg"))
    }

    fn write(&mut self, x: usize, y: usize, text: &str, style: Style) {
        let mut col = x;
        let Ok(y) = u16::try_from(y) else {
            return;
        };
        if y >= self.area.height {
            return;
        }
        let y = self.area.y + y;
        for (glyph, n) in graphemes(text) {
            if n == 0 {
                continue;
            }
            if col + n > usize::from(self.area.width) {
                break;
            }
            let x = self.area.x + col as u16;
            if let Some(cell) = self.buffer.cell_mut((x, y)) {
                cell.reset();
                cell.set_symbol(glyph).set_style(style);
            }
            if n > 1
                && let Some(cell) = self.buffer.cell_mut((x + 1, y))
            {
                cell.reset();
            }
            col += n;
        }
    }

    fn fill(&mut self, x: usize, y: usize, w: usize, glyph: &str, style: Style) {
        self.write(x, y, &glyph.repeat(w), style);
    }
}

pub(super) struct SectionGeometry {
    pub label: String,
    pub button: Option<(usize, usize, String)>,
}

pub(super) fn section_geometry(
    row: Shown<'_>,
    pane_width: usize,
    button_label: &str,
) -> SectionGeometry {
    let fold = match row.fold {
        Fold::Open => " ▾",
        Fold::Closed => " ▸",
        Fold::None => "",
    };
    let name = format!("{}{fold}", row.row.label);
    let width = pane_width.saturating_sub(2);
    let end = width.saturating_sub(2);
    let button = if button_label.is_empty() || width <= 12 {
        None
    } else {
        let text = ellipsize(button_label, width - 12).into_owned();
        let start = end.saturating_sub(2 + vis_tui_width::width(&text));
        Some((start, end, text))
    };
    let name_width = button
        .as_ref()
        .map_or(width.saturating_sub(2), |(start, _, _)| {
            start.saturating_sub(7)
        });
    SectionGeometry {
        label: ellipsize(&name, name_width).into_owned(),
        button,
    }
}

fn contrast_ink(paint: &Paint<'_>, ink: Color, bg: Color) -> Color {
    // Use the theme's rule for a custom palette as well as a built-in theme.
    let black = Color::Rgb(0, 0, 0);
    let white = Color::Rgb(255, 255, 255);
    let text = paint.color("text-fg");
    let target = if contrast_ratio(text, bg) >= 4.5 {
        text
    } else if contrast_ratio(black, bg) > contrast_ratio(white, bg) {
        black
    } else {
        white
    };
    (0..20)
        .map(|step| mix_color(ink, target, 0.05 * f64::from(step)))
        .find(|color| contrast_ratio(*color, bg) >= 4.5)
        .unwrap_or(target)
}

fn value_ink(paint: &Paint<'_>, role: &str, selected: bool) -> Style {
    if selected {
        let band = paint.color("dialog-fg");
        Style::default()
            .fg(band)
            .bg(contrast_ink(paint, paint.color(role), band))
            .add_modifier(Modifier::BOLD | Modifier::REVERSED)
    } else {
        paint.ink(role)
    }
}

struct OptionLine<'a> {
    label: &'a str,
    value: Option<&'a str>,
    tag: &'a str,
    depth: usize,
    selected: bool,
}

impl OptionLine<'_> {
    fn paint(self, p: &mut Paint<'_>, y: usize, data: &ListPaint, value_w: usize) {
        let mut style = p.ink("dialog-fg");
        if self.selected {
            style = style.add_modifier(Modifier::BOLD | Modifier::REVERSED);
        }
        p.fill(data.x, y, data.w, " ", style);
        let indent = self.depth.saturating_mul(2);
        let value_room = if value_w > 0 { value_w + 2 } else { 0 };
        let tag_w = width(self.tag);
        let tagged = tag_w > 0
            && self.value.is_none_or(|value| width(value) <= value_w)
            && width(self.label)
                <= data
                    .option_w
                    .saturating_sub(indent + value_room + tag_w + 2);
        let row_value_room = self
            .value
            .filter(|_| value_w > 0)
            .map_or(0, |v| width(v).min(value_w) + 2);
        let used = if tagged {
            value_room + tag_w + 2
        } else {
            row_value_room
        };
        let label_w = data.option_w.saturating_sub(indent + used).max(1);
        p.write(
            data.option_x + indent,
            y,
            &ellipsize(self.label, label_w),
            style,
        );
        let row_end = data.x + data.w - 1;
        if tagged {
            p.write(
                row_end.saturating_sub(value_room + tag_w),
                y,
                self.tag,
                value_ink(p, "dialog-hint", self.selected),
            );
        }
        if let Some(value) = self.value.filter(|_| value_w > 0) {
            let value = ellipsize(value, value_w);
            p.write(
                row_end.saturating_sub(width(&value)),
                y,
                &value,
                value_ink(p, "dialog-hint-key", self.selected),
            );
        }
    }
}

struct ListPaint {
    x: usize,
    w: usize,
    option_x: usize,
    option_w: usize,
}

impl ListPaint {
    fn section(&self, p: &mut Paint<'_>, row: Shown<'_>, y: usize, selected: bool) {
        let button_label = row.row.button.as_ref().map_or("", |b| b.label.as_str());
        let geo = section_geometry(row, self.w, button_label);
        let mut rule = format!("── {} ", geo.label);
        let rule_w = self.w.saturating_sub(2);
        rule.push_str(&"─".repeat(rule_w.saturating_sub(width(&rule))));
        let border = p.ink("dialog-border");
        p.fill(self.x, y, self.w, " ", border);
        p.write(self.x + 1, y, &ellipsize(&rule, rule_w), border);
        let mut heading = p.ink("dialog-hint-key").add_modifier(Modifier::BOLD);
        if selected && geo.button.is_none() {
            heading = heading.add_modifier(Modifier::REVERSED);
        }
        p.write(self.x + 4, y, &geo.label, heading);
        if let Some((start, end, label)) = geo.button {
            p.write(self.x + start.saturating_sub(1), y, " ", border);
            p.write(self.x + end, y, " ", border);
            let style = if selected {
                p.ink("header-active-tab-fg")
                    .bg(p.color("header-active-tab-bg"))
            } else {
                p.ink("dialog-bg").bg(p.color("dialog-hint"))
            };
            p.write(
                self.x + start,
                y,
                &format!(" {label} "),
                style.add_modifier(Modifier::BOLD),
            );
        }
    }
}

/// Draw only the settings content. The modal host owns the frame and hint row.
/// The same content size must be passed to `SettingsMsg::Resize` for navigation and hit tests.
pub fn render(area: Rect, buffer: &mut Buffer, state: &SettingsState, palette: &dyn Palette) {
    if area.is_empty() {
        return;
    }
    let mut p = Paint {
        buffer,
        area,
        palette,
    };
    let ink = p.ink("dialog-fg");
    let hint = p.ink("dialog-hint");
    let border = p.ink("dialog-border");
    let synthetic;
    let mut rows = state.shown();
    if rows.is_empty() && state.loading {
        synthetic = Row::new(Kind::Info, "", "Loading settings…");
        rows.push(Shown {
            row: &synthetic,
            fold: Fold::None,
            hidden: 0,
        });
    } else if rows.is_empty() && !state.query.trim().is_empty() {
        synthetic = {
            let mut r = Row::new(Kind::Info, "", "No matching settings");
            r.description = "Try another search.".into();
            r
        };
        rows.push(Shown {
            row: &synthetic,
            fold: Fold::None,
            hidden: 0,
        });
    }
    let selected = normalized_selection(&rows, state.selected);
    let m = Metrics {
        width: area.width,
        height: area.height,
        indent: state.metrics.indent,
    };
    let plan = plan(&rows, selected, m, state.scroll, state.toc_scroll);
    let w = plan.width;
    let text_w = w.saturating_sub(5).max(1);
    // Query paints over the host's base fill; its two edge columns remain as-is.
    p.fill(0, 0, w.saturating_sub(2).max(1), " ", ink);
    p.write(0, 0, "> ", hint);
    if state.query.is_empty() {
        p.write(2, 0, &ellipsize("Search settings…", text_w), hint);
    } else {
        let offset = width(&state.query).saturating_sub(text_w.saturating_sub(1));
        p.write(2, 0, &state.query[text_index(&state.query, offset)..], ink);
    }
    p.fill(0, 1, w, "─", border);
    let pane = if plan.rail > 0 { plan.rail + 1 } else { 0 };
    if plan.rail > 0 {
        p.write(pane - 1, 1, "┬", border);
    }
    let indent = usize::from(m.indent);
    let data = ListPaint {
        x: pane,
        w: plan.paint,
        option_x: pane + 1 + indent,
        option_w: plan.paint.saturating_sub(2 * indent).max(1),
    };
    let labels: Vec<_> = rows.iter().map(|r| r.row.displayed_label()).collect();
    let values: Vec<_> = rows
        .iter()
        .map(|r| r.row.displayed_value(&state.preferences))
        .collect();
    let widest_label = labels.iter().map(|s| width(s)).max().unwrap_or_default();
    let widest_value = values
        .iter()
        .flatten()
        .map(|s| width(s))
        .max()
        .unwrap_or_default();
    let value_w = data
        .option_w
        .saturating_sub(2 + widest_label.min(16))
        .min(widest_value);
    for i in 0..plan.visible {
        let y = 2 + i;
        if let Some(entry) = plan.entries.get(plan.start + i) {
            let row = rows[entry.index];
            let active = entry.index == selected;
            match &entry.part {
                Part::Gap => p.fill(pane, y, plan.paint, " ", ink),
                Part::Section => data.section(&mut p, row, y, active),
                Part::Subsection => {
                    let style = p.ink("dialog-hint-key");
                    let x = data.option_x + row.row.depth * 2;
                    p.fill(pane, y, plan.paint, " ", style);
                    p.write(
                        x,
                        y,
                        &ellipsize(&row.row.label, plan.paint.saturating_sub(x - pane + 1)),
                        style.add_modifier(Modifier::BOLD),
                    );
                }
                Part::Info { label, head } => {
                    let style = if *head && row.row.bad {
                        p.ink("status-bad")
                    } else if *head {
                        ink
                    } else {
                        hint
                    };
                    p.fill(pane, y, plan.paint, " ", style);
                    let style = if *head {
                        style.add_modifier(Modifier::BOLD)
                    } else {
                        style
                    };
                    p.write(data.option_x, y, &ellipsize(label, data.option_w), style);
                }
                Part::Option => OptionLine {
                    label: &labels[entry.index],
                    value: values[entry.index].as_deref(),
                    tag: &row.row.tag,
                    depth: row.row.depth,
                    selected: active,
                }
                .paint(&mut p, y, &data, value_w),
            }
        } else {
            p.fill(pane, y, plan.paint, " ", ink);
        }
        if plan.rail > 0 {
            p.write(pane - 1, y, "│", border);
            if let Some(toc) = plan.toc.get(plan.toc_start + i) {
                let txt = &rows[toc.index].row.label;
                let count = toc.count.to_string();
                let style = if toc.active {
                    p.ink("header-active-tab-fg")
                        .bg(p.color("header-active-tab-bg"))
                } else {
                    ink
                };
                p.fill(0, y, plan.rail, " ", style);
                let txt = ellipsize(txt, plan.rail.saturating_sub(3 + count.len()).max(1));
                p.write(
                    1,
                    y,
                    &txt,
                    if toc.active {
                        style.add_modifier(Modifier::BOLD)
                    } else {
                        style
                    },
                );
                p.write(
                    plan.rail.saturating_sub(count.len() + 1),
                    y,
                    &count,
                    if toc.active { style } else { hint },
                );
            }
        }
    }
    if let Some(thumb) = plan.scrollbar_thumb() {
        let x = pane + plan.pane - 1;
        for i in 0..plan.visible {
            p.write(
                x,
                2 + i,
                if i == thumb { "█" } else { "│" },
                if i == thumb {
                    p.ink("dialog-hint-key")
                } else {
                    border
                },
            );
        }
    }
}
