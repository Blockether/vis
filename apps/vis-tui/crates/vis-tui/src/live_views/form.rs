//! Ask values, focus, and paint plans. The gateway validates answers.
pub use super::model::Values;
use super::{
    Pane,
    layout::{self, ACCENT, DEFAULT_FG, HINT, KEY, Row},
    model::{flag, input_fields, items, text},
    paint::{self, B, I, NO, Region, Surface},
    schema,
};
use ratatui::{buffer::Buffer, layout::Rect};
use serde_json::{Value, json};
use std::collections::BTreeMap;
use vis_tui_theme::{Palette, mix_color};
use vis_tui_width::{ellipsize, width};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum FormKey {
    Next,
    Prev,
    Left,
    Right,
    Home,
    End,
    PageUp,
    PageDown,
    Enter,
    Submit,
    Cancel,
    Backspace,
    Delete,
    Char(char),
    Paste(String),
}
#[derive(Clone, Debug, PartialEq)]
pub enum Answer {
    Submit(Values),
    Cancel,
}
#[derive(Clone, Debug)]
pub struct FormState {
    pub request: Value,
    pub values: Values,
    pub errors: Values,
    pub focus: usize,
    cursors: BTreeMap<String, usize>,
    menu: Option<usize>,
}
#[derive(Clone, Copy, PartialEq, Eq)]
enum Stop<'a> {
    Field(&'a str),
    Option(&'a str, usize),
    Submit,
    Cancel,
}
impl<'a> Stop<'a> {
    fn id(self) -> Option<&'a str> {
        match self {
            Self::Field(id) | Self::Option(id, _) => Some(id),
            _ => None,
        }
    }
}
fn is_text(kind: &str) -> bool {
    matches!(
        kind,
        "plaintext" | "password" | "multiline" | "otp" | "datetime"
    )
}
fn multiple(field: &Value) -> bool {
    flag(&field["is_multiple"])
}
fn folded(field: &Value) -> bool {
    !multiple(field)
        && match text(&field["display"]) {
            "radio" => false,
            "menu" => true,
            _ => items(&field["options"]).len() >= schema::select_fold_at(),
        }
}
fn stops(request: &Value) -> Vec<Stop<'_>> {
    let mut stops = vec![];
    for field in input_fields(&request["nodes"]) {
        let id = text(&field["id"]);
        if matches!(text(&field["type"]), "select" | "toggle") && !folded(field) {
            stops.extend((0..items(&field["options"]).len()).map(|i| Stop::Option(id, i)));
        } else {
            stops.push(Stop::Field(id));
        }
    }
    stops.push(Stop::Submit);
    if request["is_cancellable"] != false {
        stops.push(Stop::Cancel);
    }
    stops
}
fn number(field: &Value, key: &str) -> f64 {
    field[key]
        .as_f64()
        .or_else(|| schema::number("range", key))
        .unwrap_or_default()
}
fn range_value(field: &Value, n: f64) -> Value {
    let lo = number(field, "min");
    let hi = number(field, "max").max(lo);
    let v = n.clamp(lo, hi);
    if [lo, hi, number(field, "step")]
        .iter()
        .all(|n| n.fract() == 0.0)
    {
        json!(v.round() as i64)
    } else {
        json!(v)
    }
}
fn selected(options: &Value, choice: &Value, multi: bool) -> bool {
    if multi {
        items(options).contains(choice)
    } else {
        options == choice
    }
}
fn default_value(field: &Value) -> Value {
    let v = &field["default"];
    match text(&field["type"]) {
        kind if is_text(kind) => json!(text(v)),
        "checkbox" => json!(flag(v)),
        "select" | "toggle" if multiple(field) => {
            if v.is_array() {
                v.clone()
            } else if v.is_null() {
                json!([])
            } else {
                json!([v])
            }
        }
        "select" if v.is_null() => field["options"][0]["value"].clone(),
        "range" => range_value(field, v.as_f64().unwrap_or_else(|| number(field, "min"))),
        _ => v.clone(),
    }
}
fn shown(field: &Value, value: &Value) -> String {
    let s = text(value);
    match text(&field["type"]) {
        "otp" => {
            let default = schema::otp_length();
            let hi = field["max_length"]
                .as_u64()
                .map_or(default, |n| n as usize)
                .max(1);
            let lo = field["min_length"]
                .as_u64()
                .map_or(default, |n| n as usize)
                .clamp(1, hi);
            let mut out = (0..hi)
                .map(|i| if i < s.len() { "[•]" } else { "[ ]" })
                .collect::<Vec<_>>()
                .join(" ");
            if lo != hi {
                out.push_str(&format!("  ({lo}-{hi} digits)"));
            }
            out
        }
        "range" => {
            let lo = number(field, "min");
            let hi = number(field, "max");
            let n = value.as_f64().unwrap_or(lo);
            let knob = if hi > lo {
                (19. * ((n - lo) / (hi - lo)).clamp(0., 1.)).round() as usize
            } else {
                0
            };
            format!(
                "{}●{}  {n}  ({lo}-{hi})",
                "─".repeat(knob),
                "─".repeat(19 - knob)
            )
        }
        "password" => "•".repeat(s.encode_utf16().count()),
        _ if flag(&field["is_secret"]) => s
            .split('\n')
            .map(|l| "•".repeat(l.encode_utf16().count()))
            .collect::<Vec<_>>()
            .join("\n"),
        _ => s.to_owned(),
    }
}
fn mark(multi: bool, on: bool) -> &'static str {
    match (multi, on) {
        (true, true) => "[✓] ",
        (true, false) => "[ ] ",
        (false, true) => "● ",
        (false, false) => "○ ",
    }
}

impl FormState {
    pub fn new(request: Value) -> Self {
        let values = input_fields(&request["nodes"])
            .into_iter()
            .map(|f| (text(&f["id"]).to_owned(), default_value(f)))
            .collect();
        Self {
            request,
            values,
            errors: Values::new(),
            focus: 0,
            cursors: BTreeMap::new(),
            menu: None,
        }
    }
    pub fn id(&self) -> &str {
        text(&self.request["id"])
    }
    pub fn set_errors(&mut self, errors: Values) {
        if let Some(i) = stops(&self.request)
            .iter()
            .position(|s| s.id().is_some_and(|id| errors.contains_key(id)))
        {
            self.focus = i;
        }
        self.menu = None;
        self.errors = errors;
    }
    fn cursor(&self, id: &str) -> usize {
        let value = self.values.get(id).map(text).unwrap_or_default();
        self.cursors
            .get(id)
            .copied()
            .unwrap_or(value.len())
            .min(value.len())
    }
    pub fn handle(&mut self, key: FormKey) -> Option<Answer> {
        let all = stops(&self.request);
        let i = self.focus.min(all.len() - 1);
        let stop = all[i];
        let id = stop.id().unwrap_or_default().to_owned();
        let field = input_fields(&self.request["nodes"])
            .into_iter()
            .find(|f| f["id"] == id)
            .cloned()
            .unwrap_or_default();
        let kind = text(&field["type"]);
        let value = self.values.get(&id).cloned().unwrap_or_default();
        let options = items(&field["options"]);
        let cancels = self.request["is_cancellable"] != false;
        let mut next_value = None;
        if let Some(active) = self.menu {
            match key {
                FormKey::Cancel => self.menu = None,
                FormKey::Next => self.menu = Some((active + 1) % options.len()),
                FormKey::Prev => self.menu = Some((active + options.len() - 1) % options.len()),
                FormKey::Home => self.menu = Some(0),
                FormKey::End => self.menu = Some(options.len() - 1),
                FormKey::PageUp => self.menu = Some(active.saturating_sub(8)),
                FormKey::PageDown => self.menu = Some((active + 8).min(options.len() - 1)),
                FormKey::Enter | FormKey::Char(' ') => {
                    next_value = Some(options[active]["value"].clone());
                    self.menu = None;
                }
                FormKey::Char(c) => {
                    let input = c.to_lowercase().to_string();
                    if let Some(j) = (1..=options.len())
                        .map(|j| (active + j) % options.len())
                        .find(|&j| {
                            text(&options[j]["label"])
                                .to_lowercase()
                                .starts_with(&input)
                        })
                    {
                        self.menu = Some(j);
                    }
                }
                _ => {}
            }
        } else {
            match key {
                FormKey::Cancel => return cancels.then_some(Answer::Cancel),
                FormKey::Submit => return Some(Answer::Submit(self.values.clone())),
                FormKey::Next => self.focus = (i + 1) % all.len(),
                FormKey::Prev => self.focus = (i + all.len() - 1) % all.len(),
                FormKey::Enter if kind == "multiline" => {
                    self.edit(&id, &field, "\n", &FormKey::Enter)
                }
                FormKey::Enter if kind != "toggle" => {
                    return Some(if stop == Stop::Cancel {
                        Answer::Cancel
                    } else {
                        Answer::Submit(self.values.clone())
                    });
                }
                FormKey::Char(' ') | FormKey::Enter if !is_text(kind) => match stop {
                    Stop::Submit => return Some(Answer::Submit(self.values.clone())),
                    Stop::Cancel => return Some(Answer::Cancel),
                    Stop::Option(_, n) => {
                        let choice = &options[n]["value"];
                        next_value = Some(if multiple(&field) {
                            let on = selected(&value, choice, true);
                            Value::Array(
                                options
                                    .iter()
                                    .map(|o| &o["value"])
                                    .filter(|v| {
                                        if *v == choice {
                                            !on
                                        } else {
                                            selected(&value, v, true)
                                        }
                                    })
                                    .cloned()
                                    .collect(),
                            )
                        } else {
                            choice.clone()
                        });
                    }
                    _ if kind == "checkbox" => next_value = Some(json!(!flag(&value))),
                    _ if kind == "select" && folded(&field) => {
                        self.menu = Some(
                            options
                                .iter()
                                .position(|o| o["value"] == value)
                                .unwrap_or(0),
                        )
                    }
                    _ => {}
                },
                FormKey::Left | FormKey::Right if kind == "toggle" => {
                    let j = if key == FormKey::Left {
                        i.saturating_sub(1)
                    } else {
                        (i + 1).min(all.len() - 1)
                    };
                    if all[j].id() == Some(&id) {
                        self.focus = j;
                    }
                }
                FormKey::Left | FormKey::Right | FormKey::Home | FormKey::End
                    if kind == "range" =>
                {
                    let n = value.as_f64().unwrap_or_default();
                    let step = number(&field, "step");
                    next_value = Some(range_value(
                        &field,
                        match key {
                            FormKey::Left => n - step,
                            FormKey::Right => n + step,
                            FormKey::Home => number(&field, "min"),
                            _ => number(&field, "max"),
                        },
                    ));
                }
                key if is_text(kind) => {
                    let insertion = match &key {
                        FormKey::Char(c) if !c.is_control() => c.to_string(),
                        FormKey::Paste(s) => s.clone(),
                        _ => String::new(),
                    };
                    self.edit(&id, &field, &insertion, &key);
                }
                _ => {}
            }
        }
        if let Some(value) = next_value {
            self.errors.remove(&id);
            self.values.insert(id, value);
        }
        None
    }
    fn edit(&mut self, id: &str, field: &Value, insertion: &str, key: &FormKey) {
        let mut value = self.values.get(id).map(text).unwrap_or_default().to_owned();
        let at = self.cursor(id);
        let before = value[..at].char_indices().last().map_or(0, |(i, _)| i);
        let after = at + value[at..].chars().next().map_or(0, char::len_utf8);
        let mut changed = false;
        let at = match key {
            FormKey::Left => before,
            FormKey::Right => after,
            FormKey::Home => 0,
            FormKey::End => value.len(),
            FormKey::Backspace => {
                value.replace_range(before..at, "");
                changed = before != at;
                before
            }
            FormKey::Delete => {
                value.replace_range(at..after, "");
                changed = at != after;
                at
            }
            _ if !insertion.is_empty() => {
                let mut room = field["max_length"].as_u64().map_or(usize::MAX, |m| {
                    (m as usize).saturating_sub(value.encode_utf16().count())
                });
                let s: String = insertion
                    .chars()
                    .filter(|c| field["type"] != "otp" || c.is_ascii_digit())
                    .take_while(|c| {
                        if c.len_utf16() > room {
                            return false;
                        }
                        room -= c.len_utf16();
                        true
                    })
                    .collect();
                value.insert_str(at, &s);
                changed = !s.is_empty();
                at + s.len()
            }
            _ => return,
        };
        if changed {
            self.values.insert(id.to_owned(), json!(value));
            self.errors.remove(id);
        }
        self.cursors.insert(id.to_owned(), at);
    }
}

pub fn control_icon(icon: &str) -> &'static str {
    match icon {
        "refresh" => "↻",
        "more" => "⋯",
        "plus" => "+",
        "search" => "⌕",
        "filter" => "▽",
        "list" => "≡",
        "grid" => "▦",
        "columns" => "▥",
        "rows" => "▤",
        "wrap" => "↵",
        "expand" => "⊞",
        "collapse" => "⊟",
        "copy" => "□",
        "edit" => "✎",
        "trash" => "×",
        "sort" => "⇅",
        "settings" => "⚙",
        _ => "◆",
    }
}

#[derive(Clone, Debug)]
enum Line {
    Blank,
    Prose(Vec<layout::Segment>, bool),
    Label(String, bool, bool),
    Toggle(String, bool, bool),
    Input(String, bool, Option<usize>),
    Error(String),
}
fn prose(s: &str, cols: usize, active: bool) -> impl Iterator<Item = Line> {
    layout::markdown_lines(s, cols, if active { DEFAULT_FG } else { HINT }, I)
        .into_iter()
        .map(move |runs| Line::Prose(runs, active))
}
fn label(field: &Value) -> String {
    let label = text(&field["label"]);
    format!(
        "{label}{}",
        if flag(&field["is_required"]) {
            " *"
        } else {
            ""
        }
    )
}
fn placeholder(field: &Value) -> &str {
    field["placeholder"].as_str().unwrap_or_else(|| {
        if field["type"] == "datetime" {
            match text(&field["mode"]) {
                "time" => "HH:MM",
                "datetime" => "YYYY-MM-DDTHH:MM",
                _ => "YYYY-MM-DD",
            }
        } else {
            ""
        }
    })
}
fn form_lines(form: &FormState, stop: Stop<'_>, cols: usize) -> Vec<Line> {
    let mut out: Vec<_> = prose(text(&form.request["description"]), cols, false).collect();
    if !out.is_empty() {
        out.push(Line::Blank);
    }
    // Container nodes hold fields in wire order, including nested groups.
    for field in super::model::walk(&form.request["nodes"]) {
        let kind = text(&field["type"]);
        let id = text(&field["id"]);
        if !schema::is_input(kind) {
            match kind {
                "heading" => out.push(Line::Label(text(&field["text"]).to_owned(), false, true)),
                "paragraph" => out.extend(prose(text(&field["text"]), cols, false)),
                _ => {}
            }
            continue;
        }
        let active = stop.id() == Some(id);
        let required = flag(&field["is_required"]);
        let value = form.values.get(id).unwrap_or(&Value::Null);
        if kind != "checkbox" && !text(&field["label"]).is_empty() {
            out.push(Line::Label(label(field), required, active));
            out.push(Line::Blank);
        }
        let description = text(&field["description"]);
        if !description.trim().is_empty() {
            out.extend(prose(description, cols, active));
            out.push(Line::Blank);
        }
        match kind {
            "checkbox" => out.push(Line::Toggle(
                format!("{}{}", mark(true, flag(value)), label(field)),
                active,
                required,
            )),
            "select" | "toggle" => {
                let options = items(&field["options"]);
                if kind == "select" && folded(field) {
                    let current = options
                        .iter()
                        .find(|o| o["value"] == *value)
                        .map_or("", |o| text(&o["label"]));
                    let current = ellipsize(current, cols.saturating_sub(2));
                    let arrow = if active && form.menu.is_some() {
                        "▴"
                    } else {
                        "▾"
                    };
                    out.push(Line::Input(
                        format!(
                            "{current}{}{arrow}",
                            " ".repeat(cols.saturating_sub(1 + width(&current)))
                        ),
                        active,
                        None,
                    ));
                    if active && let Some(i) = form.menu {
                        let start = i.saturating_sub(7).min(options.len().saturating_sub(8));
                        for (n, o) in options.iter().enumerate().skip(start).take(8) {
                            out.push(Line::Toggle(
                                format!(
                                    "{}{}",
                                    mark(false, o["value"] == *value),
                                    text(&o["label"])
                                ),
                                n == i,
                                false,
                            ));
                        }
                    }
                } else {
                    for (i, o) in options.iter().enumerate() {
                        let is_on = selected(value, &o["value"], multiple(field));
                        out.push(Line::Toggle(
                            format!(
                                "{}{}",
                                mark(multiple(field), is_on),
                                o["label"].as_str().unwrap_or(text(&o["value"]))
                            ),
                            stop == Stop::Option(id, i),
                            false,
                        ));
                    }
                }
            }
            "range" => out.push(Line::Toggle(shown(field, value), active, false)),
            _ => {
                let s = shown(field, value);
                let at = form.cursor(id);
                let raw = &text(value)[..at];
                let row = raw.matches('\n').count();
                let line = raw.rsplit('\n').next().unwrap_or_default();
                for (i, l) in s.split('\n').enumerate() {
                    let col = match kind {
                        "otp" => 1 + 4 * at.min(s.matches('[').count().saturating_sub(1)),
                        "password" => raw.encode_utf16().count(),
                        _ => width(line),
                    };
                    let l = if i == 0 && s.is_empty() {
                        placeholder(field)
                    } else {
                        l
                    };
                    out.push(Line::Input(
                        l.to_owned(),
                        active,
                        (active && i == row).then_some(col),
                    ));
                }
            }
        }
        if let Some(e) = form.errors.get(id) {
            out.push(Line::Error(layout::flat(e)));
        }
        out.push(Line::Blank);
    }
    out
}
const ERROR: &str = "footer-error-fg";
const BG: &str = "dialog-bg";
fn nonblank<'a>(v: &'a Value, fallback: &'a str) -> &'a str {
    let s = text(v).trim();
    if s.is_empty() { fallback } else { s }
}
fn marked(
    s: &mut Surface<'_>,
    x: usize,
    y: usize,
    txt: &str,
    role: &str,
    required: bool,
    bold: bool,
) {
    let style = if bold { B } else { NO };
    if let Some(head) = txt.strip_suffix(" *").filter(|_| required) {
        s.write(x, y, head, (role, BG, style));
        s.write(x + width(head), y, " *", (ERROR, BG, NO));
    } else {
        s.write(x, y, txt, (role, BG, style));
    }
}
fn paint_line(
    s: &mut Surface<'_>,
    left: usize,
    y: usize,
    body: usize,
    line: &Line,
) -> Option<(u16, u16)> {
    let ring = left + 1;
    let x = left + 2;
    let w = body.saturating_sub(5);
    match line {
        Line::Blank => s.fill(ring, y, body, DEFAULT_FG),
        Line::Prose(runs, active) => {
            // Plain field prose uses the active ink only on its glyphs.
            if !active || runs.len() != 1 || runs[0].modifiers.contains(B) {
                s.fill(ring, y, body, HINT);
            }
            let mut at = 0;
            for r in runs {
                let show = ellipsize(&r.text, body.saturating_sub(3 + at));
                s.write(x + at, y, &show, (r.fg, BG, r.modifiers));
                at += width(&show);
            }
        }
        Line::Error(txt) => {
            s.fill(ring, y, body, ERROR);
            s.write(
                x,
                y,
                &ellipsize(txt, body.saturating_sub(3)),
                (ERROR, BG, NO),
            );
        }
        Line::Label(txt, required, active) => {
            let role = if *active { DEFAULT_FG } else { HINT };
            s.fill(ring, y, body, role);
            marked(
                s,
                x,
                y,
                &ellipsize(txt, body.saturating_sub(3)),
                role,
                *required,
                true,
            );
        }
        Line::Toggle(txt, focused, required) => {
            if *focused {
                s.write(ring, y, "┃", (ACCENT, BG, NO));
            } else {
                s.fill(x, y, w + 1, HINT);
            }
            marked(
                s,
                x,
                y,
                &ellipsize(txt, w),
                if *focused { DEFAULT_FG } else { HINT },
                *required,
                *focused,
            );
        }
        Line::Input(txt, active, cursor) => {
            let bg = if *active {
                s.color("input-field-bg")
            } else {
                mix_color(s.color("input-field-bg"), s.color(BG), 0.6)
            };
            let fg = s.color(if *active { DEFAULT_FG } else { HINT });
            s.fill_rgb(ring, y, w + 3, fg, bg);
            if *active {
                s.cell(ring, y, "┃", s.color(ACCENT), bg, NO);
            }
            s.write_rgb(
                x,
                y,
                &ellipsize(txt, w),
                (fg, bg, if *active { B } else { NO }),
            );
            if let Some(col) = cursor {
                return Some(((x + col.min(&w)) as u16, y as u16));
            }
        }
    }
    None
}
/// Paint the active Ask form; return the terminal cursor if a text field owns it.
pub fn render(
    area: Rect,
    buffer: &mut Buffer,
    form: &FormState,
    palette: &dyn Palette,
    prompt_rows: u16,
) -> Option<(u16, u16)> {
    let region = Region::new(area, prompt_rows)?;
    let all = stops(&form.request);
    let stop = all[form.focus.min(all.len() - 1)];
    let mut s = Surface {
        buffer,
        clip: area,
        palette,
        paper: "terminal-bg",
    };
    let body = region.inner.saturating_sub(1);
    let left = region.left + 1;
    let plan = form_lines(form, stop, body.saturating_sub(3));
    let (sep, top, visible) = region.geometry(plan.len() + 3);
    let shown = visible.saturating_sub(3);
    let hint_at = region.foot - 1;
    let max_start = plan.len().saturating_sub(shown);
    let focus_row = plan
        .iter()
        .position(|r| matches!(r, Line::Toggle(_, true, _) | Line::Input(_, true, Some(_))));
    let start = match stop {
        Stop::Submit | Stop::Cancel => max_start,
        _ => focus_row.map_or(0, |i| {
            i.saturating_sub(shown.saturating_sub(1)).min(max_start)
        }),
    };
    region.clear(&mut s, sep);
    region.rule(&mut s, sep, form.request["title"].as_str());
    region.rule(&mut s, hint_at - 1, None);
    region.rule(&mut s, region.foot, None);
    let mut cursor = None;
    for (i, row) in plan.iter().skip(start).take(shown).enumerate() {
        cursor = paint_line(&mut s, left, top + i, body, row).or(cursor);
    }
    if visible >= 3 {
        let mut x = left + 2;
        let y = top + shown + 1;
        for (is_submit, name, default) in [
            (true, "submit_label", "Submit"),
            (false, "cancel_label", "Cancel"),
        ] {
            if !is_submit && form.request["is_cancellable"] == false {
                continue;
            }
            let txt = format!(" {} ", nonblank(&form.request[name], default));
            let focused = if is_submit {
                stop == Stop::Submit
            } else {
                stop == Stop::Cancel
            };
            let bg = if focused {
                "header-active-tab-bg"
            } else if is_submit {
                KEY
            } else {
                HINT
            };
            let fg = if focused { "header-active-tab-fg" } else { BG };
            s.write(x, y, &ellipsize(&txt, left + body - x), (fg, bg, B));
            x += width(&txt) + 2;
            if x >= left + body {
                break;
            }
        }
    }
    let active = stop.id().and_then(|id| {
        input_fields(&form.request["nodes"])
            .into_iter()
            .find(|n| n["id"] == id)
    });
    let hints = match active.map(|n| text(&n["type"])) {
        Some("select") if form.menu.is_some() => vec![("Enter", "pick"), ("Esc", "close")],
        Some("select") if active.is_some_and(folded) => vec![("Space", "open")],
        Some("select") if active.is_some_and(multiple) => vec![("Space", "toggle")],
        Some("select") => vec![("Space", "pick")],
        Some("checkbox") => vec![("Space", "toggle")],
        Some("otp") => vec![("0-9", "fill")],
        Some("range") => vec![("←/→", "adjust")],
        Some("multiline") => vec![("Enter", "newline")],
        _ => vec![],
    };
    paint::draw_hints(&mut s, region.left, hint_at, region.inner, &hints);
    paint::scrollbar(
        &mut s,
        region.left + region.inner,
        top,
        shown,
        plan.len(),
        start,
    );
    region.border(&mut s, sep);
    cursor
}

fn toggle_text(field: &Value, value: &Value, cols: usize) -> String {
    let opts = items(&field["options"]);
    let checked = |i: usize| selected(value, &opts[i]["value"], multiple(field));
    let active = (0..opts.len()).find(|&i| checked(i)).unwrap_or(0);
    let labels: Vec<_> = opts
        .iter()
        .enumerate()
        .map(|(i, opt)| {
            let word = opt["icon"]
                .as_str()
                .map(control_icon)
                .or_else(|| opt["label"].as_str())
                .unwrap_or_else(|| text(&opt["value"]));
            format!(" {}{word} ", if checked(i) { "• " } else { "" })
        })
        .collect();
    if labels.is_empty() {
        return "[]".into();
    }
    let all_width = 1 + labels.len() + labels.iter().map(|s| width(s)).sum::<usize>();
    let (mut from, mut to) = (0, labels.len() - 1);
    if all_width > cols {
        (from, to) = (active, active);
        let mut used = width(&labels[active]);
        loop {
            if to + 1 < labels.len() && used + 7 + width(&labels[to + 1]) <= cols {
                to += 1;
                used += 1 + width(&labels[to]);
            } else if from > 0 && used + 7 + width(&labels[from - 1]) <= cols {
                from -= 1;
                used += 1 + width(&labels[from]);
            } else {
                break;
            }
        }
    }
    let prefix = if from > 0 { "[…│" } else { "[" };
    let suffix = if to + 1 < labels.len() {
        "│…]"
    } else {
        "]"
    };
    let room = cols.saturating_sub(width(prefix) + width(suffix)).max(1);
    let middle = labels[from..=to]
        .iter()
        .map(|s| ellipsize(s, room))
        .collect::<Vec<_>>()
        .join("│");
    format!("{prefix}{middle}{suffix}")
}

pub fn field_for_live(pane: &Pane, field: &Value, cols: usize) -> Vec<Row> {
    let id = text(&field["id"]);
    let value = field
        .get("value")
        .cloned()
        .unwrap_or_else(|| default_value(field));
    let kind = text(&field["type"]);
    if kind == "toggle" {
        let mut rows = vec![
            layout::plain(id, label(field), DEFAULT_FG, B),
            Row::default(),
        ];
        let description = layout::markdown_lines(text(&field["description"]), cols, HINT, I);
        if !description.is_empty() {
            rows.extend(description.into_iter().map(|segments| Row {
                segments,
                ..Row::default()
            }));
            rows.push(Row::default());
        }
        rows.push(Row {
            control: pane
                .settlement
                .is_none()
                .then(|| layout::Control::Edit(id.to_owned())),
            ..layout::plain(id, toggle_text(field, &value, cols), DEFAULT_FG, NO)
        });
        rows.push(Row::default());
        return rows;
    }
    if kind == "select" && field["display"] == "radio" {
        let mut rows = vec![layout::plain(id, label(field), DEFAULT_FG, B)];
        rows.extend(
            items(&field["options"])
                .iter()
                .enumerate()
                .map(|(index, option)| {
                    let on = selected(&value, &option["value"], multiple(field));
                    Row {
                        control: (pane.settlement.is_none() && !flag(&field["is_disabled"])).then(
                            || layout::Control::Radio {
                                node: id.into(),
                                option: index,
                            },
                        ),
                        ..layout::plain(
                            id,
                            format!("{}{}", mark(false, on), text(&option["label"])),
                            DEFAULT_FG,
                            NO,
                        )
                    }
                }),
        );
        return rows;
    }
    let s = match kind {
        "checkbox" => format!("{}{}", mark(true, flag(&value)), label(field)),
        "select" => items(&field["options"])
            .iter()
            .filter(|o| selected(&value, &o["value"], multiple(field)))
            .map(|o| text(&o["label"]))
            .collect::<Vec<_>>()
            .join(", "),
        _ => shown(field, &value),
    };
    let s = if s.is_empty() { placeholder(field) } else { &s };
    vec![Row {
        control: Some(layout::Control::Edit(id.to_owned())),
        ..layout::plain(id, ellipsize(s, cols), DEFAULT_FG, NO)
    }]
}

/// The gateway owns form values. Send a choice as a normal change action.
pub(crate) fn radio_choice(field: &Value, index: usize) -> Option<Value> {
    if field["type"] != "select" || field["display"] != "radio" || flag(&field["is_disabled"]) {
        return None;
    }
    let options = items(&field["options"]);
    let choice = &options.get(index)?["value"];
    if !multiple(field) {
        return Some(choice.clone());
    }
    let value = &field["value"];
    Some(Value::Array(
        options
            .iter()
            .map(|o| &o["value"])
            .filter(|option| selected(value, option, true) != (*option == choice))
            .cloned()
            .collect(),
    ))
}
