use super::chrome::{
    Chord, HostOptions, Metrics, Paint, footer_content_width, measure_dialog, render_dialog_host,
    visible_window_start,
};
use super::{DialogResult, Key, Pointer, PointerKind};
use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
    style::Modifier,
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use vis_tui_theme::Palette;
use vis_tui_width::{ellipsize, width};

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub struct Item {
    pub id: Value,
    pub label: String,
    pub hint: Option<String>,
    pub description: Option<String>,
    pub search_text: Option<String>,
    pub section: bool,
    pub key: Option<char>,
    pub ctrl_key: Option<char>,
    /// Original row for the feature that supplied the picker.
    pub value: Value,
}

impl Item {
    pub fn from_label(label: impl Into<String>) -> Self {
        let label = label.into();
        Self {
            id: Value::String(label.clone()),
            value: Value::String(label.clone()),
            label,
            ..Self::default()
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum PickMode {
    #[default]
    Single,
    Mark,
    Check,
}

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub struct PickerOptions {
    pub filter: bool,
    pub placeholder: Option<String>,
    pub enter_label: Option<String>,
    pub content_height: bool,
    pub max_rows: Option<usize>,
    pub min_width: usize,
    pub selected: usize,
    pub mode: PickMode,
    pub checked: Vec<Value>,
    pub require_value: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Picker {
    pub items: Vec<Item>,
    pub options: PickerOptions,
    pub query: String,
    /// Visual row, including section headings and gaps.
    pub selected: usize,
    pub scroll: usize,
    pub marked: Vec<Item>,
    query_items: Vec<Item>,
    pressed: Option<usize>,
}

#[derive(Clone, Copy)]
enum Display<'a> {
    Item(&'a Item),
    Gap,
}

impl Display<'_> {
    fn selectable(self) -> bool {
        matches!(self, Self::Item(item) if !item.section)
    }
}

struct Geometry<'a> {
    host: HostOptions,
    list: Rect,
    rows: Vec<Display<'a>>,
    hints: Vec<Chord<'a>>,
    label_column: Option<usize>,
}

impl Picker {
    pub fn new(items: Vec<Item>, options: PickerOptions) -> Self {
        let selected = options.selected.min(items.len().saturating_sub(1));
        let gaps = items
            .iter()
            .enumerate()
            .take(selected + 1)
            .skip(1)
            .filter(|(_, i)| i.section)
            .count();
        Self {
            items,
            options,
            query: String::new(),
            selected: selected + gaps,
            scroll: 0,
            marked: Vec::new(),
            query_items: Vec::new(),
            pressed: None,
        }
    }

    pub fn set_query_items(&mut self, matches: Vec<Item>) {
        self.query_items = matches;
    }

    fn geometry(&self, area: Rect, mut host: HostOptions, metrics: Metrics) -> Geometry<'_> {
        let check = self.options.mode == PickMode::Check;
        let mark = self.options.mode == PickMode::Mark;
        let head_rows = u16::from(self.options.filter) * 2;
        let mut hints = Vec::new();
        if check {
            hints.extend([
                ("↑/↓", "move"),
                ("Space", "toggle"),
                ("a", "all"),
                ("Enter", "start"),
                ("Esc", "cancel"),
            ]);
        } else {
            if self.options.filter && !mark {
                hints.push(("type", "filter"));
            }
            if mark {
                hints.push(("Tab", "mark"));
            }
            hints.extend([
                ("↑/↓", "move"),
                (
                    "Enter",
                    self.options.enter_label.as_deref().unwrap_or("select"),
                ),
                ("Esc", "cancel"),
            ]);
        }
        let widest = self
            .items
            .iter()
            .filter(|i| !i.section)
            .map(|i| width(&i.label))
            .max()
            .unwrap_or(0);
        let label_column = self
            .items
            .iter()
            .any(|i| !i.section && i.description.is_some())
            .then_some(widest + 4 + if mark { 4 } else { 0 });
        let item_width = if check {
            widest + 6
        } else {
            self.items
                .iter()
                .map(|i| {
                    label_column.unwrap_or_else(|| width(&i.label))
                        + i.description.as_deref().map_or(0, width)
                        + i.hint.as_deref().map_or(0, |h| 2 + width(h))
                })
                .max()
                .unwrap_or(0)
                + 5
        };
        let raw_rows = self.items.len() + self.items.iter().skip(1).filter(|i| i.section).count();
        let ch = if check {
            metrics.content_height(area.height, Some(raw_rows.max(1)))
        } else if self.options.content_height || host.region.is_some() {
            usize::from(head_rows) + raw_rows.min(self.options.max_rows.unwrap_or(24)) + 1
        } else {
            metrics.content_height(area.height, None)
        };
        host.content_width = Some(footer_content_width(
            area,
            &hints,
            item_width.max(self.options.min_width),
        ));
        host.content_height = Some(ch);
        let frame = measure_dialog(area, host, metrics);
        let content = if check {
            frame.centered(raw_rows.max(1))
        } else {
            frame.content
        };
        let list = if check {
            content
        } else {
            Rect::new(
                content.x,
                content.y.saturating_add(head_rows),
                content.width,
                content.height.saturating_sub(head_rows + 1).max(1),
            )
        };
        let mut rows: Vec<_> = self.query_items.iter().map(Display::Item).collect();
        for (n, item) in filter_items(&self.items, &self.query)
            .into_iter()
            .enumerate()
        {
            if n > 0 && item.section {
                rows.push(Display::Gap);
            }
            rows.push(Display::Item(item));
        }
        Geometry {
            host,
            list,
            rows,
            hints,
            label_column,
        }
    }

    fn position(&self, g: &Geometry<'_>) -> (usize, usize) {
        let index = nearest(
            &g.rows,
            self.selected.min(g.rows.len().saturating_sub(1)),
            true,
        );
        (
            index,
            visible_window_start(index, self.scroll, usize::from(g.list.height), g.rows.len()),
        )
    }

    pub(super) fn reconcile(&mut self, area: Rect, host: HostOptions, metrics: Metrics) {
        let (index, scroll) = self.position(&self.geometry(area, host, metrics));
        self.selected = index;
        self.scroll = scroll;
    }

    pub(super) fn render(
        &self,
        area: Rect,
        buffer: &mut Buffer,
        title: &str,
        host: HostOptions,
        metrics: Metrics,
        palette: &dyn Palette,
    ) -> super::Painted {
        let g = self.geometry(area, host, metrics);
        let (selected, scroll) = self.position(&g);
        let title = if self.marked.is_empty() {
            title.to_owned()
        } else {
            format!("{title} · {} marked", self.marked.len())
        };
        let l = render_dialog_host(area, buffer, &title, g.host, metrics, palette);
        let mut p = Paint::new(buffer, area, palette);
        let normal = p.ink("dialog-fg", "dialog-bg");
        let border = p.ink("dialog-border", "dialog-bg");
        let check = self.options.mode == PickMode::Check;
        if !check {
            p.fill(l.content, " ", normal);
        }
        let cursor = if self.options.filter {
            let cursor = p.query(
                l.content,
                &self.query,
                self.query.chars().count(),
                self.options.placeholder.as_deref(),
            );
            p.separator(l.bounds, l.content.y.saturating_add(1), border);
            Some(cursor)
        } else if check {
            Some(Position::ORIGIN)
        } else {
            None
        };
        let total = g.rows.len();
        let scrollable = !check && total > usize::from(g.list.height);
        let row_width = g.list.width.saturating_sub(u16::from(scrollable));
        if check && total == 0 {
            paint_item(
                &mut p,
                Rect::new(g.list.x, g.list.y, row_width, 1),
                false,
                "  (no options)",
                None,
                None,
            );
        }
        for (i, item) in g
            .rows
            .iter()
            .skip(scroll)
            .take(usize::from(g.list.height))
            .copied()
            .enumerate()
        {
            let row = g.list.y.saturating_add(i as u16);
            let item_area = Rect::new(g.list.x, row, row_width, 1);
            let Display::Item(item) = item else { continue };
            if item.section {
                let label = format!(" {}", item.label);
                let shown = ellipsize(&label, usize::from(row_width.saturating_sub(2)));
                p.put(
                    item_area.x,
                    row,
                    &shown,
                    p.ink("dialog-hint-key", "dialog-bg")
                        .add_modifier(Modifier::BOLD),
                );
                let n = width(&shown) as u16;
                p.fill(
                    Rect::new(
                        item_area.x.saturating_add(1 + n),
                        row,
                        row_width.saturating_sub(3 + n),
                        1,
                    ),
                    "─",
                    border,
                );
            } else {
                let prefix = match self.options.mode {
                    PickMode::Single => " ",
                    PickMode::Mark => {
                        if self.marked.iter().any(|other| other.id == item.id) {
                            " [✓] "
                        } else {
                            " [ ] "
                        }
                    }
                    PickMode::Check => {
                        if self.options.checked.contains(&item.id) {
                            "[✓] "
                        } else {
                            "[ ] "
                        }
                    }
                };
                let label = format!("{prefix}{}", item.label);
                let desc = item.description.as_deref().zip(g.label_column);
                paint_item(
                    &mut p,
                    item_area,
                    i + scroll == selected,
                    &label,
                    item.hint.as_deref(),
                    desc,
                );
            }
        }
        if scrollable {
            scrollbar(&mut p, g.list, total, scroll, false);
        }
        p.hint_bar(l.left(), l.hint_row, l.inner(), &g.hints);
        super::Painted {
            cursor,
            footprint: l.footprint,
            close: l.close,
        }
    }

    pub(super) fn key(
        &mut self,
        area: Rect,
        host: HostOptions,
        metrics: Metrics,
        key: Key,
    ) -> Option<DialogResult> {
        let g = self.geometry(area, host, metrics);
        let (selected, scroll) = self.position(&g);
        let total = g.rows.len();
        let page = isize::try_from(g.list.height).unwrap_or(isize::MAX);
        let move_to = |index: usize| {
            let target = index.min(total.saturating_sub(1));
            nearest(&g.rows, target, target >= selected)
        };
        let pick = |i| match g.rows.get(i) {
            Some(Display::Item(item)) if !item.section => Some((*item).clone()),
            _ => None,
        };
        let can_choose = |item: &Item| !self.options.require_value || !item.value.is_null();
        let current = pick(selected).filter(can_choose);
        let check = self.options.mode == PickMode::Check;
        let mark = self.options.mode == PickMode::Mark;
        match key {
            Key::Escape => return Some(DialogResult::Cancelled),
            Key::Enter if check => {
                return Some(DialogResult::Items(
                    self.items
                        .iter()
                        .filter(|i| self.options.checked.contains(&i.id))
                        .cloned()
                        .collect(),
                ));
            }
            Key::Enter if mark && !self.marked.is_empty() => {
                return Some(DialogResult::Items(self.marked.clone()));
            }
            Key::Enter => {
                return current.map(|i| {
                    if mark {
                        DialogResult::Items(vec![i])
                    } else {
                        DialogResult::Item(i)
                    }
                });
            }
            Key::Pointer(Pointer { point, kind }) if !check => {
                if let PointerKind::Wheel(delta) = kind {
                    self.selected = move_to(selected.saturating_add_signed(delta));
                } else {
                    let index = g
                        .list
                        .contains(point)
                        .then(|| scroll + usize::from(point.y - g.list.y));
                    if let Some((index, item)) = index.and_then(|i| pick(i).map(|item| (i, item))) {
                        match kind {
                            PointerKind::Down => {
                                self.selected = index;
                                self.pressed = Some(index);
                            }
                            PointerKind::Move | PointerKind::Drag => self.selected = index,
                            PointerKind::Up => {
                                if self.pressed.take() == Some(index) && can_choose(&item) {
                                    return Some(DialogResult::Item(item));
                                }
                            }
                            PointerKind::Wheel(_) => {}
                        }
                    } else {
                        self.pressed = None;
                    }
                }
            }
            Key::Char {
                ch,
                ctrl,
                alt: false,
            } if !check
                && !self.options.filter
                && self
                    .items
                    .iter()
                    .any(|i| !i.section && (if ctrl { i.ctrl_key } else { i.key }) == Some(ch)) =>
            {
                return self
                    .items
                    .iter()
                    .find(|i| !i.section && (if ctrl { i.ctrl_key } else { i.key }) == Some(ch))
                    .cloned()
                    .map(DialogResult::Item);
            }
            Key::Up
            | Key::Char {
                ch: 'p',
                ctrl: true,
                alt: false,
            } => self.selected = move_to(selected.saturating_sub(1)),
            Key::Down
            | Key::Char {
                ch: 'n',
                ctrl: true,
                alt: false,
            } => self.selected = move_to(selected.saturating_add(1)),
            Key::PageUp => self.selected = move_to(selected.saturating_add_signed(-page)),
            Key::PageDown => self.selected = move_to(selected.saturating_add_signed(page)),
            Key::Home if !check => self.selected = move_to(0),
            Key::End if !check => self.selected = move_to(total.saturating_sub(1)),
            Key::Backspace if self.options.filter => {
                self.query.pop();
                self.selected = 0;
                self.query_items.clear();
            }
            Key::Tab if mark => {
                let next = move_to(selected.saturating_add(1));
                if let Some(item) = current {
                    if let Some(n) = self.marked.iter().position(|i| i.id == item.id) {
                        self.marked.remove(n);
                    } else {
                        self.marked.push(item);
                    }
                    self.selected = next;
                }
            }
            Key::Char { ch: ' ', .. } if check => {
                if let Some(item) = current {
                    if let Some(n) = self.options.checked.iter().position(|id| id == &item.id) {
                        self.options.checked.remove(n);
                    } else {
                        self.options.checked.push(item.id);
                    }
                }
            }
            Key::Char { ch: 'a' | 'A', .. } if check => {
                self.options.checked = if self.options.checked.len() == total {
                    Vec::new()
                } else {
                    self.items.iter().map(|i| i.id.clone()).collect()
                };
            }
            Key::Char {
                ch,
                ctrl: false,
                alt: false,
            } if self.options.filter => {
                self.query.push(ch);
                self.selected = 0;
                self.query_items.clear();
            }
            _ => {}
        }
        self.reconcile(area, host, metrics);
        None
    }
}

fn nearest(rows: &[Display<'_>], index: usize, forward: bool) -> usize {
    let next = || {
        rows.iter()
            .enumerate()
            .skip(index)
            .find_map(|(i, r)| r.selectable().then_some(i))
    };
    let prior = || {
        rows.iter()
            .enumerate()
            .take(index.saturating_add(1))
            .rfind(|(_, r)| r.selectable())
            .map(|(i, _)| i)
    };
    (if forward {
        next().or_else(prior)
    } else {
        prior().or_else(next)
    })
    .unwrap_or(index)
}

pub fn filter_items<'a>(items: &'a [Item], query: &str) -> Vec<&'a Item> {
    let query = query.to_lowercase();
    if query.trim().is_empty() {
        return items.iter().collect();
    }
    let mut section = None;
    let mut out = Vec::new();
    for i in items {
        if i.section {
            section = Some(i);
        } else if i
            .search_text
            .as_deref()
            .unwrap_or(&i.label)
            .to_lowercase()
            .contains(&query)
        {
            if let Some(section) = section.take() {
                out.push(section);
            }
            out.push(i);
        }
    }
    out
}

pub(super) fn paint_item(
    p: &mut Paint<'_>,
    row: Rect,
    selected: bool,
    label: &str,
    hint: Option<&str>,
    description: Option<(&str, usize)>,
) {
    let hint = hint.filter(|h| !h.is_empty());
    let hint_w = hint.map_or(0, |h| 2 + width(h));
    let text_w = usize::from(row.width).saturating_sub(2 + hint_w);
    let label = ellipsize(label, text_w);
    let mut style = p.ink("dialog-fg", "dialog-bg");
    if selected {
        style = style.add_modifier(Modifier::BOLD | Modifier::REVERSED);
    }
    let dim = if selected {
        style
    } else {
        p.ink("dialog-hint", "dialog-bg")
    };
    p.fill(row, " ", style);
    p.put(row.x, row.y, &label, style);
    if let Some((desc, col)) = description.filter(|(_, col)| width(&label) < *col && *col < text_w)
    {
        p.put(
            row.x + col as u16,
            row.y,
            &ellipsize(desc, text_w - col),
            dim,
        );
    }
    if let Some(hint) = hint {
        let x = row
            .right()
            .saturating_sub(1 + width(hint) as u16)
            .max(row.x);
        p.put(x, row.y, hint, dim);
    }
}

pub(super) fn scrollbar(
    p: &mut Paint<'_>,
    rect: Rect,
    total: usize,
    start: usize,
    proportional: bool,
) {
    let page = usize::from(rect.height);
    if total <= page || page == 0 || rect.width == 0 {
        return;
    }
    let x = rect.right() - 1;
    let thumb = if proportional {
        (page * page / total).max(1)
    } else {
        1
    };
    let offset = ((page - thumb) as f64 * (start as f64 / (total - page) as f64)) as u16;
    let track = p.ink("dialog-border", "dialog-bg");
    let ink = p.ink("dialog-hint-key", "dialog-bg");
    p.fill(Rect::new(x, rect.y, 1, rect.height), "│", track);
    p.fill(Rect::new(x, rect.y + offset, 1, thumb as u16), "█", ink);
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum CommandWhen {
    #[default]
    Always,
    HasTurns,
    ThinkingSummary,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Command {
    pub item: Item,
    pub group: Option<String>,
    pub show_when: CommandWhen,
}

pub fn command_palette(
    commands: impl IntoIterator<Item = Command>,
    has_turns: bool,
    thinking_summary: bool,
) -> Picker {
    let mut groups: Vec<(String, Vec<Item>)> = Vec::new();
    for Command {
        mut item,
        group,
        show_when,
    } in commands
    {
        if (show_when == CommandWhen::HasTurns && !has_turns)
            || (show_when == CommandWhen::ThinkingSummary && !thinking_summary)
        {
            continue;
        }
        let group = group.unwrap_or_else(|| "More".into());
        item.search_text = Some(
            [
                Some(item.label.as_str()),
                item.description.as_deref(),
                Some(group.as_str()),
            ]
            .into_iter()
            .flatten()
            .collect::<Vec<_>>()
            .join(" "),
        );
        if let Some((_, items)) = groups.iter_mut().find(|(label, _)| label == &group) {
            items.push(item);
        } else {
            groups.push((group, vec![item]));
        }
    }
    let items = groups
        .into_iter()
        .flat_map(|(label, items)| {
            std::iter::once(Item {
                label,
                section: true,
                ..Item::default()
            })
            .chain(items)
        })
        .collect();
    Picker::new(
        items,
        PickerOptions {
            filter: true,
            placeholder: Some("Type to search commands…".into()),
            enter_label: Some("run".into()),
            content_height: true,
            max_rows: Some(40),
            ..PickerOptions::default()
        },
    )
}
