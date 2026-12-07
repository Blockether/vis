//! Data, validation, layout and key dispatch for an embedded transient band.

use super::chrome::{Chord, HostOptions, Metrics, Paint, render_dialog_host, wrap_width, wrapped};
use super::{DialogResult, Key, Painted};
use ratatui::{buffer::Buffer, layout::Rect, style::Modifier};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};
use vis_tui_theme::Palette;
use vis_tui_width::{ellipsize, width, word_wrap};

const PANE_LEAD: usize = 2;
const ITEM_INDENT: usize = 1;
const KEY_GAP: usize = 2;
const PANE_TRAIL: usize = 1;
const PANE_GAP: usize = 3;
const PANE_MIN: usize = 22;

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
pub enum Kind {
    Switch,
    Option,
    Action,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
pub struct Item {
    pub key: char,
    #[serde(rename = "type")]
    pub kind: Kind,
    pub id: String,
    pub label: String,
    pub arg: Option<String>,
    pub description: Option<String>,
    pub prompt: Option<String>,
    pub mask: Option<char>,
    pub secret: Option<bool>,
}

impl Item {
    pub fn glyph(&self) -> String {
        if self.kind == Kind::Action {
            self.key.to_string()
        } else {
            format!("-{}", self.key)
        }
    }

    pub fn argument(&self, value: Option<&str>) -> Option<String> {
        let value = value.filter(|value| !value.trim().is_empty()).map(|value| {
            if self.secret == Some(true) {
                "••••••"
            } else {
                value
            }
        });
        match self.kind {
            Kind::Action => None,
            Kind::Switch => self.arg.as_ref().map(|arg| format!("({arg})")),
            Kind::Option => self.arg.as_deref().or(value).map(|_| {
                format!(
                    "({}{})",
                    self.arg.as_deref().unwrap_or(""),
                    value.unwrap_or("")
                )
            }),
        }
    }
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct Group {
    pub title: Option<String>,
    pub items: Vec<Item>,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
pub struct Spec {
    pub title: Option<String>,
    pub groups: Vec<Group>,
    pub escape_label: Option<String>,
    #[serde(default)]
    pub flow: bool,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Invalid(pub String);

impl std::fmt::Display for Invalid {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}
impl std::error::Error for Invalid {}

impl Spec {
    pub fn from_wire(value: serde_json::Value) -> Result<Self, Invalid> {
        let spec: Self =
            serde_json::from_value(value).map_err(|error| Invalid(error.to_string()))?;
        spec.check()?;
        Ok(spec)
    }

    pub fn items(&self) -> impl Iterator<Item = &Item> {
        self.groups.iter().flat_map(|group| &group.items)
    }
    pub fn by_key(&self, key: char) -> Option<&Item> {
        self.items().find(|item| item.key == key)
    }
    pub fn by_id(&self, id: &str) -> Option<&Item> {
        self.items().find(|item| item.id == id)
    }

    pub fn check(&self) -> Result<(), Invalid> {
        if self.groups.is_empty() {
            return Err(Invalid("Transient groups must not be empty".into()));
        }
        if self.escape_label.as_deref().is_some_and(blank) {
            return Err(Invalid("Escape label must be non-blank text".into()));
        }
        let mut keys = BTreeSet::new();
        let mut ids = BTreeSet::new();
        for (g, group) in self.groups.iter().enumerate() {
            if group.items.is_empty() {
                return Err(Invalid(format!("Group {g}: items must not be empty")));
            }
            for (i, item) in group.items.iter().enumerate() {
                let invalid = |why| Err(Invalid(format!("Group {g}, item {i}: {why}")));
                if item.key.len_utf16() != 1 {
                    return invalid("Key must be one character");
                }
                if item.id.is_empty() {
                    return invalid("Id must not be empty");
                }
                if [
                    item.arg.as_deref(),
                    item.prompt.as_deref(),
                    item.description.as_deref(),
                ]
                .into_iter()
                .flatten()
                .any(blank)
                {
                    return invalid("Argument, prompt and description must be non-blank text");
                }
                if item.kind == Kind::Action && item.arg.is_some() {
                    return invalid("Only a flag item can have an argument");
                }
                if item.kind != Kind::Option
                    && (item.prompt.is_some() || item.mask.is_some() || item.secret.is_some())
                {
                    return invalid("Only an option item can have value settings");
                }
                if !keys.insert(item.key) {
                    return invalid("Keys must be distinct");
                }
                if !ids.insert(&item.id) {
                    return invalid("Ids must be distinct");
                }
            }
        }
        Ok(())
    }

    pub fn hints(&self) -> Vec<Chord<'_>> {
        let mut hints = Vec::new();
        if self.items().any(|i| i.kind != Kind::Action) {
            hints.push(("-key", "toggle flag"));
        }
        hints.extend([
            ("key", "run command"),
            ("Esc", self.escape_label.as_deref().unwrap_or("cancel")),
        ]);
        hints
    }
}

fn blank(text: &str) -> bool {
    text.trim().is_empty()
}

#[derive(Clone, Default, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct BandState {
    pub switches: BTreeSet<String>,
    pub options: BTreeMap<String, String>,
}

impl std::fmt::Debug for BandState {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("BandState")
            .field("switches", &self.switches)
            .field("option_ids", &self.options.keys())
            .finish()
    }
}

impl BandState {
    pub fn check(&self) -> Result<(), Invalid> {
        if self.switches.iter().any(|id| id.is_empty())
            || self.options.keys().any(|id| id.is_empty())
        {
            return Err(Invalid("State ids must not be empty".into()));
        }
        self.options
            .values()
            .try_for_each(|value| check_option(value))
    }
}

pub fn check_option(value: &str) -> Result<(), Invalid> {
    if blank(value) {
        Err(Invalid("Option value must be non-blank text".into()))
    } else {
        Ok(())
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Transient {
    option_edit: Option<(String, super::TextInput)>,
    pub spec: Spec,
    pub state: BandState,
    pub body: Vec<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Outcome {
    Stay,
    Cancel,
    Action(String, BandState),
    ReadOption(Item),
}

impl Transient {
    pub fn new(spec: Spec, body: Vec<String>) -> Result<Self, Invalid> {
        spec.check()?;
        Ok(Self {
            spec,
            body,
            state: BandState::default(),
            option_edit: None,
        })
    }

    pub fn set_option(&mut self, id: &str, value: String) -> Result<(), Invalid> {
        if !self.spec.by_id(id).is_some_and(|i| i.kind == Kind::Option) {
            return Err(Invalid("Unknown option".into()));
        }
        check_option(&value)?;
        self.state.options.insert(id.into(), value);
        Ok(())
    }

    pub fn step(&mut self, key: Key) -> Outcome {
        match key {
            Key::Escape => Outcome::Cancel,
            Key::Char {
                ch,
                ctrl: false,
                alt: false,
            } => {
                let Some(item) = self.spec.by_key(ch) else {
                    return Outcome::Stay;
                };
                match item.kind {
                    Kind::Switch => {
                        if !self.state.switches.remove(&item.id) {
                            self.state.switches.insert(item.id.clone());
                        }
                        Outcome::Stay
                    }
                    Kind::Option => Outcome::ReadOption(item.clone()),
                    Kind::Action => Outcome::Action(item.id.clone(), self.state.clone()),
                }
            }
            _ => Outcome::Stay,
        }
    }

    pub(super) fn key(&mut self, key: Key) -> Result<Option<DialogResult>, Invalid> {
        if let Some((id, input)) = &mut self.option_edit {
            return match input.key(key) {
                Some(DialogResult::Cancelled) => {
                    self.option_edit = None;
                    Ok(None)
                }
                Some(DialogResult::Text(value)) => {
                    let id = id.clone();
                    self.set_option(&id, value)?;
                    self.option_edit = None;
                    Ok(None)
                }
                _ => Ok(None),
            };
        }
        match self.step(key) {
            Outcome::Cancel => Ok(Some(DialogResult::Cancelled)),
            Outcome::Action(id, state) => Ok(Some(DialogResult::Transient { action: id, state })),
            Outcome::ReadOption(item) => {
                let label = item.prompt.unwrap_or_else(|| format!("{}:", item.label));
                let mut input = super::TextInput::new(
                    label,
                    self.state
                        .options
                        .get(&item.id)
                        .cloned()
                        .unwrap_or_default(),
                );
                input.mask = item.mask;
                self.option_edit = Some((item.id, input));
                Ok(None)
            }
            Outcome::Stay => Ok(None),
        }
    }

    pub(super) fn render(
        &self,
        area: Rect,
        buffer: &mut Buffer,
        title: &str,
        mut host: HostOptions,
        metrics: Metrics,
        palette: &dyn Palette,
    ) -> Painted {
        let text_w = wrap_width(area, metrics, host);
        let guidance = wrapped(&self.body, text_w);
        let height = guidance.len()
            + usize::from(!guidance.is_empty())
            + layout(&self.spec, text_w, false).rows()
            + 1;
        host.content_height = Some(height);
        let frame = render_dialog_host(area, buffer, title, host, metrics, palette);
        let content = frame.centered(height);
        let region = BandRegion {
            left: frame.left(),
            inner_width: frame.inner(),
            hint_row: frame.hint_row,
            min_row: content
                .y
                .saturating_add((guidance.len() + usize::from(!guidance.is_empty())) as u16),
            grid: false,
            sideless: false,
        };
        let mut p = Paint::new(buffer, area, palette);
        let normal = p.ink("dialog-fg", "dialog-bg");
        for (i, line) in guidance.iter().enumerate() {
            let y = content.y.saturating_add(i as u16);
            p.fill(Rect::new(content.x, y, content.width, 1), " ", normal);
            p.put(
                content.x.saturating_add(1),
                y,
                &ellipsize(line, usize::from(frame.inner().saturating_sub(2).max(1))),
                normal,
            );
        }
        // This modal has no restore callback. Rows above the inline question
        // still show the command band that was there before the question opened.
        render_band(area, buffer, region, &self.spec, &self.state, palette);
        let cursor = self
            .option_edit
            .as_ref()
            .and_then(|(_, input)| render_option_question(area, buffer, region, input, palette));
        Painted::with(frame, cursor)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct BandRegion {
    pub left: u16,
    pub inner_width: u16,
    pub hint_row: u16,
    pub min_row: u16,
    pub grid: bool,
    pub sideless: bool,
}

impl BandRegion {
    pub fn over_prompt(area: Rect, content_top: u16, prompt_height: u16) -> Self {
        Self {
            left: area.x.saturating_add(2),
            inner_width: area.width.saturating_sub(6).max(4),
            hint_row: area
                .bottom()
                .saturating_sub(prompt_height.saturating_add(3))
                .max(content_top.saturating_add(3)),
            min_row: content_top,
            grid: true,
            sideless: true,
        }
    }

    pub fn check(self) -> Result<(), Invalid> {
        if self.inner_width == 0 || self.hint_row <= self.min_row {
            Err(Invalid(
                "Band region needs width and room above its hint row".into(),
            ))
        } else {
            Ok(())
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct BandGeometry {
    pub first_rule: u16,
    pub title_row: u16,
    pub title_rule: u16,
    pub body_top: u16,
    pub visible: usize,
    pub foot_rule: u16,
    pub foot_row: u16,
    pub wipe_top: u16,
}

pub fn band_geometry(region: BandRegion, rows: usize, separate_title: bool) -> BandGeometry {
    let foot_row = region.hint_row;
    let foot_rule = foot_row.saturating_sub(1);
    let body_top = region
        .min_row
        .saturating_add(if separate_title { 2 } else { 1 })
        .max(foot_rule.saturating_sub(u16::try_from(rows).unwrap_or(u16::MAX)));
    let title_rule = body_top.saturating_sub(1).max(region.min_row);
    let title_row = if separate_title {
        title_rule.saturating_sub(1).max(region.min_row)
    } else {
        title_rule
    };
    let first_rule = if separate_title {
        title_row.saturating_sub(1)
    } else {
        title_row
    };
    BandGeometry {
        first_rule,
        title_row,
        title_rule,
        body_top,
        visible: rows.min(usize::from(foot_rule.saturating_sub(body_top).max(1))),
        foot_rule,
        foot_row,
        wipe_top: first_rule.max(region.min_row),
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Row<'a> {
    Blank,
    Heading(String),
    Item(&'a Item),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BandLayout<'a> {
    pub panes: Vec<Vec<Row<'a>>>,
    pub widths: Vec<usize>,
}
impl BandLayout<'_> {
    pub fn rows(&self) -> usize {
        self.panes.first().map_or(0, Vec::len)
    }
}

fn group_block(group: &Group) -> Vec<Row<'_>> {
    group
        .title
        .iter()
        .cloned()
        .map(Row::Heading)
        .chain(group.items.iter().map(Row::Item))
        .collect()
}

fn pad(mut block: Vec<Row<'_>>) -> Vec<Row<'_>> {
    block.insert(0, Row::Blank);
    block.push(Row::Blank);
    block
}

fn deal(spec: &Spec, n: usize) -> Vec<Vec<Row<'_>>> {
    let mut panes = if spec.flow {
        let mut grid = vec![Vec::new(); n];
        for (i, group) in spec.groups.iter().enumerate() {
            if i > 0 {
                for p in &mut grid {
                    p.push(Row::Blank);
                }
            }
            if let Some(title) = &group.title {
                for (j, p) in grid.iter_mut().enumerate() {
                    p.push(if j == 0 {
                        Row::Heading(title.clone())
                    } else {
                        Row::Blank
                    });
                }
            }
            for batch in group.items.chunks(n) {
                for (j, pane) in grid.iter_mut().enumerate() {
                    pane.push(batch.get(j).map_or(Row::Blank, Row::Item));
                }
            }
        }
        grid
    } else {
        let mut blocks: Vec<_> = spec.groups.iter().map(group_block).collect();
        if n >= blocks.len() {
            while blocks.len() < n {
                let Some((i, block)) = blocks
                    .iter_mut()
                    .enumerate()
                    .max_by_key(|(_, block)| block.len())
                else {
                    break;
                };
                if block.len() < 5 {
                    break;
                }
                let heading = usize::from(!matches!(block.first(), Some(Row::Item(_))));
                let at = heading + (block.len() - heading).div_ceil(2);
                let mut tail = block.split_off(at);
                if heading == 1 {
                    tail.insert(0, Row::Blank);
                }
                blocks.insert(i + 1, tail);
            }
            blocks
        } else {
            let total = blocks.iter().map(Vec::len).sum::<usize>() + blocks.len().saturating_sub(1);
            let target = total.div_ceil(n).max(1);
            let mut packed = vec![Vec::new()];
            for block in blocks {
                let used = packed.last().map_or(0, Vec::len);
                if used > 0 && packed.len() < n && used + 1 + block.len() > target {
                    packed.push(block);
                } else if let Some(last) = packed.last_mut() {
                    if used > 0 {
                        last.push(Row::Blank);
                    }
                    last.extend(block);
                }
            }
            packed
        }
    }
    .into_iter()
    .map(pad)
    .collect::<Vec<_>>();
    pad_to_tallest(&mut panes);
    panes
}

fn pad_to_tallest(panes: &mut [Vec<Row<'_>>]) {
    let max = panes.iter().map(Vec::len).max().unwrap_or(0);
    for pane in panes {
        pane.resize(max, Row::Blank);
    }
}

#[derive(Clone, Copy, Default)]
struct Columns {
    key: usize,
    label: usize,
    desc: usize,
}

fn columns(pane: &[Row<'_>]) -> Columns {
    pane.iter().fold(Columns::default(), |mut c, r| {
        if let Row::Item(i) = r {
            c.key = c.key.max(width(&i.glyph()));
            c.label = c.label.max(width(&i.label));
            c.desc = c.desc.max(i.description.as_deref().map_or(0, width));
        }
        c
    })
}

fn natural(pane: &[Row<'_>]) -> usize {
    let c = columns(pane);
    let heading = pane
        .iter()
        .filter_map(|r| {
            if let Row::Heading(h) = r {
                Some(h)
            } else {
                None
            }
        })
        .flat_map(|h| h.lines())
        .map(width)
        .max()
        .unwrap_or(0);
    (PANE_LEAD
        + ITEM_INDENT
        + c.key
        + KEY_GAP
        + c.label
        + if c.desc > 0 { KEY_GAP + c.desc } else { 0 }
        + PANE_TRAIL)
        .max(PANE_LEAD + heading)
}

fn grid_deal(spec: &Spec, inner: usize, grid: bool) -> Vec<Vec<Row<'_>>> {
    if !grid {
        return deal(spec, 1);
    }
    if spec.flow {
        let items: Vec<_> = spec.items().map(Row::Item).collect();
        let n = (inner + PANE_GAP) / (natural(&items) + PANE_GAP);
        let longest = spec
            .groups
            .iter()
            .map(|g| g.items.len())
            .max()
            .unwrap_or(0)
            .max(1);
        return deal(spec, n.clamp(1, longest));
    }
    let room = ((inner + PANE_GAP) / (PANE_MIN + PANE_GAP)).max(1);
    let mut n = 4.min(room).max(spec.groups.len());
    loop {
        let panes = deal(spec, n);
        if n == 1
            || panes.iter().map(|p| natural(p)).sum::<usize>()
                + PANE_GAP * panes.len().saturating_sub(1)
                <= inner
        {
            return panes;
        }
        n -= 1;
    }
}

pub fn layout(spec: &Spec, inner_width: usize, grid: bool) -> BandLayout<'_> {
    let mut panes = grid_deal(spec, inner_width, grid);
    let n = panes.len().max(1);
    let available = inner_width.saturating_sub(PANE_GAP * (n - 1));
    let share = available / n;
    let mut widths: Vec<_> = panes.iter().map(|p| natural(p).max(share)).collect();
    if let Some(slack) = available.checked_sub(widths.iter().sum()) {
        for (i, w) in widths.iter_mut().enumerate() {
            *w += slack / n + usize::from(i < slack % n);
        }
    } else {
        widths.fill(share.max(1));
    }
    for (pane, &columns) in panes.iter_mut().zip(&widths) {
        let cols = columns.saturating_sub(PANE_LEAD).max(1);
        *pane = std::mem::take(pane)
            .into_iter()
            .flat_map(|row| match row {
                Row::Heading(h) if width(&h) > cols || h.contains('\n') => {
                    word_wrap(&h, cols).into_iter().map(Row::Heading).collect()
                }
                row => vec![row],
            })
            .collect();
    }
    pad_to_tallest(&mut panes);
    BandLayout { panes, widths }
}

struct BandPalette<'a>(&'a dyn Palette, bool);
impl Palette for BandPalette<'_> {
    fn color(&self, role: &str) -> Option<ratatui::style::Color> {
        self.0.color(if role == "dialog-bg" && self.1 {
            "terminal-bg"
        } else {
            role
        })
    }
}

/// Paint the footer-anchored band over a freshly painted host frame. The returned
/// rectangle is the physical footprint, including margins for a transcript band.
pub fn render_band(
    area: Rect,
    buffer: &mut Buffer,
    region: BandRegion,
    spec: &Spec,
    state: &BandState,
    palette: &dyn Palette,
) -> Rect {
    if region.check().is_err() {
        return Rect::ZERO;
    }
    let palette = BandPalette(palette, region.sideless);
    let mut paint = Paint::new(buffer, area, &palette);
    let lay = layout(
        spec,
        usize::from(region.inner_width),
        region.sideless || region.grid,
    );
    let g = band_geometry(region, lay.rows(), false);
    let rule_at = if region.sideless {
        g.foot_row
    } else {
        g.foot_rule
    };
    let hint_at = if region.sideless {
        g.foot_rule
    } else {
        g.foot_row
    };
    let hint_rule = hint_at.saturating_sub(1);
    let clear = |p: &mut Paint<'_>, row| clear_row(p, region, row);
    for row in g.wipe_top..g.body_top {
        clear(&mut paint, row);
    }
    if g.first_rule >= g.wipe_top {
        rule(&mut paint, region, g.first_rule, spec.title.as_deref());
    }
    if g.foot_row >= region.min_row {
        clear(&mut paint, g.foot_row);
    }
    if g.foot_rule > g.wipe_top {
        clear(&mut paint, g.foot_rule);
    }
    if rule_at > g.wipe_top {
        rule(&mut paint, region, rule_at, None);
    }
    if region.sideless && hint_rule > g.wipe_top {
        clear(&mut paint, hint_rule);
        rule(&mut paint, region, hint_rule, None);
    }
    let visible = if region.sideless {
        g.visible.saturating_sub(1).max(1).min(lay.rows())
    } else {
        g.visible
    };
    let pane_columns: Vec<_> = lay.panes.iter().map(|pane| columns(pane)).collect();
    for i in 0..visible {
        let row = g.body_top.saturating_add(i as u16);
        clear(&mut paint, row);
        let mut x = region.left;
        for ((pane, &w), &columns) in lay.panes.iter().zip(&lay.widths).zip(&pane_columns) {
            match &pane[i] {
                Row::Heading(text) => paint.put(
                    x.saturating_add(PANE_LEAD as u16),
                    row,
                    &ellipsize(text, w.saturating_sub(PANE_LEAD).max(1)),
                    paint
                        .ink("dialog-fg", "dialog-bg")
                        .add_modifier(Modifier::BOLD),
                ),
                Row::Item(item) => paint_item(
                    &mut paint,
                    Rect::new(x, row, w as u16, 1),
                    columns,
                    item,
                    state,
                ),
                Row::Blank => {}
            }
            x = x.saturating_add((w + PANE_GAP) as u16);
        }
    }
    if region.sideless && hint_at >= region.min_row {
        clear(&mut paint, hint_at);
    }
    paint.hint_bar(region.left, hint_at, region.inner_width, &spec.hints());
    if region.sideless {
        band_border(&mut paint, region, g.first_rule, rule_at);
    }
    let (x, w) = if region.sideless {
        (area.x, area.width)
    } else {
        (region.left, region.inner_width.saturating_add(2))
    };
    Rect::new(
        x,
        g.wipe_top,
        w,
        g.foot_row.saturating_sub(g.wipe_top).saturating_add(1),
    )
    .intersection(area)
}

fn clear_row(p: &mut Paint<'_>, region: BandRegion, row: u16) {
    let style = p.ink("dialog-fg", "dialog-bg");
    let border = p.ink("dialog-border", "dialog-bg");
    let inner_x = region.left.saturating_add(1);
    let right = inner_x.saturating_add(region.inner_width);
    if region.sideless {
        p.fill(Rect::new(p.clip.x, row, p.clip.width, 1), " ", style);
    } else {
        p.fill(Rect::new(inner_x, row, region.inner_width, 1), " ", style);
        p.put(region.left, row, "│", border);
        p.put(right, row, "│", border);
    }
}

fn rule(p: &mut Paint<'_>, region: BandRegion, row: u16, title: Option<&str>) {
    if region.sideless {
        p.fill(
            Rect::new(region.left.saturating_add(1), row, region.inner_width, 1),
            "─",
            p.ink("border-fg", "dialog-bg"),
        );
    } else {
        p.separator(
            Rect::new(region.left, row, region.inner_width.saturating_add(2), 1),
            row,
            p.ink("dialog-border", "dialog-bg"),
        );
    }
    if let Some(title) = title.filter(|t| !blank(t)) {
        let title = ellipsize(title, usize::from(region.inner_width.saturating_sub(6)));
        p.put(
            region.left.saturating_add(3),
            row,
            &format!(" {title} "),
            p.ink("dialog-fg", "dialog-bg").add_modifier(Modifier::BOLD),
        );
    }
}

fn band_border(p: &mut Paint<'_>, region: BandRegion, top: u16, bottom: u16) {
    let right = region
        .left
        .saturating_add(region.inner_width.saturating_add(1));
    let style = p.ink("border-fg", "dialog-bg");
    if top >= region.min_row {
        p.put(region.left, top, "┌", style);
        p.put(right, top, "┐", style);
    }
    for row in top.saturating_add(1).max(region.min_row)..bottom {
        p.put(region.left, row, "│", style);
        p.put(right, row, "│", style);
    }
    if bottom > top.max(region.min_row) {
        p.put(region.left, bottom, "└", style);
        p.put(right, bottom, "┘", style);
    }
}

fn paint_item(p: &mut Paint<'_>, row: Rect, cols: Columns, item: &Item, state: &BandState) {
    let value = state.options.get(&item.id).map(String::as_str);
    let active = (item.kind == Kind::Option && value.is_some())
        || (item.kind != Kind::Action && state.switches.contains(&item.id));
    let action = item.kind == Kind::Action;
    let x = usize::from(row.x) + PANE_LEAD + ITEM_INDENT;
    let label = x + cols.key + KEY_GAP;
    let right = usize::from(row.right());
    let arg = item.argument(value);
    let arg_x = arg.as_deref().and_then(|a| {
        [label + cols.label + 2, label + width(&item.label) + 2]
            .into_iter()
            .find(|at| *at + width(a) + PANE_TRAIL <= right)
    });
    let desc = if arg.is_none() {
        item.description
            .as_deref()
            .filter(|d| !blank(d))
            .and_then(|d| {
                let x = label + cols.label + KEY_GAP;
                (right.saturating_sub(x + PANE_TRAIL) >= 8).then_some((x, d))
            })
    } else {
        None
    };
    let budget = arg_x
        .or(desc.map(|(x, _)| x))
        .unwrap_or(right)
        .saturating_sub(label + PANE_TRAIL);
    let ink = if action || active {
        "dialog-fg"
    } else {
        "dialog-hint"
    };
    let style = |p: &Paint<'_>, fg, bold| {
        p.ink(fg, "dialog-bg").add_modifier(if bold {
            Modifier::BOLD
        } else {
            Modifier::empty()
        })
    };
    p.fill(
        Rect::new(row.x.saturating_add(1), row.y, row.width, 1),
        " ",
        p.ink("dialog-fg", "dialog-bg"),
    );
    p.put(
        x as u16,
        row.y,
        &item.glyph(),
        style(p, "dialog-hint-key", action || active),
    );
    p.put(
        label as u16,
        row.y,
        &ellipsize(&item.label, budget),
        style(p, ink, active),
    );
    if let Some((x, arg)) = arg_x.zip(arg) {
        p.put(
            x as u16,
            row.y,
            &arg,
            style(
                p,
                if active {
                    "dialog-hint-key"
                } else {
                    "dialog-hint"
                },
                active,
            ),
        );
    }
    if let Some((x, desc)) = desc {
        p.put(
            x as u16,
            row.y,
            &ellipsize(desc, right.saturating_sub(x + PANE_TRAIL)),
            style(p, "dialog-hint", false),
        );
    }
}

pub fn render_question_frame(
    area: Rect,
    buffer: &mut Buffer,
    region: BandRegion,
    title: &str,
    hints: &[Chord<'_>],
    rows: usize,
    palette: &dyn Palette,
) -> BandGeometry {
    let bg = BandPalette(palette, region.sideless);
    let mut p = Paint::new(buffer, area, &bg);
    let g = band_geometry(region, rows, true);
    for row in g.wipe_top..=g.foot_row {
        clear_row(&mut p, region, row);
    }
    if g.first_rule >= region.min_row {
        rule(&mut p, region, g.first_rule, None);
    }
    if g.title_rule > g.title_row {
        rule(&mut p, region, g.title_rule, None);
    }
    if g.foot_rule > g.wipe_top {
        rule(&mut p, region, g.foot_rule, None);
    }
    let title = ellipsize(
        title,
        usize::from(region.inner_width.saturating_sub(2).max(1)),
    );
    p.put(
        region.left.saturating_add(2),
        g.title_row,
        &title,
        p.ink("dialog-hint-key", "dialog-bg")
            .add_modifier(Modifier::BOLD),
    );
    p.hint_bar(region.left, g.foot_row, region.inner_width, hints);
    g
}

pub fn render_option_question(
    area: Rect,
    buffer: &mut Buffer,
    region: BandRegion,
    input: &super::TextInput,
    palette: &dyn Palette,
) -> Option<ratatui::layout::Position> {
    let g = render_question_frame(
        area,
        buffer,
        region,
        &input.label,
        &[("Enter", "submit"), ("Esc", "cancel")],
        1,
        palette,
    );
    let display = input.mask.map_or_else(
        || input.text.clone(),
        |ch| ch.to_string().repeat(input.text.chars().count()),
    );
    let bg = BandPalette(palette, region.sideless);
    let row = Rect::new(
        region.left.saturating_add(2),
        g.body_top,
        region.inner_width.saturating_sub(1),
        1,
    );
    super::components::render_field(
        area,
        buffer,
        row,
        super::components::Field {
            kind: super::components::FieldKind::Typed,
            text: &display,
            focused: true,
            placeholder: None,
            cursor: Some(input.cursor),
        },
        &bg,
    )
}
