//! Settings navigation and client-side projection of gateway settings.
//!
//! The shell owns the dialog chrome. Pass its content rectangle to [`render`]
//! and publish the same dimensions through [`SettingsMsg::Resize`].

#[path = "settings/automations.rs"]
pub mod automations;
#[path = "settings/catalog.rs"]
mod catalog;
#[path = "settings/config.rs"]
pub mod config;
#[path = "settings/dialog.rs"]
pub mod dialog;
#[path = "settings/extensions.rs"]
pub mod extensions;
#[path = "settings/mcp.rs"]
pub mod mcp;
#[path = "settings/models.rs"]
pub mod models;
#[path = "settings/oauth.rs"]
pub mod oauth;
#[path = "settings/paint.rs"]
mod paint;
#[path = "settings/presets.rs"]
pub mod presets;
#[path = "settings/provider.rs"]
pub mod provider;
#[path = "settings/runtime.rs"]
pub mod runtime;
#[path = "settings/startup.rs"]
pub mod startup;

pub use catalog::{Button, Kind, Row};
pub use paint::{hints, render};

use ratatui::layout::Position;
use serde_json::{Value, json};
use std::collections::BTreeSet;
use vis_tui_width::word_wrap;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Target {
    pub scope: String,
    pub id: String,
    pub label: String,
}

impl Target {
    fn scope(&self) -> &str {
        if self.scope.is_empty() {
            "global"
        } else {
            &self.scope
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum Editor {
    Message {
        title: String,
        body: String,
    },
    Text {
        row: Row,
        initial: String,
        secret: bool,
    },
    Choice {
        row: Row,
        choices: Vec<String>,
        initial: usize,
    },
    SecretAction {
        row: Row,
        may_remove: bool,
    },
    Structured {
        row: Row,
    },
    Provider {
        row: Row,
    },
    Action {
        button: Button,
    },
    /// The commands of one provider row.
    ProviderActions {
        row: Row,
        actions: Vec<provider::Action>,
    },
    /// The commands of one MCP server row.
    McpActions {
        row: Row,
        actions: Vec<mcp::Action>,
    },
    /// Choose the model priority of one row: a preset, or the custom order.
    ModelPriority {
        row: Row,
        priority: models::Priority,
        /// Every chat model of the fleet. `None` reads the fleet when the order opens.
        available: Option<Vec<models::Pick>>,
        step: models::Step,
    },
    /// Pick the default thinking level of a provider. `None` uses the built-in default.
    Thinking {
        row: Row,
        setting: String,
        choices: Vec<String>,
        current: Option<String>,
    },
    /// Ask before an effect that cannot be undone.
    Confirm {
        title: String,
        body: String,
        yes: String,
        no: String,
        effect: Box<Effect>,
    },
    /// Ask whether a sign-in with a known workspace id is the account `account` or a new one.
    SameAccount {
        owner: Owner,
        flow_id: String,
        account: String,
    },
    /// Ask for an API key and its fields, or for the redirect URL of a browser sign-in.
    AuthInput {
        owner: Owner,
        flow_id: String,
        redirect: bool,
        hint: String,
        prompt: oauth::KeyPrompt,
    },
    /// The fields of an MCP server. Pick one to change it, or save.
    McpForm {
        row: Row,
        form: mcp::Form,
    },
    /// Change one field of an MCP server form.
    McpField {
        row: Row,
        form: mcp::Form,
        field: mcp::Field,
    },
    /// Show the sign-in instructions while the client waits for the gateway.
    Login {
        owner: Owner,
        title: String,
        flow: Value,
    },
}

/// The owner of a sign-in. An MCP server is read in the scope of the settings target.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Owner {
    Provider(String),
    /// One account of a provider that the person chose. `label` names it in messages.
    Account {
        provider: String,
        account: String,
        label: String,
    },
    Mcp {
        name: String,
        target: Target,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ProviderOp {
    /// `None` uses the built-in level of the provider.
    Thinking {
        setting: String,
        value: Option<String>,
    },
    Remove,
    /// Read the reset credits, then ask before one is used.
    CheckReset,
    Reset {
        account: String,
    },
    /// Add an account with this label.
    AddAccount {
        label: String,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub enum McpOp {
    Start,
    Kill,
    Enable(bool),
    Remove,
    Edit(mcp::Write),
}

#[derive(Clone, PartialEq)]
pub enum AuthOp {
    Start,
    /// Sign in to the cloud account that reads the plan quota, such as Alibaba Cloud.
    Console,
    /// A secret. Never print it. `fields` are the extra inputs of the flow, by id.
    Key {
        flow_id: String,
        key: String,
        fields: Vec<(String, String)>,
    },
    Redirect {
        flow_id: String,
        url: String,
    },
    /// Forget a sign-in that the user left.
    Cancel {
        flow_id: String,
    },
    /// The person's answer to `confirm-account`: the same account or a new one.
    Confirm {
        flow_id: String,
        same: bool,
    },
    Logout,
    /// Forget the cloud account sign-in and keep the API key.
    ConsoleLogout,
}

#[derive(Clone, PartialEq)]
pub enum Effect {
    ReadInventory {
        target: Target,
        session: Option<String>,
    },
    ChangeSetting {
        target: Target,
        id: String,
        action: &'static str,
        value: Option<Value>,
        expected: Option<Value>,
        secret: bool,
    },
    ReloadExtensions {
        target: Target,
        session: Option<String>,
    },
    SavePreference {
        key: String,
        value: Value,
    },
    OpenEditor(Box<Editor>),
    Provider {
        target: Target,
        id: String,
        op: ProviderOp,
    },
    Mcp {
        target: Target,
        name: String,
        op: McpOp,
    },
    Auth {
        target: Target,
        owner: Owner,
        op: AuthOp,
    },
    Close,
}

// A settings write may contain a secret. The debug output must not contain it.
impl std::fmt::Debug for Effect {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Self::ReadInventory { .. } => "ReadInventory",
            Self::ChangeSetting { .. } => "ChangeSetting",
            Self::ReloadExtensions { .. } => "ReloadExtensions",
            Self::SavePreference { .. } => "SavePreference",
            Self::OpenEditor(_) => "OpenEditor",
            Self::Provider { .. } => "Provider",
            Self::Mcp { .. } => "Mcp",
            Self::Auth { .. } => "Auth",
            Self::Close => "Close",
        })
    }
}

pub enum SettingsMsg {
    Open {
        target: Target,
        session: Option<String>,
        focus: Option<String>,
    },
    Inventory {
        target: Target,
        session: Option<String>,
        inventory: Value,
    },
    Loaded {
        target: Target,
        session: Option<String>,
        catalog: Value,
        mcp: Result<Value, String>,
        router: Option<Result<Value, String>>,
    },
    InventoryFailed {
        target: Target,
        session: Option<String>,
        message: String,
    },
    Reload,
    Resize {
        width: u16,
        height: u16,
        indent: u16,
    },
    Up,
    Down,
    PageUp,
    PageDown,
    Home,
    End,
    Left,
    Right,
    Enter,
    Escape,
    Search(char),
    Backspace,
    MouseDown(Position),
    MouseUp(Position),
    MouseDrag(i32),
    /// A modal submits values or confirmed secret changes by row ID, never by list position.
    Submit {
        row: Box<Row>,
        value: String,
    },
    SetValue {
        row: Box<Row>,
        value: Value,
    },
    ReplaceSecret {
        row: Box<Row>,
    },
    Inherit {
        row: Box<Row>,
    },
    /// A command picked from the provider commands.
    ProviderVerb {
        row: Box<Row>,
        verb: provider::Verb,
    },
    /// A command picked from the MCP server commands.
    McpVerb {
        row: Box<Row>,
        verb: mcp::Verb,
    },
    /// A thinking level picked for a provider.
    Thinking {
        row: Box<Row>,
        setting: String,
        value: Option<String>,
    },
    /// Save the edit form of an MCP server.
    SaveMcp {
        row: Box<Row>,
        form: Box<mcp::Form>,
    },
    /// An effect that the user confirmed, or the answer to a sign-in question.
    Run(Box<Effect>),
}

// Submitted text can be a password or key. Never print it through an App message.
impl std::fmt::Debug for SettingsMsg {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("SettingsMsg")
    }
}

#[derive(Clone, Debug, Default)]
pub struct SettingsState {
    pub target: Target,
    pub session: Option<String>,
    pub preferences: config::Preferences,
    pub rows: Vec<Row>,
    query: String,
    selected: usize,
    scroll: usize,
    toc_scroll: usize,
    folded: BTreeSet<String>,
    metrics: Metrics,
    focus: Option<String>,
    down: Option<Hit>,
    dragging_scrollbar: bool,
    open: bool,
    display_label: Option<String>,
    /// True from an open until the gateway answers with the catalog or an error.
    loading: bool,
}

impl SettingsState {
    pub fn from_catalog(groups: &Value, target: Target, prefs: config::Preferences) -> Self {
        let rows = catalog::project(groups, target.scope() != "global");
        let mut state = Self {
            rows,
            target,
            preferences: prefs,
            ..Self::default()
        };
        state.refocus(None);
        state
    }

    pub fn title(&self) -> String {
        if self.target.scope() == "global" {
            return "Settings".into();
        }
        let scope = self.target.scope();
        let label = self
            .display_label
            .as_deref()
            .unwrap_or(if self.target.label.is_empty() {
                &self.target.id
            } else {
                &self.target.label
            });
        let mut chars = scope.chars();
        let scope = chars
            .next()
            .into_iter()
            .flat_map(char::to_uppercase)
            .collect::<String>()
            + chars.as_str();
        format!("{scope} settings: {label}")
    }

    pub fn is_open(&self) -> bool {
        self.open
    }

    /// Use the same Providers focus on a bootstrap `Error::NoProvider`.
    pub fn no_provider(session: Option<String>) -> SettingsMsg {
        SettingsMsg::Open {
            target: Target::default(),
            session,
            focus: Some("Providers".into()),
        }
    }

    fn replace_rows(&mut self, rows: Vec<Row>) {
        let selected = self.selected().map(|r| (r.kind.clone(), r.id.clone()));
        self.rows = rows;
        if let Some(label) = self.focus.take() {
            self.refocus(Some(&label));
        } else if let Some((kind, id)) = selected
            && let Some(index) = self
                .shown()
                .iter()
                .position(|r| r.row.kind == kind && r.row.id == id)
        {
            self.selected = index;
        }
    }
    pub fn query(&self) -> &str {
        &self.query
    }

    pub fn selected(&self) -> Option<&Row> {
        self.shown().get(self.selected).map(|r| r.row)
    }

    /// Relative to the content rectangle used by the settings renderer.
    pub fn cursor(&self) -> Position {
        let columns = vis_tui_width::width(&self.query);
        let max = usize::from(self.metrics.width).saturating_sub(6);
        Position::new(2 + columns.min(max) as u16, 0)
    }

    fn refocus(&mut self, label: Option<&str>) {
        let rows = self.shown();
        self.selected = initial_index(&rows, label);
        self.normalize();
    }

    fn normalize(&mut self) {
        let rows = self.shown();
        let selected = normalized_selection(&rows, self.selected);
        let plan = plan(&rows, selected, self.metrics, self.scroll, self.toc_scroll);
        self.selected = selected;
        self.scroll = plan.start;
        self.toc_scroll = plan.toc_start;
    }

    fn shown(&self) -> Vec<Shown<'_>> {
        let all = &self.rows;
        let query = self.query.trim().to_lowercase();
        if query.is_empty() {
            let mut out = Vec::new();
            let mut i = 0;
            while let Some(row) = all.get(i) {
                let mut shown = Shown {
                    row,
                    fold: Fold::None,
                    hidden: 0,
                };
                if row.kind == Kind::Section
                    && let Some(children) = all.get(i + 1..)
                {
                    let n = children
                        .iter()
                        .take_while(|r| r.kind != Kind::Section)
                        .count();
                    if n > 0 {
                        if self.folded.contains(&row.label) {
                            shown.fold = Fold::Closed;
                            shown.hidden = children[..n].iter().filter(|r| r.selectable()).count();
                            i += n;
                        } else {
                            shown.fold = Fold::Open;
                        }
                    }
                }
                out.push(shown);
                i += 1;
            }
            return out;
        }
        let mut hits: Vec<_> = all.iter().map(|r| r.search(&query)).collect();
        let named: BTreeSet<_> = all
            .iter()
            .zip(&hits)
            .filter_map(|(r, h)| (*h && r.head).then_some(r.extension.as_deref()).flatten())
            .collect();
        let members: BTreeSet<_> = all
            .iter()
            .zip(&hits)
            .filter_map(|(r, h)| (*h).then_some(r.extension.as_deref()).flatten())
            .collect();
        for (row, hit) in all.iter().zip(&mut hits) {
            if let Some(name) = row.extension.as_deref() {
                *hit |= named.contains(name) || (row.head && members.contains(name));
            }
        }
        all.iter()
            .enumerate()
            .filter_map(|(i, row)| {
                let child_hit = match row.kind {
                    Kind::Section | Kind::Subsection => all
                        .iter()
                        .enumerate()
                        .skip(i + 1)
                        .take_while(|(_, r)| {
                            r.kind != Kind::Section
                                && (row.kind == Kind::Section
                                    || (r.kind != Kind::Subsection && r.extension == row.extension))
                        })
                        .any(|(j, _)| hits[j]),
                    _ => false,
                };
                (child_hit || hits[i]).then_some(Shown {
                    row,
                    fold: Fold::None,
                    hidden: 0,
                })
            })
            .collect()
    }
}

#[derive(Clone, Copy, Debug)]
struct Metrics {
    width: u16,
    height: u16,
    indent: u16,
}
impl Default for Metrics {
    fn default() -> Self {
        Self {
            width: 80,
            height: 20,
            indent: 2,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Fold {
    None,
    Open,
    Closed,
}

#[derive(Clone, Copy)]
struct Shown<'a> {
    row: &'a Row,
    fold: Fold,
    hidden: usize,
}

impl Shown<'_> {
    fn selectable(self) -> bool {
        self.row.selectable() || self.fold == Fold::Closed
    }
}

fn first_selectable(rows: &[Shown<'_>]) -> usize {
    rows.iter().position(|r| r.selectable()).unwrap_or_default()
}

fn initial_index(rows: &[Shown<'_>], label: Option<&str>) -> usize {
    let Some(start) = rows
        .iter()
        .position(|r| r.row.kind == Kind::Section && label == Some(r.row.label.as_str()))
    else {
        return first_selectable(rows);
    };
    rows.iter()
        .enumerate()
        .skip(start + 1)
        .take_while(|(_, r)| r.row.kind != Kind::Section)
        .find_map(|(i, r)| r.selectable().then_some(i))
        .unwrap_or(start)
}

fn normalized_selection(rows: &[Shown<'_>], index: usize) -> usize {
    let index = index.min(rows.len().saturating_sub(1));
    if rows.get(index).is_some_and(|r| {
        r.selectable()
            || r.row.kind == Kind::Section && index == initial_index(rows, Some(&r.row.label))
    }) {
        index
    } else {
        first_selectable(rows)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum Part {
    Gap,
    Section,
    Subsection,
    Info { label: String, head: bool },
    Option,
}

#[derive(Clone, Debug)]
struct Entry {
    index: usize,
    part: Part,
}

fn entries(rows: &[Shown<'_>], desc_w: usize) -> Vec<Entry> {
    let mut entries: Vec<Entry> = Vec::new();
    for (index, r) in rows.iter().enumerate() {
        let header = match r.row.kind {
            Kind::Section => Some(Part::Section),
            Kind::Subsection => Some(Part::Subsection),
            _ => None,
        };
        if let Some(part) = header {
            if (part != Part::Subsection || r.row.depth == 0)
                && entries
                    .last()
                    .is_some_and(|e| !matches!(e.part, Part::Section | Part::Subsection))
            {
                entries.push(Entry {
                    index,
                    part: Part::Gap,
                });
            }
            entries.push(Entry { index, part });
        } else if r.row.kind != Kind::Info {
            entries.push(Entry {
                index,
                part: Part::Option,
            });
        }
        let info = if r.row.kind == Kind::Section && r.row.label == "Extension engines" {
            Some((
                None,
                "Auto — when applicable. On — always active. Off — tools disabled.",
            ))
        } else if r.row.kind == Kind::Info {
            Some((Some(r.row.label.as_str()), r.row.description.as_str()))
        } else {
            None
        };
        if let Some((head, body)) = info {
            if let Some(head) = head {
                let mut lines = word_wrap(head.trim(), desc_w);
                if lines.is_empty() {
                    lines.push(String::new());
                }
                entries.extend(lines.into_iter().map(|label| Entry {
                    index,
                    part: Part::Info { label, head: true },
                }));
            }
            entries.extend(
                word_wrap(body.trim(), desc_w)
                    .into_iter()
                    .filter(|l| !l.trim().is_empty())
                    .map(|label| Entry {
                        index,
                        part: Part::Info { label, head: false },
                    }),
            );
        }
    }
    entries
}

#[derive(Debug)]
struct Toc {
    index: usize,
    count: usize,
    active: bool,
}

fn toc(rows: &[Shown<'_>], selected: usize) -> Vec<Toc> {
    let mut sections: Vec<Toc> = Vec::new();
    for (i, row) in rows.iter().enumerate() {
        if row.row.kind == Kind::Section {
            sections.push(Toc {
                index: i,
                count: row.hidden,
                active: i == selected,
            });
        } else if let Some(section) = sections.last_mut() {
            if i == selected {
                section.active = true;
            }
            if row.selectable() {
                section.count += 1;
            }
        }
    }
    sections
}

fn window(index: usize, start: usize, visible: usize, count: usize) -> usize {
    if index < start {
        index
    } else if index >= start + visible {
        index + 1 - visible
    } else {
        start.min(count.saturating_sub(visible))
    }
}

struct Plan {
    width: usize,
    visible: usize,
    rail: usize,
    pane: usize,
    paint: usize,
    entries: Vec<Entry>,
    start: usize,
    toc: Vec<Toc>,
    toc_start: usize,
}

impl Plan {
    fn scroll_range(&self) -> usize {
        self.entries.len().saturating_sub(self.visible)
    }

    fn scrollbar_thumb(&self) -> Option<usize> {
        let max = self.scroll_range();
        (max > 0).then(|| ((self.visible - 1) as f64 * (self.start as f64 / max as f64)) as usize)
    }
}

fn seek_scrollbar(state: &mut SettingsState, y: i32, pressed_column: Option<usize>) -> bool {
    let rows = state.shown();
    let p = plan(
        &rows,
        state.selected,
        state.metrics,
        state.scroll,
        state.toc_scroll,
    );
    let Some(thumb) = p.scrollbar_thumb() else {
        return false;
    };
    if let Some(column) = pressed_column {
        if column + 1 != p.width || !(2..2 + p.visible as i32).contains(&y) {
            return false;
        }
        if y - 2 == thumb as i32 {
            state.dragging_scrollbar = true;
            return true;
        }
    }
    let span = (p.visible - 1).max(1);
    let offset = (y - 2).clamp(0, p.visible as i32 - 1);
    let start = (offset as f64 / span as f64 * p.scroll_range() as f64).round() as usize;
    let selected = p.entries[start..start + p.visible]
        .iter()
        .find(|entry| entry.part == Part::Option && rows[entry.index].selectable())
        .map(|entry| entry.index);
    state.dragging_scrollbar = true;
    state.scroll = start;
    if let Some(selected) = selected {
        state.selected = selected;
    }
    true
}

fn plan(
    rows: &[Shown<'_>],
    selected: usize,
    metrics: Metrics,
    start: usize,
    toc_start: usize,
) -> Plan {
    let width = usize::from(metrics.width);
    let visible = usize::from(metrics.height).saturating_sub(2).max(1);
    let toc = toc(rows, selected);
    let rail = if width >= 32 && !toc.is_empty() {
        (width / 3).clamp(14, 22)
    } else {
        0
    };
    let pane = if rail == 0 { width } else { width - rail - 1 };
    let indent = usize::from(metrics.indent);
    let built = entries(rows, pane.saturating_sub(2 * indent).max(1));
    let paint = pane
        .saturating_sub(usize::from(built.len() > visible))
        .max(1);
    let entries = if paint < pane {
        entries(rows, paint.saturating_sub(2 * indent).max(1))
    } else {
        built
    };
    let selected_visual = entries
        .iter()
        .position(|e| e.index == selected && e.part != Part::Gap)
        .unwrap_or_default();
    let mut end = entries
        .iter()
        .rposition(|e| e.index == selected)
        .unwrap_or(selected_visual);
    let intro = |part: &Part| matches!(part, Part::Gap | Part::Subsection | Part::Info { .. });
    if entries
        .get(selected_visual)
        .is_some_and(|e| e.part == Part::Section)
    {
        while entries.get(end + 1).is_some_and(|e| intro(&e.part)) {
            end += 1;
        }
    }
    let head = entries
        .iter()
        .take(selected_visual)
        .rposition(|e| !(intro(&e.part) || e.part == Part::Section))
        .map_or(0, |i| i + 1);
    let mut start = window(selected_visual, start, visible, entries.len());
    if head < start && end.saturating_sub(head) < visible {
        start = head;
    }
    if end >= start + visible {
        start = selected_visual.min((end + 1).saturating_sub(visible));
    }
    let toc_start = window(
        toc.iter().position(|t| t.active).unwrap_or_default(),
        toc_start,
        visible,
        toc.len(),
    );
    Plan {
        width,
        visible,
        rail,
        pane,
        paint,
        entries,
        start,
        toc,
        toc_start,
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum Hit {
    Row(usize),
    Fold(usize),
    Button(usize),
    Toc(usize),
}

fn hit(state: &SettingsState, pos: Position) -> Option<Hit> {
    let rows = state.shown();
    let m = state.metrics;
    let p = plan(&rows, state.selected, m, state.scroll, state.toc_scroll);
    let x = usize::from(pos.x);
    let y = usize::from(pos.y.checked_sub(2)?);
    if y >= p.visible {
        return None;
    }
    if x < p.rail {
        return p
            .toc
            .get(p.toc_start + y)
            .map(|entry| Hit::Toc(entry.index));
    }
    let pane_x = if p.rail > 0 { p.rail + 1 } else { 0 };
    if x < pane_x || x >= pane_x + p.paint {
        return None;
    }
    let entry = p.entries.get(p.start + y)?;
    let row = rows[entry.index];
    match entry.part {
        Part::Section => {
            if let Some(button) = &row.row.button {
                let geo = paint::section_geometry(row, p.paint, button.label.as_str());
                if geo
                    .button
                    .as_ref()
                    .is_some_and(|(start, end, _)| (*start..*end).contains(&(x - pane_x)))
                {
                    return Some(Hit::Button(entry.index));
                }
            }
            (row.fold != Fold::None).then_some(Hit::Fold(entry.index))
        }
        Part::Option if row.selectable() => Some(Hit::Row(entry.index)),
        _ => None,
    }
}

fn editor(row: &Row, state: &SettingsState) -> Editor {
    if let Some(locked) = &row.locked {
        return Editor::Message {
            title: "Locked".into(),
            body: locked.clone(),
        };
    }
    if let Some(button) = &row.button {
        return Editor::Action {
            button: button.clone(),
        };
    }
    if row.kind == Kind::Provider {
        let data = &row.data;
        return Editor::ProviderActions {
            row: row.clone(),
            actions: provider::actions(data, data["available_resets"].as_u64()),
        };
    }
    if row.kind == Kind::Mcp {
        return Editor::McpActions {
            row: row.clone(),
            actions: mcp::actions(&row.data),
        };
    }
    let data = &row.data;
    let configured = catalog::text(data, "editor");
    let ty = catalog::text(data, "type");
    if row.id == "theme_name" && row.kind == Kind::Local {
        let choices: Vec<_> = std::iter::once("auto".to_owned())
            .chain(vis_tui_theme::Theme::all().map(|t| t.name.clone()))
            .collect();
        let initial = choices
            .iter()
            .position(|v| state.preferences.get(&row.id).is_some_and(|p| p == v))
            .unwrap_or_default();
        return Editor::Choice {
            row: row.clone(),
            choices,
            initial,
        };
    }
    if ty == "enum" {
        let choices: Vec<String> = presets::list(data, "choices")
            .iter()
            .filter_map(|v| Some(v.as_str()?.to_owned()))
            .collect();
        let initial = choices
            .iter()
            .position(|v| data["value"] == *v)
            .unwrap_or_default();
        return Editor::Choice {
            row: row.clone(),
            choices,
            initial,
        };
    }
    if configured == "secret" && data["is_set"] == true {
        let may_remove = data["is_override"] == true || data["source"] == state.target.scope();
        return Editor::SecretAction {
            row: row.clone(),
            may_remove,
        };
    }
    if configured == "models" {
        return Editor::ModelPriority {
            row: row.clone(),
            priority: models::Priority::read(&data["value"]),
            available: None,
            step: models::Step::Mode,
        };
    }
    if matches!(ty, "array" | "object") {
        return Editor::Structured { row: row.clone() };
    }
    let secret = configured == "secret";
    let initial = if secret {
        String::new()
    } else if row.kind == Kind::Local {
        state
            .preferences
            .get(&row.id)
            .map(catalog::value_text)
            .unwrap_or_default()
    } else {
        catalog::value_text(&data["value"])
    };
    Editor::Text {
        row: row.clone(),
        initial,
        secret,
    }
}

fn message(title: impl Into<String>, body: impl Into<String>) -> Effect {
    Effect::OpenEditor(Box::new(Editor::Message {
        title: title.into(),
        body: body.into(),
    }))
}

fn provider_verb(state: &SettingsState, row: &Row, verb: provider::Verb) -> Effect {
    use provider::Verb;
    let data = &row.data;
    let target = state.target.clone();
    let op = |op| Effect::Provider {
        target: state.target.clone(),
        id: row.id.clone(),
        op,
    };
    match verb {
        Verb::Thinking => {
            let simplified = state
                .rows
                .iter()
                .find(|r| r.id == "simplified_thinking_modes")
                .is_none_or(|r| r.data["enabled"] != false && r.data["value"] != false);
            let mut rungs: Vec<String> = Vec::new();
            for model in presets::list(data, "model_details") {
                for rung in presets::list(model, "reasoning_effort_options") {
                    if let Some(rung) = rung.as_str()
                        && !rungs.iter().any(|r| r == rung)
                    {
                        rungs.push(rung.to_owned());
                    }
                }
            }
            let (setting, choices) = if !simplified && !rungs.is_empty() {
                ("reasoning_effort", rungs)
            } else {
                (
                    "reasoning_level",
                    ["quick", "balanced", "deep"].map(String::from).to_vec(),
                )
            };
            Effect::OpenEditor(Box::new(Editor::Thinking {
                row: row.clone(),
                setting: setting.into(),
                choices,
                current: data[setting].as_str().map(str::to_owned),
            }))
        }
        Verb::Authenticate => {
            if data["is_managed"] == true && data["auth_kind"] != "oauth" {
                return message(
                    &row.label,
                    format!(
                        "{} is managed. Its credential is issued for you, so there is no key to enter or change here.",
                        row.label
                    ),
                );
            }
            Effect::Auth {
                target,
                owner: Owner::Provider(row.id.clone()),
                op: AuthOp::Start,
            }
        }
        Verb::ConnectCloud | Verb::DisconnectCloud => Effect::Auth {
            target,
            owner: Owner::Provider(row.id.clone()),
            op: if verb == Verb::ConnectCloud {
                AuthOp::Console
            } else {
                AuthOp::ConsoleLogout
            },
        },
        Verb::Status => Effect::OpenEditor(Box::new(Editor::Provider { row: row.clone() })),
        Verb::AddAccount => {
            let mut ask = row.clone();
            ask.label = format!("New {} account label", row.label);
            ask.data = json!({"add_account": true});
            Effect::OpenEditor(Box::new(Editor::Text {
                row: ask,
                initial: String::new(),
                secret: false,
            }))
        }
        Verb::Account(i) => {
            let Some(account) = provider::accounts(data).get(usize::from(i)) else {
                return message(&row.label, "That account is gone. Open the provider again.");
            };
            Effect::Auth {
                target,
                owner: Owner::Account {
                    provider: row.id.clone(),
                    account: catalog::text(account, "account").into(),
                    label: catalog::text(account, "label").into(),
                },
                op: if account["status"]["is_authenticated"] == true {
                    AuthOp::Logout
                } else {
                    AuthOp::Start
                },
            }
        }
        Verb::ResetLimits => op(ProviderOp::CheckReset),
        Verb::Remove => Effect::OpenEditor(Box::new(Editor::Confirm {
            title: format!("Remove {}?", row.label),
            body: format!(
                "This signs out of {} on the gateway machine and removes its entry there. Every device paired with the gateway loses the provider.",
                row.label
            ),
            yes: "Yes, remove".into(),
            no: "Keep it".into(),
            effect: Box::new(op(ProviderOp::Remove)),
        })),
    }
}

fn mcp_verb(state: &SettingsState, row: &Row, verb: mcp::Verb) -> Option<Effect> {
    use mcp::Verb;
    let op = |op| Effect::Mcp {
        target: state.target.clone(),
        name: row.id.clone(),
        op,
    };
    let auth = |op| Effect::Auth {
        target: state.target.clone(),
        owner: Owner::Mcp {
            name: row.id.clone(),
            target: state.target.clone(),
        },
        op,
    };
    Some(match verb {
        Verb::Start => op(McpOp::Start),
        Verb::Kill => op(McpOp::Kill),
        Verb::Enable => op(McpOp::Enable(true)),
        Verb::Disable => op(McpOp::Enable(false)),
        Verb::Remove => {
            let inherit = row.data["is_scoped"] == true;
            Effect::OpenEditor(Box::new(Editor::Confirm {
                title: if inherit {
                    format!("Use the inherited {}?", row.label)
                } else {
                    format!("Remove {}?", row.label)
                },
                body: if inherit {
                    "This removes the override of this scope.".into()
                } else {
                    "This removes the server from the gateway configuration.".into()
                },
                yes: if inherit {
                    "Use inherited"
                } else {
                    "Yes, remove"
                }
                .into(),
                no: "Keep it".into(),
                effect: Box::new(op(McpOp::Remove)),
            }))
        }
        Verb::Auth => auth(AuthOp::Start),
        Verb::Logout => auth(AuthOp::Logout),
        Verb::Details => message(&row.label, mcp::details(&row.data).join("\n")),
        Verb::Edit => Effect::OpenEditor(Box::new(Editor::McpForm {
            row: row.clone(),
            form: mcp::Form::from_row(&row.data),
        })),
    })
}

fn action(state: &mut SettingsState, row: &Row) -> Effect {
    if row
        .button
        .as_ref()
        .is_some_and(|button| button.id == "extensions-reload")
    {
        return Effect::ReloadExtensions {
            target: state.target.clone(),
            session: state.session.clone(),
        };
    }
    if row.locked.is_none() {
        if row.kind == Kind::Local && row.id != "theme_name" {
            let value = json!(
                !state
                    .preferences
                    .get(&row.id)
                    .and_then(Value::as_bool)
                    .unwrap_or(false)
            );
            state.preferences.insert(row.id.clone(), value.clone());
            return Effect::SavePreference {
                key: row.id.clone(),
                value,
            };
        }
        if row.kind == Kind::Gateway && row.data["type"] == "boolean" {
            return Effect::ChangeSetting {
                target: state.target.clone(),
                id: row.id.clone(),
                action: "toggle",
                value: None,
                expected: None,
                secret: false,
            };
        }
    }
    Effect::OpenEditor(Box::new(editor(row, state)))
}

fn set(state: &mut SettingsState, row: &Row, value: Value) -> Option<Effect> {
    if row.locked.is_some() {
        return None;
    }
    if row.kind == Kind::Local {
        state.preferences.insert(row.id.clone(), value.clone());
        return Some(Effect::SavePreference {
            key: row.id.clone(),
            value,
        });
    }
    let ty = &row.data["type"];
    let secret = row.data["editor"] == "secret";
    if (ty == "enum"
        && (row.data["value"] == value || !presets::list(&row.data, "choices").contains(&value)))
        || (secret && value.as_str().is_none_or(|s| s.trim().is_empty()))
    {
        return None;
    }
    let expected = (!secret
        && ty != "enum"
        && !matches!(row.data["editor"].as_str(), Some("models" | "presets")))
    .then(|| row.data["value"].clone());
    Some(Effect::ChangeSetting {
        target: state.target.clone(),
        id: row.id.clone(),
        action: "value",
        value: Some(value),
        expected,
        secret,
    })
}

fn update_key(state: &mut SettingsState, msg: SettingsMsg) -> Option<Effect> {
    let shown = state.shown();
    let selected = state.selected;
    match msg {
        SettingsMsg::Home => state.selected = first_selectable(&shown),
        SettingsMsg::End => {
            state.selected = shown
                .iter()
                .rposition(|r| r.selectable())
                .unwrap_or_default()
        }
        SettingsMsg::Up => {
            state.selected = shown
                .iter()
                .take(selected)
                .rposition(|r| r.selectable())
                .unwrap_or(selected)
        }
        SettingsMsg::Down => {
            state.selected = shown
                .iter()
                .enumerate()
                .skip(selected + 1)
                .find_map(|(i, r)| r.selectable().then_some(i))
                .unwrap_or(selected)
        }
        SettingsMsg::PageDown | SettingsMsg::PageUp => {
            let p = plan(
                &shown,
                selected,
                state.metrics,
                state.scroll,
                state.toc_scroll,
            );
            let options: Vec<_> = p
                .entries
                .iter()
                .enumerate()
                .filter(|(_, r)| {
                    matches!(r.part, Part::Option | Part::Section) && shown[r.index].selectable()
                })
                .collect();
            let visual = options
                .iter()
                .find(|(_, r)| r.index == selected)
                .map_or(0, |(i, _)| *i);
            let found = if matches!(msg, SettingsMsg::PageDown) {
                options
                    .iter()
                    .find(|(i, _)| *i >= visual + p.visible)
                    .or_else(|| options.last())
            } else {
                options
                    .iter()
                    .rev()
                    .find(|(i, _)| *i <= visual.saturating_sub(p.visible))
                    .or_else(|| options.first())
            };
            if let Some((_, entry)) = found {
                state.selected = entry.index;
            }
        }
        SettingsMsg::Left => {
            let group = shown
                .iter()
                .take(selected + 1)
                .rfind(|r| r.row.kind == Kind::Section);
            if let Some(group) = group.filter(|r| r.fold == Fold::Open) {
                let label = group.row.label.clone();
                state.folded.insert(label.clone());
                state.refocus(Some(&label));
            }
        }
        SettingsMsg::Right | SettingsMsg::Enter => {
            let row = shown.get(selected)?;
            let row_ref = row.row;
            if row.fold == Fold::Closed {
                let label = row_ref.label.clone();
                state.folded.remove(&label);
                state.refocus(Some(&label));
            } else if row.selectable() && matches!(msg, SettingsMsg::Enter) {
                return Some(action(state, &row_ref.clone()));
            }
        }
        _ => (),
    }
    None
}

fn request(state: &SettingsState) -> Effect {
    Effect::ReadInventory {
        target: state.target.clone(),
        session: state.session.clone(),
    }
}

pub fn update(state: &mut SettingsState, msg: SettingsMsg) -> Vec<Effect> {
    let effect = match msg {
        SettingsMsg::Open {
            target,
            session,
            focus,
        } => {
            if state.target != target || state.session != session {
                state.rows.clear();
                state.display_label = None;
            }
            state.open = true;
            state.loading = true;
            state.dragging_scrollbar = false;
            state.down = None;
            state.target = target;
            state.session = session;
            state.query.clear();
            state.folded.clear();
            state.scroll = 0;
            state.toc_scroll = 0;
            state.focus = focus;
            state.refocus(state.focus.clone().as_deref());
            Some(request(state))
        }
        SettingsMsg::Inventory {
            target,
            session,
            inventory,
        } => {
            if state.target == target && state.session == session {
                state.loading = false;
                let groups = inventory.get("groups").unwrap_or(&inventory);
                state.replace_rows(catalog::project(groups, target.scope() != "global"));
            }
            None
        }
        SettingsMsg::Loaded {
            target,
            session,
            catalog,
            mcp,
            router,
        } => {
            if state.target == target && state.session == session {
                state.loading = false;
                let rows = catalog::assemble(
                    &catalog,
                    &target,
                    mcp.as_ref(),
                    router.as_ref().map(Result::as_ref),
                );
                if let Some(label) = catalog["label"].as_str().filter(|s| !s.is_empty()) {
                    // Read the label for display without changing request identity.
                    state.display_label = Some(label.to_owned());
                }
                state.replace_rows(rows);
            }
            None
        }
        SettingsMsg::InventoryFailed {
            target,
            session,
            message,
        } => {
            if state.target == target && state.session == session {
                state.loading = false;
                state.rows.retain(|r| r.id != "settings-load-error");
                let mut r = Row::new(Kind::Info, "settings-load-error", "Settings unavailable");
                r.description = message;
                r.bad = true;
                state.rows.push(r);
            }
            None
        }
        SettingsMsg::Reload => state.open.then(|| request(state)),
        SettingsMsg::Resize {
            width,
            height,
            indent,
        } => {
            state.metrics = Metrics {
                width,
                height,
                indent,
            };
            None
        }
        SettingsMsg::Escape => {
            if state.query.trim().is_empty() {
                state.open = false;
                Some(Effect::Close)
            } else {
                state.query.clear();
                state.selected = 0;
                state.scroll = 0;
                None
            }
        }
        SettingsMsg::Search(c) => {
            if !c.is_control() {
                state.query.push(c);
                state.selected = 0;
                state.scroll = 0;
            }
            None
        }
        SettingsMsg::Backspace => {
            if state.query.pop().is_some() {
                state.selected = 0;
                state.scroll = 0;
            }
            None
        }
        SettingsMsg::MouseDown(pos) => {
            state.dragging_scrollbar = false;
            state.down = if seek_scrollbar(state, i32::from(pos.y), Some(usize::from(pos.x))) {
                None
            } else {
                hit(state, pos)
            };
            None
        }
        SettingsMsg::MouseDrag(y) => {
            state.down = None;
            if state.dragging_scrollbar {
                seek_scrollbar(state, y, None);
            }
            None
        }
        SettingsMsg::MouseUp(_) if std::mem::take(&mut state.dragging_scrollbar) => None,
        SettingsMsg::MouseUp(pos) => {
            let candidate = hit(state, pos);
            if let Some(click) = state
                .down
                .take()
                .filter(|pressed| Some(pressed) == candidate.as_ref())
            {
                let (index, fold, to_left) = match click {
                    Hit::Row(index) | Hit::Button(index) => (index, false, false),
                    Hit::Fold(index) => (index, true, false),
                    Hit::Toc(index) => (index, true, true),
                };
                let shown = state.shown();
                let row = shown.get(index).map(|r| (r.row.clone(), r.fold));
                if let Some((row, current)) = row {
                    if fold {
                        if !to_left && current == Fold::Open {
                            state.folded.insert(row.label.clone());
                        } else {
                            state.folded.remove(&row.label);
                        }
                        state.refocus(Some(&row.label));
                        None
                    } else {
                        state.selected = index;
                        Some(action(state, &row))
                    }
                } else {
                    None
                }
            } else {
                None
            }
        }
        SettingsMsg::Submit { row, value } => {
            if row.kind == Kind::Provider && row.data["add_account"] == true {
                let label = value.trim();
                Some(if label.is_empty() || label.contains(['/', '@']) {
                    message(
                        &row.label,
                        "Enter a label without / or @, such as work or private.",
                    )
                } else {
                    Effect::Provider {
                        target: state.target.clone(),
                        id: row.id.clone(),
                        op: ProviderOp::AddAccount {
                            label: label.into(),
                        },
                    }
                })
            } else if row.data["type"] == "number" {
                let number = value
                    .trim()
                    .parse::<i64>()
                    .ok()
                    .map(|v| json!(v))
                    .or_else(|| {
                        value
                            .trim()
                            .parse::<f64>()
                            .ok()
                            .filter(|v| v.is_finite())
                            .map(|v| json!(v))
                    });
                match number {
                    Some(n) => set(state, &row, n),
                    None => Some(Effect::OpenEditor(Box::new(Editor::Message {
                        title: "Invalid number".into(),
                        body: "Enter a finite number. Your text is kept.".into(),
                    }))),
                }
            } else {
                set(state, &row, json!(value))
            }
        }
        SettingsMsg::SetValue { row, value } => set(state, &row, value),
        SettingsMsg::ReplaceSecret { row } => {
            (row.data["editor"] == "secret" && row.locked.is_none()).then(|| {
                Effect::OpenEditor(Box::new(Editor::Text {
                    row: *row,
                    initial: String::new(),
                    secret: true,
                }))
            })
        }
        SettingsMsg::Inherit { row } => {
            (row.locked.is_none() && row.kind == Kind::Gateway).then(|| Effect::ChangeSetting {
                target: state.target.clone(),
                id: row.id,
                action: "inherit",
                value: None,
                expected: None,
                secret: row.data["editor"] == "secret",
            })
        }
        SettingsMsg::ProviderVerb { row, verb } => Some(provider_verb(state, &row, verb)),
        SettingsMsg::McpVerb { row, verb } => mcp_verb(state, &row, verb),
        SettingsMsg::Thinking {
            row,
            setting,
            value,
        } => Some(Effect::Provider {
            target: state.target.clone(),
            id: row.id,
            op: ProviderOp::Thinking { setting, value },
        }),
        SettingsMsg::SaveMcp { row, form } => Some(match form.write(&row.id) {
            Ok(write) => Effect::Mcp {
                target: state.target.clone(),
                name: row.id.clone(),
                op: McpOp::Edit(write),
            },
            // The typed values are lost. Open Edit again to change them.
            Err(problem) => message(format!("{}: not saved", row.label), problem),
        }),
        SettingsMsg::Run(effect) => Some(*effect),
        msg => update_key(state, msg),
    };
    state.normalize();
    effect.into_iter().collect()
}
