//! Modal stack, shared chrome and generic dialogs. No terminal or gateway I/O.

#[path = "dialogs/chrome.rs"]
mod chrome;
#[path = "dialogs/components.rs"]
pub mod components;
#[path = "dialogs/generic.rs"]
mod generic;
#[path = "dialogs/picker.rs"]
mod picker;
#[path = "dialogs/session_picker.rs"]
mod session_picker;
#[path = "dialogs/transient.rs"]
pub mod transient;

pub use chrome::{
    Chord, Chrome, HostOptions, Layout, Metrics, Region, fit_hint_pairs, hint_width,
    keep_last_hint, measure_dialog, page_selected_index, render_dialog_host, visible_window_start,
};
pub use generic::{Confirm, Table, TextInput, TextView};
pub use picker::{
    Command, CommandWhen, Item, PickMode, Picker, PickerOptions, command_palette, filter_items,
};
pub use session_picker::SessionPicker;

use crossterm::event::{
    KeyCode, KeyEvent, KeyEventKind, KeyModifiers, MouseButton, MouseEvent, MouseEventKind,
};
use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
};
use vis_tui_theme::Palette;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Key {
    Escape,
    Enter,
    Tab,
    BackTab,
    Left,
    Right,
    Up,
    Down,
    Home,
    End,
    PageUp,
    PageDown,
    Backspace,
    Delete,
    Char { ch: char, ctrl: bool, alt: bool },
    Paste(String),
    Pointer(Pointer),
}

impl From<char> for Key {
    fn from(ch: char) -> Self {
        Self::Char {
            ch,
            ctrl: false,
            alt: false,
        }
    }
}

impl Key {
    pub fn from_terminal(key: KeyEvent) -> Option<Self> {
        if key.kind == KeyEventKind::Release {
            return None;
        }
        let ctrl = key.modifiers.contains(KeyModifiers::CONTROL);
        let alt = key.modifiers.contains(KeyModifiers::ALT);
        Some(match key.code {
            KeyCode::Esc | KeyCode::Char('g') if ctrl || key.code == KeyCode::Esc => Self::Escape,
            KeyCode::Enter => Self::Enter,
            KeyCode::Char('m') if ctrl && !alt => Self::Enter,
            KeyCode::Tab => Self::Tab,
            KeyCode::BackTab => Self::BackTab,
            KeyCode::Left => Self::Left,
            KeyCode::Right => Self::Right,
            KeyCode::Up => Self::Up,
            KeyCode::Down => Self::Down,
            KeyCode::Home => Self::Home,
            KeyCode::End => Self::End,
            KeyCode::PageUp => Self::PageUp,
            KeyCode::PageDown => Self::PageDown,
            KeyCode::Backspace => Self::Backspace,
            KeyCode::Delete => Self::Delete,
            KeyCode::Char(ch) => Self::Char { ch, ctrl, alt },
            _ => return None,
        })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PointerKind {
    Down,
    Up,
    Move,
    Drag,
    Wheel(isize),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Pointer {
    pub point: Position,
    pub kind: PointerKind,
}

impl Pointer {
    pub fn from_terminal(mouse: MouseEvent) -> Option<Self> {
        let kind = match mouse.kind {
            MouseEventKind::Down(MouseButton::Left) => PointerKind::Down,
            MouseEventKind::Up(MouseButton::Left) => PointerKind::Up,
            MouseEventKind::Moved => PointerKind::Move,
            MouseEventKind::Drag(MouseButton::Left) => PointerKind::Drag,
            MouseEventKind::ScrollUp => PointerKind::Wheel(-1),
            MouseEventKind::ScrollDown => PointerKind::Wheel(1),
            _ => return None,
        };
        Some(Self {
            point: Position::new(mouse.column, mouse.row),
            kind,
        })
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum Dialog {
    Picker(Picker),
    Input(TextInput),
    Confirm(Confirm),
    Text(TextView),
    Table(Table),
    Sessions(SessionPicker),
    Transient(transient::Transient),
    /// A feature paints its content and handles its own messages. The host owns the stack.
    Custom,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Modal {
    pub id: String,
    pub title: String,
    pub dialog: Dialog,
    pub host: HostOptions,
    /// Scope to the pane's columns. The shell can update this after a resize.
    pub columns: Option<(u16, u16)>,
}

impl Modal {
    pub fn new(id: impl Into<String>, title: impl Into<String>, dialog: Dialog) -> Self {
        Self {
            id: id.into(),
            title: title.into(),
            dialog,
            host: HostOptions::default(),
            columns: None,
        }
    }

    fn area(&self, area: Rect) -> Rect {
        self.columns.map_or(area, |(x, width)| {
            area.intersection(Rect::new(x, area.y, width, area.height))
        })
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Painted {
    pub cursor: Option<Position>,
    pub footprint: Rect,
    pub close: Rect,
}

impl Painted {
    pub fn with(layout: Layout, cursor: Option<Position>) -> Self {
        Self {
            cursor,
            footprint: layout.footprint,
            close: layout.close,
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct DialogsState {
    stack: Vec<Modal>,
    pub area: Rect,
    pub metrics: Metrics,
}

impl DialogsState {
    pub fn top(&self) -> Option<&Modal> {
        self.stack.last()
    }
    pub(crate) fn top_mut(&mut self) -> Option<&mut Modal> {
        self.stack.last_mut()
    }
    pub fn is_active(&self) -> bool {
        !self.stack.is_empty()
    }
    pub fn layers(&self) -> impl Iterator<Item = &Modal> {
        self.stack.iter()
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum DialogResult {
    Cancelled,
    Closed,
    Item(Item),
    Items(Vec<Item>),
    Confirmed(bool),
    Text(String),
    Row(Vec<String>),
    Transient {
        action: String,
        state: transient::BandState,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub enum Effect {
    Finished {
        id: String,
        result: DialogResult,
    },
    RefreshText {
        id: String,
    },
    QueryChanged {
        id: String,
        query: String,
    },
    CustomKey {
        id: String,
        key: Key,
    },
    InvalidOption {
        id: String,
        error: transient::Invalid,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub enum DialogsMsg {
    Open(Modal),
    Close(DialogResult),
    Key(Key),
    /// Route a pointer from the latest paint so close only captures its own hit target.
    Pointer {
        pointer: Pointer,
        painted: Painted,
    },
    Resize(Rect),
    SetColumns {
        id: String,
        columns: Option<(u16, u16)>,
    },
    RefreshText {
        id: String,
        lines: Vec<String>,
    },
    QueryItems {
        id: String,
        query: String,
        items: Vec<Item>,
    },
    SetOption {
        id: String,
        option: String,
        value: String,
    },
}

pub fn update(state: &mut DialogsState, message: DialogsMsg) -> Vec<Effect> {
    match message {
        DialogsMsg::Open(modal) => state.stack.push(modal),
        DialogsMsg::Close(result) => return finish(state, result),
        DialogsMsg::Key(key) => return route_key(state, key),
        DialogsMsg::Pointer { pointer, painted } => {
            let is_close = painted.close.contains(pointer.point);
            if let Some(top) = state.stack.last_mut() {
                top.host.close_hover = is_close;
            }
            if is_close && pointer.kind == PointerKind::Up {
                return finish(state, DialogResult::Cancelled);
            }
            return route_key(state, Key::Pointer(pointer));
        }
        DialogsMsg::Resize(area) => state.area = area,
        DialogsMsg::SetColumns { id, columns } => {
            if let Some(modal) = state.stack.iter_mut().rfind(|m| m.id == id) {
                modal.columns = columns;
            }
        }
        DialogsMsg::RefreshText { id, lines } => {
            if let Some(Dialog::Text(view)) = state
                .stack
                .iter_mut()
                .rfind(|m| m.id == id)
                .map(|m| &mut m.dialog)
            {
                view.lines = lines;
            }
        }
        DialogsMsg::SetOption { id, option, value } => {
            if let Some(Dialog::Transient(band)) = state
                .stack
                .iter_mut()
                .rfind(|m| m.id == id)
                .map(|m| &mut m.dialog)
                && let Err(error) = band.set_option(&option, value)
            {
                return vec![Effect::InvalidOption { id, error }];
            }
        }
        DialogsMsg::QueryItems { id, query, items } => {
            if let Some(Dialog::Picker(picker)) = state
                .stack
                .iter_mut()
                .rfind(|m| m.id == id)
                .map(|m| &mut m.dialog)
                && picker.query == query
            {
                picker.set_query_items(items);
            }
        }
    }
    for layer in &mut state.stack {
        let area = layer.area(state.area);
        if let Dialog::Picker(picker) = &mut layer.dialog {
            picker.reconcile(area, layer.host, state.metrics);
        }
    }
    Vec::new()
}

fn route_key(state: &mut DialogsState, key: Key) -> Vec<Effect> {
    let Some(top) = state.stack.last_mut() else {
        return Vec::new();
    };
    let area = top.area(state.area);
    let host = top.host;
    let metrics = state.metrics;
    let result = match &mut top.dialog {
        Dialog::Picker(picker) => {
            let previous = picker.query.clone();
            let result = picker.key(area, host, metrics, key);
            if previous != picker.query {
                return vec![Effect::QueryChanged {
                    id: top.id.clone(),
                    query: picker.query.clone(),
                }];
            }
            result
        }
        Dialog::Input(input) => input.key(key),
        Dialog::Confirm(confirm) => confirm.key(key),
        Dialog::Text(view) => match view.key(area, host, metrics, key) {
            generic::ViewOutcome::Stay => None,
            generic::ViewOutcome::Close => Some(DialogResult::Closed),
            generic::ViewOutcome::Refresh => {
                return vec![Effect::RefreshText { id: top.id.clone() }];
            }
        },
        Dialog::Table(table) => table.key(area, host, metrics, key),
        Dialog::Sessions(picker) => picker.key(area, host, metrics, key),
        Dialog::Transient(band) => match band.key(key) {
            Ok(result) => result,
            Err(error) => {
                return vec![Effect::InvalidOption {
                    id: top.id.clone(),
                    error,
                }];
            }
        },
        Dialog::Custom => {
            return vec![Effect::CustomKey {
                id: top.id.clone(),
                key,
            }];
        }
    };
    result.map_or_else(Vec::new, |result| finish(state, result))
}

fn finish(state: &mut DialogsState, result: DialogResult) -> Vec<Effect> {
    state.stack.pop().map_or_else(Vec::new, |modal| {
        vec![Effect::Finished {
            id: modal.id,
            result,
        }]
    })
}

/// Paint after the shell has painted a fresh host frame. The parent stack is painted
/// in order, so closing or resizing a layer cannot leave stale cells or an old cursor.
pub fn render(
    area: Rect,
    buffer: &mut Buffer,
    state: &DialogsState,
    palette: &dyn Palette,
) -> Option<Painted> {
    render_with(area, buffer, state, palette, |_, _, _, _| None)
}

/// Draw the common hint bar for a feature-owned dialog.
pub fn render_hint_bar(
    layout: Layout,
    buffer: &mut Buffer,
    palette: &dyn Palette,
    hints: &[Chord<'_>],
) {
    chrome::Paint::new(buffer, layout.bounds, palette).hint_bar(
        layout.left(),
        layout.hint_row,
        layout.inner(),
        hints,
    );
}

/// Paint a mixed generic and feature-owned stack. The callback paints custom content
/// after its chrome and returns its cursor. It is not called for generic layers.
pub fn render_with(
    area: Rect,
    buffer: &mut Buffer,
    state: &DialogsState,
    palette: &dyn Palette,
    mut custom: impl FnMut(&Modal, Layout, &mut Buffer, &dyn Palette) -> Option<Position>,
) -> Option<Painted> {
    state
        .stack
        .iter()
        .map(|modal| render_layer(area, buffer, modal, state.metrics, palette, &mut custom))
        .last()
}

/// Paint the top dialog over a feature that already drew its own surface.
pub(crate) fn render_top(
    area: Rect,
    buffer: &mut Buffer,
    state: &DialogsState,
    palette: &dyn Palette,
) -> Option<Painted> {
    state.top().map(|modal| {
        render_layer(
            area,
            buffer,
            modal,
            state.metrics,
            palette,
            &mut |_, _, _, _| None,
        )
    })
}

fn render_layer(
    area: Rect,
    buffer: &mut Buffer,
    modal: &Modal,
    metrics: Metrics,
    palette: &dyn Palette,
    custom: &mut impl FnMut(&Modal, Layout, &mut Buffer, &dyn Palette) -> Option<Position>,
) -> Painted {
    let area = modal.area(area);
    let host = modal.host;
    let title = &modal.title;
    match &modal.dialog {
        Dialog::Picker(picker) => picker.render(area, buffer, title, host, metrics, palette),
        Dialog::Input(input) => input.render(area, buffer, title, host, metrics, palette),
        Dialog::Confirm(confirm) => confirm.render(area, buffer, title, host, metrics, palette),
        Dialog::Text(view) => view.render(area, buffer, title, host, metrics, palette),
        Dialog::Table(table) => table.render(area, buffer, title, host, metrics, palette),
        Dialog::Sessions(picker) => picker.render(area, buffer, title, host, metrics, palette),
        Dialog::Transient(band) => band.render(area, buffer, title, host, metrics, palette),
        Dialog::Custom => {
            let layout = render_dialog_host(area, buffer, title, host, metrics, palette);
            Painted::with(layout, custom(modal, layout, buffer, palette))
        }
    }
}

/// An optional snapshot for hosts that repaint only part of the frame. Restore the
/// previous claimed rectangle before claiming another, and discard it after resize.
#[derive(Clone, Debug)]
pub struct Backdrop {
    cells: Buffer,
    cursor: Option<Position>,
    footprint: Rect,
}

impl Backdrop {
    pub fn capture(cells: &Buffer, cursor: Option<Position>) -> Self {
        Self {
            cells: cells.clone(),
            cursor,
            footprint: Rect::ZERO,
        }
    }
    pub fn claim(&mut self, cells: &mut Buffer, footprint: Rect) {
        if !self.restore(cells) {
            *self = Self::capture(cells, None);
        }
        self.footprint = footprint.intersection(cells.area);
    }
    pub fn finish(self, cells: &mut Buffer) -> Option<Position> {
        if self.restore(cells) {
            self.cursor
        } else {
            None
        }
    }
    pub fn restore(&self, cells: &mut Buffer) -> bool {
        if self.cells.area != cells.area {
            return false;
        }
        for p in self.footprint.positions() {
            cells[p] = self.cells[p].clone();
        }
        true
    }
    pub fn invalidate(&mut self, cells: &Buffer) {
        *self = Self::capture(cells, None);
    }
}
