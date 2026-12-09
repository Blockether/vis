//! Compose terminal chrome and route input through the last complete frame.

pub(crate) mod app_field;
pub(crate) mod attachment_keys;
pub(crate) mod automations;
pub mod compose;
mod fold_labels;
pub mod footer;
mod global_apps;
pub mod header;
pub mod help;
pub mod hit;
pub mod last_limits;
pub(crate) mod layers;
pub mod layout;
pub(crate) mod live_keys;
pub mod model_keys;
pub mod paint;
mod palette;
pub(crate) use fold_labels::{register_queue, register_transcript_hit};
pub(crate) mod palette_action;
pub mod paths;
mod prefix;
pub(crate) mod queue;
pub mod runtime;
pub(crate) mod session_apps;
mod settings_editor;
mod surfaces;
mod team_keys;
mod transfer;
pub(crate) mod viewport;

use crate::composer::keymap::{BUILTIN, Keymap};
use crossterm::event::{
    Event, KeyCode, KeyEvent, KeyEventKind, KeyModifiers, MouseButton, MouseEvent, MouseEventKind,
};
use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
    style::Color,
};
use vis_tui_theme::Palette;
use vis_tui_width::width;

use footer::Footer;
use header::Header;
use hit::{Action, HitMap};
use layout::{Heights, Layout, Slot};
use paint::{Chrome, fill, ink, row, text};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Focus {
    Sidebar,
    #[default]
    Chat,
    Panel,
}

#[derive(Debug, Default)]
pub struct ShellState {
    pub focus: Focus,
    pub pointer: Option<Position>,
    pub session_picker: bool,
    pub frame: FrameMeta,
    pub drag_origin: Option<Slot>,
    pub pointer_press: Option<PointerPress>,
}

#[derive(Debug)]
pub enum PointerPress {
    Activated,
    TranscriptControl(MouseEvent, Action),
}

fn on_transcript_release(action: &Action) -> bool {
    use crate::transcript::Target;
    matches!(
        action,
        Action::Transcript(
            Target::Toggle(_)
                | Target::Copy(_)
                | Target::CopyActivity(_)
                | Target::ActivityPage { .. }
        )
    )
}

#[derive(Debug, Default)]
pub struct FrameMeta {
    pub layout: Layout,
    pub hits: HitMap,
    pub cursor: Option<Position>,
    pub dialog: Option<crate::dialogs::Painted>,
    pub overlay_active: bool,
    pub sidebar_active: bool,
    pub panel_active: bool,
}

#[derive(Debug)]
pub enum ShellMsg {
    Painted(FrameMeta),
    Input(Event),
}

#[derive(Debug, PartialEq, Eq)]
pub enum Effect {
    Repaint,
    Resize,
    Activate(Action),
    Input(Slot, Event),
}

fn focus_slot(focus: Focus) -> Slot {
    match focus {
        Focus::Sidebar => Slot::Sidebar,
        Focus::Chat => Slot::Composer,
        Focus::Panel => Slot::Panel,
    }
}

pub fn update(state: &mut ShellState, message: ShellMsg) -> Vec<Effect> {
    match message {
        ShellMsg::Painted(frame) => {
            if (state.focus == Focus::Sidebar && !frame.sidebar_active)
                || (state.focus == Focus::Panel && !frame.panel_active)
            {
                state.focus = Focus::Chat;
            }
            if frame.overlay_active {
                state.drag_origin = None;
                state.pointer_press = None;
            }
            state.frame = frame;
            Vec::new()
        }
        ShellMsg::Input(Event::Resize(_, _)) => vec![Effect::Resize],
        ShellMsg::Input(Event::FocusLost) => {
            state.pointer = None;
            state.drag_origin = None;
            state.pointer_press = None;
            vec![Effect::Repaint]
        }
        ShellMsg::Input(Event::Key(key)) => route_key(state, key),
        ShellMsg::Input(Event::Mouse(mouse)) if state.frame.overlay_active => {
            if mouse.kind == MouseEventKind::Moved {
                state.pointer = Some(Position::new(mouse.column, mouse.row));
            }
            vec![Effect::Input(Slot::Overlay, Event::Mouse(mouse))]
        }
        ShellMsg::Input(Event::Mouse(mouse)) => {
            let pos = Position::new(mouse.column, mouse.row);
            let slot = state.frame.layout.at(pos).unwrap_or(Slot::Transcript);
            let mut effects = Vec::new();
            if mouse.kind == MouseEventKind::Moved {
                let old = state.pointer.replace(pos);
                if old.and_then(|p| state.frame.hits.hit(p)) != state.frame.hits.hit(pos) {
                    effects.push(Effect::Repaint);
                }
            }
            let left = MouseButton::Left;
            if mouse.kind == MouseEventKind::Up(left) {
                if let Some(origin) = state.drag_origin.take() {
                    effects.push(Effect::Input(origin, Event::Mouse(mouse)));
                    return effects;
                }
                match state.pointer_press.take() {
                    Some(PointerPress::Activated) => return effects,
                    Some(PointerPress::TranscriptControl(down, action)) => {
                        if (down.column, down.row) == (mouse.column, mouse.row) {
                            effects.push(Effect::Activate(action));
                        } else {
                            // Some terminals report no intermediate drag event.
                            effects.push(Effect::Input(Slot::Transcript, Event::Mouse(down)));
                            effects.push(Effect::Input(Slot::Transcript, Event::Mouse(mouse)));
                        }
                        return effects;
                    }
                    None => {
                        if let Some(region) = state.frame.hits.hit(pos) {
                            if region.enabled {
                                effects.push(Effect::Activate(region.action.clone()));
                            }
                            return effects;
                        }
                    }
                }
            }
            if mouse.kind == MouseEventKind::Drag(left) {
                if let Some(PointerPress::TranscriptControl(down, _)) = &state.pointer_press {
                    if (down.column, down.row) == (mouse.column, mouse.row) {
                        return effects;
                    }
                    effects.push(Effect::Input(Slot::Transcript, Event::Mouse(*down)));
                    state.drag_origin = Some(Slot::Transcript);
                    state.pointer_press = None;
                }
                if let Some(origin) = state.drag_origin {
                    effects.push(Effect::Input(origin, Event::Mouse(mouse)));
                    return effects;
                }
            }
            if matches!(mouse.kind, MouseEventKind::Down(_)) {
                state.drag_origin = None;
                state.pointer_press = None;
                if let Some(region) = state.frame.hits.hit(pos) {
                    if mouse.kind == MouseEventKind::Down(left) {
                        // The reference handles table rows only on an unpaired release.
                        if !region.enabled
                            || matches!(
                                region.action,
                                Action::Transcript(crate::transcript::Target::Table { .. })
                            )
                        {
                            state.pointer_press = Some(PointerPress::Activated);
                        } else if on_transcript_release(&region.action) {
                            state.pointer_press = Some(PointerPress::TranscriptControl(
                                mouse,
                                region.action.clone(),
                            ));
                        } else {
                            effects.push(Effect::Activate(region.action.clone()));
                            state.pointer_press = Some(PointerPress::Activated);
                        }
                    }
                    return effects;
                }
                if mouse.kind == MouseEventKind::Down(left) && slot == Slot::Transcript {
                    state.drag_origin = Some(slot);
                }
                let focus = match slot {
                    Slot::Sidebar => Focus::Sidebar,
                    Slot::Panel => Focus::Panel,
                    _ => Focus::Chat,
                };
                if focus != state.focus {
                    state.focus = focus;
                    effects.push(Effect::Repaint);
                }
            }
            if slot == Slot::Sidebar
                && matches!(
                    mouse.kind,
                    MouseEventKind::ScrollUp | MouseEventKind::ScrollDown
                )
                && state.focus != Focus::Sidebar
            {
                state.focus = Focus::Sidebar;
                effects.push(Effect::Repaint);
            }
            effects.push(Effect::Input(slot, Event::Mouse(mouse)));
            effects
        }
        ShellMsg::Input(event) => vec![Effect::Input(
            if state.frame.overlay_active {
                Slot::Overlay
            } else {
                focus_slot(state.focus)
            },
            event,
        )],
    }
}

fn route_key(state: &mut ShellState, key: KeyEvent) -> Vec<Effect> {
    if key.kind == KeyEventKind::Release {
        return Vec::new();
    }
    if state.frame.overlay_active {
        return vec![Effect::Input(Slot::Overlay, Event::Key(key))];
    }
    if (key.code, key.modifiers) == (KeyCode::Char('o'), KeyModifiers::CONTROL) {
        return cycle_focus(state)
            .then_some(Effect::Repaint)
            .into_iter()
            .collect();
    }
    vec![Effect::Input(focus_slot(state.focus), Event::Key(key))]
}

fn cycle_focus(state: &mut ShellState) -> bool {
    let available: Vec<_> = [
        (Focus::Sidebar, state.frame.sidebar_active),
        (Focus::Chat, true),
        (Focus::Panel, state.frame.panel_active),
    ]
    .into_iter()
    .filter_map(|(focus, shown)| shown.then_some(focus))
    .collect();
    let i = available
        .iter()
        .position(|&f| f == state.focus)
        .unwrap_or(0);
    let next = available[(i + 1) % available.len()];
    next != std::mem::replace(&mut state.focus, next)
}

#[derive(Default)]
pub struct Model<'a> {
    pub header: Header,
    pub footer: Footer,
    pub zen: bool,
    pub subagent: bool,
    pub loading: bool,
    pub building: bool,
    pub cancelling: bool,
    pub empty: bool,
    pub echo: Option<&'a str>,
    pub waiting: Option<&'a str>,
    pub now_ms: u64,
}

/// The host measures optional feature slots, not the contents of the feature.
/// A registered painter writes only within its rectangle.
pub trait Features {
    fn keymap(&self) -> &Keymap {
        &BUILTIN
    }
    fn size(&self, _slot: Slot, _area: Rect) -> u16 {
        0
    }
    fn shows(&self, _slot: Slot) -> bool {
        false
    }
    fn overlay_preserves_panes(&self) -> bool {
        false
    }

    fn sidebar_overlay(&self) -> bool {
        false
    }

    fn keeps_foreground_under_overlay(&self) -> bool {
        false
    }
    fn foreground(
        &mut self,
        _layout: &Layout,
        _buf: &mut Buffer,
        _hits: &mut HitMap,
        _palette: &dyn Palette,
    ) -> Option<Position> {
        None
    }
    fn paint(
        &mut self,
        _slot: Slot,
        _area: Rect,
        _buf: &mut Buffer,
        _hits: &mut HitMap,
        _palette: &dyn Palette,
    ) -> Option<Position> {
        None
    }
}

impl Features for () {}

pub fn render(
    area: Rect,
    buf: &mut Buffer,
    state: &ShellState,
    model: &Model<'_>,
    features: &mut dyn Features,
    palette: &dyn Palette,
) -> FrameMeta {
    let side = features.shows(Slot::Sidebar);
    let panel_open = features.shows(Slot::Panel);
    let overlay = features.shows(Slot::Overlay);
    let preserve_panes = overlay && features.overlay_preserves_panes();
    let show_panes = !overlay || preserve_panes;
    let sidebar_overlay = overlay && (preserve_panes || features.sidebar_overlay());
    let rail = if side && (!overlay || sidebar_overlay) {
        features.size(Slot::Sidebar, area)
    } else {
        0
    };
    let available = Rect::new(
        area.x + rail,
        area.y,
        area.width.saturating_sub(rail),
        area.height,
    );
    let panel_width = if panel_open && show_panes {
        features.size(Slot::Panel, available).min(available.width)
    } else {
        0
    };
    let docked = available.width.saturating_sub(panel_width) >= 60;
    let (sidebar, base_chat, panel) =
        layout::split_width(area, rail, if docked { panel_width } else { 0 });
    let chat = if model.zen {
        layout::zen_column(base_chat)
    } else {
        base_chat
    };
    let header = if model.zen { 0 } else { header::HEIGHT };
    let footer = if model.zen { 0 } else { footer::HEIGHT };
    let composer = if model.subagent {
        0
    } else if features.shows(Slot::Composer) {
        features.size(Slot::Composer, chat)
    } else {
        3
    };
    let attachments = if model.subagent {
        0
    } else {
        features.size(Slot::Attachments, chat)
    };
    let tray_budget = chat
        .height
        .saturating_sub(header + footer + 2 + composer + attachments + 6);
    let dock = features.size(Slot::Dock, chat).min(tray_budget);
    let queue = features.size(Slot::Queue, chat).min(tray_budget - dock);
    let mut layout = layout::frame(
        chat,
        Heights {
            header,
            dock,
            queue,
            attachments,
            composer,
            footer,
        },
    );
    layout.sidebar = sidebar;
    layout.panel = if docked {
        panel
    } else {
        let transcript = layout.area(Slot::Transcript);
        Rect::new(
            available.right() - panel_width,
            transcript.y,
            panel_width,
            transcript.height,
        )
    };
    layout.overlay = area;

    let mut hits = HitMap::default();
    hits.begin_frame();
    let mut cursor = None;
    fill(buf, area, " ", ink(palette, "text-fg"));
    let transcript = layout.area(Slot::Transcript);
    cursor = features
        .paint(Slot::Transcript, transcript, buf, &mut hits, palette)
        .or(cursor);
    if model.empty {
        render_empty(buf, transcript, model, palette);
    }
    header::render(
        buf,
        layout.area(Slot::Header),
        &model.header,
        model.now_ms,
        &mut Chrome {
            hits: &mut hits,
            pointer: state.pointer,
            palette,
            keymap: features.keymap(),
        },
    );
    for slot in [Slot::Dock, Slot::Queue, Slot::Attachments, Slot::Composer] {
        if features.shows(slot) {
            let next = features.paint(slot, layout.area(slot), buf, &mut hits, palette);
            if slot == Slot::Composer && cursor.is_none() {
                cursor = next;
            }
        } else if slot == Slot::Composer && !model.subagent {
            let next = empty_prompt(buf, layout.area(slot), palette);
            if cursor.is_none() {
                cursor = next;
            }
        }
    }
    let mut chrome = Chrome {
        hits: &mut hits,
        pointer: state.pointer,
        palette,
        keymap: features.keymap(),
    };
    let echo = if model.cancelling {
        Some("Cancelling... please wait")
    } else if model.building {
        Some("Starting session… type now; Enter sends when ready")
    } else if model.loading {
        Some("C-g / Esc cancel")
    } else {
        model.echo
    };
    footer::render_echo(buf, layout.area(Slot::Echo), echo, &mut chrome);
    footer::render(
        buf,
        layout.area(Slot::Footer),
        &model.footer,
        model.now_ms,
        false,
        &mut chrome,
    );
    if !overlay || sidebar_overlay {
        for (slot, focused) in [
            (Slot::Sidebar, state.focus == Focus::Sidebar),
            (Slot::Panel, state.focus == Focus::Panel),
        ] {
            if !layout.area(slot).is_empty() {
                let next = features.paint(slot, layout.area(slot), buf, &mut hits, palette);
                if focused {
                    cursor = next;
                }
            }
        }
        cursor = features
            .foreground(&layout, buf, &mut hits, palette)
            .or(cursor);
        if !layout.sidebar.is_empty() || !layout.panel.is_empty() {
            fade_unfocused(buf, area, &layout, state.focus, palette);
        }
    } else if features.keeps_foreground_under_overlay() {
        features.foreground(&layout, buf, &mut hits, palette);
    }
    if overlay {
        cursor = features.paint(Slot::Overlay, area, buf, &mut hits, palette);
    }
    hits.commit_frame();
    FrameMeta {
        layout,
        hits,
        cursor,
        dialog: None,
        overlay_active: overlay,
        sidebar_active: side,
        panel_active: panel_open,
    }
}

fn fade_unfocused(
    buf: &mut Buffer,
    area: Rect,
    layout: &Layout,
    focus: Focus,
    palette: &dyn Palette,
) {
    fn mix(a: Color, b: Color, percent: u16) -> Color {
        let (Color::Rgb(ar, ag, ab), Color::Rgb(br, bg, bb)) = (a, b) else {
            return a;
        };
        let channel = |a: u8, b: u8| {
            ((u16::from(a) * (100 - percent) + u16::from(b) * percent + 50) / 100) as u8
        };
        Color::Rgb(channel(ar, br), channel(ag, bg), channel(ab, bb))
    }
    let paper = palette.color("terminal-bg").unwrap_or(Color::Reset);
    let ink = palette.color("text-fg").unwrap_or(Color::Reset);
    for pos in buf.area.intersection(area).positions() {
        let owner = if layout.sidebar.contains(pos) {
            Focus::Sidebar
        } else if layout.panel.contains(pos) {
            Focus::Panel
        } else {
            Focus::Chat
        };
        if owner == focus {
            continue;
        }
        let cell = &mut buf[pos];
        let bg = if cell.bg == Color::Reset {
            paper
        } else {
            cell.bg
        };
        let fg = if cell.fg == Color::Reset {
            ink
        } else {
            cell.fg
        };
        cell.fg = mix(fg, bg, 45);
        cell.bg = mix(bg, paper, 25);
    }
}

fn render_empty(buf: &mut Buffer, area: Rect, m: &Model<'_>, palette: &dyn Palette) {
    let style = ink(palette, "text-fg");
    if m.loading && !m.building {
        let frame =
            ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"][(m.now_ms / 100 % 10) as usize];
        let label = format!("{frame}  Loading session…");
        let x = usize::from(area.width).saturating_sub(width(&label)) / 2;
        text(buf, row(area, area.height / 2), x, &label, style);
    } else if let Some(waiting) = m.waiting {
        text(
            buf,
            row(area, area.height.saturating_sub(2)),
            2,
            waiting,
            ink(palette, "dialog-hint"),
        );
    }
}

fn empty_prompt(buf: &mut Buffer, area: Rect, palette: &dyn Palette) -> Option<Position> {
    if area.height < 3 || area.width == 0 {
        return None;
    }
    let style = ink(palette, "border-fg");
    fill(buf, row(area, 0), "─", style);
    fill(buf, row(area, area.height - 1), "─", style);
    fill(
        buf,
        Rect::new(area.x, area.y + 1, area.width, area.height - 2),
        " ",
        paint::colors(palette, "box-fg", "box-bg"),
    );
    Some(Position::new(
        area.x + 2.min(area.width.saturating_sub(1) / 2),
        area.y + 1,
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crossterm::event::{MouseButton, MouseEvent};
    use ratatui::style::Style;

    fn press(state: &mut ShellState, ch: char, modifiers: KeyModifiers) -> Vec<Effect> {
        update(
            state,
            ShellMsg::Input(Event::Key(KeyEvent::new(KeyCode::Char(ch), modifiers))),
        )
    }

    #[test]
    fn focus_cycles_only_through_visible_panes_and_repairs_on_close() {
        let mut state = ShellState::default();
        assert!(press(&mut state, 'o', KeyModifiers::CONTROL).is_empty());
        state.frame.sidebar_active = true;
        state.frame.panel_active = true;
        for focus in [Focus::Panel, Focus::Sidebar, Focus::Chat, Focus::Panel] {
            assert_eq!(
                press(&mut state, 'o', KeyModifiers::CONTROL),
                [Effect::Repaint]
            );
            assert_eq!(state.focus, focus);
        }
        update(&mut state, ShellMsg::Painted(FrameMeta::default()));
        assert_eq!(state.focus, Focus::Chat);
    }

    #[test]
    fn panel_focus_fades_the_chat_once_at_each_width() {
        struct Panel;
        impl Features for Panel {
            fn size(&self, slot: Slot, _: Rect) -> u16 {
                if slot == Slot::Panel { 45 } else { 0 }
            }
            fn shows(&self, slot: Slot) -> bool {
                slot == Slot::Panel
            }
            fn paint(
                &mut self,
                slot: Slot,
                area: Rect,
                buf: &mut Buffer,
                _: &mut HitMap,
                _: &dyn Palette,
            ) -> Option<Position> {
                if matches!(slot, Slot::Panel | Slot::Transcript) {
                    fill(
                        buf,
                        area,
                        "x",
                        Style::default()
                            .fg(Color::Rgb(200, 200, 200))
                            .bg(Color::Rgb(0, 0, 0)),
                    );
                }
                None
            }
        }
        let state = ShellState {
            focus: Focus::Panel,
            ..ShellState::default()
        };
        let theme = vis_tui_theme::Theme::by_id("blockether-dark").unwrap();
        for cols in [80, 120] {
            let area = Rect::new(0, 0, cols, 24);
            let mut buf = Buffer::empty(area);
            let frame = render(area, &mut buf, &state, &Model::default(), &mut Panel, theme);
            let transcript = frame.layout.area(Slot::Transcript);
            let panel = frame.layout.area(Slot::Panel);
            assert_eq!(
                buf[(transcript.x, transcript.y)].fg,
                Color::Rgb(110, 110, 110)
            );
            assert_eq!(buf[(panel.x, panel.y)].fg, Color::Rgb(200, 200, 200));
        }
    }

    #[test]
    fn sends_drag_release_to_transcript_when_pointer_leaves_it() {
        use crossterm::event::{MouseButton, MouseEvent};
        let mut state = ShellState::default();
        state.frame.layout = layout::frame(
            Rect::new(0, 0, 30, 20),
            Heights {
                composer: 3,
                ..Heights::default()
            },
        );
        let mut mouse = |kind, row| {
            let event = Event::Mouse(MouseEvent {
                kind,
                column: 3,
                row,
                modifiers: KeyModifiers::NONE,
            });
            assert_eq!(
                update(&mut state, ShellMsg::Input(event.clone())),
                vec![Effect::Input(Slot::Transcript, event)]
            );
        };
        mouse(MouseEventKind::Down(MouseButton::Left), 2);
        mouse(MouseEventKind::Drag(MouseButton::Left), 18);
        mouse(MouseEventKind::Up(MouseButton::Left), 18);
        assert!(state.drag_origin.is_none());
    }

    #[test]
    fn modal_preempts_chrome_keys_and_mouse() {
        let mut state = ShellState::default();
        state.frame.overlay_active = true;
        state.frame.sidebar_active = true;
        let key = KeyEvent::new(KeyCode::Char('o'), KeyModifiers::CONTROL);
        assert_eq!(
            press(&mut state, 'o', KeyModifiers::CONTROL),
            [Effect::Input(Slot::Overlay, Event::Key(key))]
        );
        assert_eq!(state.focus, Focus::Chat);
        let click = Event::Mouse(MouseEvent {
            kind: MouseEventKind::Down(MouseButton::Left),
            column: 0,
            row: 0,
            modifiers: KeyModifiers::NONE,
        });
        assert_eq!(
            update(&mut state, ShellMsg::Input(click.clone())),
            [Effect::Input(Slot::Overlay, click)]
        );
        assert_eq!(state.pointer, None);
        assert_eq!(state.focus, Focus::Chat);
        assert_eq!(
            update(&mut state, ShellMsg::Input(Event::Resize(120, 40))),
            [Effect::Resize]
        );
    }
}
