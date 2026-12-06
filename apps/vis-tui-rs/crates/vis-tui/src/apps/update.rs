//! Foreground app transitions. The host executes all returned effects.

use crossterm::event::{
    KeyCode, KeyEvent, KeyEventKind, KeyModifiers as Mod, MouseButton, MouseEventKind,
};
use serde_json::{Value, json};

use super::{
    AppsMsg, AppsState, Effect, Focus, Geometry, Outcome, Placement, ReviewEditor, Save, Send,
    Side, Status, Target,
    diff::{self, Kind},
    geometry, log, map,
    model::{draft_action, find_node, flag, items, nodes, pending_drafts, submit_action, text},
    paint::{self, HitKind},
    plan,
};
use crate::{
    composer::{
        editor::{Edit, Editor},
        keymap,
    },
    live_views::layout::Control,
    media::picture::PicturePanel,
};

const GONE: &str = "The canvas item is gone. The comment stays here.";

pub fn update(state: &mut AppsState, msg: AppsMsg) -> Vec<Effect> {
    let mut effects = Vec::new();
    match msg {
        AppsMsg::Open { view, placement } => {
            let id = text(&view, "id").to_owned();
            if Status::from_wire(&view) != Status::Stale {
                if placement == Placement::Sidebar
                    && state.placement == placement
                    && state.view.as_ref().is_some_and(|v| text(v, "id") == id)
                {
                    close(state, &mut effects);
                } else {
                    let next = AppsState {
                        area: state.area,
                        metrics: state.metrics,
                        now_ms: state.now_ms,
                        request: state.request,
                        utc_offset_seconds: state.utc_offset_seconds,
                        log_in_chat: state.log_in_chat,
                        placement,
                        ..AppsState::default()
                    };
                    *state = next;
                    if Status::from_wire(&view) == Status::Away || flag(&view, "is_summary") {
                        effects.push(Effect::OpenOwner(id));
                    }
                    state.view = Some(view);
                    reconcile(state);
                }
            }
        }
        AppsMsg::Sync(view) => {
            if let Some(current) = &state.view
                && current["id"] == view["id"]
                && takes_sync(current, &view)
            {
                let same_seq = current["seq"] == view["seq"];
                if !same_seq {
                    state
                        .dismissed
                        .retain(|id| find_node(&view, id).is_some_and(|n| flag(n, "is_open")));
                }
                state.view = Some(view);
                reconcile(state);
            }
        }
        AppsMsg::OpenCanvasMap(id) => {
            let geom = geometry(state.area, state);
            if let Some(node) = state
                .view
                .as_ref()
                .and_then(|view| find_node(view, &id))
                .filter(|n| n["type"] == "canvas")
            {
                state.map = Some(map::initial(node, None, map::size(&geom)));
            }
        }
        AppsMsg::Close => close(state, &mut effects),
        AppsMsg::Resize { area, metrics } => {
            state.area = area;
            state.metrics = metrics;
            reconcile(state);
        }
        AppsMsg::Tick(now) => state.now_ms = now,
        AppsMsg::LocalTimeOffset(offset) => state.utc_offset_seconds = Some(offset),
        AppsMsg::Saved { request, outcome } => saved(state, request, &outcome),
        AppsMsg::Sent { request, outcome } => sent(state, request, &outcome),
        AppsMsg::SendKey(key) => send(state, key, &mut effects),
        AppsMsg::Paste(text) => {
            if let Some(editor) = state.editor.as_mut() {
                editor
                    .input
                    .insert(&text.replace("\r\n", "\n").replace('\r', "\n"));
            } else if let Some(query) = state.search.as_mut() {
                query.push_str(&text);
            }
        }
        AppsMsg::Key(key) => {
            if key.kind != KeyEventKind::Release && state.view.is_some() {
                key_event(state, key, &mut effects);
                reconcile(state);
            }
        }
        AppsMsg::Pointer(mouse, count) => {
            let map_open = state.map.is_some() && state.log.is_none();
            if map_open
                && state.editor.is_none()
                && state.key_menu.is_none()
                && state.search.is_none()
                && let Some(area) = paint::hits(state.area, state)
                    .into_iter()
                    .find(|hit| hit.kind == HitKind::Map)
                    .map(|hit| hit.area)
                && let Some(map) = &mut state.map
                && let Some(node) = state
                    .view
                    .as_ref()
                    .and_then(|view| find_node(view, &map.node_id))
                && map::pointer(map, node, area, mouse, count)
            {
                return effects;
            }
            let next = match mouse.kind {
                MouseEventKind::Down(MouseButton::Left) => {
                    AppsMsg::Click(ratatui::layout::Position::new(mouse.column, mouse.row))
                }
                MouseEventKind::ScrollUp if !map_open => AppsMsg::Scroll(-3 * count as isize),
                MouseEventKind::ScrollDown if !map_open => AppsMsg::Scroll(3 * count as isize),
                _ => return effects,
            };
            return update(state, next);
        }
        AppsMsg::Click(at) => {
            if let Some(hit) = paint::hits(state.area, state)
                .into_iter()
                .rev()
                .find(|h| h.area.contains(at))
            {
                match hit.kind {
                    HitKind::Close => {
                        if state.log.is_some() {
                            state.log = None;
                        } else {
                            close(state, &mut effects);
                        }
                    }
                    HitKind::Log => state.log = Some(log::LogState::default()),
                    HitKind::Map => {
                        if let Some(map) = &mut state.map
                            && let Some(view) = &state.view
                            && let Some(node) = find_node(view, &map.node_id)
                        {
                            let size = (i32::from(hit.area.width), i32::from(hit.area.height));
                            let point =
                                (i32::from(at.x - hit.area.x), i32::from(at.y - hit.area.y));
                            map::click(map, node, size, point);
                        }
                    }
                    HitKind::Row(i) => {
                        let geom = geometry(state.area, state);
                        state.selected = i;
                        let cell = geom.rows.get(i).and_then(|row| {
                            let x = usize::from(at.x.saturating_sub(geom.layout.bounds.x));
                            row.cells(usize::from(geom.layout.inner()))
                                .into_iter()
                                .enumerate()
                                .find(|(_, cell)| cell.left < x && x <= cell.left + cell.inner)
                        });
                        state.focus = cell.as_ref().map(|(index, _)| (i, *index));
                        state.side = if at.x
                            < geom.layout.bounds.x.saturating_add(geom.layout.inner() / 2)
                        {
                            Side::Old
                        } else {
                            Side::New
                        };
                        if geom.review_row(i).is_some_and(|r| r.kind == Kind::File)
                            || cell.is_some_and(|(_, cell)| {
                                matches!(cell.control, Control::OpenMedia { .. } | Control::Menu(_))
                            })
                        {
                            enter(state, &geom, &mut effects);
                        }
                    }
                }
                reconcile(state);
            }
        }
        AppsMsg::Scroll(delta) => {
            if let Some(log) = state.log.as_mut() {
                log.scroll = log.scroll.saturating_add_signed(delta);
            } else if state.map.is_some() {
                let size = map::size(&geometry(state.area, state));
                if let Some(map) = &mut state.map
                    && let Some(view) = &state.view
                    && let Some(node) = find_node(view, &map.node_id)
                    && !flag(node, "is_locked")
                {
                    map::move_camera(
                        map,
                        node,
                        size,
                        (0, (delta as i32).saturating_mul((size.1 / 6).max(1))),
                    );
                }
            } else {
                let geom = geometry(state.area, state);
                state.scroll = state
                    .scroll
                    .saturating_add_signed(delta)
                    .min(geom.rows.len().saturating_sub(geom.list_height));
            }
        }
    }
    effects
}

fn takes_sync(current: &Value, incoming: &Value) -> bool {
    match (flag(current, "is_summary"), flag(incoming, "is_summary")) {
        (true, false) => true,
        (false, true) => false,
        _ => match current["seq"].as_u64().cmp(&incoming["seq"].as_u64()) {
            std::cmp::Ordering::Less => true,
            std::cmp::Ordering::Greater => false,
            std::cmp::Ordering::Equal => !flag(current, "is_closed") || flag(incoming, "is_closed"),
        },
    }
}

fn close(state: &mut AppsState, effects: &mut Vec<Effect>) {
    if state.view.take().is_some() {
        state.log = None;
        state.editor = None;
        state.save = None;
        state.send = None;
        effects.push(Effect::Close);
    }
}

pub(super) fn reconcile(state: &mut AppsState) {
    if state.view.is_none() {
        return;
    }
    if let Some(log) = state.log.as_ref() {
        let mut local = log.clone();
        let layout = crate::dialogs::measure_dialog(
            state.area,
            plan::host(state.area, state, true),
            state.metrics,
        );
        let view = state.view.as_ref().unwrap();
        let rows = log::rows(
            items(view, "log"),
            &local,
            usize::from(layout.inner().saturating_sub(3).max(1)),
            state.utc_offset_seconds,
        );
        local.reconcile(&rows, layout.content.height as usize);
        state.log = Some(local);
        return;
    }
    let geom = geometry(state.area, state);
    if geom.form_id != state.form_id {
        state.key_menu = None;
        state.menu.clear();
        state.editor = None;
        state.search = None;
        state.prefix = false;
        state.map = None;
        state.notice = None;
        if geom.form_id.is_some() {
            state.background_focus.get_or_insert(Focus {
                selected: state.selected,
                scroll: state.scroll,
                cell: state.focus,
            });
            state.selected = 0;
            state.scroll = 0;
            state.focus = None;
        } else if let Some(background) = state.background_focus.take() {
            state.selected = background.selected;
            state.scroll = background.scroll;
            state.focus = background.cell;
        }
        state.form_id.clone_from(&geom.form_id);
    }
    if geom.stops.is_empty() {
        state.selected = 0;
        state.focus = None;
    } else if !geom.stops.iter().any(|(i, _)| *i == state.selected) {
        let (row, cell) = geom
            .stops
            .iter()
            .rev()
            .find(|(i, _)| *i <= state.selected)
            .unwrap_or(&geom.stops[0]);
        state.selected = *row;
        state.focus = Some((*row, *cell));
    }
    if !state
        .focus
        .is_some_and(|(row, cell)| row == state.selected && geom.stops.contains(&(row, cell)))
    {
        state.focus = geom
            .stops
            .iter()
            .copied()
            .find(|(row, _)| *row == state.selected);
    }
    let gone = state
        .editor
        .as_ref()
        .is_some_and(|edit| item_gone(state.view.as_ref().unwrap(), &edit.target));
    if gone {
        state.notice = Some(GONE.into());
    } else if state.notice.as_deref() == Some(GONE) {
        state.notice = None;
    }
    state.scroll = state
        .scroll
        .min(state.selected)
        .max((state.selected + 1).saturating_sub(geom.list_height))
        .min(geom.rows.len().saturating_sub(geom.list_height));
}

fn move_focus(state: &mut AppsState, geom: &Geometry, by: isize) {
    let focus = state.focus.unwrap_or((state.selected, 0));
    let at = geom
        .stops
        .iter()
        .position(|p| *p == focus)
        .or_else(|| geom.stops.iter().position(|(i, _)| *i == state.selected))
        .unwrap_or_default();
    if let Some(&(row, cell)) = geom.stops.get(
        at.saturating_add_signed(by)
            .min(geom.stops.len().saturating_sub(1)),
    ) {
        state.selected = row;
        state.focus = Some((row, cell));
    }
}

fn action(effects: &mut Vec<Effect>, view: &Value, request: Value) {
    effects.push(Effect::Action {
        view_id: text(view, "id").into(),
        action: request,
    });
}

fn waiting(state: &mut AppsState, status: Status) {
    let status = if status == Status::Away {
        "Connecting"
    } else {
        "Disconnected"
    };
    state.notice = Some(format!("{status}: the app waits for its owner"));
}

fn control_target(view: &Value, node: &Value, item: Option<&str>) -> Option<Target> {
    let item = item?;
    if text(node, "type") != "canvas" || flag(view, "is_transient") {
        return None;
    }
    let thread = items(node, "threads")
        .iter()
        .find(|thread| thread["item_id"].as_str() == Some(item));
    Some(Target {
        node_id: text(node, "id").into(),
        item_id: Some(item.into()),
        thread_id: thread.and_then(|t| t["id"].as_str()).map(str::to_owned),
        draft: thread.and_then(|t| t["draft"].as_str()).map(str::to_owned),
        ..Target::default()
    })
}

fn open_editor(state: &mut AppsState, target: Target) {
    let input = Editor::from_text(target.draft.clone().unwrap_or_default());
    let base_seq = state.view.as_ref().and_then(|v| v["seq"].as_u64());
    state.editor = Some(ReviewEditor {
        input,
        target,
        base_seq,
        retry_seq: None,
    });
}

fn enter(state: &mut AppsState, geom: &Geometry, effects: &mut Vec<Effect>) {
    let Some(entry) = geom.rows.get(state.selected) else {
        return;
    };
    let Some(view) = state.view.as_ref() else {
        return;
    };
    let status = Status::from_wire(view);
    if let Some(row) = entry.review() {
        match row.kind {
            Kind::ReceiptsHead => state.receipts_open = !state.receipts_open,
            Kind::File => toggle(&mut state.diff.folded, &row.path),
            Kind::FileItem => {
                state.diff.folded.remove(&row.path);
                if let Some(index) = geom.rows.iter().position(|e| {
                    e.review()
                        .is_some_and(|r| r.kind == Kind::File && r.path == row.path)
                }) {
                    state.selected = index;
                    state.focus = None;
                }
            }
            _ if status.read_only() => state.save = Some(Save::Refused(Outcome::Closed, None)),
            _ => {
                if let Some(target) = diff::target(view, row, state.side) {
                    open_editor(state, target);
                }
            }
        }
    } else {
        let cell = state
            .focus
            .filter(|(row, _)| *row == state.selected)
            .map_or(0, |(_, c)| c);
        let controls = entry.controls();
        if let Some(control) = controls.get(cell) {
            press_control(state, control, effects);
        }
    }
}

fn press_control(state: &mut AppsState, control: &Control, effects: &mut Vec<Effect>) {
    let view = state.view.as_ref().unwrap();
    let status = Status::from_wire(view);
    match control {
        Control::Expand(id) => {
            let default = find_node(view, id).is_some_and(|n| flag(n, "default_expanded"));
            let value = state.disclosures.get(id).copied().unwrap_or(default);
            state.disclosures.insert(id.clone(), !value);
        }
        Control::OpenLink { target, .. } => effects.push(Effect::OpenLink(target.clone())),
        Control::OpenMedia { node, before, play } => {
            if let Some(n) = find_node(view, node) {
                if *play {
                    effects.push(Effect::Media {
                        node: n.clone(),
                        play: true,
                    });
                } else {
                    let mut panel = PicturePanel::from_wire(n);
                    panel.flipped |= *before;
                    effects.push(Effect::Picture(Box::new(panel)));
                }
            }
        }
        _ if status.read_only() => state.save = Some(Save::Refused(Outcome::Closed, None)),
        Control::Activate(id) => press_node(state, id, effects),
        Control::Edit(id) if !status.waits() => {
            if let Some(node) = find_node(view, id) {
                effects.push(Effect::EditField(node.clone()));
            }
        }
        Control::Menu(id) => {
            if let Some(node) = find_node(view, id)
                && let Some(i) = menu_stops(node).next()
            {
                state.menu.push((id.clone(), i));
            }
        }
        Control::Select { node, item } if !status.waits() => {
            if let Some(n) = find_node(view, node) {
                if text(n, "type") == "canvas" && !flag(n, "is_selectable") {
                    if let Some(target) = control_target(view, n, Some(item)) {
                        open_editor(state, target);
                    }
                } else {
                    let deselect = text(n, "type") == "board"
                        && items(n, "selected_ids").first().and_then(Value::as_str) == Some(item);
                    action(
                        effects,
                        view,
                        json!({"action":"select", "node_id":node,
                        "item_ids": if deselect { vec![] } else { vec![item] }}),
                    );
                }
            }
        }
        Control::Edit(_) | Control::Select { .. } => waiting(state, status),
        _ => {}
    }
}

fn press_node(state: &mut AppsState, id: &str, effects: &mut Vec<Effect>) {
    let view = state.view.as_ref().unwrap();
    let status = Status::from_wire(view);
    let Some(node) = find_node(view, id) else {
        state.notice = Some(format!("The app has no control {id}"));
        return;
    };
    if text(node, "type") == "image" {
        effects.push(Effect::Picture(Box::new(PicturePanel::from_wire(node))));
    } else if flag(node, "is_disabled") {
        state.notice = Some("That button is disabled".into());
    } else if text(node, "action") == "submit" {
        request_send(state, false, effects);
    } else if status.waits() {
        waiting(state, status);
    } else if matches!(text(node, "type"), "button" | "card") {
        action(effects, view, json!({"action":"activate", "node_id": id}));
        if let Some(key) = node["reveals"].as_str().filter(|s| !s.trim().is_empty()) {
            effects.push(Effect::Reveal {
                owner: text(view, "extension").into(),
                key: key.trim().into(),
            });
        }
    }
}

fn item_gone(view: &Value, target: &Target) -> bool {
    target.item_id.as_ref().is_some_and(|id| {
        find_node(view, &target.node_id)
            .is_none_or(|n| !items(n, "cards").iter().any(|card| text(card, "id") == id))
    })
}

fn save_editor(state: &mut AppsState, remove: bool, ctrl_enter: bool, effects: &mut Vec<Effect>) {
    if matches!(state.save, Some(Save::Saving { .. })) {
        return;
    }
    let (Some(editor), Some(view)) = (&state.editor, &state.view) else {
        return;
    };
    if Status::from_wire(view).read_only() {
        state.save = Some(Save::Refused(Outcome::Closed, None));
        return;
    }
    let mut editor = editor.clone();
    if let Some(retry) = editor.retry_seq {
        if view["seq"].as_u64().unwrap_or_default() < retry {
            effects.push(Effect::Reload(text(view, "id").into()));
            state.notice = Some("Wait for the app to reload, then save again".into());
            return;
        }
        editor.base_seq = view["seq"].as_u64();
    }
    if item_gone(view, &editor.target) {
        state.notice = Some(GONE.into());
        return;
    }
    let body = editor.input.text();
    let blank = body.trim().is_empty();
    let messages = find_node(view, &editor.target.node_id).is_some_and(|node| {
        let thread = if text(node, "type") == "thread" {
            Some(node)
        } else {
            items(node, "threads")
                .iter()
                .find(|t| t["id"].as_str() == editor.target.thread_id.as_deref())
        };
        thread.is_some_and(|t| !items(t, "messages").is_empty())
    });
    if ctrl_enter && blank && !messages {
        return;
    }
    if remove && editor.target.draft.is_none() {
        return;
    }
    if let Some(limit) = super::model::canvas_draft_limit()
        && editor.target.item_id.is_some()
        && !blank
        && !remove
        && body.chars().count() > limit
    {
        state.notice = Some(format!("Use at most {limit} characters in a canvas draft"));
        return;
    }
    if !remove && blank && !messages && editor.target.draft.is_none() {
        state.editor = None;
        state.save = Some(Save::Skipped("Nothing saved: the comment is empty"));
        return;
    }
    let body = if remove || (blank && !messages) {
        None
    } else if blank {
        Some(String::new())
    } else {
        Some(body.to_owned())
    };
    state.request += 1;
    let request = state.request;
    let action = draft_action(view, &editor.target, body.as_deref(), editor.base_seq);
    effects.push(Effect::Save {
        view_id: text(view, "id").into(),
        request,
        action,
    });
    state.notice = None;
    state.save = Some(Save::Saving {
        request,
        editor: Box::new(editor),
        body,
    });
}

fn saved(state: &mut AppsState, id: u64, raw: &Value) {
    let Some(Save::Saving {
        request,
        editor,
        body,
    }) = &state.save
    else {
        return;
    };
    if *request != id {
        return;
    }
    let same_editor = state
        .editor
        .as_ref()
        .is_some_and(|e| e.target == editor.target && e.base_seq == editor.base_seq);
    let mut outcome = Outcome::from_wire(raw);
    if outcome == Outcome::Accepted {
        if let Some(seq) = raw["seq"].as_u64() {
            if same_editor && let Some(active) = &mut state.editor {
                active.target.draft.clone_from(body);
                if let Some(id) = raw["thread_id"].as_str() {
                    active.target.thread_id = Some(id.into());
                }
                active.retry_seq = None;
            }
            state.save = Some(Save::Saved(seq));
            return;
        }
        outcome = Outcome::Failed;
    }
    if outcome == Outcome::Conflict
        && same_editor
        && let Some(active) = &mut state.editor
    {
        active.retry_seq = raw["seq"]
            .as_u64()
            .or_else(|| active.base_seq.map(|seq| seq.saturating_add(1)));
    }
    let detail = (raw["http_status"].as_u64() == Some(400))
        .then(|| text(raw, "message"))
        .filter(|s| !s.is_empty())
        .map(str::to_owned);
    state.save = Some(Save::Refused(outcome, detail));
}

fn request_send(state: &mut AppsState, use_comments: bool, effects: &mut Vec<Effect>) {
    let Some(view) = &state.view else {
        return;
    };
    if Status::from_wire(view).read_only() {
        state.save = Some(Save::Refused(Outcome::Closed, None));
    } else if use_comments && pending_drafts(view) > 0 && state.placement != Placement::Global {
        effects.push(Effect::Comment(text(view, "id").into()));
        state.notice = Some("Sending the comments to the session".into());
    } else if let Some(Send::Sending { key, .. } | Send::Refused(_, key)) = &state.send {
        send(state, key.clone(), effects);
    } else {
        effects.push(Effect::NeedSendKey);
    }
}

fn send(state: &mut AppsState, key: String, effects: &mut Vec<Effect>) {
    let Some(view) = &state.view else {
        return;
    };
    if Status::from_wire(view).read_only() {
        return;
    }
    let values = crate::live_views::model::input_fields(&view["nodes"])
        .into_iter()
        .filter_map(|field| {
            let value = field.get("value").or_else(|| field.get("default"))?;
            let id = field["id"].as_str()?;
            Some((id.into(), value.clone()))
        })
        .collect();
    state.request += 1;
    let request = state.request;
    effects.push(Effect::Send {
        view_id: text(view, "id").into(),
        request,
        action: submit_action(view, &key, Value::Object(values)),
    });
    state.send = Some(Send::Sending { request, key });
}

fn sent(state: &mut AppsState, id: u64, raw: &Value) {
    let Some(Send::Sending { request, key }) = &state.send else {
        return;
    };
    if *request != id {
        return;
    }
    let result = Outcome::from_wire(raw);
    state.send = Some(if result == Outcome::Accepted {
        if let Some(id) = raw["submission"]["id"].as_str() {
            Send::Sent(id.into())
        } else {
            Send::Refused(Outcome::Failed, key.clone())
        }
    } else {
        Send::Refused(result, key.clone())
    });
}

fn edit_key(state: &mut AppsState, key: KeyEvent, effects: &mut Vec<Effect>) {
    if key.code == KeyCode::Esc {
        state.editor = None;
        return;
    }
    if key.modifiers.contains(Mod::CONTROL) {
        match key.code {
            KeyCode::Char('d' | 'D') => save_editor(state, true, false, effects),
            KeyCode::Char('s' | 'S') => save_editor(state, false, false, effects),
            KeyCode::Enter => save_editor(state, false, true, effects),
            _ => {}
        }
        return;
    }
    let input = &mut state.editor.as_mut().unwrap().input;
    let edit = match key.code {
        KeyCode::Char(c) if !key.modifiers.contains(Mod::ALT) => {
            input.insert(c.encode_utf8(&mut [0; 4]));
            None
        }
        KeyCode::Enter => {
            input.insert("\n");
            None
        }
        KeyCode::Backspace => Some(Edit::Backspace),
        KeyCode::Delete => Some(Edit::ForwardDelete),
        KeyCode::Left => Some(Edit::Left),
        KeyCode::Right => Some(Edit::Right),
        KeyCode::Up => Some(Edit::PreviousLine),
        KeyCode::Down => Some(Edit::NextLine),
        KeyCode::Home => Some(Edit::Start),
        KeyCode::End => Some(Edit::End),
        _ => None,
    };
    if let Some(edit) = edit {
        input.edit(edit, false);
    }
}

fn search_key(state: &mut AppsState, key: KeyEvent, geom: &Geometry) {
    let mut query = state.search.take().unwrap();
    if key.code == KeyCode::Esc {
        state.notice = None;
        return;
    }
    let mut after = None;
    match key.code {
        KeyCode::Enter => after = Some(state.selected),
        KeyCode::Backspace => {
            query.pop();
        }
        KeyCode::Char(ch) if !key.modifiers.intersects(Mod::ALT | Mod::CONTROL) => query.push(ch),
        _ => {}
    }
    let rows: Vec<_> = geom
        .rows
        .iter()
        .map(|e| e.review().cloned().unwrap_or_default())
        .collect();
    let hit = diff::find_code(
        &rows,
        &query,
        after,
        key.code == KeyCode::Enter && key.modifiers.contains(Mod::SHIFT),
    );
    if let Some(i) = hit {
        state.selected = i;
        state.focus = None;
    }
    let empty = if hit.is_none() && !query.trim().is_empty() {
        " · No matches"
    } else {
        ""
    };
    state.notice = Some(format!("Find: {query}{empty}"));
    state.search = Some(query);
}

pub(super) fn shortcut_name(key: KeyEvent) -> Option<String> {
    if key.modifiers.intersects(Mod::ALT | Mod::CONTROL) {
        return None;
    }
    let name = match key.code {
        KeyCode::Char(' ') => "Space",
        KeyCode::Char(c) if c.is_ascii_graphic() => return Some(c.to_string()),
        KeyCode::Enter => "Enter",
        KeyCode::Backspace => "Backspace",
        KeyCode::Delete => "Delete",
        KeyCode::Up => "ArrowUp",
        KeyCode::Down => "ArrowDown",
        KeyCode::Left => "ArrowLeft",
        KeyCode::Right => "ArrowRight",
        KeyCode::Home => "Home",
        KeyCode::End => "End",
        KeyCode::PageUp => "PageUp",
        KeyCode::PageDown => "PageDown",
        _ => return None,
    };
    Some(name.into())
}

fn press_shortcut(state: &mut AppsState, shortcut: &Value, effects: &mut Vec<Effect>) {
    let view = state.view.as_ref().unwrap();
    let status = Status::from_wire(view);
    if status.waits() {
        waiting(state, status);
    } else if let Some(id) = shortcut["node_id"].as_str() {
        press_node(state, id, effects);
    } else {
        action(
            effects,
            view,
            json!({"action":"shortcut", "key":shortcut["key"]}),
        );
        let label = shortcut["label"]
            .as_str()
            .or_else(|| shortcut["action"].as_str())
            .unwrap_or_default();
        state.notice = Some(format!("{label} …"));
    }
}

fn menu_stops(node: &Value) -> impl Iterator<Item = usize> {
    items(node, "children")
        .iter()
        .enumerate()
        .filter_map(|(i, n)| {
            (matches!(text(n, "type"), "menu" | "button") && !flag(n, "is_disabled")).then_some(i)
        })
}

fn menu_key(state: &mut AppsState, key: KeyCode, effects: &mut Vec<Effect>) {
    let nested = state.menu.len() > 1;
    let Some((id, at)) = state.menu.last_mut() else {
        return;
    };
    let Some(menu) = find_node(state.view.as_ref().unwrap(), id) else {
        state.menu.clear();
        return;
    };
    let stops: Vec<_> = menu_stops(menu).collect();
    if stops.is_empty() {
        return;
    }
    let pos = stops.iter().position(|i| i == at).unwrap_or_default();
    match key {
        KeyCode::Esc => {
            state.menu.pop();
        }
        KeyCode::Left if nested => {
            state.menu.pop();
        }
        KeyCode::Up | KeyCode::Down | KeyCode::Home | KeyCode::End => {
            let last = stops.len().saturating_sub(1);
            let pos = match key {
                KeyCode::Up => (pos + last) % stops.len(),
                KeyCode::Down => (pos + 1) % stops.len(),
                KeyCode::Home => 0,
                _ => last,
            };
            if let Some(i) = stops.get(pos) {
                *at = *i;
            }
        }
        KeyCode::Enter | KeyCode::Right | KeyCode::Char(' ') => {
            if let Some(node) = items(menu, "children").get(*at) {
                let id = text(node, "id").to_owned();
                if text(node, "type") == "menu" {
                    if let Some(i) = menu_stops(node).next() {
                        state.menu.push((id, i));
                    }
                } else if key != KeyCode::Right {
                    state.menu.clear();
                    press_node(state, &id, effects);
                }
            }
        }
        _ => {}
    }
}

fn map_toggle(state: &mut AppsState, geom: &Geometry) {
    if state.map.take().is_some() {
        return;
    }
    if let Some(view) = &state.view {
        let anchor = geom.rows.get(state.selected).and_then(|entry| match entry {
            plan::Entry::Live(row) => row.anchor.as_ref(),
            _ => None,
        });
        let preferred = anchor
            .and_then(|a| find_node(view, &a.node_id))
            .filter(|n| n["type"] == "canvas");
        if let Some(node) = preferred.or_else(|| nodes(view).find(|n| n["type"] == "canvas")) {
            state.map = Some(map::initial(
                node,
                anchor.and_then(|a| a.item_id.as_deref()),
                map::size(geom),
            ));
        }
    }
}

fn map_key(
    state: &mut AppsState,
    key: KeyEvent,
    geom: &Geometry,
    effects: &mut Vec<Effect>,
) -> bool {
    let (Some(map), Some(view)) = (&mut state.map, &state.view) else {
        return false;
    };
    let Some(node) = find_node(view, &map.node_id) else {
        state.map = None;
        return false;
    };
    let viewport = map::size(geom);
    let fast = key.modifiers.contains(Mod::SHIFT);
    let divisor = if fast { 1 } else { 4 };
    let dx = (viewport.0 / divisor).max(1);
    let dy = (viewport.1 / divisor).max(1);
    let locked = flag(node, "is_locked");
    match key.code {
        KeyCode::F(4) | KeyCode::Char('m') | KeyCode::Esc => state.map = None,
        KeyCode::Tab | KeyCode::BackTab => {
            map::cycle(map, node, viewport, key.code == KeyCode::BackTab || fast)
        }
        KeyCode::Enter => {
            let item = map::card_id(node, map.focus);
            if item.is_empty() {
                return true;
            }
            let status = Status::from_wire(view);
            if status.read_only() {
                state.save = Some(Save::Refused(Outcome::Closed, None));
            } else if status.waits() {
                waiting(state, status);
            } else if fast || !flag(node, "is_selectable") {
                if let Some(target) = control_target(view, node, Some(item)) {
                    open_editor(state, target);
                }
            } else {
                action(
                    effects,
                    view,
                    json!({"action":"select", "node_id":node["id"], "item_ids":[item]}),
                );
            }
        }
        _ if locked => {}
        KeyCode::Left | KeyCode::Char('h' | 'H') => map::move_camera(map, node, viewport, (-dx, 0)),
        KeyCode::Right | KeyCode::Char('l' | 'L') => map::move_camera(map, node, viewport, (dx, 0)),
        KeyCode::Up | KeyCode::Char('k' | 'K') => map::move_camera(map, node, viewport, (0, -dy)),
        KeyCode::Down | KeyCode::Char('j' | 'J') => map::move_camera(map, node, viewport, (0, dy)),
        KeyCode::Char('+' | '=') => map::zoom(map, node, viewport, (map.zoom + 1).min(3)),
        KeyCode::Char('-') => map::zoom(map, node, viewport, (map.zoom - 1).max(0)),
        KeyCode::Home | KeyCode::Char('0') => map::zoom(map, node, viewport, 0),
        KeyCode::End | KeyCode::Char('r') => *map = map::initial(node, None, viewport),
        _ => return false,
    }
    true
}

fn toggle(set: &mut std::collections::BTreeSet<String>, key: &str) {
    if !set.remove(key) {
        set.insert(key.into());
    }
}

fn start_search(state: &mut AppsState) {
    state.search = Some(String::new());
    state.notice = Some("Find: ".into());
}

fn key_event(state: &mut AppsState, key: KeyEvent, effects: &mut Vec<Effect>) {
    if let Some(local) = state.log.as_ref() {
        let mut local = local.clone();
        let view = state.view.as_ref().unwrap();
        let layout = crate::dialogs::measure_dialog(
            state.area,
            plan::host(state.area, state, true),
            state.metrics,
        );
        let rows = log::rows(
            items(view, "log"),
            &local,
            usize::from(layout.inner().saturating_sub(3).max(1)),
            state.utc_offset_seconds,
        );
        state.log = local.key(key.code, &rows).then_some(local);
        return;
    }
    if state.editor.is_some() {
        edit_key(state, key, effects);
        return;
    }
    if !state.menu.is_empty() {
        menu_key(state, key.code, effects);
        return;
    }
    let geom = geometry(state.area, state);
    if state.search.is_some() {
        search_key(state, key, &geom);
        return;
    }
    if state.key_menu.is_some() {
        key_menu_event(state, key, &geom, effects);
        return;
    }
    if geom.form_id.is_none() {
        state.notice = None;
    }
    if key.modifiers.contains(Mod::CONTROL) {
        match key.code {
            KeyCode::Char(c) if c == keymap::prefix() => state.prefix = true,
            KeyCode::Char('f') => start_search(state),
            KeyCode::Char('h') => state.key_menu = Some(0),
            _ => {}
        }
        return;
    }
    let prefixed = std::mem::take(&mut state.prefix);
    let view = state.view.as_ref().unwrap();
    if let Some(id) = &geom.form_id {
        if key.code == KeyCode::Esc {
            let status = Status::from_wire(view);
            if status.waits() {
                waiting(state, status);
            } else {
                action(effects, view, json!({"action":"activate", "node_id":id}));
                state.dismissed.insert(id.clone());
            }
            return;
        }
        if matches!(key.code, KeyCode::Tab | KeyCode::BackTab) {
            move_focus(
                state,
                &geom,
                if key.code == KeyCode::BackTab { -1 } else { 1 },
            );
            return;
        }
        if matches!(key.code, KeyCode::Char(_)) {
            return;
        }
    } else if !prefixed
        && let Some(name) = shortcut_name(key)
        && let Some(shortcut) = geom.shortcut.iter().find(|s| text(s, "key") == name)
    {
        press_shortcut(state, shortcut, effects);
        return;
    }
    if map_key(state, key, &geom, effects) {
        return;
    }
    surface_key(state, key.code, &geom, effects);
}

fn surface_key(state: &mut AppsState, key: KeyCode, geom: &Geometry, effects: &mut Vec<Effect>) {
    let view = state.view.as_ref().unwrap();
    let selected = geom.review_row(state.selected);
    let diff = geom.rows.iter().any(|r| {
        r.review()
            .is_some_and(|r| r.kind.code() || r.kind == Kind::Split)
    });
    match key {
        KeyCode::Esc => close(state, effects),
        KeyCode::Enter => enter(state, geom, effects),
        KeyCode::Up => move_focus(state, geom, -1),
        KeyCode::Down => move_focus(state, geom, 1),
        KeyCode::PageUp => move_focus(state, geom, -(geom.list_height.max(1) as isize)),
        KeyCode::PageDown => move_focus(state, geom, geom.list_height.max(1) as isize),
        KeyCode::Home => move_focus(state, geom, -(geom.rows.len() as isize)),
        KeyCode::End => move_focus(state, geom, geom.rows.len() as isize),
        KeyCode::Left => {
            if let Some(row) = selected
                && let Some(i) = (0..=state.selected).rev().find(|i| {
                    geom.review_row(*i)
                        .is_some_and(|r| r.kind == Kind::File && r.path == row.path)
                })
            {
                state.diff.folded.insert(row.path.clone());
                state.selected = i;
                state.focus = None;
            }
        }
        KeyCode::Right => {
            if let Some(row) = selected.filter(|r| r.kind == Kind::File) {
                state.diff.folded.remove(&row.path);
            }
        }
        KeyCode::Tab => {
            if selected.is_some_and(|r| r.kind == Kind::Split) {
                state.side = if state.side == Side::Old {
                    Side::New
                } else {
                    Side::Old
                };
            }
        }
        KeyCode::F(4) | KeyCode::Char('m') => map_toggle(state, geom),
        KeyCode::Char('?') => state.key_menu = Some(0),
        KeyCode::Char('<') if !state.diff.wrap => {
            state.horizontal = state.horizontal.saturating_sub(8)
        }
        KeyCode::Char('>') if !state.diff.wrap => {
            state.horizontal = state.horizontal.saturating_add(8)
        }
        KeyCode::Char('u') if diff => state.diff.unified = !state.diff.unified,
        KeyCode::Char('w') if diff => {
            state.diff.wrap = !state.diff.wrap;
            state.horizontal = 0;
        }
        KeyCode::Char('/') => start_search(state),
        KeyCode::Char('f') => state.diff.file_list = !state.diff.file_list,
        KeyCode::Char('t') => state.diff.hide_tests = !state.diff.hide_tests,
        KeyCode::Char('i') => state.diff.hide_whitespace = !state.diff.hide_whitespace,
        KeyCode::Char('a') => {
            let files: Vec<_> = geom
                .rows
                .iter()
                .filter_map(|r| r.review())
                .filter(|r| r.kind == Kind::File)
                .map(|r| r.path.clone())
                .collect();
            if files.iter().all(|p| state.diff.folded.contains(p)) {
                state.diff.folded.clear();
            } else {
                state.diff.folded.extend(files);
            }
        }
        KeyCode::Char('c') => {
            if let Some(row) = selected.filter(|r| !r.path.is_empty()) {
                effects.push(Effect::Copy(row.path.clone()));
            }
        }
        KeyCode::Char('v') => {
            let id = geom.rows.get(state.selected).and_then(|r| {
                r.controls().into_iter().find_map(|c| {
                    if let Control::OpenMedia { node, .. } = c {
                        Some(node.as_str())
                    } else {
                        None
                    }
                })
            });
            if let Some(id) = id
                && find_node(view, id).is_some_and(|n| n["before"].is_object())
            {
                toggle(&mut state.flipped, id);
            }
        }
        KeyCode::Char('s') => request_send(state, true, effects),
        KeyCode::Char('r') => effects.push(Effect::Reload(text(view, "id").into())),
        KeyCode::Char('l') if !items(view, "log").is_empty() => {
            state.log = Some(log::LogState::default())
        }
        _ => {}
    }
}

fn key_hint(name: &str) -> &str {
    match name {
        "ArrowUp" => "↑",
        "ArrowDown" => "↓",
        "ArrowLeft" => "←",
        "ArrowRight" => "→",
        "PageUp" => "PgUp",
        "PageDown" => "PgDn",
        "Backspace" => "Bksp",
        "Delete" => "Del",
        _ => name,
    }
}

fn key_code(name: &str) -> KeyCode {
    match name {
        "Space" => KeyCode::Char(' '),
        "Enter" => KeyCode::Enter,
        "Escape" => KeyCode::Esc,
        "ArrowUp" => KeyCode::Up,
        "ArrowDown" => KeyCode::Down,
        "ArrowLeft" => KeyCode::Left,
        "ArrowRight" => KeyCode::Right,
        "PageUp" => KeyCode::PageUp,
        "PageDown" => KeyCode::PageDown,
        "Home" => KeyCode::Home,
        "End" => KeyCode::End,
        "Backspace" => KeyCode::Backspace,
        "Delete" => KeyCode::Delete,
        "Tab" => KeyCode::Tab,
        _ if name.chars().count() == 1 => KeyCode::Char(name.chars().next().unwrap()),
        _ => KeyCode::Null,
    }
}

fn capitalized(label: &str) -> String {
    let mut chars = label.chars();
    let Some(first) = chars.next() else {
        return String::new();
    };
    first.to_uppercase().chain(chars).collect()
}

pub(super) fn key_menu(
    state: &AppsState,
    geom: &Geometry,
) -> Vec<(String, String, KeyCode, Option<Value>)> {
    let view = state.view.as_ref().unwrap();
    let status = Status::from_wire(view);
    let mut keys = Vec::new();
    if !status.read_only() && status != Status::Stale {
        for key in items(view, "shortcuts") {
            let name = text(key, "key");
            let node = find_node(view, text(key, "node_id"));
            if node.is_some_and(|node| text(node, "type") == "button" && flag(node, "is_disabled"))
            {
                continue;
            }
            let label = [
                text(key, "label"),
                node.map_or("", |node| text(node, "label")),
                text(key, "action"),
                text(key, "node_id"),
            ]
            .into_iter()
            .find(|label| !label.is_empty())
            .unwrap_or_default();
            keys.push((
                key_hint(name).into(),
                capitalized(label),
                key_code(name),
                Some(key.clone()),
            ));
        }
    }
    let section = |label: &str| (String::new(), label.into(), KeyCode::Null, None);
    let surface = |name: &str, label: &str| {
        let glyph = key_hint(name);
        let prefix = if !status.read_only()
            && items(view, "shortcuts")
                .iter()
                .any(|key| text(key, "key") == name)
        {
            "C-x "
        } else {
            ""
        };
        let extra = if name == "/" { ", C-f" } else { "" };
        (
            format!("{prefix}{glyph}{extra}"),
            capitalized(label),
            key_code(name),
            None,
        )
    };
    keys.push(section("Pane"));
    let enter = paint::enter_label(geom, state, view).unwrap_or("press selected control");
    for (name, label) in [
        ("ArrowUp", "Previous row"),
        ("ArrowDown", "Next row"),
        ("PageUp", "Previous page"),
        ("PageDown", "Next page"),
        ("Home", "First row"),
        ("End", "Last row"),
        ("ArrowLeft", "Fold file"),
        ("ArrowRight", "Expand file"),
        ("Enter", enter),
        ("/", "Find code"),
        ("r", "Reload"),
    ] {
        keys.push(surface(name, label));
    }
    if !state.diff.wrap {
        keys.push(surface("<", "Scroll code left"));
        keys.push(surface(">", "Scroll code right"));
    }
    if !status.read_only() {
        keys.push(surface("s", "Send review"));
    }
    if !items(view, "log").is_empty() {
        keys.push(surface("l", "Open app log"));
    }
    let close = if state.placement == Placement::Chat {
        "Back to chat"
    } else {
        "Close app"
    };
    keys.push(surface("Escape", close));
    if geom.rows.iter().any(|r| {
        r.review()
            .is_some_and(|r| r.kind.code() || r.kind == Kind::Split)
    }) {
        keys.push(section("Diff"));
        for (name, label) in [
            (
                "u",
                if state.diff.unified {
                    "Diff: stacked"
                } else {
                    "Diff: split"
                },
            ),
            (
                "w",
                if state.diff.wrap {
                    "Wrap: on"
                } else {
                    "Wrap: off"
                },
            ),
            (
                "f",
                if state.diff.file_list {
                    "Files: on"
                } else {
                    "Files: off"
                },
            ),
            (
                "t",
                if state.diff.hide_tests {
                    "Tests: hidden"
                } else {
                    "Tests: shown"
                },
            ),
            (
                "i",
                if state.diff.hide_whitespace {
                    "Whitespace-only files: hidden"
                } else {
                    "Whitespace-only files: shown"
                },
            ),
            ("a", "Fold / expand all files"),
            ("c", "Copy file path"),
            (
                "Tab",
                if state.side == Side::Old {
                    "Comment side: left"
                } else {
                    "Comment side: right"
                },
            ),
        ] {
            keys.push(surface(name, label));
        }
    }
    keys
}

pub(super) fn menu_section(entry: &(String, String, KeyCode, Option<Value>)) -> bool {
    entry.2 == KeyCode::Null && entry.3.is_none()
}

fn key_menu_event(
    state: &mut AppsState,
    key: KeyEvent,
    geom: &Geometry,
    effects: &mut Vec<Effect>,
) {
    let ctrl = key.modifiers.contains(Mod::CONTROL);
    if key.code == KeyCode::Esc
        || key.code == KeyCode::Char('?')
        || (ctrl && key.code == KeyCode::Char('h'))
    {
        state.key_menu = None;
        state.prefix = false;
        return;
    }
    if ctrl && key.code == KeyCode::Char(keymap::prefix()) {
        state.prefix = true;
        return;
    }
    if ctrl && key.code == KeyCode::Char('f') {
        state.key_menu = None;
        start_search(state);
        return;
    }
    let prefixed = std::mem::take(&mut state.prefix);
    let keys = key_menu(state, geom);
    let choices: Vec<_> = keys
        .iter()
        .enumerate()
        .filter(|(_, key)| !menu_section(key))
        .collect();
    let at = state.key_menu.unwrap_or_default();
    let pos = choices
        .iter()
        .position(|(i, _)| *i >= at)
        .unwrap_or_default();
    let last = choices.len().saturating_sub(1);
    let next = match key.code {
        KeyCode::Up => Some(pos.saturating_sub(1)),
        KeyCode::Down => Some((pos + 1).min(last)),
        KeyCode::PageUp => Some(pos.saturating_sub(geom.list_height)),
        KeyCode::PageDown => Some((pos + geom.list_height).min(last)),
        KeyCode::Home => Some(0),
        KeyCode::End => Some(last),
        _ => None,
    };
    if let Some(next) = next {
        state.key_menu = choices.get(next).map(|(i, _)| *i);
        return;
    }
    let choice = if key.code == KeyCode::Enter {
        choices.get(pos).map(|(_, choice)| *choice)
    } else {
        keys.iter().find(|(hint, _, code, shortcut)| {
            *code == key.code
                && !ctrl
                && !key.modifiers.contains(Mod::ALT)
                && (shortcut.is_some() || matches!(code, KeyCode::Char(_)))
                && prefixed == hint.starts_with("C-x ")
        })
    };
    if let Some((_, _, code, shortcut)) = choice {
        state.key_menu = None;
        if let Some(shortcut) = shortcut {
            press_shortcut(state, shortcut, effects);
        } else {
            surface_key(state, *code, geom, effects);
        }
    }
}
