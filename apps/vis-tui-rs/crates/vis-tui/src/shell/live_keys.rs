use crossterm::event::{Event, KeyCode, KeyEvent, KeyModifiers};
use serde_json::{Value, json};

use super::runtime::{Input, Runtime};
use crate::{
    dialogs::{self, Dialog, DialogResult, DialogsMsg, Item, Modal, Picker, PickerOptions},
    live_views::{
        Pane,
        layout::{self, Control},
        model, paint,
    },
};

pub const TRANSCRIPT_MAP: &str = "transcript-map";

pub(super) const CONTROLS: &str = "live-controls";

pub(super) struct LiveControl {
    sid: String,
    view: String,
    actions: Vec<Control>,
}

fn repaint() -> Input {
    Input {
        repaint: true,
        ..Input::default()
    }
}

fn board_move(pane: &Pane, key: KeyEvent) -> Option<Value> {
    if key.modifiers != KeyModifiers::SHIFT || pane.minimized || pane.settlement.is_some() {
        return None;
    }
    let delta = match key.code {
        KeyCode::Left => -1,
        KeyCode::Right => 1,
        _ => return None,
    };
    model::walk(&pane.view["nodes"]).filter(|node| node["type"] == "board" && node["is_editable"] == true).find_map(|node| {
        let item = node["selected_ids"].get(0)?.as_str()?;
        let column = model::items(&node["issues"]).iter().find(|issue| issue["id"] == item)?["column"].as_str()?;
        let columns = model::items(&node["columns"]);
        let current = columns.iter().position(|c| c["id"] == column)?;
        let target = columns.get(current.checked_add_signed(delta)?)?["id"].as_str()?;
        Some(json!({"action":"move", "node_id":node["id"], "item_id":item, "column":target, "index":0}))
    })
}

impl Runtime {
    pub(super) fn open_transcript_map(&mut self, sid: &str) -> Option<Input> {
        use crate::apps::{self, AppsMsg, Placement};
        let open = |pane: &Pane| {
            model::walk(&pane.view["nodes"])
                .find(|n| n["type"] == "canvas" && !model::items(&n["cards"]).is_empty())
                .and_then(|n| n["id"].as_str().map(|id| id.to_owned()))
        };
        let state = self.live.get(sid)?;
        let (pane, node) = state
            .panes
            .iter()
            .rev()
            .filter(|p| p.viewer || p.reopened)
            .find_map(|pane| Some((pane, open(pane)?)))
            .or_else(|| {
                state
                    .panes
                    .iter()
                    .rev()
                    .find_map(|pane| Some((pane, open(pane)?)))
            })?;
        let mut view = pane.view.clone();
        view["is_transient"] = true.into();
        view["is_closed"] = pane.settlement.is_some().into();
        let mut app = apps::AppsState::default();
        apps::update(
            &mut app,
            AppsMsg::Resize {
                area: self.dialogs.area,
                metrics: self.dialogs.metrics,
            },
        );
        apps::update(
            &mut app,
            AppsMsg::Open {
                view,
                placement: Placement::Chat,
            },
        );
        apps::update(&mut app, AppsMsg::OpenCanvasMap(node));
        self.transcript_map = Some((sid.into(), app));
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new(TRANSCRIPT_MAP, "Map", Dialog::Custom)),
        );
        Some(repaint())
    }

    pub(super) fn transcript_map_input(&mut self, event: Event) -> Input {
        use crate::apps::{self, AppsMsg, Effect};
        let Some((sid, app)) = self.transcript_map.as_mut() else {
            return Input::default();
        };
        let message = match event {
            Event::Key(key) => AppsMsg::Key(key),
            Event::Paste(text) => AppsMsg::Paste(text),
            _ => return Input::default(),
        };
        let effects = apps::update(app, message);
        let sid = sid.clone();
        let mut out = repaint();
        for effect in effects {
            match effect {
                Effect::Close => {
                    self.transcript_map = None;
                    dialogs::update(&mut self.dialogs, DialogsMsg::Close(DialogResult::Closed));
                }
                Effect::Action { view_id, action } if action["action"] == "select" => {
                    out.merge(self.view_action(&sid, view_id, action));
                }
                Effect::Copy(text) => out.copy = Some(text),
                _ => {}
            }
        }
        out
    }

    pub(super) fn live_panel_key(&mut self, sid: &str, event: &Event) -> Option<Input> {
        let Event::Key(key) = event else {
            return None;
        };
        let state = self.live.get_mut(sid)?;
        let (tabs, shown) = state.panel.shown(&state.panes);
        let pane = state.panel.selected(&shown)?;
        let id = pane.id().to_owned();
        if let Some(action) = board_move(pane, *key) {
            return Some(self.view_action(sid, id, action));
        }
        match key.code {
            KeyCode::Up | KeyCode::Down => {
                let index = shown.iter().position(|p| p.id() == id)?;
                let delta = if key.code == KeyCode::Up { -1 } else { 1 };
                state.panel.selected = shown
                    .get(index.saturating_add_signed(delta).min(shown.len() - 1))
                    .map(|p| p.id().into());
            }
            KeyCode::Left => {
                state.panel.folded.insert(id);
            }
            KeyCode::Right => {
                state.panel.folded.remove(&id);
            }
            KeyCode::Tab | KeyCode::BackTab => {
                if tabs.len() > 1 {
                    let index = tabs
                        .iter()
                        .position(|tab| Some(tab) == state.panel.tab.as_ref())
                        .unwrap_or_default();
                    let delta = if key.code == KeyCode::BackTab {
                        tabs.len() - 1
                    } else {
                        1
                    };
                    state.panel.tab = Some(tabs[(index + delta) % tabs.len()].clone());
                }
            }
            KeyCode::Esc => self.live_panel = false,
            KeyCode::Enter | KeyCode::F(3) => self.open_live_controls(sid, &id),
            _ => return None,
        }
        Some(repaint())
    }

    pub(super) fn live_viewer_key(&mut self, sid: &str, event: &Event) -> Option<Input> {
        let Event::Key(key) = event else {
            return None;
        };
        let state = self.live.get_mut(sid)?;
        let pane = state
            .panes
            .iter_mut()
            .rev()
            .find(|pane| pane.viewer || pane.reopened);
        let Some(pane) = pane else {
            return (key.code == KeyCode::F(3)).then(Input::default);
        };
        let id = pane.id().to_owned();
        if let Some(action) = board_move(pane, *key) {
            return Some(self.view_action(sid, id, action));
        }
        match key.code {
            KeyCode::F(3) => self.open_live_controls(sid, &id),
            KeyCode::Esc => {
                pane.viewer = false;
                pane.reopened = false;
            }
            _ => return None,
        }
        Some(repaint())
    }

    fn open_live_controls(&mut self, sid: &str, id: &str) {
        let Some(state) = self.live.get(sid) else {
            return;
        };
        let Some(pane) = state.panes.iter().find(|pane| pane.id() == id) else {
            return;
        };
        let actions = if pane.minimized {
            vec![("Restore live view".into(), Control::Restore)]
        } else {
            let mut rows = Vec::new();
            for row in layout::plan(
                pane,
                usize::from(self.dialogs.area.width.max(30)),
                state.now_ms,
            )
            .rows
            {
                if let Some(action) = row.control.clone()
                    && !rows.iter().any(|(_, existing)| existing == &action)
                {
                    rows.push((row.text(), action));
                }
                if row.log_search
                    && let Some(anchor) = row.anchor
                {
                    let action = Control::SearchLog(anchor.node_id);
                    if !rows.iter().any(|(_, existing)| existing == &action) {
                        rows.push(("Search log".into(), action));
                    }
                }
            }
            rows
        };
        self.open_live_picker(sid, id, "Live view controls", "activate", actions);
    }

    fn open_live_picker(
        &mut self,
        sid: &str,
        id: &str,
        title: &str,
        enter: &str,
        actions: Vec<(String, Control)>,
    ) {
        if actions.is_empty() {
            return;
        }
        let items = actions
            .iter()
            .enumerate()
            .map(|(index, (label, _))| Item {
                id: json!(index),
                label: label.clone(),
                ..Item::default()
            })
            .collect();
        self.live_control = Some(LiveControl {
            sid: sid.into(),
            view: id.into(),
            actions: actions.into_iter().map(|(_, action)| action).collect(),
        });
        let picker = Picker::new(
            items,
            PickerOptions {
                enter_label: Some(enter.into()),
                content_height: true,
                ..PickerOptions::default()
            },
        );
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new(CONTROLS, title, Dialog::Picker(picker))),
        );
    }

    pub(super) fn finish_live_controls(&mut self, result: DialogResult) -> Input {
        let Some(LiveControl {
            sid,
            view: id,
            actions,
        }) = self.live_control.take()
        else {
            return Input::default();
        };
        let DialogResult::Item(item) = result else {
            return Input::default();
        };
        let Some(action) = item
            .id
            .as_u64()
            .and_then(|i| actions.get(i as usize))
            .cloned()
        else {
            return Input::default();
        };
        if let Control::Menu(node) = action {
            let Some(menu) = self
                .live
                .get(&sid)
                .and_then(|s| s.panes.iter().find(|p| p.id() == id))
                .and_then(|p| model::node_at(&p.view, &node))
            else {
                return Input::default();
            };
            let title = model::text(&menu["label"]).to_owned();
            let items = model::items(&menu["children"])
                .iter()
                .filter_map(|child| {
                    if child["is_disabled"] == true {
                        return None;
                    }
                    let id = child["id"].as_str()?.to_owned();
                    let label = model::text(&child["label"]);
                    Some(match model::text(&child["type"]) {
                        "menu" => (format!("{label} ▸"), Control::Menu(id)),
                        "button" => (label.into(), Control::Activate(id)),
                        _ => return None,
                    })
                })
                .collect();
            self.open_live_picker(&sid, &id, &title, "choose", items);
            repaint()
        } else {
            self.live_click(&sid, id, paint::Action::Row(action))
        }
    }
}
