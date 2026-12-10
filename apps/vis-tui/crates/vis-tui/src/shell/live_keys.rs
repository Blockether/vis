use crossterm::event::{Event, KeyCode};
use serde_json::json;

use super::runtime::{Input, Runtime};
use crate::{
    dialogs::{self, Dialog, DialogResult, DialogsMsg, Item, Modal, Picker, PickerOptions},
    live_views::{
        layout::{self, Control},
        model, paint,
    },
};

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

fn push_control(
    pane: &crate::live_views::Pane,
    row: &layout::Row,
    rows: &mut Vec<(String, Control)>,
) {
    if row.control.is_none() && !row.log_search {
        return;
    }
    let node = row
        .anchor
        .as_ref()
        .and_then(|a| model::node_at(&pane.view, &a.node_id));
    if let Some(action) = &row.control
        && !rows.iter().any(|(_, existing)| existing == action)
    {
        let mut label = row.text();
        if let Some(hint) = node.and_then(|n| n["hint"].as_str()) {
            label.push_str(" · ");
            label.push_str(hint);
        }
        rows.push((label, action.clone()));
    }
    if row.log_search
        && let Some(anchor) = &row.anchor
    {
        let action = Control::SearchLog(anchor.node_id.clone());
        if !rows.iter().any(|(_, existing)| existing == &action) {
            let label = node
                .map(|n| model::text(&n["label"]))
                .filter(|label| !label.is_empty())
                .unwrap_or("Output");
            rows.push((format!("Search {label}"), action));
        }
    }
}

fn move_actions(node: &str, ids: &[String], base_seq: u64) -> Vec<(String, Control)> {
    let mut actions = Vec::new();
    for (at, item) in ids.iter().enumerate() {
        let action = |direction, before: Option<&String>| {
            (
                format!("Move {item} {direction}"),
                Control::MoveItem {
                    node: node.into(),
                    item: item.clone(),
                    before: before.cloned(),
                    base_seq,
                },
            )
        };
        if let Some(before) = at.checked_sub(1).and_then(|at| ids.get(at)) {
            actions.push(action("up", Some(before)));
        }
        if at.saturating_add(1) < ids.len() {
            actions.push(action("down", ids.get(at.saturating_add(2))));
        }
    }
    actions
}

impl Runtime {
    pub(super) fn live_panel_key(&mut self, sid: &str, event: &Event) -> Option<Input> {
        let Event::Key(key) = event else {
            return None;
        };
        let state = self.live.get_mut(sid)?;
        let (tabs, shown) = state.panel.shown(&state.panes);
        let pane = state.panel.selected(&shown)?;
        let id = pane.id().to_owned();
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
            if key.code != KeyCode::F(3) {
                return None;
            }
            if let Some(id) = state
                .panes
                .iter()
                .rev()
                .find(|pane| pane.placement() == "inline" && !pane.dormant())
                .map(|pane| pane.id().to_owned())
            {
                self.open_live_controls(sid, &id);
                return Some(repaint());
            }
            return Some(Input::default());
        };
        let id = pane.id().to_owned();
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
                row.visit(&mut |row| {
                    push_control(pane, row, &mut rows);
                });
            }
            rows
        };
        self.open_live_picker(sid, id, "Live view controls", "activate", actions);
    }

    pub(super) fn open_live_moves(&mut self, sid: &str, id: &str, node: &str) -> Input {
        let Some(pane) = self
            .live
            .get(sid)
            .and_then(|s| s.panes.iter().find(|pane| pane.id() == id))
        else {
            return Input::default();
        };
        let Some(spec) = model::node_at(&pane.view, node) else {
            return Input::default();
        };
        let ids = layout::reorder_ids(pane, spec, node);
        let seq = pane
            .view
            .get("seq")
            .and_then(serde_json::Value::as_u64)
            .unwrap_or_default();
        let actions = move_actions(node, &ids, seq);
        if actions.is_empty() {
            return Input::default();
        }
        self.open_live_picker(sid, id, "Move items", "move", actions);
        repaint()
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{live_views::Pane, network::Feature};

    #[test]
    fn move_picker_keeps_the_display_order_and_the_sequence_it_opened_on() {
        let mut runtime = Runtime::default();
        let pane = Pane::opened(json!({"id":"v", "seq":6, "nodes":[
            {"id":"rows", "type":"each", "is_reorderable":true, "key":"/id",
                "items":{"$lit":[{"id":"a/1"},{"id":"b"}]},
                "children":[{"id":"label", "type":"paragraph", "text":"Item"}]},
            {"id":"table", "type":"table", "is_reorderable":true, "order":"newest-first",
                "rows":[{"id":"1"},{"id":"2"},{"id":"3"}]}
        ]}));
        runtime.live.entry("s".into()).or_default().panes.push(pane);
        runtime.open_live_moves("s", "v", "rows");
        let pane = runtime
            .live
            .get_mut("s")
            .and_then(|s| s.panes.first_mut())
            .expect("pane");
        pane.patch(&json!({"view_id":"v", "seq":7, "ops":[]}))
            .expect("patch");
        let pick = |i| {
            DialogResult::Item(Item {
                id: json!(i),
                ..Item::default()
            })
        };
        let input = runtime.finish_live_controls(pick(1));
        assert!(
            matches!(input.requests.as_slice(), [Feature::ViewAction { body, .. }]
            if *body == json!({"action":"reorder", "node_id":"rows", "item_id":"b", "before_id":"a/1", "base_seq":6}))
        );
        runtime.open_live_moves("s", "v", "table");
        let input = runtime.finish_live_controls(pick(2));
        assert!(
            matches!(input.requests.as_slice(), [Feature::ViewAction { body, .. }]
            if *body == json!({"action":"reorder", "node_id":"table", "item_id":"2", "before_id":null, "base_seq":7}))
        );
    }
}
