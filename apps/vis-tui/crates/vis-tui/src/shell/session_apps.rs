//! Interaction state for the selected session app.

use crossterm::event::{Event, KeyCode};
use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
};
use serde_json::Value;
use vis_tui_theme::Palette;

use super::{
    Focus,
    runtime::{Input, Runtime},
};
use crate::{
    apps::{self, AppsMsg, AppsState, Effect, Placement},
    dialogs::{self, Dialog, DialogResult, DialogsMsg, Item, Modal, Picker, PickerOptions},
    live_views::{self, LiveViewsMsg, Pane},
    network::Feature,
};

pub(crate) const ID: &str = "session-app";
pub(super) const PICKER: &str = "session-app-picker";

pub(crate) struct SessionApp {
    sid: String,
    state: AppsState,
}

impl SessionApp {
    fn matches(&self, sid: &str, id: &str) -> bool {
        self.sid == sid
            && self
                .state
                .view
                .as_ref()
                .is_some_and(|view| view["id"] == id)
    }
}

fn pane_view(pane: &Pane, transient: bool) -> Value {
    let mut view = pane.view.clone();
    if transient {
        view["is_transient"] = true.into();
    }
    if pane.settlement.is_some() {
        view["is_closed"] = true.into();
    }
    view
}

impl Runtime {
    pub(super) fn session_app_list(
        &mut self,
        app: &crate::state::App,
        sid: &str,
        result: Result<Value, String>,
        now: u64,
    ) -> Input {
        if self.dialogs.is_active() {
            return Input::default();
        }
        let data = match result {
            Ok(data) => data,
            Err(_) if app.fleet_apps.marker(0).is_some() => return self.pick_global_app(app, now),
            Err(_) => {
                self.notify_session_app(sid, "Could not read the apps.", now);
                return Input {
                    repaint: true,
                    ..Input::default()
                };
            }
        };
        let views = data.as_array().map(Vec::as_slice).unwrap_or_default();
        let global: Vec<_> = app.fleet_apps.views().cloned().collect();
        let items: Vec<_> = apps::picker_items(views, &global)
            .into_iter()
            .filter_map(|row| {
                let value = if row.placement == Placement::Global {
                    serde_json::json!({"view": app.fleet_apps.view(&row.id)?})
                } else {
                    let view = views.iter().find(|view| view["id"] == row.id)?;
                    serde_json::json!({"sid": sid, "view": view})
                };
                Some(Item {
                    id: row.id.into(),
                    label: row.label,
                    hint: Some(row.hint),
                    description: Some(row.description.into()),
                    value,
                    ..Item::default()
                })
            })
            .collect();
        if items.is_empty() {
            self.notify_session_app(sid, "No app is open.", now);
        } else {
            dialogs::update(
                &mut self.dialogs,
                DialogsMsg::Open(Modal::new(
                    PICKER,
                    "Apps",
                    Dialog::Picker(Picker::new(
                        items,
                        PickerOptions {
                            enter_label: Some("open".into()),
                            content_height: true,
                            ..PickerOptions::default()
                        },
                    )),
                )),
            );
        }
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    fn notify_session_app(&mut self, sid: &str, text: &str, now: u64) {
        use crate::agent_team::notifications::{Level, Notice};
        self.team.notifications.push(
            Notice {
                id: format!("session-app-{now}"),
                text: text.into(),
                session_id: Some(sid.into()),
                level: Level::Info,
                ttl_ms: Some(1500),
                ..Notice::default()
            },
            now as i64,
        );
    }

    pub(super) fn finish_session_app_picker(&mut self, result: DialogResult) -> Input {
        let DialogResult::Item(item) = result else {
            return Input::default();
        };
        let view = item.value["view"].clone();
        if let Some(sid) = item.value["sid"].as_str() {
            self.open_session_app_view(sid, view)
        } else {
            self.choose_global_app(view)
        }
    }

    pub(super) fn session_app_read(
        &mut self,
        sid: &str,
        id: &str,
        result: Result<Value, String>,
    ) -> Input {
        let Some(app) = self.session_app.as_mut().filter(|app| app.matches(sid, id)) else {
            return Input::default();
        };
        match result {
            Ok(data) => {
                let view = super::layers::view_value(id, &data, 0);
                if let Some(live) = self.live.get_mut(sid) {
                    live_views::update(live, LiveViewsMsg::Open(view.clone()));
                }
                apps::update(&mut app.state, AppsMsg::Sync(view));
            }
            Err(_) => app.state.notice = Some("Could not read the app.".into()),
        }
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub fn open_session_app(&mut self, sid: &str, id: &str) -> Input {
        let Some(pane) = self
            .live
            .get(sid)
            .and_then(|live| live.panes.iter().find(|p| p.id() == id))
        else {
            return Input::default();
        };
        self.open_session_app_view(sid, pane_view(pane, false))
    }

    fn open_session_app_view(&mut self, sid: &str, view: Value) -> Input {
        let Some(id) = view["id"].as_str() else {
            return Input::default();
        };
        let Some(placement) = apps::session_target(&view) else {
            return Input::default();
        };
        if placement == Placement::Sidebar
            && self.has_session_app_panel(sid)
            && self
                .session_app
                .as_ref()
                .is_some_and(|active| active.matches(sid, id))
        {
            return self.close_session_app();
        }
        self.start_session_app(sid, view, placement, None)
    }

    pub(super) fn start_session_app(
        &mut self,
        sid: &str,
        view: Value,
        placement: Placement,
        map: Option<String>,
    ) -> Input {
        let mut state = AppsState::default();
        apps::update(
            &mut state,
            AppsMsg::Resize {
                area: self.dialogs.area,
                metrics: self.dialogs.metrics,
            },
        );
        let effects = apps::update(&mut state, AppsMsg::Open { view, placement });
        state.log_in_chat = placement == Placement::Chat;
        let Some(view) = state.view.as_ref() else {
            return Input::default();
        };
        if placement == Placement::Chat {
            let title = view["title"].as_str().unwrap_or("App");
            dialogs::update(
                &mut self.dialogs,
                DialogsMsg::Open(Modal::new(ID, title, Dialog::Custom)),
            );
        } else {
            self.live_panel = true;
        }
        if let Some(node) = map {
            apps::update(&mut state, AppsMsg::OpenCanvasMap(node));
        }
        self.session_app = Some(SessionApp {
            sid: sid.into(),
            state,
        });
        let mut input = self.session_app_effects(sid, effects);
        if placement == Placement::Sidebar {
            input.focus = Some(Focus::Panel);
        }
        input
    }

    fn close_session_app(&mut self) -> Input {
        self.session_app = None;
        if self.dialogs.top().is_some_and(|modal| modal.id == ID) {
            dialogs::update(&mut self.dialogs, DialogsMsg::Close(DialogResult::Closed));
        } else {
            self.live_panel = false;
        }
        Input {
            repaint: true,
            focus: Some(Focus::Chat),
            ..Input::default()
        }
    }

    pub(crate) fn session_app_count(&self, sid: &str) -> usize {
        self.live.get(sid).map_or(0, |live| {
            live.panes
                .iter()
                .filter(|pane| {
                    let view = &pane.view;
                    view["placement"] == "attachment"
                        && pane.settlement.is_none()
                        && !matches!(
                            apps::Status::from_wire(view),
                            apps::Status::Closed | apps::Status::Stale
                        )
                        && apps::session_target(view).is_some()
                })
                .count()
        })
    }

    pub fn has_session_app_panel(&self, sid: &str) -> bool {
        self.session_app
            .as_ref()
            .is_some_and(|app| app.sid == sid && app.state.placement == Placement::Sidebar)
    }

    pub fn session_app_panel_input_counted(
        &mut self,
        sid: &str,
        event: &Event,
        count: i32,
    ) -> Option<Input> {
        if !self.has_session_app_panel(sid)
            || self.live.get(sid).is_some_and(|live| live.form.is_some())
        {
            return None;
        }
        if self.prompt.prefix_input(event) && !self.session_app.as_ref()?.state.pane_holds_prefix()
        {
            return None;
        }
        Some(self.session_app_input(event.clone(), count))
    }

    pub(super) fn session_app_input(&mut self, event: Event, count: i32) -> Input {
        let Some(app) = self.session_app.as_mut() else {
            return Input::default();
        };
        let pane_escape = (app.state.placement == Placement::Sidebar
            && matches!(&event, Event::Key(key) if key.code == KeyCode::Esc))
        .then(|| app.state.clone());
        let message = match event {
            Event::Key(key) => AppsMsg::Key(key),
            Event::Paste(text) => AppsMsg::Paste(text),
            Event::Mouse(mouse) => AppsMsg::Pointer(mouse, count),
            _ => return Input::default(),
        };
        let effects = apps::update(&mut app.state, message);
        if let Some(previous) = pane_escape
            && effects.iter().any(|effect| matches!(effect, Effect::Close))
        {
            app.state = previous;
            return Input {
                repaint: true,
                focus: Some(Focus::Chat),
                ..Input::default()
            };
        }
        let sid = app.sid.clone();
        self.session_app_effects(&sid, effects)
    }

    fn session_app_effects(&mut self, sid: &str, effects: Vec<Effect>) -> Input {
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        for effect in effects {
            match effect {
                Effect::Close => input.merge(self.close_session_app()),
                Effect::Action { view_id, action } => {
                    input.requests.push(write(sid, view_id, action, None))
                }
                Effect::Save {
                    view_id,
                    request,
                    action,
                } => input
                    .requests
                    .push(write(sid, view_id, action, Some((request, false)))),
                Effect::Send {
                    view_id,
                    request,
                    action,
                } => input
                    .requests
                    .push(write(sid, view_id, action, Some((request, true)))),
                Effect::OpenOwner(id) | Effect::Reload(id) => {
                    input.requests.push(Feature::SessionAppRead {
                        sid: sid.into(),
                        id,
                    })
                }
                Effect::NeedSendKey => {
                    if let Some(app) = self.session_app.as_mut() {
                        let key = self.prompt.client_id(app.state.now_ms);
                        let effects = apps::update(&mut app.state, AppsMsg::SendKey(key));
                        input.merge(self.session_app_effects(sid, effects));
                    }
                }
                Effect::EditField(node) => {
                    if let Some(view) = self
                        .session_app
                        .as_ref()
                        .filter(|app| app.sid == sid)
                        .and_then(|app| app.state.view.as_ref())
                        .and_then(|view| view["id"].as_str())
                    {
                        self.edit_app_text(Some(sid), view.into(), &node);
                    }
                }
                Effect::Copy(text) => input.copy = Some(text),
                Effect::OpenLink(link) => input.requests.extend(Feature::session_link(sid, link)),
                Effect::Media { node, .. } => input.requests.push(Feature::OpenMedia {
                    node,
                    before: false,
                }),
                _ => {}
            }
        }
        input
    }

    pub(super) fn session_app_written(
        &mut self,
        sid: &str,
        id: &str,
        receipt: Option<(u64, bool)>,
        outcome: Value,
    ) -> Input {
        let Some(app) = self.session_app.as_mut().filter(|app| app.matches(sid, id)) else {
            return Input::default();
        };
        if let Some((request, send)) = receipt {
            let msg = if send {
                AppsMsg::Sent { request, outcome }
            } else {
                AppsMsg::Saved { request, outcome }
            };
            let effects = apps::update(&mut app.state, msg);
            self.session_app_effects(sid, effects)
        } else {
            if outcome["is_accepted"] != true {
                app.state.notice = Some("The app did not accept the action.".into());
            } else if outcome["action"] == "shortcut"
                && let Some(view) = &app.state.view
                && let Some(shortcut) = view["shortcuts"]
                    .as_array()
                    .and_then(|rows| rows.iter().find(|row| row["key"] == outcome["key"]))
            {
                let label = shortcut["label"]
                    .as_str()
                    .filter(|label| !label.is_empty())
                    .or_else(|| shortcut["action"].as_str())
                    .unwrap_or_default();
                app.state.notice = Some(format!("{label} ✓"));
            }
            let ahead = outcome["is_accepted"] == true
                && outcome["seq"].as_u64()
                    > app
                        .state
                        .view
                        .as_ref()
                        .and_then(|view| view["seq"].as_u64());
            Input {
                requests: ahead
                    .then(|| Feature::SessionAppRead {
                        sid: sid.into(),
                        id: id.into(),
                    })
                    .into_iter()
                    .collect(),
                repaint: true,
                ..Input::default()
            }
        }
    }

    pub(crate) fn paint_session_app(
        &mut self,
        area: Rect,
        buf: &mut Buffer,
        palette: &dyn Palette,
        now: u64,
    ) -> Option<Position> {
        let app = self.session_app.as_mut()?;
        let view = app.state.view.as_ref()?;
        let transient = view["is_transient"] == true;
        if let Some(pane) = self
            .live
            .get(&app.sid)
            .and_then(|live| live.panes.iter().find(|pane| view["id"] == pane.id()))
        {
            let updated = pane_view(pane, transient);
            if *view != updated {
                apps::update(&mut app.state, AppsMsg::Sync(updated));
            }
        }
        apps::update(
            &mut app.state,
            AppsMsg::Resize {
                area,
                metrics: self.dialogs.metrics,
            },
        );
        apps::update(&mut app.state, AppsMsg::Tick(now));
        apps::render(area, buf, &app.state, palette);
        apps::cursor(area, &app.state)
    }
}

pub(super) fn write(sid: &str, id: String, body: Value, receipt: Option<(u64, bool)>) -> Feature {
    Feature::SessionAppWrite {
        sid: sid.into(),
        id,
        body,
        receipt,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crossterm::event::{KeyEvent, KeyModifiers};
    use serde_json::json;

    #[test]
    fn accepted_session_action_reads_a_newer_view() {
        let mut runtime = Runtime::default();
        let view = json!({"id":"app", "seq":1, "is_summary":true});
        runtime
            .live
            .entry("sid".into())
            .or_default()
            .panes
            .push(Pane::opened(view.clone()));
        runtime.start_session_app("sid", view, Placement::Sidebar, None);
        let input =
            runtime.session_app_written("sid", "app", None, json!({"is_accepted":true,"seq":1}));
        assert!(input.requests.is_empty());
        let input =
            runtime.session_app_written("sid", "app", None, json!({"is_accepted":true,"seq":2}));
        assert!(
            matches!(input.requests.as_slice(), [Feature::SessionAppRead {sid, id}] if sid == "sid" && id == "app")
        );
        let saved = json!({"id":"app", "seq":2, "nodes":[{"id":"handle","type":"plaintext","value":"saved"}]});
        runtime.session_app_read("sid", "app", Ok(json!({"view":saved})));
        runtime.session_app_read(
            "sid",
            "app",
            Ok(json!({"view":{"id":"app", "seq":1, "nodes":[]}})),
        );
        assert_eq!(runtime.live["sid"].panes[0].view["seq"], 2);
        assert_eq!(
            runtime.live["sid"].panes[0].view["nodes"][0]["value"],
            "saved"
        );
    }

    #[test]
    fn app_picker_keeps_both_scopes_in_reference_order() {
        let mut runtime = Runtime::default();
        let mut app = crate::state::App::new(None);
        app.fleet_apps
            .loaded(json!([{"id":"fleet", "title":"A fleet app"}]));
        runtime.session_app_list(
            &app,
            "sid",
            Ok(json!([{"id":"session", "title":"Z session app"}])),
            0,
        );
        let Dialog::Picker(picker) = &runtime.dialogs.top().unwrap().dialog else {
            panic!("expected app picker");
        };
        assert_eq!(picker.items.len(), 2);
        assert_eq!(picker.items[0].value["sid"], "sid");
        assert_eq!(picker.items[1].value["view"]["id"], "fleet");
        assert!(picker.items[1].value["sid"].is_null());
    }

    #[test]
    fn selected_app_actions_preserve_session_id_and_refusals() {
        let mut runtime = Runtime::default();
        let view = json!({"id":"app", "title":"Test app", "seq":1, "nodes":[]});
        runtime.start_session_app("sid", view, Placement::Sidebar, None);
        let input = runtime.session_app_effects(
            "sid",
            vec![Effect::Action {
                view_id: "app".into(),
                action: json!({"action":"activate", "node_id":"start"}),
            }],
        );
        assert!(
            matches!(input.requests.as_slice(), [Feature::SessionAppWrite {
            sid, id, body, receipt: None
        }] if sid == "sid" && id == "app" && body["node_id"] == "start")
        );
        assert!(
            !runtime
                .session_app_written("wrong", "app", None, json!({"is_accepted":false}))
                .repaint
        );
        assert!(
            runtime
                .session_app_written("sid", "app", None, json!({"is_accepted":false}))
                .repaint
        );
        let esc = Event::Key(KeyEvent::new(KeyCode::Esc, KeyModifiers::NONE));
        assert_eq!(
            runtime
                .session_app_panel_input_counted("sid", &esc, 1)
                .unwrap()
                .focus,
            Some(Focus::Chat)
        );
        assert!(runtime.has_session_app_panel("sid"));
    }
}
