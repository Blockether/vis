//! Connect the global Apps picker and overlay to the fleet store.

use super::runtime::{Input, Runtime};
use crate::{
    apps::{self, AppsMsg, Effect, Outcome, Placement, Status},
    dialogs::{self, Dialog, DialogsMsg, Item, Modal, Picker, PickerOptions},
    network::{Feature, FleetAction},
    state::{App, Message},
};
use crossterm::event::{Event, KeyEventKind, MouseButton, MouseEventKind};
use ratatui::layout::Position;
use serde_json::{Value, json};

pub(super) const PICKER: &str = "global-app-picker";

impl Runtime {
    pub(super) fn pick_global_app(&mut self, app: &App, now: u64) -> Input {
        if self.dialogs.is_active() || self.global_app.view.is_some() {
            return Input::default();
        }
        let global: Vec<_> = app.fleet_apps.views().cloned().collect();
        let items: Vec<_> = apps::picker_items(&[], &global)
            .into_iter()
            .map(|row| {
                let view = app.fleet_apps.view(&row.id).cloned().unwrap_or_default();
                Item {
                    id: json!(row.id),
                    label: row.label,
                    hint: Some(row.hint),
                    description: Some(row.description.into()),
                    value: view,
                    ..Item::default()
                }
            })
            .collect();
        if items.is_empty() {
            return Input {
                messages: vec![Message::LocalNotice {
                    text: "No app is open.".into(),
                    now_ms: now,
                }],
                repaint: true,
                ..Input::default()
            };
        }
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new(
                PICKER,
                "Apps",
                Dialog::Picker(Picker::new(
                    items,
                    PickerOptions {
                        content_height: true,
                        enter_label: Some("open".into()),
                        ..PickerOptions::default()
                    },
                )),
            )),
        );
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub(super) fn choose_global_app(&mut self, view: Value) -> Input {
        self.update_global_app(AppsMsg::Open {
            view,
            placement: Placement::Global,
        })
    }

    pub(super) fn global_app_input(&mut self, event: Event) -> Input {
        let msg = match event {
            Event::Key(key) if key.kind != KeyEventKind::Release => AppsMsg::Key(key),
            Event::Paste(text) => AppsMsg::Paste(text),
            Event::Mouse(mouse) => match mouse.kind {
                MouseEventKind::Down(MouseButton::Left) => {
                    AppsMsg::Click(Position::new(mouse.column, mouse.row))
                }
                MouseEventKind::ScrollUp => AppsMsg::Scroll(-3),
                MouseEventKind::ScrollDown => AppsMsg::Scroll(3),
                _ => return Input::default(),
            },
            _ => return Input::default(),
        };
        self.update_global_app(msg)
    }

    fn update_global_app(&mut self, msg: AppsMsg) -> Input {
        let effects = apps::update(&mut self.global_app, msg);
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        for effect in effects {
            match effect {
                Effect::OpenOwner(id) => {
                    if self
                        .global_app
                        .view
                        .as_ref()
                        .is_some_and(|view| Status::from_wire(view) == Status::Away)
                    {
                        input.requests.push(Feature::FleetAppAction {
                            id,
                            kind: FleetAction::Connect,
                            body: json!({"action":"connect"}),
                        });
                    } else {
                        input.messages.push(self.read_global_app(id, true));
                    }
                }
                Effect::Reload(id) => input.messages.push(self.read_global_app(id, true)),
                Effect::Action { view_id, action } => {
                    input.requests.push(Feature::FleetAppAction {
                        id: view_id,
                        kind: FleetAction::Run,
                        body: action,
                    })
                }
                Effect::Save {
                    view_id,
                    request,
                    action,
                } => input.requests.push(Feature::FleetAppAction {
                    id: view_id,
                    kind: FleetAction::Save(request),
                    body: action,
                }),
                Effect::Send {
                    view_id,
                    request,
                    action,
                } => input.requests.push(Feature::FleetAppAction {
                    id: view_id,
                    kind: FleetAction::Send(request),
                    body: action,
                }),
                Effect::NeedSendKey => {
                    use std::sync::atomic::{AtomicU64, Ordering};
                    static SERIAL: AtomicU64 = AtomicU64::new(0);
                    let serial = SERIAL.fetch_add(1, Ordering::Relaxed);
                    input.merge(self.update_global_app(AppsMsg::SendKey(format!(
                        "tui-app-{}-{}-{serial}",
                        std::process::id(),
                        self.global_app.now_ms
                    ))));
                }
                Effect::EditField(node) => {
                    if let Some(view) = self
                        .global_app
                        .view
                        .as_ref()
                        .and_then(|view| view["id"].as_str())
                    {
                        self.edit_app_text(None, view.into(), &node);
                    }
                }
                Effect::Copy(text) => input.copy = Some(text),
                Effect::OpenLink(url) => input.requests.push(Feature::OpenTarget(url)),
                Effect::Media { node, play } => input.requests.push(Feature::OpenMedia {
                    node,
                    before: !play,
                }),
                _ => {}
            }
        }
        input
    }

    fn read_global_app(&self, id: String, whole: bool) -> Message {
        Message::ReadFleetApp {
            id,
            now_ms: self.global_app.now_ms,
            whole,
        }
    }

    pub(super) fn sync_global_app(&mut self, app: &App, now: u64) -> Option<Message> {
        self.global_app.now_ms = now;
        let id = self.global_app.view.as_ref()?["id"].as_str()?.to_owned();
        if let Some(view) = app.fleet_apps.view(&id)
            && self.global_app.view.as_ref() != Some(view)
        {
            apps::update(&mut self.global_app, AppsMsg::Sync(view.clone()));
        }
        app.fleet_apps
            .needs_read(&id)
            .then(|| self.read_global_app(id, false))
    }

    pub(super) fn global_action_reply(
        &mut self,
        id: String,
        kind: FleetAction,
        outcome: Value,
    ) -> Input {
        let Some(view) = self
            .global_app
            .view
            .as_ref()
            .filter(|view| view["id"] == id)
        else {
            return Input::default();
        };
        let accepted = outcome["is_accepted"] == true;
        let conflict = Outcome::from_wire(&outcome) == Outcome::Conflict;
        let ahead =
            outcome["seq"].as_u64().unwrap_or_default() > view["seq"].as_u64().unwrap_or_default();
        let mut input = Input {
            repaint: true,
            ..Input::default()
        };
        if let FleetAction::Save(request) = kind {
            input.merge(self.update_global_app(AppsMsg::Saved { request, outcome }));
        } else if let FleetAction::Send(request) = kind {
            input.merge(self.update_global_app(AppsMsg::Sent { request, outcome }));
        } else if !accepted && kind == FleetAction::Run {
            self.global_app.notice = Some(refusal(&outcome));
        }
        if (accepted && (kind == FleetAction::Connect || ahead))
            || (matches!(kind, FleetAction::Save(_)) && conflict)
        {
            input
                .messages
                .push(self.read_global_app(id, kind == FleetAction::Connect || conflict));
        }
        input
    }
}

fn refusal(outcome: &Value) -> String {
    let reason = outcome["reason"].as_str().unwrap_or_default();
    match reason {
        "offline" => "Offline: the gateway is out of reach".into(),
        "closed" => "The app is closed".into(),
        "disconnected" => "Disconnected: the app waits for its owner".into(),
        "unbound" => "That key has no app action".into(),
        "disabled" => "That control is disabled".into(),
        reason => outcome["message"]
            .as_str()
            .or(Some(reason))
            .filter(|s| !s.is_empty())
            .map_or_else(|| "Refused".into(), |text| format!("Refused: {text}")),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};

    #[test]
    fn global_picker_and_actions_are_not_bound_to_a_session() {
        let mut app = App::new(None);
        let mut runtime = Runtime::default();
        let view = json!({"id":"global", "seq":1, "title":"Board", "is_summary":true});
        app.reduce(Message::FleetAppFrame(
            json!({"kind":"live", "type":"view.open", "view":view}),
        ));
        runtime.command(&app, &mut Default::default(), "session-apps");
        assert_eq!(runtime.dialogs.top().unwrap().id, PICKER);
        let input = runtime.overlay_input(
            Event::Key(KeyEvent::new(KeyCode::Enter, KeyModifiers::NONE)),
            0,
        );
        assert!(
            matches!(input.messages.as_slice(), [Message::ReadFleetApp { id, whole: true,.. }] if id == "global")
        );
        assert_eq!(runtime.global_app.placement, Placement::Global);
        let input = runtime.global_action_reply(
            "global".into(),
            FleetAction::Run,
            json!({"reason":"disabled"}),
        );
        assert!(input.repaint);
        assert_eq!(
            runtime.global_app.notice.as_deref(),
            Some("That control is disabled")
        );
    }

    #[test]
    fn fleet_text_field_submits_one_change_and_refreshes() {
        let mut runtime = Runtime::default();
        let node = json!({"id":"handle", "type":"plaintext", "label":"Contact handle"});
        runtime.choose_global_app(json!({"id":"global", "seq":1, "nodes":[node]}));
        apps::update(
            &mut runtime.global_app,
            AppsMsg::Resize {
                area: ratatui::layout::Rect::new(0, 0, 120, 40),
                metrics: Default::default(),
            },
        );
        runtime.global_app_input(Event::Key(KeyEvent::new(
            KeyCode::Enter,
            KeyModifiers::NONE,
        )));
        assert_eq!(
            runtime.dialogs.top().unwrap().id,
            crate::shell::app_field::ID
        );
        runtime.overlay_input(Event::Paste("reader@example.test".into()), 0);
        let input = runtime.overlay_input(
            Event::Key(KeyEvent::new(KeyCode::Enter, KeyModifiers::NONE)),
            0,
        );
        assert!(
            matches!(input.requests.as_slice(), [Feature::FleetAppAction {
                id, kind: FleetAction::Run, body
            }] if id == "global" && *body == json!({
                "action":"change", "node_id":"handle", "value":"reader@example.test"
            }))
        );
        let input = runtime.global_action_reply(
            "global".into(),
            FleetAction::Run,
            json!({"is_accepted":true,"seq":2}),
        );
        assert!(matches!(input.messages.as_slice(), [Message::ReadFleetApp {
            id, whole: false, ..
        }] if id == "global"));
    }

    #[test]
    fn gap_read_retries_two_seconds_after_failure() {
        let mut apps = crate::apps::fleet::FleetApps::default();
        assert!(apps.begin_read("app", 100));
        assert!(!apps.begin_read("app", 10_000));
        assert!(!apps.finish_read("app", None, 1000));
        assert!(!apps.begin_read("app", 2999));
        assert!(apps.begin_read("app", 3000));
    }
}
