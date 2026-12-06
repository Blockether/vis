//! Open the team inspector instead of changing the timeline.

use serde_json::Value;

use super::runtime::{Input, Runtime};
use crate::{
    agent_team::{details, model},
    dialogs::{self, Dialog, DialogResult, DialogsMsg, Item, Modal, Picker, PickerOptions},
    state::App,
};

pub(super) const ID: &str = "agents/picker";
const REFRESH: &str = "refresh";

impl Runtime {
    pub(super) fn open_agent_team(&mut self, app: &App, cols: u16) -> Input {
        let Some(session) = app.active_session().filter(|s| s.subagents_enabled) else {
            return Input::default();
        };
        let parent = model::breadcrumb(&session.id, &self.agents);
        let picker = details::picker(
            &self.agents,
            parent.as_ref().map(|b| b.parent_id.as_str()),
            true,
            session.team.stale,
            cols,
            self.now_ms as i64,
        );
        let items = picker
            .entries
            .into_iter()
            .map(|entry| {
                let (id, value) = match entry.choice {
                    Some(details::Choice::Refresh) => (Value::String(REFRESH.into()), Value::Null),
                    Some(details::Choice::Child(id) | details::Choice::Parent(id)) => {
                        (Value::Null, Value::String(id))
                    }
                    None => (Value::Null, Value::Null),
                };
                Item {
                    id,
                    value,
                    label: entry.label,
                    search_text: Some(entry.search),
                    section: entry.section,
                    ..Item::default()
                }
            })
            .collect();
        let modal = Modal::new(
            ID,
            picker.title,
            Dialog::Picker(Picker::new(
                items,
                PickerOptions {
                    filter: true,
                    content_height: true,
                    ..PickerOptions::default()
                },
            )),
        );
        dialogs::update(&mut self.dialogs, DialogsMsg::Open(modal));
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub(super) fn finish_agent_team(&mut self, result: DialogResult) -> Input {
        let mut out = Input {
            repaint: true,
            ..Input::default()
        };
        if let DialogResult::Item(item) = result {
            if item.id == REFRESH || item.value.is_null() {
                out.command = Some("agent-team".into());
            } else {
                out.open = item.value.as_str().map(str::to_owned);
            }
        }
        out
    }
}
