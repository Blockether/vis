//! Team inspector opened by the shared agent chord.

use serde_json::json;

use super::runtime::{Input, Runtime};
use crate::{
    agent_team::{details, model},
    dialogs::{self, Dialog, DialogResult, DialogsMsg, Item, Modal, Picker, PickerOptions},
    network::Feature,
    state::App,
};

pub(super) const PREFIX: &str = "session-team:";

impl Runtime {
    pub(super) fn team_key(&self, sid: &str) -> Input {
        Input {
            requests: vec![Feature::TeamEnabled(sid.into())],
            ..Input::default()
        }
    }

    pub(super) fn team_key_reply(&mut self, app: &App, sid: &str, enabled: bool) -> Input {
        if !enabled || self.dialogs.is_active() || app.active_session().is_none_or(|s| s.id != sid)
        {
            return Input::default();
        }
        let parent = model::breadcrumb(sid, &self.agents).map(|row| row.parent_id);
        let team = details::picker(
            &self.agents,
            parent.as_deref(),
            true,
            app.active_session().is_some_and(|s| s.team.stale),
            self.dialogs.area.width,
            self.navigator.now_ms,
        );
        let items = team
            .entries
            .into_iter()
            .map(|row| {
                let value = match row.choice {
                    Some(details::Choice::Refresh) => json!({"refresh": true}),
                    Some(details::Choice::Parent(id) | details::Choice::Child(id)) => json!(id),
                    None => serde_json::Value::Null,
                };
                Item {
                    id: value.clone(),
                    value,
                    label: row.label,
                    section: row.section,
                    search_text: Some(row.search),
                    ..Item::default()
                }
            })
            .collect();
        let picker = Picker::new(
            items,
            PickerOptions {
                filter: true,
                content_height: true,
                require_value: true,
                ..PickerOptions::default()
            },
        );
        dialogs::update(
            &mut self.dialogs,
            DialogsMsg::Open(Modal::new(
                format!("{PREFIX}{sid}"),
                team.title,
                Dialog::Picker(picker),
            )),
        );
        Input {
            repaint: true,
            ..Input::default()
        }
    }

    pub(super) fn finish_team_key(&self, sid: &str, result: DialogResult) -> Input {
        let DialogResult::Item(item) = result else {
            return Input::default();
        };
        if item.value["refresh"] == true {
            self.team_key(sid)
        } else {
            Input {
                open: item.value.as_str().map(str::to_owned),
                ..Input::default()
            }
        }
    }
}
