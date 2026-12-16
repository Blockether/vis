//! Team inspector opened by the shared agent chord.

use serde_json::json;

use super::runtime::{Input, Runtime};
use crate::{
    agent_team::{details, model},
    dialogs::{self, Dialog, DialogsMsg, Item, Modal, Picker, PickerOptions},
    state::SessionState,
};

pub(super) const PREFIX: &str = "session-team:";

impl Runtime {
    pub(super) fn team_key(&mut self, session: &SessionState) -> Input {
        let sid = &session.id;
        let parent = model::breadcrumb(sid, &self.agents).map(|row| row.parent_id);
        let team = details::picker(
            &self.agents,
            parent.as_deref(),
            session.team.stale,
            self.dialogs.area.width,
            self.navigator.now_ms,
        );
        let items = team
            .entries
            .into_iter()
            .map(|row| {
                let value = match row.choice {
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
}
