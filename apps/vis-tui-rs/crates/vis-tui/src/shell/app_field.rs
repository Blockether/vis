//! Edit an app text field with the shared input dialog.

use serde_json::{Value, json};

use super::runtime::{Input, Runtime};
use crate::{
    dialogs::{self, Dialog, DialogResult, DialogsMsg, Modal, Region, TextInput},
    network::{Feature, FleetAction},
};

pub(crate) const ID: &str = "app/text-field";

pub(super) struct Field {
    session: Option<String>,
    view: String,
    node: String,
}

impl Runtime {
    pub(super) fn edit_app_text(&mut self, session: Option<&str>, view: String, node: &Value) {
        if node["type"] != "plaintext" || node["is_secret"] == true {
            return;
        }
        let Some((id, label)) = node["id"].as_str().zip(node["label"].as_str()) else {
            return;
        };
        let input = TextInput::new("Value", node["value"].as_str().unwrap_or_default());
        self.app_field = Some(Field {
            session: session.map(str::to_owned),
            view,
            node: id.into(),
        });
        let mut modal = Modal::new(ID, label, Dialog::Input(input));
        modal.host.region = Some(Region { anchor_row: None });
        dialogs::update(&mut self.dialogs, DialogsMsg::Open(modal));
    }

    pub(super) fn finish_app_text(&mut self, result: DialogResult) -> Input {
        let (Some(field), DialogResult::Text(value)) = (self.app_field.take(), result) else {
            return Input::default();
        };
        let body = json!({"action":"change", "node_id":field.node, "value":value});
        let request = match field.session {
            Some(sid) => super::session_apps::write(&sid, field.view, body, None),
            None => Feature::FleetAppAction {
                id: field.view,
                kind: FleetAction::Run,
                body,
            },
        };
        Input {
            requests: vec![request],
            repaint: true,
            ..Input::default()
        }
    }
}
