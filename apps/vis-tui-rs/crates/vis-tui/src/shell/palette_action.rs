//! Run palette actions that need session data before they can open a dialog.

use vis_tui_wire::{Client, navigator::Query};

use crate::{
    navigator::{
        menu::{Dialog, Target},
        modal,
    },
    network::Feature,
    state::App,
};

use super::runtime::{Input, Runtime};

#[derive(Default)]
pub(super) struct State {
    serial: u64,
    pending: Option<u64>,
}

impl State {
    pub(super) fn waiting(&self) -> bool {
        self.pending.is_some()
    }
}

pub struct Read {
    ticket: u64,
    sid: String,
    target: Target,
}

pub struct Reply {
    read: Read,
    title: Option<String>,
}

impl Read {
    pub(crate) async fn run(self, client: &Client) -> Reply {
        let title = client
            .navigator_query(&Query::Inspect {
                session: self.sid.clone(),
            })
            .await
            .ok()
            .and_then(|row| row["title"].as_str().map(str::to_owned));
        Reply { read: self, title }
    }
}

impl Runtime {
    pub(super) fn palette_action(&mut self, app: &App, verb: &str) -> Option<Input> {
        if verb != "rename-session" {
            return None;
        }
        let Some(session) = app.active_session() else {
            return Some(Input::default());
        };
        self.palette.serial = self.palette.serial.wrapping_add(1);
        let ticket = self.palette.serial;
        self.palette.pending = Some(ticket);
        Some(Input {
            requests: vec![Feature::Palette(Read {
                ticket,
                sid: session.id.clone(),
                target: Target::Session {
                    project: session.project_id.clone().unwrap_or_default(),
                    group: session.group_id.clone(),
                    id: session.id.clone(),
                },
            })],
            ..Input::default()
        })
    }

    pub(super) fn palette_reply(&mut self, app: &App, reply: Reply) -> Input {
        let Reply { read, title } = reply;
        if self.palette.pending != Some(read.ticket) {
            return Input::default();
        }
        self.palette.pending = None;
        if app.active_session().is_some_and(|s| s.id == read.sid) && !self.dialogs.is_active() {
            self.open_navigator_modal(modal::action(Dialog::Rename {
                target: read.target,
                current: title.unwrap_or_default(),
            }));
        }
        Input {
            repaint: true,
            ..Input::default()
        }
    }
}
