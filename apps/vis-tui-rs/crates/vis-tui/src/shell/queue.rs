//! Draw the queue mirror and route its controls to the session reducer.

use super::runtime::{Input, Runtime};
use crate::{
    composer::queue::{self, Control, QueueInput},
    state::{App, Message, QueueMsg, SessionMsg, SessionState},
};
use crossterm::event::Event;

pub(crate) struct View {
    rows: Vec<queue::Row>,
    pause: Option<queue::Pause>,
    focus: Option<queue::Focus>,
}

impl View {
    pub(crate) fn new(session: &SessionState, now: u64) -> Self {
        let pending = &session.queue;
        Self {
            rows: pending
                .rows
                .iter()
                .map(|row| queue::Row {
                    text: row.draft.text.clone(),
                    preview: row.preview.clone(),
                    turn_id: row.turn_id.clone(),
                    client_id: row.client_id.clone(),
                    unsent: row.turn_id.is_none() && !row.awaiting_ack,
                    deliver: queue::Delivery::from_wire(row.delivery.wire()),
                })
                .collect(),
            pause: pending.paused.as_ref().map(|pause| queue::Pause {
                breaker_open: pause["reason"] == "breaker_open",
                reason: pause["reason"].as_str().map(str::to_owned),
            }),
            focus: pending.focus.map(|index| queue::Focus {
                index,
                marked: pending.selected_keys().clone(),
                undo: pending.can_undo(now),
            }),
        }
    }

    pub(crate) fn tray<'a>(
        &'a self,
        session: &'a SessionState,
        under_team: bool,
    ) -> queue::Tray<'a> {
        queue::Tray {
            rows: &self.rows,
            focus: self.focus.as_ref(),
            pause: self.pause.as_ref(),
            session_id: &session.id,
            running: session.active_turn.is_some(),
            under_team,
        }
    }
}

fn action(session: &SessionState, msg: QueueMsg) -> Input {
    Input {
        messages: vec![Message::Session {
            id: session.id.clone(),
            action: SessionMsg::Queue(msg),
        }],
        repaint: true,
        ..Input::default()
    }
}

impl Runtime {
    pub(super) fn queue_command(&mut self, app: &App, verb: &str) -> Input {
        let Some(session) = app.active_session() else {
            return Input::default();
        };
        if verb == "queue-send-all-now" {
            return action(session, QueueMsg::SendNow);
        }
        if session.queue.rows.is_empty() {
            self.info_notice("Nothing is queued", 1500);
            return Input {
                repaint: true,
                ..Input::default()
            };
        }
        action(session, QueueMsg::SelectNewest)
    }

    pub fn queue_event(&mut self, app: &App, event: &Event, now_ms: u64) -> Option<Input> {
        let session = app.active_session()?;
        session.queue.focus?;
        let Event::Key(key) = event else { return None };
        let message = match queue::focus_event(*key)? {
            QueueInput::Move(by) => QueueMsg::FocusBy(by),
            QueueInput::Reorder(by) => QueueMsg::MoveSelected(by),
            QueueInput::Select(index) => QueueMsg::Select(index),
            QueueInput::Edit => QueueMsg::EditSelected,
            QueueInput::Remove => QueueMsg::DeleteSelected { now_ms },
            QueueInput::Mark => QueueMsg::ToggleSelection,
            QueueInput::Deliver(deliver) => QueueMsg::SetFocusedDelivery(match deliver {
                queue::Delivery::TurnEnd => crate::state::Delivery::TurnEnd,
                queue::Delivery::NextIteration => crate::state::Delivery::NextIteration,
            }),
            QueueInput::Undo => QueueMsg::Undo {
                now_ms,
                client_id: self.prompt.client_id(now_ms),
            },
            QueueInput::Blur => QueueMsg::Unfocus,
        };
        Some(action(session, message))
    }

    pub(super) fn queue_click(&mut self, app: &App, control: Control) -> Input {
        let Some(session) = app.active_session() else {
            return Input::default();
        };
        match control {
            Control::Edit => self.queue_command(app, "queue-edit"),
            Control::SendAll { session_id } if session_id == session.id => {
                action(session, QueueMsg::SendNow)
            }
            Control::Send {
                session_id,
                turn_id,
                ..
            } if session_id == session.id => {
                let Some(index) = session
                    .queue
                    .rows
                    .iter()
                    .position(|row| row.turn_id.as_deref() == Some(&turn_id))
                else {
                    return Input::default();
                };
                action(session, QueueMsg::ToggleDelivery(Some(index)))
            }
            _ => Input::default(),
        }
    }
}
