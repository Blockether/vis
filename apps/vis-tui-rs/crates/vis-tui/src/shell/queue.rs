use super::runtime::{Input, Runtime};
use crate::{
    composer::queue::{self, QueueInput},
    state::{App, Delivery, Message, QueueMsg, SessionMsg},
};
use crossterm::event::Event;

pub(super) fn action(sid: &str, action: QueueMsg) -> Input {
    Input {
        repaint: true,
        messages: vec![Message::Session {
            id: sid.into(),
            action: SessionMsg::Queue(action),
        }],
        ..Input::default()
    }
}

impl Runtime {
    /// A focused queue consumes its keys ahead of the composer.
    pub fn queue_event(
        &mut self,
        app: &App,
        event: &Event,
        now: u64,
    ) -> (Option<Input>, Option<Message>) {
        let Some(session) = app.active_session() else {
            return (None, None);
        };
        if session.queue.focus.is_none()
            || (session.queue.rows.is_empty() && !session.queue.undo_open(now))
        {
            return (None, None);
        }
        let Event::Key(key) = event else {
            return (None, None);
        };
        let Some(key) = queue::focus_event(*key) else {
            return (None, action(&session.id, QueueMsg::Unfocus).messages.pop());
        };
        let msg = match key {
            QueueInput::Move(delta) => QueueMsg::FocusBy(delta),
            QueueInput::Reorder(delta) => QueueMsg::MoveSelected(delta),
            QueueInput::Select(index) => QueueMsg::FocusIndex(index),
            QueueInput::Edit => QueueMsg::EditSelected,
            QueueInput::Remove => {
                let count = session.queue.focused_count();
                if count > 0 {
                    use crate::agent_team::notifications::Notice;
                    let plural = if count == 1 { "" } else { "s" };
                    self.team.notifications.push(
                        Notice {
                            id: format!("queue-remove:{now}"),
                            text: format!("Removed {count} queued message{plural} · u undo"),
                            ttl_ms: Some(3000),
                            ..Notice::default()
                        },
                        now as i64,
                    );
                }
                QueueMsg::DeleteSelected { now_ms: now }
            }
            QueueInput::Mark => QueueMsg::ToggleSelection,
            QueueInput::Deliver(queue::Delivery::NextIteration) => {
                QueueMsg::DeliverSelected(Delivery::NextIteration)
            }
            QueueInput::Deliver(queue::Delivery::TurnEnd) => {
                QueueMsg::DeliverSelected(Delivery::TurnEnd)
            }
            QueueInput::Undo => QueueMsg::Undo {
                now_ms: now,
                client_id: self.prompt.client_id(now),
            },
            QueueInput::Resume => QueueMsg::Resume,
            QueueInput::Blur => QueueMsg::Unfocus,
        };
        (Some(action(&session.id, msg)), None)
    }
}
