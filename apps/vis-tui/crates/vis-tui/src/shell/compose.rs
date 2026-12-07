//! Project the active draft into the terminal editor and return changes to the reducer.

use crossterm::event::Event;
use serde_json::{Value, json};

use crate::{
    composer::{
        self, ComposerEffect, ComposerMsg, ComposerState, Submission, attachments::Attachment,
        keymap::Action, paste,
    },
    state::{App, Draft, Message, QueueMsg, SessionMsg},
};

#[derive(Default)]
pub struct Prompt {
    pub editor: ComposerState,
    session: Option<String>,
    saved: Draft,
    serial: u64,
}

#[derive(Default)]
pub struct Input {
    pub messages: Vec<Message>,
    pub action: Option<Action>,
    pub agent_row: Option<usize>,
    pub quit: bool,
}

impl Prompt {
    pub fn sync(&mut self, app: &App) {
        let session = app.active_session();
        let id = session.map(|s| s.id.as_str());
        let draft = session.map(|s| &s.draft);
        if id != self.session.as_deref() || draft.is_some_and(|d| d != &self.saved) {
            self.session = id.map(str::to_owned);
            self.saved = draft.cloned().unwrap_or_default();
            let saved = &self.saved;
            let restore = Submission {
                visible: saved.text.clone(),
                text: saved.text.clone(),
                attachments: saved
                    .attachments
                    .iter()
                    .map(Attachment::from_wire)
                    .collect(),
                pastes: paste::tokens(&saved.text)
                    .filter_map(|t| Some((t.id, saved.pastes.get(t.text)?.clone())))
                    .collect(),
                paste_counter: saved.paste_counter,
                image_counter: saved.image_counter,
            };
            composer::update(&mut self.editor, ComposerMsg::Restore(restore));
            if let Some(cursor) = saved.cursor {
                self.editor.editor.set_caret(cursor, false);
            }
        }
        self.editor.turn_running = session.is_some_and(|s| s.active_turn.is_some());
        self.editor.commands = session
            .and_then(|s| s.slashes["commands"].as_array())
            .cloned()
            .unwrap_or_default();
    }

    pub fn accepts(&self, event: &Event) -> bool {
        use crossterm::event::{KeyCode, KeyModifiers};
        self.session.is_some()
            || self.editor.prefix_group().is_some()
            || matches!(event,
            Event::Key(key) if key.code == KeyCode::Char(composer::keymap::prefix())
                && key.modifiers.intersects(KeyModifiers::CONTROL | KeyModifiers::ALT))
    }

    pub fn input(&mut self, event: Event, now_ms: u64) -> Input {
        let msg = match event {
            Event::Key(key) => ComposerMsg::Key(key),
            // File intake runs outside the host. Text paste does not read paths.
            Event::Paste(text) => ComposerMsg::PasteText(text),
            _ => return Input::default(),
        };
        let effects = composer::update(&mut self.editor, msg);
        self.finish(effects, now_ms)
    }

    pub(super) fn accept_attachments(&mut self, items: Vec<Attachment>) -> Input {
        let effects = composer::update(&mut self.editor, ComposerMsg::AcceptAttachments(items));
        self.finish(effects, 0)
    }

    pub fn remove(&mut self, id: String, now_ms: u64) -> Input {
        let effects = composer::update(&mut self.editor, ComposerMsg::RemoveAttachment(id));
        self.finish(effects, now_ms)
    }

    fn finish(&mut self, effects: Vec<ComposerEffect>, now_ms: u64) -> Input {
        let mut output = Input::default();
        let id = self.session.as_deref();
        let mut session_action = |action| {
            if let Some(id) = id {
                output.messages.push(Message::Session {
                    id: id.into(),
                    action,
                });
            }
        };
        let text = self.editor.editor.text();
        let attachments_changed = self.editor.attachments.len() != self.saved.attachments.len()
            || self
                .editor
                .attachments
                .iter()
                .zip(&self.saved.attachments)
                .any(|(a, b)| a.id != b["id"].as_str().unwrap_or_default());
        if id.is_some()
            && (text != self.saved.text
                || attachments_changed
                || self.editor.paste_counter != self.saved.paste_counter)
        {
            self.saved = Draft {
                text: text.into(),
                cursor: Some(self.editor.editor.caret()),
                pastes: paste::tokens(text)
                    .filter_map(|t| Some((t.text.into(), self.editor.pastes.get(&t.id)?.clone())))
                    .collect(),
                paste_counter: self.editor.paste_counter,
                attachments: retain_attachments(&self.editor.attachments, &self.saved.attachments),
                image_counter: self.editor.image_counter,
                queue_edit_position: self.saved.queue_edit_position,
            };
            session_action(SessionMsg::SetDraft(self.saved.clone()));
        }
        for effect in effects {
            match effect {
                ComposerEffect::Action(action) => output.action = Some(action),
                ComposerEffect::AgentRow(row) => output.agent_row = Some(row + 1),
                ComposerEffect::Quit => output.quit = true,
                ComposerEffect::Cancel => session_action(SessionMsg::Cancel { now_ms }),
                ComposerEffect::HistoryPrevious => session_action(SessionMsg::HistoryPrevious),
                ComposerEffect::HistoryNext => session_action(SessionMsg::HistoryNext),
                ComposerEffect::QueueRow(row) => {
                    session_action(SessionMsg::Queue(QueueMsg::Edit(Some(row))))
                }
                ComposerEffect::Submit(_) if self.saved.is_dirty() => {
                    self.serial = self.serial.wrapping_add(1);
                    let client_id = format!("tui-{}-{now_ms}-{}", std::process::id(), self.serial);
                    session_action(SessionMsg::Submit { client_id, now_ms });
                }
                _ => {}
            }
        }
        output
    }
}

fn retain_attachments(attachments: &[Attachment], previous: &[Value]) -> Vec<Value> {
    attachments.iter().map(|a| {
        previous.iter().find(|row| row["id"].as_str() == Some(&a.id)).cloned().unwrap_or_else(|| json!({
            "id": a.id, "filename": a.filename, "media_type": a.media_type, "size": a.size,
            "base64": a.restored_base64,
            "reference": a.image_number.map(paste::image_reference),
        }))
    }).collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};

    fn press(prompt: &mut Prompt, code: KeyCode, modifiers: KeyModifiers) -> Input {
        prompt.input(Event::Key(KeyEvent::new(code, modifiers)), 1)
    }

    #[test]
    fn abort_and_ctrl_c_stop_a_turn_without_clearing_a_dirty_prompt() {
        let mut prompt = Prompt {
            session: Some("current".into()),
            ..Prompt::default()
        };
        let _ = prompt.input(Event::Paste("keep this draft".into()), 1);
        prompt.editor.turn_running = true;
        for (code, modifier) in [
            (KeyCode::Esc, KeyModifiers::NONE),
            (KeyCode::Char('c'), KeyModifiers::CONTROL),
        ] {
            assert!(matches!(
                press(&mut prompt, code, modifier).messages.as_slice(),
                [Message::Session {
                    action: SessionMsg::Cancel { .. },
                    ..
                }]
            ));
            assert_eq!(prompt.editor.editor.text(), "keep this draft");
        }
        prompt.editor.turn_running = false;
        let input = press(&mut prompt, KeyCode::Char('c'), KeyModifiers::CONTROL);
        assert!(!input.quit);
        assert!(prompt.editor.editor.is_empty());
        assert!(press(&mut prompt, KeyCode::Char('c'), KeyModifiers::CONTROL).quit);
    }

    #[test]
    fn chrome_and_editor_share_the_same_command_bindings() {
        let mut prompt = Prompt::default();
        assert_eq!(
            prompt.editor.keymap().chord("pick-reasoning").as_deref(),
            Some("C-x m r")
        );
        for ch in ['x', 'm'] {
            let modifiers = if ch == 'x' {
                KeyModifiers::CONTROL
            } else {
                KeyModifiers::NONE
            };
            assert!(
                press(&mut prompt, KeyCode::Char(ch), modifiers)
                    .action
                    .is_none()
            );
        }
        assert_eq!(
            press(&mut prompt, KeyCode::Char('r'), KeyModifiers::NONE).action,
            Some(Action::Verb("pick-reasoning".into()))
        );
    }

    #[test]
    fn text_paste_and_submit_flow_through_the_active_session() {
        let mut prompt = Prompt {
            session: Some("current".into()),
            ..Prompt::default()
        };
        let input = prompt.input(Event::Paste("one\ntwo".into()), 1);
        let [
            Message::Session {
                id,
                action: SessionMsg::SetDraft(draft),
            },
        ] = input.messages.as_slice()
        else {
            panic!("expected a draft update");
        };
        assert_eq!(id, "current");
        assert_eq!(
            draft.pastes.get(&draft.text).map(String::as_str),
            Some("one\ntwo")
        );
        let submitted = press(&mut prompt, KeyCode::Enter, KeyModifiers::NONE);
        assert!(matches!(
            submitted.messages.as_slice(),
            [Message::Session {
                action: SessionMsg::Submit { .. },
                ..
            }]
        ));
    }
}
