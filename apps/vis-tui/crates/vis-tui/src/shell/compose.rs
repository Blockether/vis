//! Project the active draft into the terminal editor and return changes to the reducer.

use crossterm::event::Event;
use serde_json::{Value, json};

use crate::{
    composer::{
        self, ComposerEffect, ComposerMsg, ComposerState, Submission,
        attachments::{self, Admission, Attachment, Capability},
        keymap::Action,
        paste,
    },
    state::{App, Draft, Message, QueueMsg, SessionMsg},
};

#[derive(Default)]
pub struct PasteIntake {
    capabilities: Option<Capability>,
}

impl PasteIntake {
    /// Resolve file drops and empty clipboard pastes before text reaches the prompt.
    pub async fn admit(
        &mut self,
        client: Option<&vis_tui_wire::Client>,
        text: &str,
        current: &[Attachment],
    ) -> Option<Admission> {
        enum Source {
            Image(Vec<u8>),
            Files(Vec<std::path::PathBuf>),
        }
        let source = if text.is_empty() {
            Source::Image(crate::media::clipboard_png().await?)
        } else if let Some(bytes) = attachments::pasted_png(text) {
            Source::Image(bytes)
        } else {
            let text = text.to_owned();
            Source::Files(
                tokio::task::spawn_blocking(move || {
                    let root = std::env::current_dir().unwrap_or_default();
                    let home = std::env::var_os("HOME")
                        .map(std::path::PathBuf::from)
                        .unwrap_or_default();
                    attachments::dropped_files(&text, &root, &home)
                })
                .await
                .ok()??,
            )
        };
        if self.capabilities.is_none()
            && let Some(client) = client
        {
            self.capabilities = client
                .capabilities()
                .await
                .ok()
                .as_ref()
                .and_then(Capability::from_wire);
        }
        let capability = self.capabilities.clone();
        let current = current
            .iter()
            .map(|a| Attachment {
                id: a.id.clone(),
                ..Attachment::default()
            })
            .collect::<Vec<_>>();
        let result = tokio::task::spawn_blocking(move || match source {
            Source::Image(bytes) => attachments::admit_png(capability.as_ref(), &current, &bytes),
            Source::Files(paths) => attachments::snapshot_files(attachments::admit(
                capability.as_ref(),
                &current,
                &paths,
            )),
        })
        .await;
        Some(result.unwrap_or_else(|_| Admission {
            rejected: vec!["Could not read the attachment.".into()],
            ..Admission::default()
        }))
    }
}

#[derive(Default)]
pub struct Prompt {
    pub editor: ComposerState,
    session: Option<String>,
    saved: Draft,
    serial: u64,
    keybindings: Vec<Value>,
    local_commands: usize,
}

#[derive(Default)]
pub struct Input {
    pub messages: Vec<Message>,
    pub action: Option<Action>,
    pub local_route: bool,
    pub new_session_seed: Option<String>,
    pub agent_row: Option<usize>,
    pub inspect_attachment: Option<String>,
    pub quit: bool,
}

impl Prompt {
    pub fn sync(&mut self, app: &App) {
        let session = app.active_session();
        let local = app.local_tab();
        let id = session
            .map(|s| s.id.as_str())
            .or_else(|| local.map(|t| t.key.as_str()));
        let draft = session
            .map(|s| &s.draft)
            .or_else(|| local.map(|t| &t.draft));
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
        self.editor.prediction = session.and_then(|s| s.prediction.clone());
        self.editor.turn_running = session.is_some_and(|s| s.active_turn.is_some());
        let bindings = session.map_or(&[][..], |s| s.keybindings.as_slice());
        if self.keybindings != bindings {
            self.keybindings = bindings.to_vec();
            self.editor.keymap = Some(composer::keymap::Keymap::from_wire(bindings));
        }
        self.editor.commands = super::palette::slash_aliases(
            self.editor.keymap(),
            session.is_some_and(|s| !s.turns.is_empty()),
            session.is_some_and(crate::state::SessionState::thinking_summary_available),
        );
        self.local_commands = self.editor.commands.len();
        if let Some(commands) = session.and_then(|s| s.slashes["commands"].as_array()) {
            self.editor.commands.extend(commands.iter().cloned());
        }
    }

    pub(super) fn clear_local_command(&mut self, sid: &str) {
        if self.session.as_deref() == Some(sid) {
            self.saved = Draft::default();
            composer::update(&mut self.editor, ComposerMsg::Reset);
        }
    }

    pub(super) fn bare_command(&mut self, text: String, now_ms: u64) -> SessionMsg {
        let client_id = self.client_id(now_ms);
        SessionMsg::SubmitCommand {
            text,
            client_id,
            now_ms,
        }
    }

    pub(super) fn client_id(&mut self, now_ms: u64) -> String {
        next_client_id(&mut self.serial, now_ms)
    }

    pub fn prefix_input(&self, event: &Event) -> bool {
        matches!(event, Event::Key(key) if self.editor.prefix_group().is_some()
            || key.code == crossterm::event::KeyCode::Char(composer::keymap::prefix())
                && key.modifiers == crossterm::event::KeyModifiers::CONTROL)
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

    pub fn add_files(&mut self, items: Vec<Attachment>, now_ms: u64) -> Input {
        let effects = composer::update(&mut self.editor, ComposerMsg::AcceptAttachments(items));
        self.finish(effects, now_ms)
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
        let local = effects.iter().find_map(|effect| {
            let ComposerEffect::Submit(draft) = effect else {
                return None;
            };
            let (command, _) = composer::suggest::exact(
                &draft.visible,
                &self.editor.commands[..self.local_commands],
            )?;
            let verb = command["local_verb"].as_str()?;
            // Submitting the alias clears the source draft and its paste registry.
            let seed = (verb == "new-session")
                .then(|| composer::suggest::slash_query(&draft.text)?.1)
                .flatten()
                .map(str::trim)
                .filter(|text| !text.is_empty())
                .map(str::to_owned);
            Some((verb.to_owned(), seed))
        });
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
                ComposerEffect::InspectAttachment(id) => output.inspect_attachment = Some(id),
                ComposerEffect::AgentRow(row) => output.agent_row = Some(row + 1),
                ComposerEffect::Quit => output.quit = true,
                ComposerEffect::Cancel => session_action(SessionMsg::Cancel { now_ms }),
                ComposerEffect::HistoryPrevious => session_action(SessionMsg::HistoryPrevious),
                ComposerEffect::HistoryNext => session_action(SessionMsg::HistoryNext),
                ComposerEffect::QueueRow(row) => {
                    session_action(SessionMsg::Queue(QueueMsg::ToggleDelivery(Some(row))))
                }
                ComposerEffect::Submit(_) if local.is_some() => {
                    if let Some((verb, seed)) = local.clone() {
                        output.action = Some(Action::Verb(verb));
                        output.new_session_seed = seed;
                        output.local_route = true;
                    }
                }
                ComposerEffect::Submit(_) if self.saved.is_dirty() => {
                    let client_id = next_client_id(&mut self.serial, now_ms);
                    session_action(SessionMsg::Submit { client_id, now_ms });
                }
                _ => {}
            }
        }
        output
    }
}

fn next_client_id(serial: &mut u64, now_ms: u64) -> String {
    *serial = serial.wrapping_add(1);
    format!("tui-{}-{now_ms}-{serial}", std::process::id())
}

fn retain_attachments(attachments: &[Attachment], previous: &[Value]) -> Vec<Value> {
    attachments.iter().map(|a| {
        previous.iter().find(|row| row["id"].as_str() == Some(&a.id)).cloned().unwrap_or_else(|| json!({
            "id": a.id, "filename": a.filename, "media_type": a.media_type, "size": a.size,
            "base64": a.restored_base64,
            "width": a.dimensions.map(|d| d.0), "height": a.dimensions.map(|d| d.1),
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
    fn next_prompt_tab_only_inserts_on_empty_input() {
        let mut prompt = Prompt::default();
        prompt.editor.prediction = Some("Dodaj testy".into());
        press(&mut prompt, KeyCode::Tab, KeyModifiers::NONE);
        assert_eq!(prompt.editor.editor.text(), "Dodaj testy");
        prompt.editor.prediction = Some("Other".into());
        assert!(prompt.editor.hint().is_none());
    }

    #[test]
    fn rail_enter_targets_the_staged_item_after_focus_returns() {
        let mut prompt = Prompt::default();
        prompt.editor.attachments = ["first", "second"]
            .map(|id| Attachment {
                id: id.into(),
                filename: format!("{id}.ZIP"),
                restored_base64: Some("YWJj".into()),
                ..Attachment::default()
            })
            .into();
        press(&mut prompt, KeyCode::Char('x'), KeyModifiers::CONTROL);
        press(&mut prompt, KeyCode::Char('a'), KeyModifiers::NONE);
        assert_eq!(
            press(&mut prompt, KeyCode::Char('i'), KeyModifiers::NONE).action,
            Some(Action::Verb("focus-attachments".into()))
        );
        assert_eq!(prompt.editor.attachment_focus, None);
        composer::update(&mut prompt.editor, ComposerMsg::FocusAttachments);
        press(&mut prompt, KeyCode::Right, KeyModifiers::NONE);
        press(&mut prompt, KeyCode::BackTab, KeyModifiers::SHIFT);
        press(&mut prompt, KeyCode::Char('z'), KeyModifiers::NONE);
        assert_eq!(prompt.editor.attachment_focus, Some(1));
        press(&mut prompt, KeyCode::Esc, KeyModifiers::NONE);
        composer::update(&mut prompt.editor, ComposerMsg::FocusAttachments);
        let id = press(&mut prompt, KeyCode::Enter, KeyModifiers::NONE)
            .inspect_attachment
            .unwrap();
        assert_eq!(id, "second");
        let mut runtime = crate::shell::runtime::Runtime::default();
        runtime.prompt = prompt;
        let requests = runtime.open_staged_attachment(&id).requests;
        assert!(
            matches!(requests.as_slice(), [crate::network::Feature::OpenStagedFile(item)]
            if item.id == id && item.reveal_in_file_manager() && item.path.is_none()
               && item.staged_bytes().unwrap() == b"abc")
        );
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
    fn new_session_seed_expands_paste_from_the_source_draft() {
        let mut prompt = Prompt {
            session: Some("source".into()),
            ..Prompt::default()
        };
        prompt.editor.commands =
            super::super::palette::slash_aliases(prompt.editor.keymap(), true, false);
        prompt.local_commands = prompt.editor.commands.len();
        prompt.input(Event::Paste("/new-session ".into()), 1);
        prompt.input(Event::Paste("first line\nsecond line".into()), 1);
        let result = press(&mut prompt, KeyCode::Enter, KeyModifiers::NONE);
        assert_eq!(result.action, Some(Action::Verb("new-session".into())));
        assert!(result.local_route);
        assert_eq!(
            result.new_session_seed.as_deref(),
            Some("first line\nsecond line")
        );
        assert!(!result.messages.iter().any(|message| matches!(
            message,
            Message::Session {
                action: SessionMsg::Submit { .. },
                ..
            }
        )));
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
    fn clipboard_image_is_staged_with_bytes_and_a_reference() {
        let cap = Capability::from_wire(
            &json!({"max_files":1,"max_file_bytes":1024,"media_types":["image/png"]}),
        )
        .unwrap();
        let mut bytes = std::io::Cursor::new(Vec::new());
        image::DynamicImage::new_rgba8(1, 1)
            .write_to(&mut bytes, image::ImageFormat::Png)
            .unwrap();
        let admission = attachments::admit_png(Some(&cap), &[], bytes.get_ref());
        assert!(admission.rejected.is_empty());
        let mut prompt = Prompt {
            session: Some("current".into()),
            ..Prompt::default()
        };
        let output = prompt.add_files(admission.added, 1);
        let [
            Message::Session {
                action: SessionMsg::SetDraft(draft),
                ..
            },
        ] = output.messages.as_slice()
        else {
            panic!("expected a draft update");
        };
        assert_eq!(draft.text, "[IMAGE #1]");
        let wire = &draft.attachments[0];
        let restored = Attachment::from_wire(wire);
        assert_eq!(restored.dimensions, Some((1, 1)));
        assert_eq!(restored.image_number, Some(1));
        assert_eq!(restored.inline_payload().unwrap()["base64"], wire["base64"]);
        assert!(wire.get("path").is_none());
        let duplicate = attachments::admit_png(Some(&cap), &[restored], bytes.get_ref());
        assert!(duplicate.added.is_empty());
        assert_eq!(duplicate.rejected.len(), 1);
    }

    #[test]
    fn gateway_slash_completion_runs_on_enter_and_completes_only_on_tab() {
        let build = || {
            let mut prompt = Prompt {
                session: Some("current".into()),
                ..Prompt::default()
            };
            prompt.editor.commands = vec![json!({"name":"/catalog list", "doc":"List catalogs"})];
            prompt
        };
        let mut prompt = build();
        prompt.input(Event::Paste("/catal".into()), 1);
        let tab = press(&mut prompt, KeyCode::Tab, KeyModifiers::NONE);
        assert_eq!(prompt.editor.editor.text(), "/catalog list ");
        assert_eq!(tab.messages.len(), 1);
        let mut prompt = build();
        prompt.input(Event::Paste("/catal".into()), 1);
        let enter = press(&mut prompt, KeyCode::Enter, KeyModifiers::NONE);
        assert!(matches!(enter.messages.as_slice(), [
            Message::Session { action: SessionMsg::SetDraft(draft), .. },
            Message::Session { action: SessionMsg::Submit { .. }, .. }
        ] if draft.text == "/catalog list "));
    }

    #[test]
    fn settings_suggestions_do_not_search_palette_descriptions() {
        let prompt = Prompt::default();
        let commands = super::super::palette::slash_aliases(prompt.editor.keymap(), true, false);
        let rows = crate::composer::suggest::slash("/settings", &commands, 0, usize::MAX);
        assert_eq!(
            rows.iter().map(|row| row.name.as_str()).collect::<Vec<_>>(),
            [
                "settings",
                "group-settings",
                "session-settings",
                "project-settings"
            ]
        );
    }

    #[test]
    fn commands_without_local_intent_keep_the_text_for_gateway_submission() {
        for text in [
            "/catalog ",
            "/catalog list",
            "/catalog new",
            "/goal ",
            "/goal sample",
            "/session-title ",
            "/session-title sample",
        ] {
            let mut prompt = Prompt {
                session: Some("current".into()),
                ..Prompt::default()
            };
            prompt.editor.commands =
                super::super::palette::slash_aliases(prompt.editor.keymap(), false, false);
            prompt.local_commands = prompt.editor.commands.len();
            let paste = prompt.input(Event::Paste(text.into()), 1);
            assert!(matches!(paste.messages.as_slice(), [Message::Session {
                action: SessionMsg::SetDraft(draft), ..
            }] if draft.text == text));
            let enter = press(&mut prompt, KeyCode::Enter, KeyModifiers::NONE);
            assert!(enter.action.is_none());
            assert_eq!(prompt.saved.text, text);
            assert!(
                enter.messages.iter().any(|message| matches!(
                    message,
                    Message::Session {
                        action: SessionMsg::Submit { .. },
                        ..
                    }
                )),
                "gateway submission missing for {text}: {:?}",
                enter.messages
            );
        }
    }

    #[tokio::test]
    async fn file_drop_uses_the_gateway_contract_and_keeps_paths_out_of_the_draft() {
        let mut file = tempfile::NamedTempFile::new().unwrap();
        use std::io::Write;
        image::DynamicImage::new_rgba8(4, 3)
            .write_to(&mut file, image::ImageFormat::Png)
            .unwrap();
        file.flush().unwrap();
        let text = format!("'{}'", file.path().display());
        let mut paste = PasteIntake::default();
        assert!(paste.admit(None, "just pasted prose", &[]).await.is_none());
        let unavailable = paste.admit(None, &text, &[]).await.unwrap();
        assert_eq!(unavailable.rejected.len(), 1);
        assert!(unavailable.added.is_empty());
        paste.capabilities = Capability::from_wire(
            &json!({"max_files":1,"max_file_bytes":1024,"media_types":["image/png"]}),
        );
        let admission = paste.admit(None, &text, &[]).await.unwrap();
        assert!(admission.rejected.is_empty());
        drop(file);
        let item = &admission.added[0];
        assert!(item.path.is_none());
        assert_eq!(item.dimensions, Some((4, 3)));
        assert!(item.inline_payload().unwrap()["base64"].is_string());
    }

    // iTerm2 3.6 asks how to paste a clipboard image. Its Base64 choice must attach the
    // image, not put the encoded text in the prompt.
    #[tokio::test]
    async fn iterm_base64_image_paste_attaches_the_image() {
        use base64::{Engine as _, engine::general_purpose::STANDARD};
        let mut png = std::io::Cursor::new(Vec::new());
        image::DynamicImage::new_rgba8(4, 3)
            .write_to(&mut png, image::ImageFormat::Png)
            .unwrap();
        let encoded = STANDARD.encode(png.get_ref());
        let mut paste = PasteIntake {
            capabilities: Capability::from_wire(
                &json!({"max_files":1,"max_file_bytes":1024,"media_types":["image/png"]}),
            ),
        };
        for text in [
            encoded.clone(),
            format!("{}\n{}\n", &encoded[..20], &encoded[20..]),
            format!("data:image/png;base64,{encoded}"),
        ] {
            let admission = paste.admit(None, &text, &[]).await.unwrap();
            assert!(admission.rejected.is_empty(), "{:?}", admission.rejected);
            assert_eq!(admission.added[0].media_type, "image/png");
            assert_eq!(admission.added[0].dimensions, Some((4, 3)));
        }
        assert!(
            paste
                .admit(None, "iVBORw0KGgo is a word", &[])
                .await
                .is_none()
        );
    }

    // iTerm2 3.6 "Save to Temp File and Paste Path" writes the clipboard image to
    // `$TMPDIR/<id>/pasted-image-<yyyyMMdd-HHmmss>-<uuid>.png` and pastes that path,
    // shell-escaped or quoted. The pasted path must attach the image.
    #[tokio::test]
    async fn iterm_temp_file_image_paste_attaches_the_image() {
        let root = tempfile::tempdir().unwrap();
        let folder = root.path().join("8C1F3A2B 4D5E-0000");
        std::fs::create_dir(&folder).unwrap();
        let file =
            folder.join("pasted-image-20261207-231407-9E5C2D1A-77B4-4C3E-9F00-1A2B3C4D5E6F.png");
        image::DynamicImage::new_rgba8(4, 3)
            .save_with_format(&file, image::ImageFormat::Png)
            .unwrap();
        let path = file.display().to_string();
        let mut paste = PasteIntake {
            capabilities: Capability::from_wire(
                &json!({"max_files":1,"max_file_bytes":1024,"media_types":["image/png"]}),
            ),
        };
        for text in [
            path.replace(' ', "\\ "),
            format!("'{path}'"),
            format!("\"{path}\""),
        ] {
            let admission = paste.admit(None, &text, &[]).await.unwrap();
            assert!(
                admission.rejected.is_empty(),
                "{text}: {:?}",
                admission.rejected
            );
            assert_eq!(admission.added[0].media_type, "image/png", "{text}");
            assert_eq!(admission.added[0].dimensions, Some((4, 3)), "{text}");
            assert!(admission.added[0].inline_payload().unwrap()["base64"].is_string());
        }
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
