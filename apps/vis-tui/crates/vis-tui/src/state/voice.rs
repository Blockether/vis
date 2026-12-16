//! Compose voice intent, terminal answers, and session drafts in the app reducer.

use super::{App, Draft, SessionMsg, SessionState, Turn, TurnStatus, Update};
use crate::voice::{self, VoiceEffect, VoiceMsg, VoiceOwner, recordings};

/// The composer range a running dictation owns, so it can be replaced or retracted.
#[derive(Clone, Debug)]
pub(super) struct DictationSpan {
    owner: VoiceOwner,
    id: u64,
    /// Start of the text, before the separator that joined it to the draft.
    start: usize,
    /// Start of the dictated text, after that separator.
    body: usize,
    /// End of the dictated text.
    end: usize,
    /// The text last written there, so a user edit is never overwritten blindly.
    text: String,
}

impl DictationSpan {
    fn owns(&self, draft: &Draft) -> bool {
        draft.text.get(self.body..self.end) == Some(self.text.as_str())
    }
}

fn owner(session: &SessionState) -> VoiceOwner {
    VoiceOwner {
        session_id: session.id.clone(),
        tab_key: tab_key(session),
    }
}

pub(super) fn tab_key(session: &SessionState) -> String {
    format!("{}:{}", session.epoch, session.id)
}

impl App {
    /// Resolve a voice verb decoded by the composer. The session owns recording rows.
    pub fn voice_action(&self, verb: &str, binding: &str) -> Option<VoiceMsg> {
        let session = self.active_session();
        Some(match verb {
            "toggle-voice-recording" => VoiceMsg::ToggleCapture {
                owner: session.map(owner),
                engine: None,
            },
            "toggle-voice-conversation" => VoiceMsg::ToggleConversation(tab_key(session?)),
            "play-recording" => VoiceMsg::PlayRecordings {
                session_id: session.map(|s| s.id.clone()).unwrap_or_default(),
                oldest_first: session.map_or_else(Vec::new, session_recordings),
                binding: binding.into(),
            },
            _ => return None,
        })
    }

    pub(super) fn apply_voice(&mut self, message: VoiceMsg, out: &mut Update) {
        let before = self.voice.status().cloned();
        let notice = self.voice.notification().cloned();
        let picker = self.voice.picker().is_some();
        for effect in voice::update(&mut self.voice, message) {
            match effect {
                VoiceEffect::Notify { .. } => {}
                VoiceEffect::Append {
                    owner,
                    text,
                    auto_submit,
                } => {
                    self.append_transcript(owner, text, auto_submit, out);
                }
                VoiceEffect::Dictate { owner, id, text } => {
                    self.dictate(owner, id, text, true, out);
                }
                VoiceEffect::Revise { owner, id, text } => {
                    self.dictate(owner, id, text, false, out);
                }
                VoiceEffect::Submit { owner, id } => {
                    if let Some(span) = &self.dictation
                        && span.id == id
                        && span.owner == owner
                        && let Some(session) = self.models.get(&owner.session_id)
                        && span.owns(&session.draft)
                    {
                        self.submit_voice_draft(owner, out);
                    }
                }
                effect => out.voice.push(effect),
            }
        }
        out.repaint |= before.as_ref() != self.voice.status()
            || notice.as_ref() != self.voice.notification()
            || picker != self.voice.picker().is_some();
    }

    pub(super) fn speak_live_answers(&mut self, out: &mut Update) {
        for (id, text) in std::mem::take(&mut out.voice_answers) {
            if let Some(session) = self.models.get(&id) {
                self.apply_voice(
                    VoiceMsg::Answer {
                        owner: owner(session),
                        text,
                        engine: None,
                        voice_id: None,
                    },
                    out,
                );
            }
        }
    }

    fn append_transcript(
        &mut self,
        owner: VoiceOwner,
        text: String,
        auto_submit: bool,
        out: &mut Update,
    ) {
        if !self.tabs.contains(&owner.session_id) {
            return;
        }
        let focused = self
            .opened
            .as_ref()
            .is_some_and(|s| s.id == owner.session_id);
        let Some(session) = self
            .models
            .get_mut(&owner.session_id)
            .filter(|s| tab_key(s) == owner.tab_key)
        else {
            return;
        };
        let mut draft = session.draft.clone();
        if draft.text.trim().is_empty() {
            draft.text.clear();
        }
        draft.append(Draft {
            text,
            ..Draft::default()
        });
        session.action(SessionMsg::SetDraft(draft), out);
        out.repaint |= focused;
        if auto_submit {
            self.submit_voice_draft(owner, out);
        }
    }

    /// Write the words of a running dictation into the composer.
    ///
    /// A live chunk may claim a fresh span at the end of the draft, `append`. The transcript of
    /// the whole recording only rewrites the span the dictation still owns: words a person
    /// edited stay as they typed them, and the transcript is dropped instead of repeating them.
    /// An empty text removes the span.
    fn dictate(
        &mut self,
        owner: VoiceOwner,
        id: u64,
        text: String,
        append: bool,
        out: &mut Update,
    ) {
        if !self.tabs.contains(&owner.session_id) {
            if self.dictation.as_ref().is_some_and(|span| span.id == id) {
                self.dictation = None;
            }
            return;
        }
        let focused = self
            .opened
            .as_ref()
            .is_some_and(|s| s.id == owner.session_id);
        let span = self
            .dictation
            .clone()
            .filter(|span| span.id == id && span.owner.session_id == owner.session_id);
        let Some(session) = self
            .models
            .get_mut(&owner.session_id)
            .filter(|s| tab_key(s) == owner.tab_key)
        else {
            return;
        };
        let mut draft = session.draft.clone();
        let owned = span.as_ref().filter(|span| span.owns(&draft));
        let mut write = true;
        self.dictation = match owned {
            Some(span) if text.is_empty() => {
                // The user may have replaced the separator without moving the body.
                let start = if draft.text.get(span.start..span.body) == Some("\n") {
                    span.start
                } else {
                    span.body
                };
                draft.text.replace_range(start..span.end, "");
                None
            }
            Some(span) => {
                draft.text.replace_range(span.body..span.end, &text);
                Some(DictationSpan {
                    end: span.body + text.len(),
                    text,
                    ..span.clone()
                })
            }
            None if text.is_empty() || !append => {
                // Nothing to rewrite: leave the caret and the draft of the person alone.
                write = false;
                None
            }
            None => {
                if draft.text.trim().is_empty() {
                    draft.text.clear();
                }
                let start = draft.text.len();
                if start > 0 {
                    draft.text.push('\n');
                }
                let body = draft.text.len();
                draft.text.push_str(&text);
                Some(DictationSpan {
                    owner,
                    id,
                    start,
                    body,
                    end: draft.text.len(),
                    text,
                })
            }
        };
        if write {
            draft.cursor = None;
            session.action(SessionMsg::SetDraft(draft), out);
            out.repaint |= focused;
        }
    }

    /// Send the draft that a dictation already wrote into the composer.
    fn submit_voice_draft(&mut self, owner: VoiceOwner, out: &mut Update) {
        let focused = self
            .opened
            .as_ref()
            .is_some_and(|s| s.id == owner.session_id);
        if !focused {
            return;
        }
        let now_ms = self.voice.now_ms();
        let Some(session) = self
            .models
            .get_mut(&owner.session_id)
            .filter(|s| tab_key(s) == owner.tab_key)
        else {
            return;
        };
        if session.cancelling() {
            return;
        }
        self.voice_submit_serial = self.voice_submit_serial.wrapping_add(1);
        let client_id = format!(
            "tui-voice-{}-{now_ms}-{}",
            std::process::id(),
            self.voice_submit_serial
        );
        session.action(SessionMsg::Submit { client_id, now_ms }, out);
    }
}

fn session_recordings(session: &SessionState) -> Vec<recordings::Recording> {
    let mut entries = Vec::new();
    for turn in session.transcript_turns() {
        entries.extend(recordings::recording_descriptors(
            turn.id.as_deref(),
            &turn.attachments,
        ));
        for iteration in &turn.trace {
            entries.extend(
                iteration
                    .attachments
                    .iter()
                    .filter_map(|att| recordings::produced_recording(iteration.id.as_deref(), att)),
            );
        }
    }
    entries
}

pub(super) fn live_answer(turn: &Turn) -> Option<String> {
    if turn.status != TurnStatus::Completed
        || turn.request_kind.as_deref() == Some("council")
        || turn.wire["subagent"] == true
    {
        return None;
    }
    let paragraphs: Vec<_> = turn
        .content
        .iter()
        .filter_map(|part| {
            (part["type"] == "prose")
                .then(|| part["markdown"].as_str().or_else(|| part["text"].as_str()))
                .flatten()
                .filter(|text| !text.trim().is_empty())
        })
        .collect();
    (!paragraphs.is_empty()).then(|| paragraphs.join("\n\n"))
}
