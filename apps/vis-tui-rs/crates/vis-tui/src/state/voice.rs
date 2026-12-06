//! Compose voice intent, terminal answers, and session drafts in the app reducer.

use super::{App, Draft, SessionMsg, SessionState, Turn, TurnStatus, Update};
use crate::voice::{self, VoiceEffect, VoiceMsg, VoiceOwner, recordings};

fn owner(session: &SessionState) -> VoiceOwner {
    VoiceOwner {
        session_id: session.id.clone(),
        workspace_id: workspace(session),
    }
}

pub(super) fn workspace(session: &SessionState) -> String {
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
            "toggle-voice-conversation" => VoiceMsg::ToggleConversation(workspace(session?)),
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
            .filter(|s| workspace(s) == owner.workspace_id)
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
        if auto_submit && focused && !session.cancelling() {
            let now_ms = self.voice.now_ms();
            self.voice_submit_serial = self.voice_submit_serial.wrapping_add(1);
            let client_id = format!(
                "tui-voice-{}-{now_ms}-{}",
                std::process::id(),
                self.voice_submit_serial
            );
            session.action(SessionMsg::Submit { client_id, now_ms }, out);
        }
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
