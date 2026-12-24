//! Shared live voice public state and media controls.

use serde_json::Value;
use std::sync::atomic::{AtomicBool, Ordering};
use vis_contract::voice::{
    VoiceState, VoiceStateAgent, VoiceStateCapture, VoiceStateOutput, VoiceStateUtterance,
};

/// The host supplies expiry and verifies the keyed tag without storing the raw ticket.
#[derive(Debug)]
pub struct TicketAdmission {
    origin: Option<String>,
    claimed: AtomicBool,
}

impl TicketAdmission {
    pub fn new(origin: Option<String>) -> Self {
        Self {
            origin,
            claimed: AtomicBool::new(false),
        }
    }

    pub fn is_claimed(&self) -> bool {
        self.claimed.load(Ordering::SeqCst)
    }

    pub fn claim(
        &self,
        live: bool,
        unexpired: bool,
        origin: Option<&str>,
        ticket: &str,
        verify: impl FnOnce(&str) -> bool,
    ) -> bool {
        live && !self.is_claimed()
            && unexpired
            && self.origin.as_deref() == origin
            && ticket.len() == 43
            && verify(ticket)
            && !self.claimed.swap(true, Ordering::SeqCst)
    }
}

pub fn initial_state(id: &str, muted: bool) -> VoiceState {
    let capture = if muted {
        VoiceStateCapture::Muted
    } else {
        VoiceStateCapture::Live
    };
    VoiceState::new(
        id.into(),
        0,
        0,
        capture,
        VoiceStateUtterance::Idle,
        VoiceStateAgent::Idle,
        VoiceStateOutput::Idle,
    )
}

/// The lease calls this once, when it records the first close reason.
pub fn close_state(state: &mut VoiceState) {
    state.capture_generation = state.capture_generation.wrapping_add(1);
    state.output_epoch = state.output_epoch.wrapping_add(1);
    state.running_turn_id = None;
    state.capture = VoiceStateCapture::Off;
    state.output = VoiceStateOutput::Interrupted;
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ControlError {
    Media,
    Control,
}

#[derive(Debug, PartialEq, Eq)]
pub enum Control {
    Interrupt(u32, &'static str),
    Receipt(u32, u32, u32),
    MuteInput(bool),
    MuteOutput(bool),
    Cancel(String),
    Heartbeat,
    EndSession,
}

fn integer(value: &Value) -> Option<u32> {
    value.as_u64().and_then(|n| n.try_into().ok())
}

pub fn parse_control(bytes: &[u8]) -> Result<Control, ControlError> {
    let mut value: Value = serde_json::from_slice(bytes).map_err(|_| ControlError::Media)?;
    let object = value.as_object_mut().ok_or(ControlError::Control)?;
    // Hyphenated and underscored wire keys convert to one name.
    let keys = object
        .keys()
        .filter(|key| key.contains('-'))
        .cloned()
        .collect::<Vec<_>>();
    for key in keys {
        let Some(value) = object.remove(&key) else {
            continue;
        };
        if object.insert(key.replace('-', "_"), value).is_some() {
            return Err(ControlError::Media);
        }
    }
    let n = object.len();
    let u = |k| integer(&value[k]).ok_or(ControlError::Control);
    let bool = || value["muted"].as_bool().ok_or(ControlError::Control);
    Ok(
        match (value["type"].as_str().ok_or(ControlError::Control)?, n) {
            ("output.interrupt", 3) => {
                let reason = match value["reason"].as_str() {
                    Some("stop_speech") => "stop_speech",
                    Some("device_change") => "device_change",
                    _ => return Err(ControlError::Control),
                };
                Control::Interrupt(u("output_epoch")?, reason)
            }
            ("playback.receipt", 4) => {
                Control::Receipt(u("output_epoch")?, u("segment_id")?, u("played")?)
            }
            ("capture.mute", 2) => Control::MuteInput(bool()?),
            ("output.mute", 2) => Control::MuteOutput(bool()?),
            ("task.cancel", 2) => Control::Cancel(
                value["turn_id"]
                    .as_str()
                    .filter(|s| crate::routes::common::valid_uuid(s))
                    .ok_or(ControlError::Control)?
                    .to_owned(),
            ),
            ("heartbeat", 1) => Control::Heartbeat,
            ("session.end", 1) => Control::EndSession,
            _ => return Err(ControlError::Control),
        },
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn validates_control_and_rejects_transcript_injection() {
        assert_eq!(
            parse_control(
                br#"{"type":"output.interrupt","output_epoch":3,"reason":"stop_speech"}"#
            )
            .ok(),
            Some(Control::Interrupt(3, "stop_speech"))
        );
        // The gateway finds speech itself: a client cannot open an utterance or claim a barge-in.
        for input in [
            r#"{"type":"transcript","text":"new task"}"#,
            r#"{"type":"heartbeat","extra":true}"#,
            r#"{"type":"utterance.start","capture_generation":3,"utterance_id":42}"#,
            r#"{"type":"output.interrupt","output_epoch":3,"reason":"barge_in"}"#,
            r#"{"type":"output.interrupt","output_epoch":4294967296,"reason":"stop_speech"}"#,
        ] {
            assert!(parse_control(input.as_bytes()).is_err(), "{input}");
        }
    }

    #[test]
    fn a_rejected_ticket_does_not_spend_the_claim() {
        let origin = Some("https://example.test");
        let ticket = "a".repeat(43);
        let admission = TicketAdmission::new(origin.map(str::to_owned));
        fn never(_: &str) -> bool {
            panic!("a rejected claim must not check the tag");
        }
        assert!(!admission.claim(false, true, origin, &ticket, never));
        assert!(!admission.claim(true, false, origin, &ticket, never));
        assert!(!admission.claim(true, true, None, &ticket, never));
        assert!(!admission.claim(true, true, origin, "short", never));
        assert!(!admission.claim(true, true, origin, &ticket, |_| false));
        assert!(!admission.is_claimed());
        assert!(admission.claim(true, true, origin, &ticket, |value| value == ticket));
        assert!(admission.is_claimed());
        assert!(!admission.claim(true, true, origin, &ticket, never));
    }

    #[test]
    fn close_changes_both_media_generations() {
        let mut state = initial_state("voice-session", true);
        assert_eq!(state.capture, VoiceStateCapture::Muted);
        state.output_epoch = 42;
        state.running_turn_id = Some("current".into());
        close_state(&mut state);
        assert_eq!(
            json!(state),
            json!({"voice_session_id": "voice-session", "capture_generation": 1,
            "output_epoch": 43, "capture": "off", "utterance": "idle", "agent": "idle",
            "output": "interrupted"})
        );
    }
}
