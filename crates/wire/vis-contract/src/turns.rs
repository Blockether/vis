//! Turns: the request, its files, the queue and the cost. `vis-gen` writes the types from
//! `contract/schema/gateway.json`.

include!("turns_gen.rs");

use crate::event::TurnFile;

/// What the cancel of a turn answers: `turn_cancel` in `gateway.json`. It is written by hand,
/// because no word tells the two objects apart.
#[derive(Clone, Debug, Eq, PartialEq, serde::Serialize)]
#[serde(untagged)]
pub enum TurnCancel {
    Cancelled(TurnCancelled),
    Refused(TurnCancelRefused),
}

impl TurnCancel {
    #[must_use]
    pub const fn of(status: TurnCancelStatus, turn_id: Option<crate::ids::TurnId>) -> Self {
        Self::Cancelled(TurnCancelled { status, turn_id })
    }

    /// The session runs no turn.
    #[must_use]
    pub const fn no_running_turn() -> Self {
        Self::Refused(TurnCancelRefused {
            accepted: false,
            reason: TurnCancelRefusal::NoRunningTurn,
            turn_id: None,
            turn_status: None,
        })
    }

    /// The turn waits or has ended.
    #[must_use]
    pub const fn not_running(turn_id: crate::ids::TurnId, status: TurnStatus) -> Self {
        Self::Refused(TurnCancelRefused {
            accepted: false,
            reason: TurnCancelRefusal::NotRunning,
            turn_id: Some(turn_id),
            turn_status: Some(status),
        })
    }
}

/// The file as the events name it, without its bytes.
impl From<&RequestFile> for TurnFile {
    fn from(file: &RequestFile) -> Self {
        Self {
            filename: file.filename.clone(),
            media_type: file.media_type.clone(),
            reference: file.reference.clone(),
            kind: file.kind.clone(),
            size: file.size,
            native_input: file.native_input,
            origin: file.origin.clone(),
        }
    }
}

impl TurnFeatures {
    /// What a call beside the turn takes from it. The rest belongs to the route and to the
    /// answer of the turn.
    pub fn aside(&self) -> Self {
        Self {
            codex_fast_mode: self.codex_fast_mode.clone(),
            provider_fallback: self.provider_fallback,
            reasoning_effort: self.reasoning_effort,
            refusal_fallback: self.refusal_fallback,
            ..Self::default()
        }
    }
}

/// A person starts a turn, unless the caller names an entry of the Council.
impl Default for RequestKind {
    fn default() -> Self {
        Self::User
    }
}

/// A queued message waits for its own turn, unless its sender asks for the next step.
impl Default for TurnDelivery {
    fn default() -> Self {
        Self::TurnEnd
    }
}

impl ModelRoute {
    /// `provider/model`, or the model alone.
    #[must_use]
    pub fn label(&self) -> Option<String> {
        let given = |text: &Option<String>| text.clone().filter(|text| !text.is_empty());
        let model = given(&self.model)?;
        Some(match given(&self.provider) {
            Some(provider) => format!("{provider}/{model}"),
            None => model,
        })
    }
}

/// The saved pause of a queue. The first one comes after a failed turn.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct QueueHold {
    pub reason: QueuePauseReason,
    /// It goes up with each pause.
    #[serde(rename = "gen")]
    pub generation: u64,
    /// When the queue paused.
    pub at: u64,
}

impl Default for QueueHold {
    fn default() -> Self {
        Self {
            reason: QueuePauseReason::TurnFailed,
            generation: 1,
            at: 0,
        }
    }
}

impl QueueHold {
    /// The marker for clients, with the number of held turns.
    #[must_use]
    pub fn marker(&self, held: usize) -> QueuePaused {
        QueuePaused {
            r#gen: Some(self.generation),
            at: i64::try_from(self.at).ok(),
            ..QueuePaused::new(self.reason, u64::try_from(held).unwrap_or(u64::MAX))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Clients tell the answers apart by their keys.
    #[test]
    fn a_cancel_answer_keeps_its_keys() {
        let text = |answer: TurnCancel| serde_json::to_string(&answer).unwrap();
        assert_eq!(
            text(TurnCancel::no_running_turn()),
            r#"{"accepted":false,"reason":"no_running_turn"}"#
        );
        assert_eq!(
            text(TurnCancel::not_running("t".into(), TurnStatus::Queued)),
            r#"{"accepted":false,"reason":"not_running","turn_id":"t","turn_status":"queued"}"#
        );
        assert_eq!(
            text(TurnCancel::of(
                TurnCancelStatus::Cancelled,
                Some("t".into())
            )),
            r#"{"status":"cancelled","turn_id":"t"}"#
        );
        assert_eq!(
            text(TurnCancel::of(TurnCancelStatus::Deleted, None)),
            r#"{"status":"deleted"}"#
        );
    }

    #[test]
    fn a_saved_pause_has_three_keys() {
        let third = QueueHold {
            reason: QueuePauseReason::TurnInterrupted,
            generation: 3,
            at: 7,
        };
        let text = serde_json::to_string(&third).unwrap();
        assert_eq!(text, r#"{"reason":"turn_interrupted","gen":3,"at":7}"#);
        assert_eq!(serde_json::from_str::<QueueHold>(&text).unwrap(), third);
    }
}
