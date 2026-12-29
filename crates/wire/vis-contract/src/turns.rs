//! Turns: the request, its files, the queue and the cost. `vis-gen` writes the types from
//! `contract/schema/gateway.json`.

include!("turns_gen.rs");

use crate::{event::TurnFile, foreign, open::fitting};
use std::borrow::Cow;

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

/// A file of a turn request, with its bytes. The queue keeps it until the turn starts.
#[derive(Clone, Debug, Default, Eq, PartialEq, serde::Serialize)]
pub struct RequestFile {
    #[serde(flatten)]
    pub file: TurnFile,
    /// The bytes in base64.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub base64: Option<String>,
    /// A client does not list a queued file that is for the model alone.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub audience: Option<AttachmentAudience>,
    /// The upload that has the bytes. The gateway replaces the row with the uploaded file.
    #[serde(skip_serializing)]
    pub upload_id: Option<String>,
}

/// A client writes the row. A field that does not fit counts as absent, and another key is dropped.
impl<'de> serde::Deserialize<'de> for RequestFile {
    fn deserialize<D: serde::Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        #[derive(Default, serde::Deserialize)]
        #[serde(default)]
        struct Row<'a> {
            #[serde(borrow, deserialize_with = "foreign::word")]
            filename: Option<Cow<'a, str>>,
            #[serde(borrow, deserialize_with = "foreign::word")]
            media_type: Option<Cow<'a, str>>,
            #[serde(borrow, deserialize_with = "foreign::word")]
            reference: Option<Cow<'a, str>>,
            #[serde(borrow, deserialize_with = "foreign::word")]
            kind: Option<Cow<'a, str>>,
            #[serde(deserialize_with = "foreign::count")]
            size: Option<u64>,
            #[serde(deserialize_with = "foreign::flag")]
            native_input: Option<bool>,
            #[serde(deserialize_with = "crate::open::or_default")]
            origin: Option<AttachmentOrigin>,
            #[serde(borrow, deserialize_with = "foreign::word")]
            base64: Option<Cow<'a, str>>,
            #[serde(borrow, deserialize_with = "foreign::word")]
            audience: Option<Cow<'a, str>>,
            #[serde(borrow, deserialize_with = "foreign::word")]
            upload_id: Option<Cow<'a, str>>,
        }
        let row: Option<Row<'_>> = foreign::maybe(from)?;
        let row = row.ok_or_else(|| serde::de::Error::custom("a file must be an object"))?;
        let audience = row.audience.as_deref();
        Ok(Self {
            file: TurnFile {
                filename: row.filename.map(Cow::into_owned),
                media_type: row.media_type.map(Cow::into_owned),
                reference: row.reference.map(Cow::into_owned),
                kind: row.kind.map(Cow::into_owned),
                size: row.size,
                native_input: row.native_input,
                origin: row.origin,
            },
            base64: row.base64.map(Cow::into_owned),
            audience: audience.and_then(AttachmentAudience::from_wire),
            upload_id: row.upload_id.map(Cow::into_owned),
        })
    }
}

/// A client writes the features of a turn. One that does not fit counts as absent, and another key
/// is dropped.
///
/// # Errors
/// The value is neither an object nor null.
pub fn features<'de, D: serde::Deserializer<'de>>(
    from: D,
) -> Result<Option<TurnFeatures>, D::Error> {
    let fields: Option<crate::open::Object> = serde::Deserialize::deserialize(from)?;
    Ok(fields.map(|fields| fitting(&fields).unwrap_or_default()))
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

/// The saved pause of a queue. A pause that is not readable is the first one after a failed
/// turn, so its queue stays paused.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Serialize)]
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

impl<'de> serde::Deserialize<'de> for QueueHold {
    fn deserialize<D: serde::Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        #[derive(Default, serde::Deserialize)]
        #[serde(default)]
        struct Saved<'a> {
            #[serde(borrow, deserialize_with = "foreign::word")]
            reason: Option<Cow<'a, str>>,
            #[serde(rename = "gen", deserialize_with = "foreign::count")]
            generation: Option<u64>,
            #[serde(deserialize_with = "foreign::count")]
            at: Option<u64>,
        }
        let saved = Saved::deserialize(from)?;
        let first = Self::default();
        let reason = saved
            .reason
            .as_deref()
            .and_then(QueuePauseReason::from_wire);
        Ok(Self {
            reason: reason.unwrap_or(first.reason),
            generation: saved.generation.unwrap_or(first.generation),
            at: saved.at.unwrap_or(first.at),
        })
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

    /// An older gateway saved only the reason, and one saved a plain `true`.
    #[test]
    fn a_saved_pause_always_reads() {
        let saved = |text| foreign::read::<QueueHold>(text).unwrap_or_default();
        let first = QueueHold::default();
        let stopped = QueueHold {
            reason: QueuePauseReason::TurnInterrupted,
            ..first
        };
        assert_eq!(saved(r#"{"reason":"turn_interrupted"}"#), stopped);
        for text in ["true", "}", "{}", r#"{"reason":"gone","gen":"2","at":-1}"#] {
            assert_eq!(saved(text), first, "{text}");
        }
        let third = QueueHold {
            generation: 3,
            at: 7,
            ..stopped
        };
        let text = serde_json::to_string(&third).unwrap();
        assert_eq!(text, r#"{"reason":"turn_interrupted","gen":3,"at":7}"#);
        assert_eq!(saved(&text), third);
    }
}
