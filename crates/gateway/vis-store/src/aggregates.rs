use crate::prelude::*;
use vis_codec::wire::Ordered;

/// What an aggregate holds. It gives the owner and the kind of the row.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AggregateKind<'a> {
    /// A value that the extension of this ID keeps.
    State(&'a str),
    /// A message that the queue gave to a running turn.
    SentTurn,
    /// A shared turn that was removed from the queue before it started.
    RemovedSharedTurn,
    /// A turn that a gateway process runs.
    LaunchedTurn,
    /// A model step that a restart replays.
    ParkedStep,
    VoiceAdmission,
    DictationCounts,
}

impl<'a> AggregateKind<'a> {
    pub const fn owner(self) -> &'a str {
        match self {
            Self::State(extension) => extension,
            Self::SentTurn | Self::LaunchedTurn | Self::RemovedSharedTurn => {
                "com.blockether.vis.internal.gateway.state"
            }
            Self::ParkedStep => "com.blockether.vis.internal.gateway.restart",
            Self::VoiceAdmission | Self::DictationCounts => {
                "com.blockether.vis.internal.gateway.voice"
            }
        }
    }

    /// The JSON text in the column of the kind.
    pub const fn stored(self) -> &'static str {
        match self {
            Self::State(_) => "\"py-state\"",
            Self::SentTurn => "\"sent-turn\"",
            Self::RemovedSharedTurn => "\"removed-shared-turn\"",
            Self::LaunchedTurn => "\"rust-launched-turn\"",
            Self::ParkedStep => "\"rust-model-step\"",
            Self::VoiceAdmission => "\"admission\"",
            Self::DictationCounts => "\"counts\"",
        }
    }
}

/// The key of an aggregate below its kind.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum AggregateKey {
    Text(String),
    /// A voice session and the number of its utterance.
    Utterance(String, u64),
}

impl AggregateKey {
    /// Reads the text that `stored` makes.
    pub fn read(text: &str) -> serde_json::Result<Self> {
        if text.starts_with('[') {
            let (voice, number) = serde_json::from_str(text)?;
            return Ok(Self::Utterance(voice, number));
        }
        serde_json::from_str(text).map(Self::Text)
    }

    /// The key when it is one text.
    #[must_use]
    pub fn text(&self) -> Option<&str> {
        match self {
            Self::Text(text) => Some(text),
            Self::Utterance(..) => None,
        }
    }

    /// The JSON text in the column of the key.
    pub fn stored(&self) -> Result<String> {
        match self {
            Self::Text(text) => stored_key(text),
            Self::Utterance(voice, number) => Ok(format!("[{},{number}]", stored_key(voice)?)),
        }
    }
}

/// The JSON text of a key that is a text. JSON lets the two line separators be, but the rows have
/// an escape for them.
pub fn stored_key(text: &str) -> Result<String> {
    let stored = vis_codec::json::to_string(text)?;
    if stored.contains(['\u{2028}', '\u{2029}']) {
        let stored = stored.replace('\u{2028}', "\\u2028");
        return Ok(stored.replace('\u{2029}', "\\u2029"));
    }
    Ok(stored)
}

/// The fields beside the content.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct AggregateIndex {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub idempotency_key: Option<String>,
    /// The process that runs a launched turn.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub owner_pid: Option<i64>,
    /// A time in Unix milliseconds at which that process ran. Another one can get its ID later.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub owner_started_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub voice_session_id: Option<String>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct NewAggregate<'a> {
    pub kind: AggregateKind<'a>,
    pub key: AggregateKey,
    pub index: Option<AggregateIndex>,
    /// The JSON text of the content.
    pub content: Option<String>,
    pub session: Option<String>,
    pub turn_state: Option<TurnStateId>,
}

impl<'a> NewAggregate<'a> {
    /// A value that an extension keeps, with the keys of its objects in order.
    pub fn state(extension: &'a str, key: String, value: &Value) -> Result<Self> {
        Ok(Self {
            kind: AggregateKind::State(extension),
            key: AggregateKey::Text(key),
            index: None,
            content: Some(vis_codec::json::to_string(&Ordered(value))?),
            session: None,
            turn_state: None,
        })
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Aggregate {
    pub key: AggregateKey,
    pub index: Option<AggregateIndex>,
    /// The JSON text of the content. `None` also when the filter does not ask for it.
    pub content: Option<String>,
    pub session: Option<String>,
    pub turn_state: Option<TurnStateId>,
    pub created_at: i64,
}

/// The rows of a kind that a filter takes.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum AggregateScope<'a> {
    #[default]
    Any,
    /// The rows that belong to no session.
    Global,
    Session(&'a str),
    /// The rows of one attempt of a turn in a session.
    Run(&'a str, &'a TurnStateId),
}

/// A field of [`AggregateIndex`] and its value.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum IndexedBy<'a> {
    IdempotencyKey(&'a str),
    VoiceSession(&'a str),
}

#[derive(Clone, Debug, PartialEq)]
pub struct AggregateFilter<'a> {
    pub kind: AggregateKind<'a>,
    pub key: Option<&'a str>,
    pub scope: AggregateScope<'a>,
    pub index: Option<IndexedBy<'a>>,
    /// Whether the reader does not need the content, which can be large.
    pub without_content: bool,
    /// The most rows of a list. `None` is all.
    pub limit: Option<u32>,
}

impl<'a> AggregateFilter<'a> {
    pub const fn of(kind: AggregateKind<'a>) -> Self {
        Self {
            kind,
            key: None,
            scope: AggregateScope::Any,
            index: None,
            without_content: false,
            limit: None,
        }
    }

    /// The model steps saved for one parked run.
    pub const fn parked_steps(sid: &'a str, state: &'a TurnStateId) -> Self {
        Self {
            scope: AggregateScope::Run(sid, state),
            ..Self::of(AggregateKind::ParkedStep)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_identity_keeps_its_stored_text() {
        for (kind, text) in [
            (AggregateKind::State("example"), "py-state"),
            (AggregateKind::SentTurn, "sent-turn"),
            (AggregateKind::RemovedSharedTurn, "removed-shared-turn"),
            (AggregateKind::LaunchedTurn, "rust-launched-turn"),
            (AggregateKind::ParkedStep, "rust-model-step"),
            (AggregateKind::VoiceAdmission, "admission"),
            (AggregateKind::DictationCounts, "counts"),
        ] {
            assert_eq!(kind.stored(), Value::from(text).to_string());
        }
        for (key, text) in [
            ("caf\u{e9}/\"a\"", "\"caf\u{e9}/\\\"a\\\"\""),
            ("a\u{1}\u{2028}\u{2029}", r#""a\u0001\u2028\u2029""#),
        ] {
            assert_eq!(stored_key(key).unwrap(), text);
        }
        let key = AggregateKey::Utterance("voice".into(), 7);
        assert_eq!(key.stored().unwrap(), r#"["voice",7]"#);
    }

    #[test]
    fn the_keys_of_a_state_are_in_order_at_every_depth() {
        let value = serde_json::json!({"b": {"z": 1, "a": 2}, "a": [ {"y": 1, "x": 2} ]});
        let row = NewAggregate::state("example", "key".into(), &value).unwrap();
        assert_eq!(
            row.content.as_deref(),
            Some(r#"{"a":[{"x":2,"y":1}],"b":{"a":2,"z":1}}"#)
        );
    }
}
