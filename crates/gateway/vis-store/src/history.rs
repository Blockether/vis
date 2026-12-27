use crate::prelude::*;
use vis_contract::gateway::MessageAuthor;

/// The saved senders of a turn. A label never identifies an account for access checks.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct MessageAuthors {
    pub initial: MessageAuthor,
    pub queued: BTreeMap<String, MessageAuthor>,
    pub council: BTreeMap<u64, MessageAuthor>,
}

impl Default for MessageAuthors {
    fn default() -> Self {
        Self {
            initial: MessageAuthor::Unknown,
            queued: BTreeMap::new(),
            council: BTreeMap::new(),
        }
    }
}

impl MessageAuthors {
    fn alias(session: &str, kind: &str, id: &str) -> String {
        // Domain separation and a length boundary keep labels local to this conversation.
        let key = format!("vis-message:{kind}:{}:{session}:{id}", session.len());
        let mut alias = vis_codec::etag::sha256_hex(key.as_bytes());
        alias.truncate(24);
        alias
    }

    pub fn member(session: &str, person: &str) -> MessageAuthor {
        if person.trim().is_empty() {
            return MessageAuthor::Unknown;
        }
        MessageAuthor::Member {
            label: Self::alias(session, "person", person),
        }
    }
    pub fn agent(session: &str, agent: &str) -> MessageAuthor {
        if agent.trim().is_empty() {
            return MessageAuthor::Unknown;
        }
        MessageAuthor::Agent {
            label: Self::alias(session, "agent", agent),
        }
    }
}

/// Where the last model history read stopped. Only the backend that made it reads it.
#[derive(Debug)]
pub struct HistoryCursor {
    pub ticket: i64,
    pub state: SessionStateId,
    pub before: i64,
    pub ordinal: usize,
    pub version: i64,
}

#[derive(Debug)]
pub struct HistorySlice {
    pub rows: Vec<TurnHistory>,
    pub iterations: BTreeMap<String, Vec<ReplayIteration>>,
    pub cursor: Option<HistoryCursor>,
    pub appended: bool,
}
