//! What each chat call answers.
use serde::Serialize;
use vis_contract::space_sharing::{SpaceFile, SpaceMessage as Message, SpaceSessions};
use vis_store_sqlite::spaces::chat;

#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum Answer {
    Sessions(SpaceSessions),
    SessionStatus(vis_contract::space_sharing::SpaceTurn),
    SessionHistory(vis_contract::space_sharing::SpaceSessionHistory),
    Pins { sessions: Vec<String> },
    Access(Access),
    Granted { ok: bool },
    Spaces { spaces: Vec<Space> },
    Posted { id: i64 },
    History(History),
    Opened { data: String },
    Withdrawn { withdrawn: bool },
    Review(Review),
}

/// The people that the owner can let into a Space of this gateway.
#[derive(Serialize)]
pub(crate) struct Access {
    pub name: String,
    pub people: Vec<Candidate>,
    pub archived: bool,
}

#[derive(Serialize)]
pub(crate) struct Candidate {
    pub id: String,
    pub name: String,
    /// The approval that a grant sends back.
    pub admission: String,
    pub shared: bool,
}

#[derive(Serialize)]
pub(crate) struct Pin {
    pub id: String,
    pub title: Option<String>,
}

#[derive(Serialize)]
pub(crate) struct Space {
    pub pins: Vec<Pin>,
    pub id: String,
    pub name: String,
    pub publish: bool,
    pub people: Vec<Participant>,
    /// Who shared the local Space. Council rooms have no local share.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub owner: Option<String>,
    /// The local Space ID, visible only to the sharing owner.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub local: Option<String>,
}

#[derive(Serialize)]
pub(crate) struct History {
    pub messages: Vec<Message>,
    pub more: bool,
    pub people: Vec<Participant>,
    pub audience: String,
}
pub(super) fn message(row: chat::Message) -> Message {
    let (mine, session) = match row.author {
        chat::Author::Human { mine } => (mine, None),
        chat::Author::Session { id } => (false, Some(id)),
    };
    let mut files: Vec<_> = row
        .files
        .into_iter()
        .map(|file| SpaceFile {
            name: file.name,
            size: file.size,
            media_type: file.media_type,
        })
        .collect();
    let file = if session.is_none() && row.text.is_none() {
        files.pop()
    } else {
        None
    };
    Message {
        target: row.target,
        status: None,
        id: row.id,
        sender: row.sender,
        sent_at: row.sent_at,
        mine,
        session,
        mentions: row.text.as_ref().map(|_| row.mentions),
        text: row.text,
        file,
        files: (!files.is_empty()).then_some(files),
    }
}

#[derive(Serialize)]
pub(crate) struct Participant {
    pub id: String,
    pub name: String,
    pub mine: bool,
}

#[cfg(test)]
#[test]
fn ordinary_single_upload_uses_files_but_reviewed_file_uses_file() {
    let row = chat::Message {
        id: 1,
        author: chat::Author::Human { mine: true },
        sender: "Member".into(),
        sent_at: 1,
        files: vec![chat::Metadata {
            name: "note.txt".into(),
            media_type: "text/plain".into(),
            size: 10,
        }],
        text: Some(String::new()),
        mentions: vec![],
        target: None,
    };
    let ordinary = message(row.clone());
    assert!(ordinary.file.is_none());
    assert_eq!(ordinary.files.unwrap().len(), 1);
    let reviewed = message(chat::Message { text: None, ..row });
    assert!(reviewed.file.is_some());
    assert!(reviewed.files.is_none());
}

/// The file that a person confirms before it goes to a chat.
#[derive(Serialize)]
pub(crate) struct Review {
    pub ticket: String,
    pub space: String,
    pub name: String,
    pub size: usize,
    pub media_type: String,
    pub audience: Vec<String>,
}
