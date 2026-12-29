//! What each chat call answers.
use serde::Serialize;
use vis_store_sqlite::spaces::chat;

#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum Answer {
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

#[derive(Serialize)]
pub(crate) struct Message {
    id: i64,
    sender: String,
    sent_at: i64,
    mine: bool,
    #[serde(flatten)]
    words: Option<Words>,
    #[serde(skip_serializing_if = "Option::is_none")]
    file: Option<FileFacts>,
}

/// A message without text has no mentions.
#[derive(Serialize)]
struct Words {
    text: String,
    mentions: Vec<String>,
}

#[derive(Serialize)]
struct FileFacts {
    name: String,
    size: i64,
    media_type: String,
}

impl From<chat::Message> for Message {
    fn from(row: chat::Message) -> Self {
        let mentions = row.mentions;
        Self {
            id: row.id,
            sender: row.sender,
            sent_at: row.sent_at,
            mine: row.mine,
            words: row.text.map(|text| Words { text, mentions }),
            file: row.file.map(|file| FileFacts {
                name: file.name,
                size: file.size,
                media_type: file.media_type,
            }),
        }
    }
}

#[derive(Serialize)]
pub(crate) struct Participant {
    pub id: String,
    pub name: String,
    pub mine: bool,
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
