//! Durable Space chat for people and shared sessions. The gateway authenticates
//! current membership; these rows constrain reads to the reviewed admissions.

mod session;
pub use session::{SessionPost, validate_files};

use super::Spaces;
use crate::{Error, Result};
use rusqlite::{Connection, OptionalExtension, Row, Transaction, TransactionBehavior, params};
use vis_codec::id::SharedSpaceId;

pub(super) const SCHEMA: &str = "CREATE TABLE IF NOT EXISTS space_chat (
    space BLOB NOT NULL REFERENCES space(id),
    id INTEGER NOT NULL CHECK(id>0),
    request_key BLOB NOT NULL UNIQUE CHECK(length(request_key)=32),
    person BLOB CHECK(length(person)=32),
    session TEXT CHECK(length(session)>0),
    sender TEXT NOT NULL, sent_at INTEGER NOT NULL,
    CHECK((person IS NOT NULL) != (session IS NOT NULL)),
    PRIMARY KEY(space, id)
) STRICT, WITHOUT ROWID;
CREATE TABLE IF NOT EXISTS space_private_pin (
    space BLOB NOT NULL REFERENCES space(id) ON DELETE CASCADE,
    author BLOB NOT NULL CHECK(length(author)=32),
    session TEXT NOT NULL,
    PRIMARY KEY(space, author, session)
) STRICT, WITHOUT ROWID;
CREATE TABLE IF NOT EXISTS space_chat_audience (
    space BLOB NOT NULL,
    message INTEGER NOT NULL,
    stamp BLOB NOT NULL CHECK(length(stamp)=32),
    PRIMARY KEY(space, stamp, message),
    FOREIGN KEY(space, message) REFERENCES space_chat(space, id)
) STRICT, WITHOUT ROWID;
CREATE TABLE IF NOT EXISTS space_chat_text (
    space BLOB NOT NULL,
    message INTEGER NOT NULL,
    body TEXT NOT NULL,
    mentions TEXT NOT NULL,
    PRIMARY KEY(space, message),
    FOREIGN KEY(space, message) REFERENCES space_chat(space, id)
) STRICT, WITHOUT ROWID;
CREATE TABLE IF NOT EXISTS space_chat_file (
    space BLOB NOT NULL,
    message INTEGER NOT NULL,
    position INTEGER NOT NULL CHECK(position>=0),
    name TEXT NOT NULL,
    media_type TEXT NOT NULL,
    bytes BLOB NOT NULL,
    PRIMARY KEY(space, message, position),
    FOREIGN KEY(space, message) REFERENCES space_chat(space, id)
) STRICT, WITHOUT ROWID;";

/// The exact reviewed admissions. Include a human author's stamp for author reads.
pub type Audience = Vec<[u8; 32]>;

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct File {
    pub name: String,
    pub media_type: String,
    pub bytes: Vec<u8>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Post {
    pub key: [u8; 32],
    pub author: [u8; 32],
    pub sender: String,
    pub audience: Audience,
    pub sent_at: i64,
    pub file: File,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct TextPost {
    pub key: [u8; 32],
    pub author: [u8; 32],
    pub sender: String,
    pub audience: Audience,
    pub sent_at: i64,
    pub text: String,
    pub mentions: Vec<String>,
    pub files: Vec<File>,
    /// Opaque destination token, already checked by the gateway.
    pub target: Option<String>,
    /// Opaque grant revision paired with the target. Not part of chat history.
    pub revision: Option<String>,
}

#[derive(Clone, Copy)]
struct Append<'a> {
    key: &'a [u8; 32],
    sender: &'a str,
    audience: &'a [[u8; 32]],
    sent_at: i64,
    text: Option<Text<'a>>,
    files: &'a [File],
}

#[derive(Clone, Copy)]
struct Text<'a> {
    body: &'a str,
    mentions: &'a [String],
    target: Option<Target<'a>>,
}

#[derive(Clone, Copy, Eq, PartialEq)]
struct Target<'a> {
    token: &'a str,
    revision: &'a str,
}

#[derive(serde::Serialize, serde::Deserialize)]
#[serde(untagged)]
enum StoredMentions<M, T> {
    Plain(M),
    Withdrawn { withdrawn: M, target: Option<T> },
    Targeted { mentions: M, target: T, revision: T },
}

type ReadMentions = StoredMentions<Vec<String>, String>;

#[derive(Clone, Copy)]
enum Origin<'a> {
    Human(&'a [u8; 32]),
    Session(&'a str),
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Author {
    Human { mine: bool },
    Session { id: String },
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Message {
    pub id: i64,
    pub author: Author,
    pub sender: String,
    pub sent_at: i64,
    pub files: Vec<Metadata>,
    pub text: Option<String>,
    pub mentions: Vec<String>,
    pub target: Option<String>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Metadata {
    pub name: String,
    pub media_type: String,
    pub size: i64,
}

fn denied() -> Error {
    Error::Invalid("Space chat access denied")
}

fn receipt(
    db: &Connection,
    gateway: &str,
    space: &[u8; 16],
    author: &[u8; 32],
    key: &[u8; 32],
) -> Result<Option<i64>> {
    Ok(db
        .query_row(
            "SELECT m.id FROM space_chat m JOIN space s ON s.id=m.space
             JOIN space_chat_audience a ON a.space=m.space AND a.message=m.id
             WHERE s.gateway=?1 AND m.space=?2 AND m.person=?3 AND a.stamp=?3
                 AND m.request_key=?4",
            params![gateway, space, author, key],
            |row| row.get(0),
        )
        .optional()?)
}

fn check_human_retry(db: &Connection, space: &[u8; 16], id: i64, post: Append<'_>) -> Result<()> {
    let stored = db
        .query_row(
            "SELECT body,mentions FROM space_chat_text WHERE space=?1 AND message=?2",
            params![space, id],
            |row| Ok((row.get::<_, String>(0)?, read_mentions(row, 1)?)),
        )
        .optional()?;
    let untargeted = post.text.is_none_or(|text| text.target.is_none());
    let Some((body, Some(mentions))) = stored else {
        // Legacy reviewed files retain their receipt even after withdrawal.
        return if untargeted && (post.text.is_none() || post.files.is_empty()) {
            Ok(())
        } else {
            Err(denied())
        };
    };
    let stored_files = db.prepare(
        "SELECT name,media_type,bytes FROM space_chat_file WHERE space=?1 AND message=?2 ORDER BY position",
    )?.query_map(params![space, id], read_file)?.collect::<rusqlite::Result<Vec<_>>>()?;
    // Legacy text-only retries remain key-based, but uploads always match the payload.
    let (mentions, target) = match &mentions {
        StoredMentions::Withdrawn { .. } => return Err(denied()),
        StoredMentions::Plain(_) if stored_files.is_empty() => {
            return if untargeted && (post.text.is_none() || post.files.is_empty()) {
                Ok(())
            } else {
                Err(denied())
            };
        }
        StoredMentions::Plain(mentions) => (mentions, None),
        StoredMentions::Targeted {
            mentions,
            target,
            revision,
        } => (
            mentions,
            Some(Target {
                token: target,
                revision,
            }),
        ),
    };
    if stored_files != post.files
        || !post.text.is_some_and(|text| {
            text.target == target && text.body == body && text.mentions == mentions
        })
    {
        return Err(denied());
    }
    check_retry_audience(db, space, id, post.audience)
}

fn check_retry_audience(
    db: &Connection,
    space: &[u8; 16],
    id: i64,
    audience: &[[u8; 32]],
) -> Result<()> {
    let mut audience = audience.to_vec();
    audience.sort_unstable();
    let stored_audience = db
        .prepare(
            "SELECT stamp FROM space_chat_audience WHERE space=?1 AND message=?2 ORDER BY stamp",
        )?
        .query_map(params![space, id], |row| row.get(0))?
        .collect::<rusqlite::Result<Audience>>()?;
    if audience == stored_audience {
        Ok(())
    } else {
        Err(denied())
    }
}

fn append(
    db: &Transaction<'_>,
    gateway: &str,
    space: &[u8; 16],
    origin: Origin<'_>,
    post: Append<'_>,
) -> Result<i64> {
    let (person, session) = match origin {
        Origin::Human(person) => (Some(person), None),
        Origin::Session(session) => (None, Some(session)),
    };
    let id = db
        .query_row(
            "INSERT INTO space_chat(space,id,request_key,person,session,sender,sent_at)
             SELECT id,(SELECT COALESCE(MAX(id),0)+1 FROM space_chat WHERE space=?2),
                 ?3,?4,?5,?6,?7 FROM space WHERE gateway=?1 AND id=?2
             RETURNING id",
            params![
                gateway,
                space,
                post.key,
                person,
                session,
                post.sender,
                post.sent_at
            ],
            |row| row.get(0),
        )
        .optional()?
        .ok_or_else(denied)?;
    if let Some(Text {
        body,
        mentions,
        target,
    }) = post.text
    {
        let mentions = match target {
            Some(target) => StoredMentions::Targeted {
                mentions,
                target: target.token,
                revision: target.revision,
            },
            None => StoredMentions::Plain(mentions),
        };
        db.execute(
            "INSERT INTO space_chat_text(space,message,body,mentions) VALUES (?1,?2,?3,?4)",
            params![space, id, body, vis_codec::json::to_string(&mentions)?],
        )?;
    }
    if !post.files.is_empty() {
        let mut insert = db.prepare(
            "INSERT INTO space_chat_file(space,message,position,name,media_type,bytes)
             VALUES (?1,?2,?3,?4,?5,?6)",
        )?;
        for (index, file) in post.files.iter().enumerate() {
            insert.execute(params![
                space,
                id,
                index,
                file.name,
                file.media_type,
                file.bytes
            ])?;
        }
    }
    let mut insert =
        db.prepare("INSERT INTO space_chat_audience(space,message,stamp) VALUES (?1,?2,?3)")?;
    for stamp in post.audience {
        insert.execute(params![space, id, stamp])?;
    }
    Ok(id)
}

fn read_message(row: &Row<'_>) -> rusqlite::Result<Message> {
    let author = match row.get::<_, Option<String>>(2)? {
        Some(id) => Author::Session { id },
        None => Author::Human { mine: row.get(3)? },
    };
    let (mentions, target) = match read_mentions(row, 6)? {
        Some(StoredMentions::Targeted {
            mentions, target, ..
        }) => (mentions, Some(target)),
        Some(StoredMentions::Plain(mentions)) => (mentions, None),
        Some(StoredMentions::Withdrawn { withdrawn, target }) => (withdrawn, target),
        None => (Vec::new(), None),
    };
    Ok(Message {
        id: row.get(0)?,
        author,
        sender: row.get(1)?,
        sent_at: row.get(4)?,
        files: Vec::new(),
        text: row.get(5)?,
        mentions,
        target,
    })
}

fn read_mentions(row: &Row<'_>, index: usize) -> rusqlite::Result<Option<ReadMentions>> {
    row.get::<_, Option<String>>(index)?
        .map(|json| serde_json::from_str(&json))
        .transpose()
        .map_err(|error| {
            rusqlite::Error::FromSqlConversionFailure(
                index,
                rusqlite::types::Type::Text,
                Box::new(error),
            )
        })
}

fn read_file(row: &Row<'_>) -> rusqlite::Result<File> {
    Ok(File {
        name: row.get(0)?,
        media_type: row.get(1)?,
        bytes: row.get(2)?,
    })
}

impl Spaces {
    /// A private index, not chat history or a session grant. The caller checks both ends.
    pub fn private_pins(
        &mut self,
        space: &SharedSpaceId,
        author: &[u8; 32],
        change: Option<(&str, bool)>,
    ) -> Result<Vec<String>> {
        let space = space.to_bytes();
        if let Some((sid, attach)) = change {
            let sql = if attach {
                "INSERT OR IGNORE INTO space_private_pin SELECT id,?3,?4 FROM space WHERE gateway=?1 AND id=?2"
            } else {
                "DELETE FROM space_private_pin WHERE space IN (SELECT id FROM space WHERE gateway=?1 AND id=?2) AND author=?3 AND session=?4"
            };
            self.db
                .execute(sql, params![self.gateway, space, author, sid])?;
        }
        let mut query=self.db.prepare("SELECT p.session FROM space_private_pin p JOIN space s ON s.id=p.space WHERE s.gateway=?1 AND p.space=?2 AND p.author=?3 ORDER BY p.session")?;
        let rows = query.query_map(params![self.gateway, space, author], |r| r.get(0))?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    /// Look up an accepted human retry, even after withdrawal. The caller checks
    /// current Space access before deriving this exact admission stamp.
    pub fn chat_receipt(
        &self,
        space: &SharedSpaceId,
        author: &[u8; 32],
        key: &[u8; 32],
    ) -> vis_store::Result<Option<i64>> {
        receipt(&self.db, &self.gateway, &space.to_bytes(), author, key).map_err(Into::into)
    }

    /// Append to a space of this gateway. The first use of a retry key wins,
    /// including after withdrawal.
    pub fn chat_post(&mut self, space: &SharedSpaceId, post: &Post) -> Result<i64> {
        self.chat_append_human(
            space,
            &post.author,
            Append {
                key: &post.key,
                sender: &post.sender,
                audience: &post.audience,
                sent_at: post.sent_at,
                text: None,
                files: std::slice::from_ref(&post.file),
            },
        )
    }

    /// Append text with the same sequence and retry keys as files. A targeted
    /// or upload retry must match its original content, files, audience, and target.
    pub fn chat_write(&mut self, space: &SharedSpaceId, post: &TextPost) -> Result<i64> {
        let target = match (post.target.as_deref(), post.revision.as_deref()) {
            (None, None) => None,
            (Some(token), Some(revision)) => Some(Target { token, revision }),
            _ => return Err(denied()),
        };
        self.chat_append_human(
            space,
            &post.author,
            Append {
                key: &post.key,
                sender: &post.sender,
                audience: &post.audience,
                sent_at: post.sent_at,
                text: Some(Text {
                    body: &post.text,
                    mentions: &post.mentions,
                    target,
                }),
                files: &post.files,
            },
        )
    }

    fn chat_append_human(
        &mut self,
        space: &SharedSpaceId,
        person: &[u8; 32],
        post: Append<'_>,
    ) -> Result<i64> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let space = space.to_bytes();
        let id = if let Some(id) = receipt(&tx, &self.gateway, &space, person, post.key)? {
            check_human_retry(&tx, &space, id, post)?;
            id
        } else {
            if !post.audience.contains(person) {
                return Err(denied());
            }
            append(&tx, &self.gateway, &space, Origin::Human(person), post)?
        };
        tx.commit()?;
        Ok(id)
    }

    /// Return up to 51 visible messages, including withdrawal traces, in append order.
    /// Use only a stamp resolved from current membership by the gateway.
    pub fn chat_history(
        &mut self,
        space: &SharedSpaceId,
        viewer: &[u8; 32],
        after: i64,
    ) -> Result<Vec<Message>> {
        let space = space.to_bytes();
        let tx = self.db.transaction()?;
        let mut messages = {
            let mut query = tx.prepare(
                "SELECT m.id,m.sender,m.session,m.person=?3,m.sent_at,t.body,t.mentions
                 FROM space_chat_audience a JOIN space_chat m ON m.space=a.space AND m.id=a.message
                 JOIN space s ON s.id=a.space
                 LEFT JOIN space_chat_text t ON t.space=m.space AND t.message=m.id
                 WHERE s.gateway=?1 AND a.space=?2 AND a.stamp=?3 AND a.message>?4
                 ORDER BY a.message LIMIT 51",
            )?;
            query
                .query_map(params![self.gateway, space, viewer, after], read_message)?
                .collect::<rusqlite::Result<Vec<_>>>()?
        };
        {
            let mut query = tx.prepare(
                "SELECT name,media_type,length(bytes) FROM space_chat_file
                 WHERE space=?1 AND message=?2 ORDER BY position",
            )?;
            for message in &mut messages {
                message.files = query
                    .query_map(params![space, message.id], |row| {
                        Ok(Metadata {
                            name: row.get(0)?,
                            media_type: row.get(1)?,
                            size: row.get(2)?,
                        })
                    })?
                    .collect::<rusqlite::Result<_>>()?;
            }
        }
        tx.commit()?;
        Ok(messages)
    }

    /// Read one published file for the viewer's exact current admission.
    pub fn chat_open(
        &mut self,
        space: &SharedSpaceId,
        viewer: &[u8; 32],
        id: i64,
        index: usize,
    ) -> Result<File> {
        self.db
            .query_row(
                "SELECT f.name,f.media_type,f.bytes FROM space_chat_file f
                 JOIN space s ON s.id=f.space
                 JOIN space_chat_audience a ON a.space=f.space AND a.message=f.message
                 WHERE s.gateway=?1 AND f.space=?2 AND a.stamp=?3 AND f.message=?4 AND f.position=?5",
                params![self.gateway, space.to_bytes(), viewer, id, index],
                read_file,
            )
            .optional()?
            .ok_or_else(denied)
    }

    /// Check that the exact author still has an ordinary upload at the mention.
    pub fn chat_has_uploads(
        &mut self,
        space: &SharedSpaceId,
        author: &[u8; 32],
        id: i64,
    ) -> Result<bool> {
        Ok(self.db.query_row(
            "SELECT EXISTS(SELECT 1 FROM space_chat m JOIN space s ON s.id=m.space
             JOIN space_chat_text t ON t.space=m.space AND t.message=m.id
             JOIN space_chat_file f ON f.space=m.space AND f.message=m.id AND f.position=0
             WHERE s.gateway=?1 AND m.space=?2 AND m.person=?3 AND m.id=?4)",
            params![self.gateway, space.to_bytes(), author, id],
            |row| row.get(0),
        )?)
    }

    /// Clear all files of a human message atomically. Keep its text and audience.
    pub fn chat_withdraw(
        &mut self,
        space: &SharedSpaceId,
        author: &[u8; 32],
        id: i64,
    ) -> Result<()> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let space = space.to_bytes();
        let mentions = tx
            .query_row(
                "SELECT t.mentions FROM space_chat m JOIN space s ON s.id=m.space
             LEFT JOIN space_chat_text t ON t.space=m.space AND t.message=m.id
             WHERE s.gateway=?1 AND m.space=?2 AND m.person=?3 AND m.id=?4",
                params![self.gateway, space, author, id],
                |row| read_mentions(row, 0),
            )
            .optional()?
            .ok_or_else(denied)?;
        if matches!(mentions, Some(StoredMentions::Withdrawn { .. })) {
            return Ok(());
        }
        let removed = tx.execute(
            "DELETE FROM space_chat_file WHERE space=?1 AND message=?2",
            params![space, id],
        )?;
        if let Some(mentions) = mentions {
            if removed == 0 {
                return Err(denied());
            }
            let (withdrawn, target) = match mentions {
                StoredMentions::Plain(mentions) => (mentions, None),
                StoredMentions::Targeted {
                    mentions, target, ..
                } => (mentions, Some(target)),
                StoredMentions::Withdrawn { .. } => return Ok(()),
            };
            let marker = StoredMentions::Withdrawn { withdrawn, target };
            tx.execute(
                "UPDATE space_chat_text SET mentions=?3 WHERE space=?1 AND message=?2",
                params![space, id, vis_codec::json::to_string(&marker)?],
            )?;
        }
        tx.commit()?;
        Ok(())
    }
}

#[cfg(test)]
mod tests;
