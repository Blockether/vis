//! Durable space chat messages. The gateway authenticates live admissions and space
//! membership on every call; these rows constrain them to the reviewed audience.

#[cfg(feature = "authority")]
pub mod agent;

use super::Spaces;
use crate::{Error, Result};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use vis_codec::id::SharedSpaceId;

pub(super) const SCHEMA: &str = "CREATE TABLE IF NOT EXISTS space_private_pin (
    space BLOB NOT NULL REFERENCES space(id) ON DELETE CASCADE,
    author BLOB NOT NULL CHECK(length(author)=32),
    session TEXT NOT NULL,
    PRIMARY KEY(space, author, session)
) STRICT, WITHOUT ROWID;
CREATE TABLE IF NOT EXISTS space_chat (
    space BLOB NOT NULL REFERENCES space(id),
    id INTEGER NOT NULL CHECK(id>0),
    request_key BLOB NOT NULL UNIQUE CHECK(length(request_key)=32),
    author BLOB NOT NULL CHECK(length(author)=32),
    sender TEXT NOT NULL, sent_at INTEGER NOT NULL,
    name TEXT, media_type TEXT, bytes BLOB,
    CHECK((name IS NULL AND media_type IS NULL AND bytes IS NULL)
        OR (name IS NOT NULL AND media_type IS NOT NULL AND bytes IS NOT NULL)),
    PRIMARY KEY(space, id)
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
) STRICT, WITHOUT ROWID;";

/// The exact reviewed admissions. Include the author's stamp for author reads.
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
}

#[derive(Clone, Copy)]
struct Append<'a> {
    key: &'a [u8; 32],
    author: &'a [u8; 32],
    sender: &'a str,
    audience: &'a [[u8; 32]],
    sent_at: i64,
    content: Content<'a>,
}

#[derive(Clone, Copy)]
enum Content<'a> {
    File(&'a File),
    Text(&'a str, &'a [String]),
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Message {
    pub id: i64,
    pub sender: String,
    pub mine: bool,
    pub sent_at: i64,
    pub file: Option<Metadata>,
    pub text: Option<String>,
    pub mentions: Vec<String>,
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
             WHERE s.gateway=?1 AND m.space=?2 AND m.author=?3 AND a.stamp=?3
                 AND m.request_key=?4",
            params![gateway, space, author, key],
            |row| row.get(0),
        )
        .optional()?)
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

    /// Look up the accepted retry for the caller's current author stamp, even after withdrawal.
    /// The caller must first check current space access.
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
        self.chat_append(
            space,
            Append {
                key: &post.key,
                author: &post.author,
                sender: &post.sender,
                audience: &post.audience,
                sent_at: post.sent_at,
                content: Content::File(&post.file),
            },
        )
    }

    /// Append text with the same sequence and retry keys as files.
    pub fn chat_write(&mut self, space: &SharedSpaceId, post: &TextPost) -> Result<i64> {
        self.chat_append(
            space,
            Append {
                key: &post.key,
                author: &post.author,
                sender: &post.sender,
                audience: &post.audience,
                sent_at: post.sent_at,
                content: Content::Text(&post.text, &post.mentions),
            },
        )
    }

    fn chat_append(&mut self, space: &SharedSpaceId, post: Append<'_>) -> Result<i64> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let space = space.to_bytes();
        if let Some(id) = receipt(&tx, &self.gateway, &space, post.author, post.key)? {
            tx.commit()?;
            return Ok(id);
        }
        if !post.audience.contains(post.author) {
            return Err(denied());
        }
        let (name, media_type, bytes) = match post.content {
            Content::File(file) => (
                Some(file.name.as_str()),
                Some(file.media_type.as_str()),
                Some(file.bytes.as_slice()),
            ),
            Content::Text(..) => (None, None, None),
        };
        let id = tx
            .query_row(
                "INSERT INTO space_chat(space,id,request_key,author,sender,sent_at,name,media_type,bytes)
                 SELECT id,(SELECT COALESCE(MAX(id),0)+1 FROM space_chat WHERE space=?2),
                     ?3,?4,?5,?6,?7,?8,?9 FROM space WHERE gateway=?1 AND id=?2
                 RETURNING id",
                params![
                    self.gateway, space, post.key, post.author, post.sender, post.sent_at,
                    name, media_type, bytes,
                ],
                |row| row.get(0),
            )
            .optional()?
            .ok_or_else(denied)?;
        if let Content::Text(body, mentions) = post.content {
            tx.execute(
                "INSERT INTO space_chat_text(space,message,body,mentions) VALUES (?1,?2,?3,?4)",
                params![space, id, body, vis_codec::json::to_string(mentions)?],
            )?;
        }
        {
            let mut insert = tx.prepare(
                "INSERT INTO space_chat_audience(space,message,stamp) VALUES (?1,?2,?3)",
            )?;
            for stamp in post.audience {
                insert.execute(params![space, id, stamp])?;
            }
        }
        tx.commit()?;
        Ok(id)
    }

    /// Return up to 51 visible messages, including withdrawal traces, in append order.
    pub fn chat_history(
        &mut self,
        space: &SharedSpaceId,
        viewer: &[u8; 32],
        after: i64,
    ) -> Result<Vec<Message>> {
        let mut query = self.db.prepare(
            "SELECT m.id,m.sender,m.author=?3,m.sent_at,m.name,m.media_type,length(m.bytes),
                    t.body,t.mentions
             FROM space_chat_audience a JOIN space_chat m ON m.space=a.space AND m.id=a.message
             JOIN space s ON s.id=a.space
             LEFT JOIN space_chat_text t ON t.space=m.space AND t.message=m.id
             WHERE s.gateway=?1 AND a.space=?2 AND a.stamp=?3 AND a.message>?4
             ORDER BY a.message LIMIT 51",
        )?;
        let rows = query.query_map(
            params![self.gateway, space.to_bytes(), viewer, after],
            |row| {
                let file = match row.get::<_, Option<String>>(4)? {
                    Some(name) => Some(Metadata {
                        name,
                        media_type: row.get(5)?,
                        size: row.get(6)?,
                    }),
                    None => None,
                };
                let mentions = row
                    .get::<_, Option<String>>(8)?
                    .map(|json| serde_json::from_str(&json))
                    .transpose()
                    .map_err(|error| {
                        rusqlite::Error::FromSqlConversionFailure(
                            8,
                            rusqlite::types::Type::Text,
                            Box::new(error),
                        )
                    })?
                    .unwrap_or_default();
                Ok(Message {
                    id: row.get(0)?,
                    sender: row.get(1)?,
                    mine: row.get(2)?,
                    sent_at: row.get(3)?,
                    file,
                    text: row.get(7)?,
                    mentions,
                })
            },
        )?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    /// Read only a live file granted to this exact admission.
    pub fn chat_open(&mut self, space: &SharedSpaceId, viewer: &[u8; 32], id: i64) -> Result<File> {
        self.db
            .query_row(
                "SELECT m.name,m.media_type,m.bytes FROM space_chat m
                 JOIN space s ON s.id=m.space
                 JOIN space_chat_audience a ON a.space=m.space AND a.message=m.id
                 WHERE s.gateway=?1 AND m.space=?2 AND a.stamp=?3 AND m.id=?4
                     AND m.bytes IS NOT NULL",
                params![self.gateway, space.to_bytes(), viewer, id],
                |row| {
                    Ok(File {
                        name: row.get(0)?,
                        media_type: row.get(1)?,
                        bytes: row.get(2)?,
                    })
                },
            )
            .optional()?
            .ok_or_else(denied)
    }

    /// Clear the file atomically, retaining only the trace and the original grant.
    pub fn chat_withdraw(
        &mut self,
        space: &SharedSpaceId,
        author: &[u8; 32],
        id: i64,
    ) -> Result<()> {
        if self.db.execute(
            "UPDATE space_chat SET name=NULL,media_type=NULL,bytes=NULL
             WHERE space=?2 AND author=?3 AND id=?4
               AND EXISTS(SELECT 1 FROM space WHERE gateway=?1 AND id=?2)
               AND NOT EXISTS(SELECT 1 FROM space_chat_text WHERE space=?2 AND message=?4)",
            params![self.gateway, space.to_bytes(), author, id],
        )? == 0
        {
            return Err(denied());
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests;
