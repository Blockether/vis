//! Private, same-gateway history. Reserve IDs in the chat sequence but give
//! no ordinary chat audience or receipt to an agent. Older readers must not
//! mistake agent text for human speech. No schema writes on ordinary startup.
use super::{Message, Result, SharedSpaceId, Spaces, TransactionBehavior, denied, params};

type Stamp = [u8; 32];
const SCHEMA: &str = "CREATE TABLE IF NOT EXISTS space_chat_agent (
    space BLOB NOT NULL, message INTEGER NOT NULL, body TEXT NOT NULL,
    PRIMARY KEY(space,message),
    FOREIGN KEY(space,message) REFERENCES space_chat(space,id)
) STRICT, WITHOUT ROWID;
CREATE TABLE IF NOT EXISTS space_chat_agent_reader (
    space BLOB NOT NULL, message INTEGER NOT NULL, stamp BLOB NOT NULL CHECK(length(stamp)=32),
    PRIMARY KEY(space,stamp,message),
    FOREIGN KEY(space,message) REFERENCES space_chat_agent(space,message)
) STRICT, WITHOUT ROWID;";

impl std::fmt::Debug for Approved<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Approved(..)")
    }
}
pub struct Approved<'a> {
    pub key: Stamp,
    pub agent: Stamp,
    pub audience: &'a [Stamp],
    pub sent_at: i64,
    pub body: &'a str,
}
#[derive(Debug, PartialEq, Eq)]
pub enum Entry {
    Person(Message),
    Agent {
        id: i64,
        agent: Stamp,
        sent_at: i64,
        body: String,
    },
}
impl Entry {
    pub fn id(&self) -> i64 {
        match self {
            Self::Person(message) => message.id,
            Self::Agent { id, .. } => *id,
        }
    }
}
impl Spaces {
    /// Call only inside the original delivery fences. The unique request key
    /// rejects even a retry with a different body, room or audience.
    pub fn append_approved(
        &mut self,
        room: &SharedSpaceId,
        post: Approved<'_>,
        current: impl Fn() -> bool,
    ) -> Result<i64> {
        if post.body.trim().is_empty()
            || post.body.len() > 256 * 1024
            || post.audience.len() < 2
            || post.audience.contains(&post.agent)
            || post.audience.contains(&[0; 32])
            || post.agent == [0; 32]
            || post.key == [0; 32]
        {
            return Err(denied());
        }
        let space = room.to_bytes();
        // In DELETE journal mode, drain readers before checking authority.
        // IMMEDIATE could wait for them during COMMIT, after current().
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Exclusive)?;
        tx.execute_batch(SCHEMA)?;
        let id: i64 = tx.query_row(
            "INSERT INTO space_chat(space,id,request_key,author,sender,sent_at)
            SELECT id,(SELECT COALESCE(MAX(id),0)+1 FROM space_chat WHERE space=?2),?3,?4,'Agent',?5
            FROM space WHERE gateway=?1 AND id=?2 RETURNING id",
            params![self.gateway, space, post.key, post.agent, post.sent_at],
            |row| row.get(0),
        )?;
        tx.execute(
            "INSERT INTO space_chat_agent(space,message,body) VALUES(?1,?2,?3)",
            params![space, id, post.body],
        )?;
        {
            let mut insert = tx.prepare(
                "INSERT INTO space_chat_agent_reader(space,message,stamp) VALUES(?1,?2,?3)",
            )?;
            for stamp in post.audience {
                insert.execute(params![space, id, stamp])?;
            }
        }
        if !current() {
            return Err(denied());
        }
        tx.commit()?;
        Ok(id)
    }

    /// A page of the original audience intersected with a current admission.
    /// Only the gateway resolves viewer stamps. Never return the operation key.
    pub fn private_history(
        &mut self,
        room: &SharedSpaceId,
        viewer: &Stamp,
        after: i64,
    ) -> Result<Vec<Entry>> {
        let mut entries: Vec<_> = self
            .chat_history(room, viewer, after)?
            .into_iter()
            .map(Entry::Person)
            .collect();
        if !self.db.query_row(
            "SELECT EXISTS(SELECT 1 FROM sqlite_schema WHERE name='space_chat_agent')",
            [],
            |row| row.get::<_, bool>(0),
        )? {
            return Ok(entries);
        }
        let mut query=self.db.prepare("SELECT m.id,m.author,m.sent_at,r.body FROM space_chat_agent_reader a
            JOIN space_chat_agent r ON r.space=a.space AND r.message=a.message
            JOIN space_chat m ON m.space=a.space AND m.id=a.message
            JOIN space s ON s.id=a.space
            WHERE s.gateway=?1 AND a.space=?2 AND a.stamp=?3 AND a.message>?4 ORDER BY a.message LIMIT 51")?;
        for entry in query.query_map(
            params![self.gateway, room.to_bytes(), viewer, after],
            |row| {
                Ok(Entry::Agent {
                    id: row.get(0)?,
                    agent: row.get(1)?,
                    sent_at: row.get(2)?,
                    body: row.get(3)?,
                })
            },
        )? {
            entries.push(entry?)
        }
        entries.sort_by_key(Entry::id);
        entries.truncate(51);
        Ok(entries)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::private::tests::Directory;
    #[test]
    fn competing_reader_expires_login_before_agent_commit() {
        use std::cell::RefCell;
        thread_local! {static READER:RefCell<Option<Spaces>>=const{RefCell::new(None)};}
        let dir = Directory::new();
        let mut writer = Spaces::open(&dir.0, "gateway").unwrap();
        let room = writer.create().unwrap();
        writer.db.execute_batch(SCHEMA).unwrap();
        let reader = Spaces::open(&dir.0, "gateway").unwrap();
        reader
            .db
            .execute_batch("BEGIN; SELECT id FROM space;")
            .unwrap();
        READER.set(Some(reader));
        // Release the competing read transaction and expire the login at
        // the first lock wait. No sleep or dependency on scheduler timing.
        writer
            .db
            .busy_handler(Some(|_| READER.take().is_some()))
            .unwrap();
        let result = writer.append_approved(
            &room,
            Approved {
                key: [7; 32],
                agent: [8; 32],
                audience: &[[1; 32], [2; 32]],
                sent_at: 100,
                body: "answer",
            },
            || READER.with_borrow(Option::is_some),
        );
        assert!(READER.take().is_none());
        assert!(result.is_err());
        assert!(
            writer
                .private_history(&room, &[1; 32], 0)
                .unwrap()
                .is_empty()
        );
    }
    #[test]
    fn approved_history_is_atomic_typed_scoped_and_not_public() {
        let dir = Directory::new();
        let open = || Spaces::open(&dir.0, "gateway").unwrap();
        let mut store = open();
        let room = store.create().unwrap();
        let other = store.create().unwrap();
        let audience = [[1; 32], [2; 32]];
        let post = || Approved {
            key: [7; 32],
            agent: [8; 32],
            audience: &audience,
            body: "answer",
            sent_at: 100,
        };
        let person = |key| super::super::TextPost {
            key: [key; 32],
            author: audience[0],
            sender: "Agent".into(),
            audience: audience.to_vec(),
            sent_at: 100,
            text: "human".into(),
            mentions: vec![],
        };
        store.chat_write(&room, &person(1)).unwrap();
        assert!(store.append_approved(&room, post(), || false).is_err());
        assert!(
            store
                .append_approved(
                    &room,
                    Approved {
                        audience: &[audience[0]; 2],
                        ..post()
                    },
                    || true
                )
                .is_err()
        );
        assert_eq!(store.append_approved(&room, post(), || true).unwrap(), 2);
        assert_eq!(store.chat_write(&room, &person(3)).unwrap(), 3);
        drop(store);
        let mut db = open();
        assert!(db.append_approved(&room, post(), || true).is_err());
        assert!(
            db.append_approved(
                &other,
                Approved {
                    body: "changed",
                    ..post()
                },
                || true
            )
            .is_err()
        );
        for viewer in audience {
            let entries = db.private_history(&room, &viewer, 0).unwrap();
            assert!(
                matches!(entries.as_slice(),[Entry::Person(_),Entry::Agent{id:2,agent,body,..},Entry::Person(_)] if agent==&[8;32]&&body=="answer")
            );
            assert_eq!(db.private_history(&room, &viewer, 2).unwrap().len(), 1);
            assert_eq!(db.chat_history(&room, &viewer, 0).unwrap().len(), 2);
            assert!(db.chat_withdraw(&room, &viewer, 2).is_err());
        }
        assert!(db.private_history(&room, &[9; 32], 0).unwrap().is_empty());
        assert!(
            db.private_history(&other, &audience[0], 0)
                .unwrap()
                .is_empty()
        );
        let mut foreign = Spaces::open(&dir.0, "other").unwrap();
        assert!(
            foreign
                .private_history(&room, &audience[0], 0)
                .unwrap()
                .is_empty()
        );
        assert!(
            foreign
                .append_approved(
                    &room,
                    Approved {
                        key: [9; 32],
                        ..post()
                    },
                    || true
                )
                .is_err()
        );
    }
}
