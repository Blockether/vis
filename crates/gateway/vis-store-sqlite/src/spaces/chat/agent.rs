//! Private, same-gateway history. Reserve IDs in the chat sequence but give
//! no ordinary chat audience or receipt to an agent. Older readers must not
//! mistake agent text for human speech. No schema writes on ordinary startup.
use super::{
    Connection, File, Message, Metadata, OptionalExtension, Result, SharedSpaceId, Spaces,
    TransactionBehavior, denied, params,
};

type Stamp = [u8; 32];
const MAX_FILES: usize = 8;
const MAX_FILE_BYTES: usize = 1024 * 1024;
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

const FILE_SCHEMA: &str = "CREATE TABLE IF NOT EXISTS space_chat_agent_file (
    space BLOB NOT NULL, message INTEGER NOT NULL, position INTEGER NOT NULL,
    name TEXT NOT NULL, media_type TEXT NOT NULL, bytes BLOB NOT NULL,
    PRIMARY KEY(space,message,position), UNIQUE(space,message,name),
    FOREIGN KEY(space,message) REFERENCES space_chat_agent(space,message)
) STRICT, WITHOUT ROWID;";

fn has_files(db: &Connection) -> Result<bool> {
    Ok(db.query_row(
        "SELECT EXISTS(SELECT 1 FROM sqlite_schema WHERE name='space_chat_agent_file')",
        [],
        |row| row.get(0),
    )?)
}

/// Check a complete snapshot before offering it or writing it to the private history.
pub fn validate_files(files: &[File]) -> Result<()> {
    if files.len() > MAX_FILES {
        return Err(denied());
    }
    let mut remaining = MAX_FILE_BYTES;
    for (index, file) in files.iter().enumerate() {
        let name = &file.name;
        if name.is_empty()
            || name.len() > 255
            || name.trim() != name
            || name.ends_with('.')
            || name.contains(['/', '\\', ':'])
            || name.chars().any(char::is_control)
            || files[..index].iter().any(|other| other.name == *name)
            || file.media_type.trim().is_empty()
            || file.media_type.len() > 255
            || file.media_type.chars().any(char::is_control)
        {
            return Err(denied());
        }
        remaining = remaining.checked_sub(file.bytes.len()).ok_or_else(denied)?;
    }
    Ok(())
}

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
    pub files: &'a [File],
}
#[derive(Debug, PartialEq, Eq)]
pub enum Entry {
    Person(Message),
    Agent {
        id: i64,
        agent: Stamp,
        sent_at: i64,
        body: String,
        files: Vec<Metadata>,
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
        validate_files(post.files)?;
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
        if !post.files.is_empty() {
            tx.execute_batch(FILE_SCHEMA)?;
            let mut insert = tx.prepare(
                "INSERT INTO space_chat_agent_file(space,message,position,name,media_type,bytes)
                 VALUES(?1,?2,?3,?4,?5,?6)",
            )?;
            for (position, file) in post.files.iter().enumerate() {
                insert.execute(params![
                    space,
                    id,
                    position,
                    file.name,
                    file.media_type,
                    file.bytes
                ])?;
            }
        }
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
                    files: Vec::new(),
                })
            },
        )? {
            entries.push(entry?)
        }
        entries.sort_by_key(Entry::id);
        entries.truncate(51);
        if entries
            .iter()
            .any(|entry| matches!(entry, Entry::Agent { .. }))
            && has_files(&self.db)?
        {
            let mut query = self.db.prepare(
                "SELECT name,media_type,length(bytes) FROM space_chat_agent_file
                 WHERE space=?1 AND message=?2 ORDER BY position",
            )?;
            for entry in &mut entries {
                if let Entry::Agent { id, files, .. } = entry {
                    *files = query
                        .query_map(params![room.to_bytes(), *id], |row| {
                            Ok(Metadata {
                                name: row.get(0)?,
                                media_type: row.get(1)?,
                                size: row.get(2)?,
                            })
                        })?
                        .collect::<rusqlite::Result<_>>()?;
                }
            }
        }
        Ok(entries)
    }

    /// The caller must first check the viewer's current space admission.
    pub fn approved_file(
        &mut self,
        room: &SharedSpaceId,
        viewer: &Stamp,
        agent: &Stamp,
        id: i64,
        index: usize,
    ) -> Result<File> {
        if index >= MAX_FILES || !has_files(&self.db)? {
            return Err(denied());
        }
        self.db
            .query_row(
                "SELECT f.name,f.media_type,f.bytes FROM space_chat_agent_file f
             JOIN space_chat_agent_reader a ON a.space=f.space AND a.message=f.message
             JOIN space_chat m ON m.space=f.space AND m.id=f.message AND m.author=?6
             JOIN space s ON s.id=f.space
             WHERE s.gateway=?1 AND f.space=?2 AND a.stamp=?3 AND f.message=?4 AND f.position=?5",
                params![self.gateway, room.to_bytes(), viewer, id, index, agent],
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
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::private::tests::Directory;

    fn test_file(name: &str, bytes: &[u8]) -> File {
        File {
            name: name.into(),
            media_type: "text/plain".into(),
            bytes: bytes.to_vec(),
        }
    }

    #[test]
    fn legacy_approved_entries_have_no_files() {
        let dir = Directory::new();
        let mut store = Spaces::open(&dir.0, "gateway").unwrap();
        let room = store.create().unwrap();
        let viewer = [1; 32];
        let id = store
            .append_approved(
                &room,
                Approved {
                    key: [7; 32],
                    agent: [8; 32],
                    audience: &[viewer, [2; 32]],
                    sent_at: 100,
                    body: "legacy",
                    files: &[],
                },
                || true,
            )
            .unwrap();
        assert!(!has_files(&store.db).unwrap());
        assert!(
            matches!(store.private_history(&room, &viewer, 0).unwrap().as_slice(),
            [Entry::Agent { files, .. }] if files.is_empty())
        );
        assert!(
            store
                .approved_file(&room, &viewer, &[8; 32], id, 0)
                .is_err()
        );
        store.db.execute_batch(FILE_SCHEMA).unwrap();
        assert!(
            matches!(store.private_history(&room, &viewer, 0).unwrap().as_slice(),
            [Entry::Agent { files, .. }] if files.is_empty())
        );
        assert!(
            store
                .approved_file(&room, &viewer, &[8; 32], id, 0)
                .is_err()
        );
    }

    #[test]
    fn result_files_require_safe_unique_names_and_fit_one_budget() {
        for name in [
            "",
            " ",
            ".",
            "..",
            "../escape",
            "sub/file",
            "sub\\file",
            "/absolute",
            "C:drive",
            "bad\nname",
            "nul\0byte",
        ] {
            assert!(
                validate_files(&[test_file(name, b"x")]).is_err(),
                "{name:?}"
            );
        }
        let mut invalid_media = test_file("file.txt", b"x");
        invalid_media.media_type = "text/plain\r\n".into();
        assert!(validate_files(&[invalid_media]).is_err());
        let mut files: Vec<_> = (0..8)
            .map(|id| test_file(&format!("{id}.txt"), b""))
            .collect();
        files[0].bytes.resize(1024 * 1024, 0);
        assert!(validate_files(&files).is_ok());
        files[7].bytes.push(1);
        assert!(validate_files(&files).is_err());
        files[7].bytes.clear();
        files.push(test_file("ninth.txt", b""));
        assert!(validate_files(&files).is_err());
        files.pop();
        files[7].name = files[0].name.clone();
        assert!(validate_files(&files).is_err());
    }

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
                files: &[],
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
        let files = [
            test_file("answer.txt", b"answer"),
            test_file("empty.txt", b""),
        ];
        let post = || Approved {
            key: [7; 32],
            agent: [8; 32],
            audience: &audience,
            body: "answer",
            sent_at: 100,
            files: &files,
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
        let duplicate = [files[0].clone(), files[0].clone()];
        assert!(
            store
                .append_approved(
                    &room,
                    Approved {
                        files: &duplicate,
                        ..post()
                    },
                    || true
                )
                .is_err()
        );
        assert!(!has_files(&store.db).unwrap());
        store.db.execute_batch(FILE_SCHEMA).unwrap();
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
        assert!(
            store
                .private_history(&room, &audience[0], 1)
                .unwrap()
                .is_empty()
        );
        assert!(
            store
                .approved_file(&room, &audience[0], &[8; 32], 2, 0)
                .is_err()
        );
        let count: i64 = store
            .db
            .query_row("SELECT count(*) FROM space_chat_agent_file", [], |row| {
                row.get(0)
            })
            .unwrap();
        assert_eq!(count, 0);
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
                matches!(entries.as_slice(), [Entry::Person(_), Entry::Agent { id: 2, agent, sent_at: 100, body, files }, Entry::Person(_)]
                if agent == &[8;32] && body == "answer" && files == &[
                    Metadata { name: "answer.txt".into(), media_type: "text/plain".into(), size: 6 },
                    Metadata { name: "empty.txt".into(), media_type: "text/plain".into(), size: 0 },
                ])
            );
            assert_eq!(db.private_history(&room, &viewer, 2).unwrap().len(), 1);
            assert_eq!(db.chat_history(&room, &viewer, 0).unwrap().len(), 2);
            assert!(db.chat_withdraw(&room, &viewer, 2).is_err());
            assert!(db.chat_open(&room, &viewer, 2).is_err());
            assert!(db.approved_file(&room, &viewer, &[7; 32], 2, 0).is_err());
            for (index, file) in files.iter().enumerate() {
                assert_eq!(
                    &db.approved_file(&room, &viewer, &[8; 32], 2, index)
                        .unwrap(),
                    file
                );
            }
            assert!(
                db.approved_file(&room, &viewer, &[8; 32], 2, files.len())
                    .is_err()
            );
        }
        assert!(db.private_history(&room, &[9; 32], 0).unwrap().is_empty());
        assert!(
            db.private_history(&other, &audience[0], 0)
                .unwrap()
                .is_empty()
        );
        assert!(db.approved_file(&room, &[9; 32], &[8; 32], 2, 0).is_err());
        assert!(db.approved_file(&room, &[8; 32], &[8; 32], 2, 0).is_err());
        assert!(
            db.approved_file(&other, &audience[0], &[8; 32], 2, 0)
                .is_err()
        );
        let mut foreign = Spaces::open(&dir.0, "other").unwrap();
        assert!(
            foreign
                .approved_file(&room, &audience[0], &[8; 32], 2, 0)
                .is_err()
        );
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
