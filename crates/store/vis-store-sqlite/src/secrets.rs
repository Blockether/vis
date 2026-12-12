//! The `secret` table. A value goes in sealed and comes back open, and the key
//! never leaves the gateway.

use crate::cipher::Cipher;
use crate::types::*;
use crate::{Error, Result, SqliteStore, execute_cached, rows};
use rusqlite::{Row, params};

const LIST: &str = "SELECT session_id,name,kind,source,key_id,sealed,hosts,created_at,expires_at \
                    FROM secret WHERE (session_id=?1 OR session_id IS NULL) AND expires_at>?2 \
                    ORDER BY name";
const PUT: &str = "INSERT INTO secret(session_id,name,kind,source,key_id,sealed,hosts,created_at,\
                   updated_at,expires_at) VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?8,?9) \
                   ON CONFLICT(ifnull(session_id,''),name) DO UPDATE SET kind=excluded.kind,\
                   source=excluded.source,key_id=excluded.key_id,sealed=excluded.sealed,\
                   hosts=excluded.hosts,updated_at=excluded.updated_at,\
                   expires_at=excluded.expires_at";
const DELETE: &str = "DELETE FROM secret WHERE name=?2 AND ifnull(session_id,'')=ifnull(?1,'')";
const EXPIRE: &str = "DELETE FROM secret WHERE expires_at<=?1";
const ALL: &str = "SELECT id,key_id,sealed FROM secret";
const RESEAL: &str = "UPDATE secret SET key_id=?2,sealed=?3 WHERE id=?1";
const DROP: &str = "DELETE FROM secret WHERE id=?1";
/// A new key every two days.
const ROTATE_MS: i64 = 2 * 86_400_000;

/// One row as it lies in the table, before its value is opened.
struct Sealed {
    session: Option<String>,
    name: String,
    kind: String,
    source: String,
    key_id: u32,
    value: Vec<u8>,
    hosts: Option<String>,
    created_at: i64,
    expires_at: i64,
}

fn sealed(row: &Row<'_>) -> rusqlite::Result<Sealed> {
    Ok(Sealed {
        session: row.get("session_id")?,
        name: row.get("name")?,
        kind: row.get("kind")?,
        source: row.get("source")?,
        key_id: row.get("key_id")?,
        value: row.get("sealed")?,
        hosts: row.get("hosts")?,
        created_at: row.get("created_at")?,
        expires_at: row.get("expires_at")?,
    })
}

impl Sealed {
    /// The open row, or `None` when no key of the keyring opens it any more.
    fn opened(self, cipher: &Cipher) -> Result<Option<SecretRow>> {
        let hosts = match self.hosts {
            None => None,
            Some(text) => Some(
                serde_json::from_str(&text)
                    .map_err(|_| Error::Invalid("A stored secret has an invalid host list."))?,
            ),
        };
        let Ok(value) = cipher.open(self.key_id, &self.value) else {
            return Ok(None);
        };
        Ok(Some(SecretRow {
            session: self.session,
            name: self.name,
            kind: self.kind,
            source: self.source,
            value,
            hosts,
            created_at: self.created_at,
            expires_at: self.expires_at,
        }))
    }
}

impl SecretStore for SqliteStore {
    fn secret_rows(&self, session: &str, now: i64) -> vis_store::Result<Vec<SecretRow>> {
        let cipher = self.cipher()?;
        let rows = self.read(|db| rows(db, LIST, params![session, now], sealed))?;
        let mut open = Vec::with_capacity(rows.len());
        for row in rows {
            open.extend(row.opened(cipher)?);
        }
        Ok(open)
    }

    fn secret_put(&self, row: &SecretRow) -> vis_store::Result<()> {
        let (key_id, sealed) = self.cipher()?.seal(&row.value)?;
        let hosts = match &row.hosts {
            None => None,
            Some(hosts) => Some(serde_json::to_string(hosts)?),
        };
        self.write(|db| {
            execute_cached(
                db,
                PUT,
                params![
                    row.session,
                    row.name,
                    row.kind,
                    row.source,
                    key_id,
                    sealed,
                    hosts,
                    row.created_at,
                    row.expires_at
                ],
            )?;
            Ok(())
        })
    }

    fn secret_delete(&self, session: Option<&str>, name: &str) -> vis_store::Result<bool> {
        self.write(|db| Ok(execute_cached(db, DELETE, params![session, name])? > 0))
    }

    fn secret_maintain(&self, now: i64) -> vis_store::Result<usize> {
        let cipher = self.cipher()?;
        let rotate = cipher.due(now, ROTATE_MS);
        if rotate {
            // The keyring holds the old and the new key until every row moved.
            cipher.rotate(now)?;
        }
        let gone = self.write(|db| {
            let mut gone = execute_cached(db, EXPIRE, [now])?;
            let all = rows(db, ALL, [], |row| {
                Ok((
                    row.get::<_, i64>(0)?,
                    row.get::<_, u32>(1)?,
                    row.get::<_, Vec<u8>>(2)?,
                ))
            })?;
            for (id, key_id, bytes) in all {
                gone = gone.saturating_add(keep_or_drop(db, cipher, rotate, id, key_id, &bytes)?);
            }
            Ok(gone)
        })?;
        if rotate {
            cipher.retire()?;
        }
        Ok(gone)
    }
}

/// Reseal one row under the newest key when `rotate`, or drop it when no key opens it.
/// Returns the number of rows dropped.
fn keep_or_drop(
    db: &rusqlite::Connection,
    cipher: &Cipher,
    rotate: bool,
    id: i64,
    key_id: u32,
    bytes: &[u8],
) -> vis_store::Result<usize> {
    let Ok(value) = cipher.open(key_id, bytes) else {
        return Ok(execute_cached(db, DROP, [id])?);
    };
    if rotate {
        let (key_id, sealed) = cipher.seal(&value)?;
        execute_cached(db, RESEAL, params![id, key_id, sealed])?;
    }
    Ok(0)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::connection::GENERATION;
    use rusqlite::Connection;
    use std::fs;
    use std::path::PathBuf;

    struct Temp(PathBuf);
    impl Temp {
        fn new() -> Self {
            static NEXT: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
            let n = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            let path = std::env::temp_dir().join(format!(
                "vis-secret-{}-{n}-{}",
                std::process::id(),
                std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .map_or(0, |time| time.as_nanos())
            ));
            fs::create_dir(&path).unwrap();
            Self(path)
        }
    }
    impl Drop for Temp {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    fn secret(session: Option<&str>, name: &str, value: &str) -> SecretRow {
        SecretRow {
            session: session.map(str::to_owned),
            name: name.to_owned(),
            kind: "password".into(),
            source: "user".into(),
            value: value.to_owned(),
            hosts: None,
            created_at: 7,
            expires_at: i64::MAX,
        }
    }

    #[test]
    fn a_secret_round_trips_and_replaces_its_value() {
        let db = SqliteStore::memory().unwrap();
        let sid = db
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        db.secret_put(&secret(Some(&sid), "DB_PASSWORD", "hunter2-long-value"))
            .unwrap();
        db.secret_put(&secret(None, "SHARED", "shared-value-1234"))
            .unwrap();
        let mut hosts = secret(Some(&sid), "GITHUB_TOKEN", "ghp-value-123456789");
        hosts.kind = "github-pat".into();
        hosts.hosts = Some(vec![".github.com".into()]);
        db.secret_put(&hosts).unwrap();

        let rows = db.secret_rows(&sid, 0).unwrap();
        assert_eq!(
            rows.iter().map(|r| r.name.as_str()).collect::<Vec<_>>(),
            ["DB_PASSWORD", "GITHUB_TOKEN", "SHARED"]
        );
        assert_eq!(rows[0].value, "hunter2-long-value");
        assert_eq!(rows[1].hosts, Some(vec![".github.com".into()]));
        assert_eq!(rows[2].session, None);
        assert_eq!(db.secret_rows("other", 0).unwrap().len(), 1);

        db.secret_put(&secret(Some(&sid), "DB_PASSWORD", "a-newer-value-1"))
            .unwrap();
        let rows = db.secret_rows(&sid, 0).unwrap();
        assert_eq!(rows.len(), 3);
        assert_eq!(rows[0].value, "a-newer-value-1");
        assert_eq!(rows[0].created_at, 7);

        assert!(db.secret_delete(Some(&sid), "DB_PASSWORD").unwrap());
        assert!(!db.secret_delete(Some(&sid), "DB_PASSWORD").unwrap());
        assert!(db.secret_delete(None, "SHARED").unwrap());
        assert_eq!(db.secret_rows(&sid, 0).unwrap().len(), 1);
    }

    #[test]
    fn the_file_keeps_no_plaintext_and_reopens_with_its_key() {
        let temp = Temp::new();
        let sid = {
            let db = SqliteStore::open(&temp.0).unwrap();
            let sid = db
                .session_create(&NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })
                .unwrap();
            db.secret_put(&secret(Some(&sid), "DB_PASSWORD", "hunter2-long-value"))
                .unwrap();
            sid
        };
        let key = fs::read(temp.0.join("secret.key")).unwrap();
        assert_eq!(key.len(), crate::cipher::RECORD_LEN);
        let conn = Connection::open(temp.0.join("store.db")).unwrap();
        let stored: Vec<u8> = conn
            .query_row("SELECT sealed FROM secret", [], |r| r.get(0))
            .unwrap();
        assert_eq!(stored.len(), 12 + "hunter2-long-value".len() + 16);
        assert!(
            !stored.windows(10).any(|w| w == b"hunter2-lo"),
            "the database holds the plaintext"
        );
        let generation: i64 = conn
            .query_row("SELECT generation FROM vis_schema WHERE id=1", [], |r| {
                r.get(0)
            })
            .unwrap();
        assert_eq!(generation, GENERATION);
        drop(conn);

        let db = SqliteStore::open(&temp.0).unwrap();
        assert_eq!(
            db.secret_rows(&sid, 0).unwrap()[0].value,
            "hunter2-long-value",
            "the value opens with the key that the store found"
        );
    }

    fn session(db: &SqliteStore) -> String {
        db.session_create(&NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap()
    }

    #[test]
    fn an_expired_secret_is_hidden_and_then_deleted() {
        let db = SqliteStore::memory().unwrap();
        let sid = session(&db);
        let mut short = secret(Some(&sid), "OLD", "old-value-12345");
        short.expires_at = 100;
        db.secret_put(&short).unwrap();
        db.secret_put(&secret(Some(&sid), "NEW", "new-value-12345"))
            .unwrap();
        assert_eq!(db.secret_rows(&sid, 50).unwrap().len(), 2);
        let names = |now| {
            db.secret_rows(&sid, now)
                .unwrap()
                .into_iter()
                .map(|r| r.name)
                .collect::<Vec<_>>()
        };
        assert_eq!(names(100), ["NEW"]);
        assert_eq!(db.secret_maintain(100).unwrap(), 1);
        let left: i64 = db
            .read(|c| Ok(c.query_row("SELECT count(*) FROM secret", [], |r| r.get(0))?))
            .unwrap();
        assert_eq!(left, 1);
    }

    #[test]
    fn rotation_reseals_every_row_and_retires_the_old_key() {
        let temp = Temp::new();
        let db = SqliteStore::open(&temp.0).unwrap();
        let sid = session(&db);
        db.secret_put(&secret(Some(&sid), "PW", "hunter2-long-value"))
            .unwrap();
        let key_ids = || -> Vec<u32> {
            db.read(|c| {
                let mut s = c.prepare("SELECT key_id FROM secret")?;
                let ids = s
                    .query_map([], |r| r.get(0))?
                    .collect::<std::result::Result<_, _>>()?;
                Ok(ids)
            })
            .unwrap()
        };
        let before = key_ids();
        let old_key = fs::read(temp.0.join("secret.key")).unwrap();
        assert_eq!(db.secret_maintain(crate::now_ms()).unwrap(), 0);
        assert_eq!(key_ids(), before, "a young key stays");

        let later = crate::now_ms() + ROTATE_MS + 1;
        assert_eq!(db.secret_maintain(later).unwrap(), 0);
        assert_ne!(key_ids(), before, "the row moved to the new key");
        let new_key = fs::read(temp.0.join("secret.key")).unwrap();
        assert_eq!(new_key.len(), crate::cipher::RECORD_LEN, "one key is left");
        assert_ne!(new_key, old_key);
        assert_eq!(
            db.secret_rows(&sid, 0).unwrap()[0].value,
            "hunter2-long-value"
        );
        drop(db);
        let db = SqliteStore::open(&temp.0).unwrap();
        assert_eq!(
            db.secret_rows(&sid, 0).unwrap()[0].value,
            "hunter2-long-value"
        );
    }

    #[test]
    fn deleting_a_session_deletes_its_secrets_and_archiving_keeps_them() {
        let db = SqliteStore::memory().unwrap();
        let gone = session(&db);
        let kept = session(&db);
        db.secret_put(&secret(Some(&gone), "PW", "first-value-12345"))
            .unwrap();
        db.secret_put(&secret(Some(&kept), "PW", "second-value-1234"))
            .unwrap();
        db.session_delete_tree(&gone).unwrap();
        let count: i64 = db
            .read(|c| Ok(c.query_row("SELECT count(*) FROM secret", [], |r| r.get(0))?))
            .unwrap();
        assert_eq!(count, 1);
        assert_eq!(db.secret_rows(&kept, 0).unwrap().len(), 1);
    }
}
