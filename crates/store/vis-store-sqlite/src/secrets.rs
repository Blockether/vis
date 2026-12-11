//! The `secret` table. A value goes in sealed and comes back open, and the key
//! never leaves the gateway.

use crate::cipher::Cipher;
use crate::types::*;
use crate::{Error, Result, SqliteStore, execute_cached, rows};
use rusqlite::{Row, params};

const LIST: &str = "SELECT session_id,name,kind,source,sealed,hosts,created_at FROM secret \
                    WHERE session_id=?1 OR session_id IS NULL ORDER BY name";
const PUT: &str = "INSERT INTO secret(session_id,name,kind,source,sealed,hosts,created_at,updated_at) \
                   VALUES(?1,?2,?3,?4,?5,?6,?7,?7) \
                   ON CONFLICT(ifnull(session_id,''),name) DO UPDATE SET kind=excluded.kind,\
                   source=excluded.source,sealed=excluded.sealed,hosts=excluded.hosts,\
                   updated_at=excluded.updated_at";
const DELETE: &str = "DELETE FROM secret WHERE name=?2 AND ifnull(session_id,'')=ifnull(?1,'')";

/// One row as it lies in the table, before its value is opened.
struct Sealed {
    session: Option<String>,
    name: String,
    kind: String,
    source: String,
    value: Vec<u8>,
    hosts: Option<String>,
    created_at: i64,
}

fn sealed(row: &Row<'_>) -> rusqlite::Result<Sealed> {
    Ok(Sealed {
        session: row.get("session_id")?,
        name: row.get("name")?,
        kind: row.get("kind")?,
        source: row.get("source")?,
        value: row.get("sealed")?,
        hosts: row.get("hosts")?,
        created_at: row.get("created_at")?,
    })
}

impl Sealed {
    fn opened(self, cipher: &Cipher) -> Result<SecretRow> {
        let hosts = match self.hosts {
            None => None,
            Some(text) => Some(
                serde_json::from_str(&text)
                    .map_err(|_| Error::Invalid("A stored secret has an invalid host list."))?,
            ),
        };
        Ok(SecretRow {
            session: self.session,
            name: self.name,
            kind: self.kind,
            source: self.source,
            value: cipher.open(&self.value)?,
            hosts,
            created_at: self.created_at,
        })
    }
}

impl SecretStore for SqliteStore {
    fn secret_rows(&self, session: &str) -> vis_store::Result<Vec<SecretRow>> {
        let cipher = self.cipher()?;
        let rows = self.read(|db| rows(db, LIST, [session], sealed))?;
        Ok(rows
            .into_iter()
            .map(|row| row.opened(cipher))
            .collect::<Result<Vec<_>>>()?)
    }

    fn secret_put(&self, row: &SecretRow) -> vis_store::Result<()> {
        let sealed = self.cipher()?.seal(&row.value)?;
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
                    sealed,
                    hosts,
                    row.created_at
                ],
            )?;
            Ok(())
        })
    }

    fn secret_delete(&self, session: Option<&str>, name: &str) -> vis_store::Result<bool> {
        self.write(|db| Ok(execute_cached(db, DELETE, params![session, name])? > 0))
    }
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
            let path = std::env::temp_dir().join(format!(
                "vis-secret-{}-{}",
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

        let rows = db.secret_rows(&sid).unwrap();
        assert_eq!(
            rows.iter().map(|r| r.name.as_str()).collect::<Vec<_>>(),
            ["DB_PASSWORD", "GITHUB_TOKEN", "SHARED"]
        );
        assert_eq!(rows[0].value, "hunter2-long-value");
        assert_eq!(rows[1].hosts, Some(vec![".github.com".into()]));
        assert_eq!(rows[2].session, None);
        assert_eq!(db.secret_rows("other").unwrap().len(), 1);

        db.secret_put(&secret(Some(&sid), "DB_PASSWORD", "a-newer-value-1"))
            .unwrap();
        let rows = db.secret_rows(&sid).unwrap();
        assert_eq!(rows.len(), 3);
        assert_eq!(rows[0].value, "a-newer-value-1");
        assert_eq!(rows[0].created_at, 7);

        assert!(db.secret_delete(Some(&sid), "DB_PASSWORD").unwrap());
        assert!(!db.secret_delete(Some(&sid), "DB_PASSWORD").unwrap());
        assert!(db.secret_delete(None, "SHARED").unwrap());
        assert_eq!(db.secret_rows(&sid).unwrap().len(), 1);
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
        assert_eq!(key.len(), 32);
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
            db.secret_rows(&sid).unwrap()[0].value,
            "hunter2-long-value",
            "the value opens with the key that the store found"
        );
    }
}
