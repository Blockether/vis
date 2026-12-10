use rusqlite::{Connection, OpenFlags, OptionalExtension};
use serde_json::{Value, json};
use std::{io, path::Path, time::Duration};

/// Read the selected installation without migrating the database or running the binary.
/// `browsers` is the recorded install setting, not a probe of the live cache.
pub fn installed(home: &Path) -> io::Result<Value> {
    let path = home.join("sessions.sqlite3");
    if path.try_exists()? {
        read(&path).map_err(io::Error::other)
    } else {
        Ok(Value::Null)
    }
}

fn read(path: &Path) -> rusqlite::Result<Value> {
    let db = Connection::open_with_flags(path, OpenFlags::SQLITE_OPEN_READ_ONLY)?;
    db.busy_timeout(Duration::from_secs(10))?;
    let exists = db.query_row(
        "SELECT EXISTS(SELECT 1 FROM sqlite_schema WHERE name='installation' AND type='table')",
        [],
        |row| row.get::<_, bool>(0),
    )?;
    if !exists {
        return Ok(Value::Null);
    }
    Ok(db.query_row(
        "SELECT version, executable, browsers FROM installation WHERE singleton=1",
        [],
        |row| {
            let executable: String = row.get(1)?;
            if !Path::new(&executable).is_file() {
                return Ok(Value::Null);
            }
            Ok(json!({"version": row.get::<_, String>(0)?, "executable": executable, "browsers": row.get::<_, bool>(2)?}))
        },
    ).optional()?.unwrap_or(Value::Null))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{env, fs, time::SystemTime};

    #[test]
    fn missing_installation_creates_nothing_and_a_selected_binary_is_not_run() {
        let nonce = SystemTime::now()
            .duration_since(SystemTime::UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let home = env::temp_dir().join(format!("vis-spel-{}-{nonce}", std::process::id()));
        assert_eq!(installed(&home).unwrap(), Value::Null);
        assert!(!home.exists());
        fs::create_dir_all(&home).unwrap();
        let executable = home.join("spel");
        fs::write(&executable, b"Never run this.").unwrap();
        let path = home.join("sessions.sqlite3");
        let db = Connection::open(&path).unwrap();
        assert_eq!(installed(&home).unwrap(), Value::Null);
        db.execute_batch("CREATE TABLE installation (singleton INTEGER PRIMARY KEY, version TEXT, executable TEXT, browsers INTEGER);").unwrap();
        db.execute(
            "INSERT INTO installation VALUES (1, '0.9.59', ?1, 1)",
            [executable.to_str().unwrap()],
        )
        .unwrap();
        drop(db);
        let bytes = fs::read(&path).unwrap();
        assert_eq!(
            installed(&home).unwrap(),
            json!({"version":"0.9.59","executable":executable,"browsers":true})
        );
        assert_eq!(fs::read(&path).unwrap(), bytes);
        fs::remove_file(executable).unwrap();
        assert_eq!(installed(&home).unwrap(), Value::Null);
        fs::remove_dir_all(&home).unwrap();
    }
}
