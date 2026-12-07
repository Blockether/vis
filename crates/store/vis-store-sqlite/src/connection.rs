use crate::{Error, Result, StoreVersion, now_ms, one, payload, rows};
use rusqlite::functions::FunctionFlags;
use rusqlite::{Connection, TransactionBehavior, config::DbConfig};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, PoisonError, Weak};
use std::time::Duration;

use crate::schema::{roots_upgrade, schema, turn_stats_upgrade};
use crate::sql::{EMPTY, GENERATION_READ, GENERATION_TABLE, GENERATION_WRITE};
/// The native store generation. Generation 30 keeps one session_root row per state, not a workspace.
pub const GENERATION: i64 = 30;
// The vendored `schema.sql` must be the generation that this store writes.
const _: () = assert!(crate::sql::GENERATION == GENERATION);
static NEXT_POOL: AtomicU64 = AtomicU64::new(1);
static POOLS: Mutex<BTreeMap<PathBuf, Weak<Pool>>> = Mutex::new(BTreeMap::new());

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SchemaError {
    #[serde(rename = "type")]
    pub kind: String,
    #[serde(rename = "vis/user-error")]
    pub user_error: bool,
    #[serde(rename = "stored-generation", skip_serializing_if = "Option::is_none")]
    pub stored_generation: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub generation: Option<i64>,
}

impl SchemaError {
    fn mismatch(stored: Option<i64>) -> Error {
        let kind = if stored.is_some_and(|value| value > GENERATION) {
            "persistance/newer-schema"
        } else {
            "persistance/older-schema"
        };
        Error::Schema(Self {
            kind: kind.into(),
            user_error: true,
            stored_generation: stored,
            generation: stored.map(|_| GENERATION),
        })
    }

    pub fn message(&self) -> &'static str {
        if self.stored_generation.is_none() {
            "The store.db path points to the old vis.db. Use a new store directory."
        } else if self.kind == "persistance/newer-schema" {
            "This Vis database is from a newer version. Use a newer Vis."
        } else {
            "This Vis database is too old or has no schema version. Use a new store directory."
        }
    }
}

#[derive(Debug, Eq, PartialEq)]
struct Identity {
    #[cfg(unix)]
    device: u64,
    #[cfg(unix)]
    inode: u64,
    #[cfg(not(unix))]
    path: PathBuf,
}

impl Identity {
    fn read(path: &Path) -> std::io::Result<Self> {
        #[cfg(unix)]
        {
            use std::os::unix::fs::MetadataExt;
            let stat = fs::metadata(path)?;
            Ok(Self {
                device: stat.dev(),
                inode: stat.ino(),
            })
        }
        #[cfg(not(unix))]
        {
            Ok(Self {
                path: path.canonicalize()?,
            })
        }
    }
}

#[derive(Debug)]
struct Pool {
    id: u64,
    identity: Option<Identity>,
    path: Option<PathBuf>,
    writer: Mutex<Connection>,
    readers: Vec<Mutex<Connection>>,
}

#[derive(Debug)]
pub struct SqliteStore(Option<Arc<Pool>>);

impl SqliteStore {
    /// A store specification is a directory, not the database filename. An upgrade
    /// moves log rows to the `logs` folder beside the store directory.
    pub fn open(dir: impl AsRef<Path>) -> Result<Self> {
        let logs = dir
            .as_ref()
            .parent()
            .map_or_else(|| PathBuf::from("logs"), |home| home.join("logs"));
        Self::open_with_logs(dir, &logs)
    }

    /// Open the store. An upgrade moves log rows to files under `logs`, never into the store.
    pub fn open_with_logs(dir: impl AsRef<Path>, logs: &Path) -> Result<Self> {
        fs::create_dir_all(dir.as_ref())?;
        let dir = dir.as_ref().canonicalize()?;
        let file = dir.join("store.db");
        if let (Ok(old), Ok(current)) = (Identity::read(&dir.join("vis.db")), Identity::read(&file))
            && old == current
        {
            return Err(SchemaError::mismatch(None));
        }
        let mut pools = POOLS.lock().unwrap_or_else(PoisonError::into_inner);
        pools.retain(|_, pool| pool.strong_count() > 0);
        if let Some(pool) = pools.get(&file).and_then(Weak::upgrade)
            && pool.identity == Identity::read(&file).ok()
        {
            return Ok(Self(Some(pool)));
        }
        let mut writer = configure(Connection::open(&file)?)?;
        if install(&mut writer, Some(logs))? {
            reclaim(&writer)?;
        }
        writer.pragma_update(None, "journal_mode", "WAL")?;
        let mut readers = Vec::new();
        for _ in 0..2 {
            let reader = configure(Connection::open(&file)?)?;
            reader.pragma_update(None, "query_only", true)?;
            readers.push(Mutex::new(reader));
        }
        let pool = Arc::new(Pool {
            id: pool_id(),
            identity: Some(Identity::read(&file)?),
            path: Some(file.clone()),
            writer: Mutex::new(writer),
            readers,
        });
        pools.insert(file, Arc::downgrade(&pool));
        Ok(Self(Some(pool)))
    }

    /// Each memory handle has its own database. Reads and writes share the gate.
    pub fn memory() -> Result<Self> {
        let mut writer = configure(Connection::open_in_memory()?)?;
        install(&mut writer, None)?;
        Ok(Self(Some(Arc::new(Pool {
            id: pool_id(),
            identity: None,
            path: None,
            writer: Mutex::new(writer),
            readers: Vec::new(),
        }))))
    }

    /// The database file, or none for a store in memory.
    pub fn path(&self) -> Option<&Path> {
        self.0.as_ref()?.path.as_deref()
    }

    pub fn store_version(&self) -> Result<Option<StoreVersion>> {
        let pool = self.pool()?;
        let Some(reader) = pool.readers.first() else {
            return Ok(None);
        };
        Ok(Some(StoreVersion {
            generation: pool.id,
            data_version: reader
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .pragma_query_value(None, "data_version", |r| r.get(0))?,
        }))
    }

    fn pool(&self) -> Result<&Pool> {
        let pool = self.0.as_deref().ok_or(Error::Closed)?;
        if let Some(path) = &pool.path
            && pool.identity != Identity::read(path).ok()
        {
            return Err(Error::Closed);
        }
        Ok(pool)
    }

    /// Run `f` in one read transaction.
    pub(crate) fn read<T>(&self, f: impl FnOnce(&Connection) -> Result<T>) -> vis_store::Result<T> {
        Ok(self.read_local(f)?)
    }

    fn read_local<T>(&self, f: impl FnOnce(&Connection) -> Result<T>) -> Result<T> {
        let mut f = Some(f);
        let mut value = None;
        self.read_transaction(&mut |conn| {
            if let Some(f) = f.take() {
                value = Some(f(conn)?);
            }
            Ok(())
        })?;
        value.ok_or(Error::Invalid("The store read returned no value."))
    }

    #[inline(never)]
    fn read_transaction(&self, f: &mut dyn FnMut(&Connection) -> Result<()>) -> Result<()> {
        let pool = self.pool()?;
        // A file pool has two readers. A memory pool has none and reads through the writer.
        let conn = match pool.readers.as_slice() {
            [first, second] => first
                .try_lock()
                .or_else(|_| second.lock())
                .unwrap_or_else(PoisonError::into_inner),
            _ => pool.writer.lock().unwrap_or_else(PoisonError::into_inner),
        };
        let tx = conn.unchecked_transaction()?;
        f(&tx)?;
        tx.commit()?;
        Ok(())
    }

    pub(crate) fn writer_snapshot<T>(
        &self,
        f: impl FnOnce(&Connection) -> Result<T>,
    ) -> vis_store::Result<T> {
        Ok(self.writer_snapshot_local(f)?)
    }

    fn writer_snapshot_local<T>(&self, f: impl FnOnce(&Connection) -> Result<T>) -> Result<T> {
        let pool = self.pool()?;
        let conn = pool
            .writer
            .lock()
            .map_err(|_| Error::Invalid("Cannot lock the store writer."))?;
        let tx = conn.unchecked_transaction()?;
        let value = f(&tx)?;
        tx.commit()?;
        Ok(value)
    }

    /// Run `f` in one write transaction. A busy database runs it again.
    pub(crate) fn write<T>(&self, f: impl FnMut(&Connection) -> Result<T>) -> vis_store::Result<T> {
        Ok(self.write_local(f)?)
    }

    fn write_local<T>(&self, mut f: impl FnMut(&Connection) -> Result<T>) -> Result<T> {
        let mut value = None;
        self.write_transaction(&mut |conn| {
            value = Some(f(conn)?);
            Ok(())
        })?;
        value.ok_or(Error::Invalid("The store write returned no value."))
    }

    #[inline(never)]
    fn write_transaction(&self, f: &mut dyn FnMut(&Connection) -> Result<()>) -> Result<()> {
        let pool = self.pool()?;
        let mut gaps = [5, 10, 20, 40, 80, 160].into_iter();
        loop {
            let result = {
                let mut conn = pool.writer.lock().unwrap_or_else(PoisonError::into_inner);
                transaction(&mut conn, &mut *f)
            };
            match result {
                Err(Error::Sqlite(rusqlite::Error::SqliteFailure(ref error, _)))
                    if matches!(
                        error.code,
                        rusqlite::ErrorCode::DatabaseBusy | rusqlite::ErrorCode::DatabaseLocked
                    ) =>
                {
                    let Some(gap) = gaps.next() else {
                        return result;
                    };
                    std::thread::sleep(Duration::from_millis(gap));
                }
                _ => return result,
            }
        }
    }
}

impl vis_store::Store for SqliteStore {
    /// Release this handle. Other handles to the same file remain open.
    fn close(&mut self) {
        self.0 = None;
    }
}

fn transaction(conn: &mut Connection, f: impl FnOnce(&Connection) -> Result<()>) -> Result<()> {
    let tx = conn.transaction_with_behavior(TransactionBehavior::Immediate)?;
    f(&tx)?;
    tx.commit()?;
    Ok(())
}

fn pool_id() -> u64 {
    NEXT_POOL.fetch_add(1, Ordering::Relaxed)
}

fn configure(connection: Connection) -> Result<Connection> {
    connection.create_scalar_function(
        "vis_text",
        1,
        FunctionFlags::SQLITE_DETERMINISTIC,
        |ctx| {
            let value: Option<Vec<u8>> = ctx.get(0)?;
            value
                .map(|bytes| {
                    payload::text(&bytes)
                        .map_err(|e| rusqlite::Error::UserFunctionError(Box::new(e)))
                })
                .transpose()
                .map(Option::flatten)
        },
    )?;
    // Keep the fixed turn reads and writes in the same bounded cache.
    connection.set_prepared_statement_cache_capacity(64);
    // A max() or newest-row lookup on a bound key otherwise compiles again
    // after each new binding. The plan does not depend on the bound values.
    connection.set_db_config(DbConfig::SQLITE_DBCONFIG_ENABLE_QPSG, true)?;
    connection.busy_timeout(Duration::from_secs(30))?;
    connection.execute_batch(
        "PRAGMA foreign_keys=ON; PRAGMA synchronous=NORMAL; PRAGMA journal_size_limit=16777216;",
    )?;
    Ok(connection)
}

fn empty(conn: &Connection) -> Result<bool> {
    Ok(conn.query_row(EMPTY, [], |row| row.get(0))?)
}

/// Install or upgrade the schema. True when an upgrade removed rows, so the file has free pages.
fn install(conn: &mut Connection, logs: Option<&Path>) -> Result<bool> {
    if empty(conn)? {
        conn.pragma_update(None, "auto_vacuum", "INCREMENTAL")?;
    }
    let mut moved = false;
    transaction(conn, |tx| {
        if empty(tx)? {
            tx.execute_batch(&schema()?)?;
            tx.execute(GENERATION_WRITE, (GENERATION, now_ms()))?;
        } else {
            let table = rows(tx, GENERATION_TABLE, [], |r| r.get::<_, i64>(0))?;
            let stored = if table.is_empty() {
                0
            } else {
                one(tx, GENERATION_READ, [], |r| r.get::<_, Option<i64>>(0))?
                    .flatten()
                    .unwrap_or(0)
            };
            if !(crate::sql::UPGRADES_FROM..=GENERATION).contains(&stored) {
                return Err(SchemaError::mismatch(Some(stored)));
            }
            // Upgrade an older store in place, one generation after the other.
            if stored == crate::sql::UPGRADES_FROM {
                tx.execute_batch(&turn_stats_upgrade()?)?;
            }
            if stored <= crate::sql::ROUTING_LOG_FROM {
                move_routing_log(tx, logs)?;
                moved = true;
            }
            if stored <= crate::sql::ROOTS_FROM {
                tx.execute_batch(&roots_upgrade()?)?;
            }
            // Release 1.0.0 saved child turns as leader turns of a finished task.
            crate::agents::repair_child_turn_ids(tx)?;
        }
        Ok(())
    })?;
    Ok(moved)
}

/// Generation 28 to 29: write the routing trace rows to log files, then drop their table.
/// A failed file write stops the upgrade before the rows go.
fn move_routing_log(tx: &Connection, logs: Option<&Path>) -> Result<()> {
    let lines = rows(tx, crate::sql::ROUTING_LOG_ROWS, [], |r| {
        let event: String = r.get("event_json")?;
        Ok(vis_store::logs::RoutingLine {
            at_ms: r.get("created_at")?,
            session_id: r.get("session_id")?,
            turn_id: r.get("turn_id")?,
            iteration_id: r.get("iteration_id")?,
            position: r.get("position")?,
            event: serde_json::from_str(&event).unwrap_or(serde_json::Value::String(event)),
        })
    })?;
    if !lines.is_empty() {
        let root = logs.ok_or(Error::Invalid("The store upgrade needs a log folder."))?;
        vis_store::logs::append_routing(root, &lines)?;
    }
    tx.execute_batch(crate::sql::ROUTING_LOG_DROP)?;
    tx.execute(
        "UPDATE vis_schema SET generation=?1,updated_at=?2 WHERE id=1",
        (crate::sql::ROUTING_LOG_FROM + 1, now_ms()),
    )?;
    Ok(())
}

/// Give the pages of removed rows back to the file system, and keep later deletions cheap.
fn reclaim(conn: &Connection) -> Result<()> {
    let mode: i64 = conn.pragma_query_value(None, "auto_vacuum", |r| r.get(0))?;
    if mode == 2 {
        // Each step frees one page: step to the end.
        let mut stmt = conn.prepare("PRAGMA incremental_vacuum")?;
        let mut pages = stmt.query([])?;
        while pages.next()?.is_some() {}
    } else {
        conn.execute_batch("PRAGMA auto_vacuum=INCREMENTAL; VACUUM;")?;
    }
    Ok(())
}

#[cfg(test)]
#[path = "connection_tests.rs"]
mod tests;
