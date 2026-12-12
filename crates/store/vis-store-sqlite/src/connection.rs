use crate::{Error, Result, StoreVersion, now_ms, one, rows};
use rusqlite::{Connection, TransactionBehavior, config::DbConfig};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, PoisonError, Weak};
use std::time::Duration;

use crate::schema::schema;
use crate::sql::{EMPTY, GENERATION_READ, GENERATION_TABLE, GENERATION_WRITE};
/// The native store generation. Generation 41 drops the routing lock table;
/// generation 40 adds a key and an expiry to each sealed secret; generation 39
/// drops the subagent model columns; generation 38 adds the sealed `secret`
/// table; generation 37 lets sessions select a runtime by name.
pub const GENERATION: i64 = 41;
// The vendored `schema.sql` must be the generation that this store writes.
const _: () = assert!(crate::sql::GENERATION == GENERATION);
const WRITE_BUSY_TIMEOUT: Duration = Duration::from_secs(30);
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
    /// Opens the values of the `secret` table of this store directory.
    cipher: crate::cipher::Cipher,
    writer: Mutex<Connection>,
    compaction: Mutex<crate::attachments::Compaction>,
    readers: Vec<Mutex<Connection>>,
}

#[derive(Debug)]
pub struct SqliteStore(Option<Arc<Pool>>);

impl SqliteStore {
    /// A store specification is a directory, not the database filename.
    pub fn open(dir: impl AsRef<Path>) -> Result<Self> {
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
        install(&mut writer)?;
        writer.pragma_update(None, "journal_mode", "WAL")?;
        let mut readers = Vec::new();
        for _ in 0..2 {
            let reader = configure(Connection::open(&file)?)?;
            reader.pragma_update(None, "query_only", true)?;
            readers.push(Mutex::new(reader));
        }
        let cipher = crate::cipher::Cipher::in_dir(&dir, now_ms())?;
        let pool = Arc::new(Pool {
            id: pool_id(),
            identity: Some(Identity::read(&file)?),
            path: Some(file.clone()),
            cipher,
            writer: Mutex::new(writer),
            compaction: Mutex::default(),
            readers,
        });
        pools.insert(file, Arc::downgrade(&pool));
        Ok(Self(Some(pool)))
    }

    /// Each memory handle has its own database. Reads and writes share the gate.
    pub fn memory() -> Result<Self> {
        let mut writer = configure(Connection::open_in_memory()?)?;
        install(&mut writer)?;
        Ok(Self(Some(Arc::new(Pool {
            id: pool_id(),
            identity: None,
            path: None,
            cipher: crate::cipher::Cipher::ephemeral(now_ms())?,
            writer: Mutex::new(writer),
            compaction: Mutex::default(),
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

    /// The cipher that seals the stored secret values of this store.
    pub(crate) fn cipher(&self) -> Result<&crate::cipher::Cipher> {
        Ok(&self.pool()?.cipher)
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

    /// Idle work yields to a busy writer instead of waiting or retrying.
    pub(crate) fn try_write_maintenance<T>(
        &self,
        f: impl FnOnce(&Connection) -> Result<T>,
    ) -> vis_store::Result<Option<T>> {
        with_idle_writer(self.pool()?, |conn| transaction(conn, f)).map_err(Into::into)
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
                Err(ref error) if is_busy(error) => {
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
    fn maintain_storage(&self, checkpoint: bool) -> vis_store::Result<bool> {
        let pool = self.pool()?;
        if pool.path.is_none() {
            return Ok(false);
        }
        Ok(with_idle_writer(pool, |conn| {
            let Ok(mut compaction) = pool.compaction.try_lock() else {
                return Ok(false);
            };
            crate::maintenance::step(conn, &mut compaction, checkpoint)
        })?
        .unwrap_or(true))
    }

    fn maintain_request_data(&self) -> vis_store::Result<bool> {
        self.try_write_maintenance(crate::request_data::maintain)
            .map(|more| more.unwrap_or(true))
    }

    /// Release this handle. Other handles to the same file remain open.
    fn close(&mut self) {
        self.0 = None;
    }

    fn maintain_json_payloads(&self) -> vis_store::Result<bool> {
        self.compact_json_payloads()
    }
}

fn with_idle_writer<T>(
    pool: &Pool,
    f: impl FnOnce(&mut Connection) -> Result<T>,
) -> Result<Option<T>> {
    let Ok(mut conn) = pool.writer.try_lock() else {
        return Ok(None);
    };
    conn.busy_timeout(Duration::ZERO)?;
    let result = f(&mut conn);
    conn.busy_timeout(WRITE_BUSY_TIMEOUT)?;
    match result {
        Err(ref error) if is_busy(error) => Ok(None),
        other => Ok(Some(other?)),
    }
}

fn is_busy(error: &Error) -> bool {
    matches!(error, Error::Sqlite(rusqlite::Error::SqliteFailure(e, _))
        if matches!(e.code, rusqlite::ErrorCode::DatabaseBusy | rusqlite::ErrorCode::DatabaseLocked))
}

fn transaction<T>(conn: &mut Connection, f: impl FnOnce(&Connection) -> Result<T>) -> Result<T> {
    let tx = conn.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let value = f(&tx)?;
    tx.commit()?;
    Ok(value)
}

fn pool_id() -> u64 {
    NEXT_POOL.fetch_add(1, Ordering::Relaxed)
}

fn configure(connection: Connection) -> Result<Connection> {
    // Keep the fixed turn reads and writes in the same bounded cache.
    connection.set_prepared_statement_cache_capacity(64);
    // A max() or newest-row lookup on a bound key otherwise compiles again
    // after each new binding. The plan does not depend on the bound values.
    connection.set_db_config(DbConfig::SQLITE_DBCONFIG_ENABLE_QPSG, true)?;
    connection.busy_timeout(WRITE_BUSY_TIMEOUT)?;
    connection.execute_batch(
        "PRAGMA foreign_keys=ON; PRAGMA synchronous=NORMAL; PRAGMA journal_size_limit=16777216;",
    )?;
    Ok(connection)
}

fn empty(conn: &Connection) -> Result<bool> {
    Ok(conn.query_row(EMPTY, [], |row| row.get(0))?)
}

/// Install in an empty file or upgrade a supported earlier generation.
fn install(conn: &mut Connection) -> Result<()> {
    if empty(conn)? {
        conn.pragma_update(None, "auto_vacuum", "INCREMENTAL")?;
    }
    transaction(conn, |tx| {
        if empty(tx)? {
            tx.execute_batch(&schema()?)?;
            tx.execute(GENERATION_WRITE, (GENERATION, now_ms()))?;
            return Ok(());
        }
        let table = rows(tx, GENERATION_TABLE, [], |r| r.get::<_, i64>(0))?;
        let stored = if table.is_empty() {
            0
        } else {
            one(tx, GENERATION_READ, [], |r| r.get::<_, Option<i64>>(0))?
                .flatten()
                .unwrap_or(0)
        };
        upgrade(tx, stored)?;
        crate::request_data::install(tx)
    })
}

fn upgrade(db: &Connection, stored: i64) -> Result<()> {
    match stored {
        GENERATION => return Ok(()),
        crate::sql::DISPLAY_REQUEST_FROM => {
            db.execute_batch(crate::sql::DISPLAY_REQUEST_UPGRADE)?
        }
        32..=40 => (),
        _ => return Err(SchemaError::mismatch(Some(stored))),
    }
    let schema = schema()?;
    if stored < 36 {
        let marker = match stored {
            ..=32 => "-- Runtime checkpoint ledger (generation 33).",
            33 => "-- Runtime checkpoint pruning (generation 34).",
            _ => "-- JSON payload compaction (generation 36).",
        };
        let (_, upgrade) = schema
            .split_once(marker)
            .ok_or(Error::Invalid("Missing schema upgrade."))?;
        db.execute_batch(upgrade)?;
    }
    remove_runtime_pins(db, &schema)?;
    remove_agent_models(db)?;
    // Model pins no longer lock routing.
    db.execute_batch("DROP TABLE IF EXISTS session_routing_policy;")?;
    // The secret block drops and recreates its table, so it runs only before generation 40.
    if stored < 40 {
        let (_, secrets) = schema
            .split_once("-- Sealed secrets (generation 40).")
            .ok_or(Error::Invalid("Missing schema upgrade."))?;
        db.execute_batch(secrets)?;
    }
    // Leave retired iteration columns in the old layout. SQLite would rewrite every row.
    db.execute(
        "UPDATE vis_schema SET generation=?1,updated_at=?2 WHERE id=1",
        (GENERATION, now_ms()),
    )?;
    Ok(())
}

/// The gateway picks subagent models from settings, so the agent row keeps none.
fn remove_agent_models(db: &Connection) -> Result<()> {
    for column in ["allowed_models", "fallback_model"] {
        if db.query_row(
            "SELECT EXISTS(SELECT 1 FROM pragma_table_info('session_agent') WHERE name=?1)",
            [column],
            |r| r.get::<_, bool>(0),
        )? {
            db.execute_batch(&format!("ALTER TABLE session_agent DROP COLUMN {column};"))?;
        }
    }
    Ok(())
}

fn remove_runtime_pins(db: &Connection, schema: &str) -> Result<()> {
    if db.query_row("SELECT EXISTS(SELECT 1 FROM pragma_table_info('session_soul') WHERE name='runtime_artifact_digest')", [], |r| r.get::<_, bool>(0))? {
        db.execute_batch("ALTER TABLE session_soul DROP COLUMN runtime_artifact_digest;")?;
    }
    if db.query_row(
        "SELECT EXISTS(SELECT 1 FROM pragma_table_info('runtime_checkpoint') WHERE name='pin')",
        [],
        |r| r.get::<_, bool>(0),
    )? {
        // The old table has a CHECK spanning both pin columns. Rebuild it in this transaction.
        let ledger = schema
            .find("CREATE TABLE runtime_checkpoint (")
            .and_then(|start| schema.get(start..))
            .ok_or(Error::Invalid("Missing checkpoint table."))?;
        let (ledger, _) = ledger
            .split_once("-- Runtime checkpoint pruning")
            .ok_or(Error::Invalid("Missing checkpoint index."))?;
        db.execute_batch(
            "DROP INDEX idx_runtime_checkpoint_session;
            ALTER TABLE runtime_checkpoint RENAME TO old_checkpoint;",
        )?;
        db.execute_batch(ledger)?;
        db.execute_batch(
            "INSERT INTO runtime_checkpoint
            SELECT sequence,owner_id,session_id,turn_id,generation,runtime_id,codec_id,
                   codec_version,bytes,sha256,artifact,provenance FROM old_checkpoint;
            DROP TABLE old_checkpoint;",
        )?;
    }
    Ok(())
}

#[cfg(test)]
#[path = "connection_tests.rs"]
mod tests;
