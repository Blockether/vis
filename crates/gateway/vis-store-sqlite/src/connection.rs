use crate::columns::Cells;
use crate::{Error, Result, StoreVersion, now_ms, one, rows, turns::Shown};
use rusqlite::{Connection, TransactionBehavior, config::DbConfig};
use serde::{Deserialize, Serialize};
use std::borrow::Cow;
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, PoisonError, Weak};
use std::time::Duration;
use vis_contract::foreign;
use vis_store::TurnStateId;

use crate::schema::schema;
use crate::sql::{EMPTY, GENERATION_READ, GENERATION_TABLE, GENERATION_WRITE};
/// Generation 56 gives each agent a title.
/// Generation 55 keeps the past goals of a session. A cancelled goal is a cleared one.
/// Generation 54 calls a group a Space in table and column names.
/// Generation 53 stores the length of a recording in milliseconds.
/// Generation 52 gives a Space an owner and lets a session be in many Spaces.
/// Generation 51 drops the step limit and the file grant of agents.
/// Generation 50 stores the steps of a turn.
/// Generation 49 groups live ownership and transcription with their attachment.
/// Generation 48 moves audio and transcription status into attachment metadata.
/// Generation 47 renames `session_team.busy_since` to `busy_started_at`.
/// Generation 46 binds Council pings to the recipient and records delivery.
/// Generation 45 adds the pinned account; 44 the time of the model choice and
/// the account of each turn route.
/// Generation 43 replaces fold snapshots with events.
/// Generation 42 replaces turn snapshots with sparse facts.
/// Generation 41 drops the routing lock table;
/// generation 40 adds a key and an expiry to each sealed secret; generation 39
/// drops the subagent model columns; generation 38 adds the sealed `secret`
/// table; generation 37 lets sessions select a runtime by name.
pub const GENERATION: i64 = 57;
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

/// Access only while holding the writer lock. Any unaccounted change, including
/// maintenance, invalidates all outstanding tokens.
#[derive(Debug, Default)]
struct Revisions {
    accounted: u64,
    next: u64,
    clock: u64,
    sessions: BTreeMap<Arc<str>, (u64, u64)>,
    recency: BTreeMap<u64, Arc<str>>,
}

impl Revisions {
    fn token(&mut self, sid: &str, changes: u64) -> Result<u64> {
        if self.accounted != changes {
            self.sessions.clear();
            self.recency.clear();
            self.accounted = changes;
        }
        // A hit advances recency without changing the session's revision.
        self.clock = self
            .clock
            .checked_add(1)
            .ok_or(Error::Invalid("LRU clock exhausted."))?;
        if let Some((token, last)) = self.sessions.get_mut(sid) {
            if let Some(key) = self.recency.remove(last) {
                self.recency.insert(self.clock, key);
            }
            *last = self.clock;
            return Ok(*token);
        }
        self.next = self
            .next
            .checked_add(1)
            .ok_or(Error::Invalid("Session revision counter exhausted."))?;
        if self.sessions.len() >= vis_store::CONTEXT_CACHE_SESSIONS
            && let Some((_, oldest)) = self.recency.pop_first()
        {
            self.sessions.remove(&oldest);
        }
        let key = Arc::<str>::from(sid);
        self.recency.insert(self.clock, key.clone());
        self.sessions.insert(key, (self.next, self.clock));
        Ok(self.next)
    }

    fn account(&mut self, sid: Option<&str>, before: u64, after: u64) {
        // A scoped write must never hide an earlier unclassified write.
        if self.accounted == before {
            if let Some(sid) = sid
                && let Some((_, last)) = self.sessions.remove(sid)
            {
                self.recency.remove(&last);
            }
            self.accounted = after;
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
    revisions: Mutex<Revisions>,
    #[cfg(feature = "authority")]
    spaces: Mutex<BTreeMap<String, Weak<Mutex<u64>>>>,
    compaction: Mutex<crate::attachments::Compaction>,
    readers: Vec<Mutex<Connection>>,
}

#[derive(Debug)]
pub struct SqliteStore {
    pool: Option<Arc<Pool>>,
    /// The connection of a reader. It makes each read of this handle.
    own: Option<Mutex<Connection>>,
}

impl From<Arc<Pool>> for SqliteStore {
    fn from(pool: Arc<Pool>) -> Self {
        Self {
            pool: Some(pool),
            own: None,
        }
    }
}

impl vis_store::Reader for SqliteStore {
    fn snapshot(&self, f: &mut dyn FnMut(&dyn vis_store::Store)) -> vis_store::Result<()> {
        let own = self.own.as_ref().ok_or(Error::Closed)?;
        let run = |sql: &str| -> Result<()> {
            let conn = own.lock().unwrap_or_else(PoisonError::into_inner);
            Ok(conn.execute_batch(sql)?)
        };
        // Do not hold the lock: each read in `f` takes it.
        run("BEGIN")?;
        f(self);
        Ok(run("COMMIT")?)
    }
}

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
            return Ok(pool.into());
        }
        let mut writer = configure(Connection::open(&file)?)?;
        install(&mut writer)?;
        writer.pragma_update(None, "journal_mode", "WAL")?;
        // A savepoint over 64 KiB of pages otherwise opens a temporary file inside the write.
        // An upgrade can need more than that, so it runs before this.
        writer.pragma_update(None, "temp_store", "MEMORY")?;
        let mut readers = Vec::new();
        for _ in 0..2 {
            readers.push(Mutex::new(read_connection(&file)?));
        }
        let cipher = crate::cipher::Cipher::in_dir(&dir, now_ms())?;
        let pool = Arc::new(Pool {
            id: pool_id(),
            identity: Some(Identity::read(&file)?),
            path: Some(file.clone()),
            cipher,
            writer: Mutex::new(writer),
            revisions: Mutex::default(),
            compaction: Mutex::default(),
            #[cfg(feature = "authority")]
            spaces: Mutex::default(),
            readers,
        });
        pools.insert(file, Arc::downgrade(&pool));
        Ok(pool.into())
    }

    /// Each memory handle has its own database. Reads and writes share the gate.
    pub fn memory() -> Result<Self> {
        let mut writer = configure(Connection::open_in_memory()?)?;
        install(&mut writer)?;
        Ok(Arc::new(Pool {
            id: pool_id(),
            identity: None,
            path: None,
            cipher: crate::cipher::Cipher::ephemeral(now_ms())?,
            writer: Mutex::new(writer),
            revisions: Mutex::default(),
            compaction: Mutex::default(),
            #[cfg(feature = "authority")]
            spaces: Mutex::default(),
            readers: Vec::new(),
        })
        .into())
    }

    /// Another handle of the same database. A test starts a second gateway on a store in memory.
    pub fn share(&self) -> Self {
        Self {
            pool: self.pool.clone(),
            own: None,
        }
    }

    /// The database file, or none for a store in memory.
    pub fn path(&self) -> Option<&Path> {
        self.pool.as_ref()?.path.as_deref()
    }

    /// Compare live backing files, including hard links. Memory stores share
    /// a database only when they use the same pool.
    #[cfg(all(unix, feature = "authority"))]
    pub fn same_database(&self, other: &Self) -> Result<bool> {
        let a = self.pool()?;
        let b = other.pool()?;
        Ok(std::ptr::eq(a, b) || (a.identity.is_some() && a.identity == b.identity))
    }

    /// Reserve each session writer without waiting. These read-only checks
    /// roll back on drop. Never retry a callback that may have delivered bytes.
    #[cfg(feature = "authority")]
    pub(crate) fn hold_sessions<T>(
        stores: &[&Self],
        check: impl Fn(usize, &Connection) -> Result<()>,
        operation: impl FnOnce() -> vis_store::Result<T>,
    ) -> vis_store::Result<T> {
        let mut guards = Vec::with_capacity(stores.len());
        for store in stores {
            let pool = store.pool()?;
            guards.push(
                pool.writer
                    .try_lock()
                    .map_err(|_| Error::Invalid("session writer unavailable"))?,
            );
        }
        let mut locks = Vec::with_capacity(guards.len());
        for conn in &mut guards {
            conn.busy_timeout(Duration::ZERO).map_err(Error::from)?;
            let held = rusqlite::Transaction::new_unchecked(conn, TransactionBehavior::Immediate);
            conn.busy_timeout(WRITE_BUSY_TIMEOUT).map_err(Error::from)?;
            let tx = held.map_err(Error::from)?;
            locks.push(tx);
        }
        // Validate only once every database is reserved.
        for (index, tx) in locks.iter().enumerate() {
            check(index, tx)?;
        }
        operation()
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

    // Independent handles of the same store must drain the same Space.
    // Never hold the map while waiting for an active handoff or a DB writer.
    #[cfg(feature = "authority")]
    pub(crate) fn space_gate(&self, id: &str) -> Result<Arc<Mutex<u64>>> {
        let mut spaces = self.pool()?.spaces.lock().map_err(|_| Error::Closed)?;
        if let Some(gate) = spaces.get(id).and_then(Weak::upgrade) {
            return Ok(gate);
        }
        spaces.retain(|_, g| g.strong_count() > 0);
        let gate = Arc::new(Mutex::new(0));
        spaces.insert(id.to_owned(), Arc::downgrade(&gate));
        Ok(gate)
    }
    fn pool(&self) -> Result<&Pool> {
        let pool = self.pool.as_deref().ok_or(Error::Closed)?;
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
        if let Some(own) = &self.own {
            let conn = own.lock().unwrap_or_else(PoisonError::into_inner);
            if !conn.is_autocommit() {
                return f(&conn);
            }
            let tx = conn.unchecked_transaction()?;
            f(&tx)?;
            tx.commit()?;
            return Ok(());
        }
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

    /// Read on the writer, whose TEMP tables and triggers keep a cache of the read.
    /// `f` changes no other table, so each session token stays valid.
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
        let before = conn.total_changes();
        let tx = conn.unchecked_transaction()?;
        let value = f(&tx)?;
        tx.commit()?;
        pool.account(None, before, conn.total_changes());
        Ok(value)
    }

    pub(crate) fn session_revision(&self, sid: &str) -> Result<(u64, u64)> {
        let pool = self.pool()?;
        let conn = pool
            .writer
            .lock()
            .map_err(|_| Error::Invalid("Cannot lock the store writer."))?;
        let version = conn
            .prepare_cached("PRAGMA data_version")?
            .query_row([], |r| r.get(0))?;
        let mut revisions = pool
            .revisions
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        Ok((revisions.token(sid, conn.total_changes())?, version))
    }

    /// Run `f` in one write transaction. A busy database runs it again.
    pub(crate) fn write<T>(
        &self,
        mut f: impl FnMut(&Connection) -> Result<T>,
    ) -> vis_store::Result<T> {
        self.write_scoped(|conn| Ok((f(conn)?, None)))
    }

    #[cfg(any(test, feature = "authority"))]
    /// Like `write`, but the disk holds the change before this returns. A record
    /// outside the database can then name it.
    pub(crate) fn write_durable<T>(
        &self,
        f: impl FnOnce(&Connection) -> Result<T>,
    ) -> vis_store::Result<T> {
        Ok(self.write_durable_local(f)?)
    }

    #[cfg(any(test, feature = "authority"))]
    fn write_durable_local<T>(&self, f: impl FnOnce(&Connection) -> Result<T>) -> Result<T> {
        if self.own.is_some() {
            return Err(Error::Invalid("A store reader cannot write."));
        }
        let pool = self.pool()?;
        let mut conn = pool
            .writer
            .lock()
            .map_err(|_| Error::Invalid("Cannot lock the store writer."))?;
        let before = conn.total_changes();
        // On macOS only `fullfsync` empties the cache of the disk too.
        conn.pragma_update(None, "fullfsync", true)?;
        conn.pragma_update(None, "synchronous", "FULL")?;
        let value = transaction(&mut conn, f);
        conn.pragma_update(None, "synchronous", "NORMAL")?;
        conn.pragma_update(None, "fullfsync", false)?;
        pool.account(None, before, conn.total_changes());
        value
    }

    /// Only for metadata owned by this session alone.
    pub(crate) fn write_session_metadata<T>(
        &self,
        sid: &str,
        mut f: impl FnMut(&Connection) -> Result<T>,
    ) -> vis_store::Result<T> {
        self.write_scoped(|conn| Ok((f(conn)?, Some(Cow::Borrowed(sid)))))
    }

    /// Return the sole owner resolved in this attempt, or None for a global write.
    pub(crate) fn write_scoped<'a, T>(
        &self,
        mut f: impl FnMut(&Connection) -> Result<(T, Option<Cow<'a, str>>)>,
    ) -> vis_store::Result<T> {
        let mut value = None;
        self.write_transaction(&mut |conn| {
            let (output, owner) = f(conn)?;
            value = Some(output);
            Ok(owner)
        })?;
        value.ok_or_else(|| Error::Invalid("The store write returned no value.").into())
    }

    /// Idle work yields to a busy writer instead of waiting or retrying.
    pub(crate) fn try_write_maintenance<T>(
        &self,
        f: impl FnOnce(&Connection) -> Result<T>,
    ) -> vis_store::Result<Option<T>> {
        with_idle_writer(self.pool()?, |conn| transaction(conn, f)).map_err(Into::into)
    }

    #[inline(never)]
    fn write_transaction<'a>(
        &self,
        f: &mut dyn FnMut(&Connection) -> Result<Option<Cow<'a, str>>>,
    ) -> Result<()> {
        let pool = self.pool()?;
        if self.own.is_some() {
            return Err(Error::Invalid("A store reader cannot write."));
        }
        let mut gaps = [5, 10, 20, 40, 80, 160].into_iter();
        loop {
            let result = pool.write_attempt(f);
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

impl Pool {
    fn write_attempt<'a>(
        &self,
        f: &mut dyn FnMut(&Connection) -> Result<Option<Cow<'a, str>>>,
    ) -> Result<()> {
        // Keep the writer locked through accounting, including on a busy retry.
        let mut conn = self.writer.lock().unwrap_or_else(PoisonError::into_inner);
        let before = conn.total_changes();
        let tx = conn.transaction_with_behavior(TransactionBehavior::Immediate)?;
        let (owner, result) = match f(&tx) {
            Ok(owner) => {
                tx.commit()?;
                let Some(sid) = owner else {
                    return Ok(());
                };
                (Some(sid), Ok(()))
            }
            Err(error) if tx.is_autocommit() => return Err(error),
            Err(error) => {
                // SQLite counts rolled-back rows. Only discount a confirmed rollback.
                tx.rollback()?;
                (None, Err(error))
            }
        };
        self.account(owner.as_deref(), before, conn.total_changes());
        result
    }

    /// Count the changes of a call that holds the writer and changed only the session `sid`.
    fn account(&self, sid: Option<&str>, before: u64, after: u64) {
        if after != before {
            self.revisions
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .account(sid, before, after);
        }
    }
}

impl vis_store::Store for SqliteStore {
    fn reader(&self) -> vis_store::Result<Option<Box<dyn vis_store::Reader>>> {
        let pool = self.pool.as_ref().ok_or(Error::Closed)?;
        let Some(path) = &pool.path else {
            return Ok(None);
        };
        Ok(Some(Box::new(Self {
            own: Some(Mutex::new(read_connection(path)?)),
            pool: Some(pool.clone()),
        })))
    }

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
        self.pool = None;
        self.own = None;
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
    connection.set_prepared_statement_cache_capacity(128);
    // A max() or newest-row lookup on a bound key otherwise compiles again
    // after each new binding. The plan does not depend on the bound values.
    connection.set_db_config(DbConfig::SQLITE_DBCONFIG_ENABLE_QPSG, true)?;
    connection.busy_timeout(WRITE_BUSY_TIMEOUT)?;
    connection.execute_batch(
        "PRAGMA foreign_keys=ON; PRAGMA synchronous=NORMAL; PRAGMA journal_size_limit=16777216;",
    )?;
    Ok(connection)
}

fn read_connection(file: &Path) -> Result<Connection> {
    let reader = configure(Connection::open(file)?)?;
    reader.pragma_update(None, "query_only", true)?;
    Ok(reader)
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
    })?;
    migrate_messages(conn)
}

/// Generation 57: each message of a turn is a row with its author. The turn table is built
/// again, because its CHECK names a removed column. SQLite changes these two settings only
/// outside a transaction, so this step has its own. A stop before it leaves generation 56.
fn migrate_messages(conn: &mut Connection) -> Result<()> {
    if !conn.column_exists(None, "session_turn_soul", "user_request")? {
        // The messages have their rows: only the number can be old.
        return conn
            .execute(
                "UPDATE vis_schema SET generation=?1 WHERE id=1 AND generation=?2",
                (GENERATION, crate::sql::MESSAGES_FROM),
            )
            .map(|_| ())
            .map_err(Error::from);
    }
    conn.execute_batch("PRAGMA foreign_keys=OFF; PRAGMA legacy_alter_table=ON;")?;
    let moved = transaction(conn, move_messages);
    conn.execute_batch("PRAGMA legacy_alter_table=OFF; PRAGMA foreign_keys=ON;")?;
    moved
}

fn move_messages(db: &Connection) -> Result<()> {
    let schema = schema()?;
    let section = |name: &str| {
        schema
            .split_once(&format!("-- BEGIN {name}"))
            .and_then(|(_, tail)| tail.split_once(&format!("-- END {name}")))
            .map(|(ddl, _)| ddl)
            .ok_or(Error::Invalid("Missing session message schema."))
    };
    db.execute_batch(crate::sql::MESSAGES_OPEN)?;
    if db.table_exists(None, "transcript_fts_rebuild_progress")? {
        db.execute(
            "DELETE FROM transcript_fts_rebuild_progress WHERE name='transcript_request_fts'",
            [],
        )?;
    }
    let kept = rows(
        db,
        "SELECT type,name,sql FROM sqlite_schema
         WHERE tbl_name='session_turn_soul' AND type IN ('index','trigger') AND sql IS NOT NULL",
        [],
        |r| {
            Ok((
                r.get::<_, String>(0)?,
                r.get::<_, String>(1)?,
                r.get::<_, String>(2)?,
            ))
        },
    )?;
    db.execute_batch(section("SESSION MESSAGES")?)?;
    db.execute_batch(crate::sql::MESSAGES_MOVE)?;
    for (kind, name, _) in &kept {
        db.execute_batch(&format!("DROP {kind} \"{name}\""))?;
    }
    db.execute_batch("ALTER TABLE session_turn_soul RENAME TO old_turn_soul")?;
    db.execute_batch(section("TURN SOUL")?)?;
    db.execute_batch(crate::sql::MESSAGES_CLOSE)?;
    for (_, _, ddl) in &kept {
        db.execute_batch(ddl)?;
    }
    db.execute_batch(section("REQUEST SEARCH")?)?;
    db.execute_batch(
        "INSERT INTO transcript_request_fts(transcript_request_fts) VALUES('rebuild')",
    )?;
    let is_broken: bool = db.query_row(
        "SELECT EXISTS(SELECT 1 FROM pragma_foreign_key_check
         WHERE parent='session_turn_soul' OR \"table\"='session_message')",
        [],
        |r| r.get(0),
    )?;
    if is_broken {
        return Err(Error::Invalid("A message lost its turn in the upgrade."));
    }
    set_generation(db, GENERATION)
}

fn set_generation(db: &Connection, generation: i64) -> Result<()> {
    db.execute(
        "UPDATE vis_schema SET generation=?1,updated_at=?2 WHERE id=1",
        (generation, now_ms()),
    )?;
    Ok(())
}

fn upgrade(db: &Connection, stored: i64) -> Result<()> {
    match stored {
        GENERATION | crate::sql::MESSAGES_FROM => return Ok(()),
        crate::sql::DISPLAY_REQUEST_FROM => {
            db.execute_batch(crate::sql::DISPLAY_REQUEST_UPGRADE)?
        }
        32..=55 => (),
        _ => return Err(SchemaError::mismatch(Some(stored))),
    }
    name_spaces(db)?;
    if stored < 43 {
        let schema = schema()?;
        if stored < 42 {
            upgrade_to_turn_facts(db, stored, &schema)?;
        }
        migrate_folds(db, &schema)?;
        let indexes = schema
            .split_once("-- BEGIN TURN FACT INDEXES")
            .and_then(|(_, tail)| tail.split_once("-- END TURN FACT INDEXES"))
            .ok_or(Error::Invalid("Missing turn fact indexes."))?;
        db.execute_batch(indexes.0)?;
        inherit_fold_revisions(db)?;
    }
    if stored < 47 {
        add_route_columns(db)?;
        migrate_council_pings(db)?;
        rename_team_busy_start(db)?;
    }
    migrate_attachment_metadata(db)?;
    add_table(db, "session_turn_step", "TURN STEPS")?;
    add_table(db, "session_past_goal", "PAST GOALS")?;
    clear_cancelled_goals(db)?;
    rebuild_agents(db)?;
    migrate_spaces(db)?;
    // `migrate_messages` makes the last step.
    set_generation(db, crate::sql::MESSAGES_FROM)
}

/// Add an empty table only. Older turns keep their rows: a read makes their steps
/// from them, so a large store opens without a rewrite.
fn add_table(db: &Connection, table: &str, section: &str) -> Result<()> {
    if db.table_exists(None, table)? {
        return Ok(());
    }
    let schema = schema()?;
    let (ddl, _) = schema
        .split_once(&format!("-- BEGIN {section}"))
        .and_then(|(_, tail)| tail.split_once(&format!("-- END {section}")))
        .ok_or(Error::Invalid("Missing table schema."))?;
    db.execute_batch(ddl)?;
    Ok(())
}

/// Generation 55: only `/goal clear` ends a goal early. A quote inside a goal text has a
/// backslash before it, so these patterns match fields only.
fn clear_cancelled_goals(db: &Connection) -> Result<()> {
    db.execute(
        r#"UPDATE session_soul SET goal=replace(replace(json(goal),
             '"status":"cancelled"','"status":"cleared"'),
             '"reason":"cancel_command"','"reason":"clear_command"')
           WHERE goal LIKE '%"cancelled"%' OR goal LIKE '%"cancel_command"%'"#,
        [],
    )?;
    Ok(())
}

/// Generation 54: a group is a Space. Run it first: the later steps and the vendored
/// schema use the new names. A store before generation 52 keeps `session_group` until
/// `migrate_spaces` reads it.
fn name_spaces(db: &Connection) -> Result<()> {
    if db.column_exists(None, "council_entry", "group_id")? {
        db.execute_batch(crate::sql::COUNCIL_SPACE_NAMES)?;
    }
    if db.table_exists(None, "session_group_member")? {
        db.execute_batch(crate::sql::SPACE_NAMES)?;
    }
    Ok(())
}

/// Generation 52: move the one Space of a session to a membership row. Sessions keep the
/// values that they got from their Space, unless they have their own.
fn migrate_spaces(db: &Connection) -> Result<()> {
    if !db.column_exists(None, "session_soul", "group_id")? {
        return Ok(());
    }
    let schema = schema()?;
    let (ddl, _) = schema
        .split_once("-- BEGIN SPACES")
        .and_then(|(_, tail)| tail.split_once("-- END SPACES"))
        .ok_or(Error::Invalid("Missing Spaces schema."))?;
    db.execute_batch(crate::sql::SPACES_OPEN)?;
    db.execute_batch(ddl)?;
    db.execute_batch(crate::sql::SPACES_CLOSE)?;
    Ok(())
}

/// Rebuild the agent table, because SQLite cannot change a CHECK in place. Run it after
/// `migrate_council_pings`: it closes pings in the new form of that table.
fn rebuild_agents(db: &Connection) -> Result<()> {
    let has_limits = db.column_exists(None, "session_agent", "iteration_budget")?;
    let schema = schema()?;
    let (ddl, _) = schema
        .split_once("-- BEGIN SESSION AGENT")
        .and_then(|(_, tail)| tail.split_once("-- END SESSION AGENT"))
        .ok_or(Error::Invalid("Missing session agent schema."))?;
    db.execute_batch(crate::sql::AGENTS_OPEN)?;
    db.execute_batch(ddl)?;
    db.execute_batch(crate::sql::AGENTS_CLOSE)?;
    if has_limits {
        db.execute_batch(crate::sql::AGENT_LIMIT_REQUESTS)?;
    }
    Ok(())
}

fn migrate_attachment_metadata(db: &Connection) -> Result<()> {
    if !db.table_exists(None, "session_attachment_meta")? {
        let schema = schema()?;
        let (ddl, _) = schema
            .split_once("-- Begin attachment metadata.")
            .and_then(|(_, tail)| tail.split_once("-- End attachment metadata."))
            .ok_or(Error::Invalid("Missing attachment metadata schema."))?;
        db.execute_batch(ddl)?;
    }
    if db.table_exists(None, "session_attachment_visualization")? {
        db.execute_batch(
            "INSERT INTO session_attachment_meta(attachment_id,key,value)
                 SELECT attachment_id,'visualization',state FROM session_attachment_visualization
                 WHERE true ON CONFLICT(attachment_id,key) DO NOTHING;
                 DROP TABLE session_attachment_visualization;",
        )?;
    }
    if db.table_exists(None, "session_attachment_audio")? {
        db.execute_batch(
            "INSERT INTO session_attachment_meta(attachment_id,key,value)
                 SELECT attachment_id,'audio',json_object('duration_ms',CAST(round(duration*1000) AS INTEGER),'peaks',json(peaks))
                 FROM session_attachment_audio WHERE true ON CONFLICT(attachment_id,key) DO NOTHING;
                 DROP TABLE session_attachment_audio;",
        )?;
    }
    if db.table_exists(None, "session_attachment_transcription_status")? {
        db.execute_batch(
                "INSERT INTO session_attachment_meta(attachment_id,key,value)
                 SELECT attachment_id,'transcription_status',json_quote(status)
                 FROM session_attachment_transcription_status WHERE true ON CONFLICT(attachment_id,key) DO NOTHING;
                 DROP TABLE session_attachment_transcription_status;",
            )?;
    }
    let columns = rows(
        db,
        "SELECT name FROM pragma_table_info('session_attachment')",
        [],
        |r| r.get::<_, String>(0),
    )?;
    let mut moved = Vec::new();
    for (key, fields) in [
        (
            "live",
            &[
                ("view_id", "view_id"),
                ("invocation_id", "live_invocation_id"),
                ("activity_id", "live_activity_id"),
            ][..],
        ),
        (
            "transcription",
            &[
                ("text", "transcription"),
                ("segments", "transcription_segments"),
            ][..],
        ),
    ] {
        for &(field, column) in fields {
            if !columns.iter().any(|name| name == column) {
                continue;
            }
            let value = if field == "segments" {
                format!("json({column})")
            } else {
                column.to_owned()
            };
            db.execute(&format!("INSERT INTO session_attachment_meta(attachment_id,key,value)
                SELECT id,?1,json_object(?2,{value}) FROM session_attachment WHERE {column} IS NOT NULL
                ON CONFLICT(attachment_id,key) DO UPDATE SET value=json_patch(value,excluded.value)"),
                [key,field])?;
            moved.push(column);
        }
    }
    // The empty columns stay: to drop one, SQLite copies the bytes of each attachment.
    if !moved.is_empty() {
        db.execute_batch(&format!(
            "UPDATE session_attachment SET {}=NULL WHERE coalesce({}) IS NOT NULL",
            moved.join("=NULL,"),
            moved.join(",")
        ))?;
    }
    db.execute_batch(
        "INSERT INTO session_attachment_meta(attachment_id,key,value)
         SELECT attachment_id,'transcription',json_object('status',json(value))
         FROM session_attachment_meta WHERE key='transcription_status'
         ON CONFLICT(attachment_id,key) DO UPDATE SET value=json_patch(value,excluded.value)
         WHERE trim(coalesce(json_extract(value,'$.text'),''))='';
         DELETE FROM session_attachment_meta WHERE key='transcription_status';
         UPDATE session_attachment_meta SET value=json_set(json_remove(value,'$.duration'),
           '$.duration_ms',CAST(round(json_extract(value,'$.duration')*1000) AS INTEGER))
         WHERE key='audio' AND json_extract(value,'$.duration') IS NOT NULL;",
    )?;
    Ok(())
}

fn upgrade_to_turn_facts(db: &Connection, stored: i64, schema: &str) -> Result<()> {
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
    remove_runtime_pins(db, schema)?;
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
    migrate_turn_facts(db)?;
    migrate_measurements(db, schema)
}

fn migrate_folds(db: &Connection, schema: &str) -> Result<()> {
    let (ddl, _) = schema
        .split_once("-- BEGIN FOLD EVENTS")
        .and_then(|(_, tail)| tail.split_once("-- END FOLD EVENTS"))
        .ok_or(Error::Invalid("Missing fold events."))?;
    db.execute_batch(ddl)?;
    db.execute_batch(
        "CREATE INDEX IF NOT EXISTS idx_turn_fact_fold_intents
           ON session_turn_state(fact_branch, fact_position, version)
           WHERE fact_branch IS NOT NULL AND fold_intents IS NOT NULL;",
    )?;
    write_fold_events(db)?;
    db.execute_batch(
        "DROP TRIGGER IF EXISTS trg_turn_fact_ai;
         DROP TRIGGER IF EXISTS trg_turn_fact_au;
         DROP INDEX idx_turn_fact_fold_intents;
         ALTER TABLE session_turn_state DROP COLUMN fold_intents;",
    )?;
    Ok(())
}

// Legacy snapshots and revisions inherited independently. Replay indexes events by revision.
fn inherit_fold_revisions(db: &Connection) -> Result<()> {
    db.execute_batch(
        "WITH RECURSIVE tree(id,revision) AS (
           SELECT id,0 FROM session_state WHERE parent_state_id IS NULL
           UNION ALL
           SELECT c.id,coalesce((
             SELECT fold_revision FROM session_turn_state INDEXED BY idx_turn_fact_fold_revision
             WHERE fact_branch=p.id AND fold_revision IS NOT NULL
             ORDER BY fact_position DESC,version DESC LIMIT 1
           ),p.revision)
           FROM tree p JOIN session_state c ON c.parent_state_id=p.id
         )
         UPDATE session_turn_state AS s SET fold_revision=coalesce((
           SELECT r.fold_revision FROM session_turn_state r INDEXED BY idx_turn_fact_fold_revision
           WHERE r.fact_branch=s.fact_branch AND r.fold_revision IS NOT NULL
             AND (r.fact_position,r.version)<(s.fact_position,s.version)
           ORDER BY r.fact_position DESC,r.version DESC LIMIT 1
         ),tree.revision)
         FROM tree JOIN session_fold_event e
         WHERE s.id=e.state_id AND s.fact_branch=tree.id AND s.fold_revision IS NULL;",
    )?;
    Ok(())
}

fn fold_snapshot(cells: &mut Cells<'_>) -> Result<Vec<serde_json::Value>> {
    match cells.packed(|text| serde_json::from_slice(text))? {
        Some(serde_json::Value::Array(items)) => Ok(items),
        _ => Err(Error::Invalid("Invalid fold snapshot.")),
    }
}

/// Keep the longest prefix of new that occurs in order in old.
fn fold_diff<'a, T: PartialEq>(old: &[T], new: &'a [T]) -> (Vec<usize>, Vec<&'a T>) {
    let mut removed = Vec::new();
    let mut added = new.iter().peekable();
    for (index, value) in old.iter().enumerate() {
        if added.next_if_eq(&value).is_none() {
            removed.push(index);
        }
    }
    (removed, added.collect())
}

fn write_fold_events(db: &Connection) -> Result<()> {
    // Carry only the nearest snapshot rowid through branches without folds.
    let mut branches = db.prepare(
        "WITH RECURSIVE tree(id,inherited) AS (
           SELECT id,NULL FROM session_state WHERE parent_state_id IS NULL
           UNION ALL
           SELECT c.id,coalesce((
             SELECT rowid FROM session_turn_state INDEXED BY idx_turn_fact_fold_intents
             WHERE fact_branch=p.id AND fold_intents IS NOT NULL
             ORDER BY fact_position DESC,version DESC LIMIT 1
           ),p.inherited)
           FROM tree p JOIN session_state c ON c.parent_state_id=p.id
         ) SELECT id,inherited FROM tree",
    )?;
    let mut snapshots = db.prepare(
        "SELECT id,fold_intents FROM session_turn_state INDEXED BY idx_turn_fact_fold_intents
         WHERE fact_branch=?1 AND fold_intents IS NOT NULL ORDER BY fact_position,version",
    )?;
    let mut inherited = db.prepare("SELECT fold_intents FROM session_turn_state WHERE rowid=?1")?;
    let mut insert = db.prepare(
        "INSERT INTO session_fold_event(state_id,removed,added,result_count) VALUES(?1,?2,?3,?4)",
    )?;
    let mut tree = branches.query([])?;
    while let Some(branch) = tree.next()? {
        let mut runs = snapshots.query([branch.get::<_, String>(0)?])?;
        let mut prior = branch.get::<_, Option<i64>>(1)?;
        let mut old = Vec::new();
        while let Some(run) = runs.next()? {
            if let Some(id) = prior.take() {
                let mut parent = inherited.query([id])?;
                let row = parent.next()?;
                let row = row.ok_or(Error::Invalid("Missing fold snapshot."))?;
                old = fold_snapshot(&mut Cells::new(row))?;
            }
            let mut cells = Cells::new(run);
            let state = cells.text()?;
            let new = fold_snapshot(&mut cells)?;
            if old != new {
                let (removed, added) = fold_diff(&old, &new);
                insert.execute((
                    state,
                    vis_codec::json::to_string(&removed)?,
                    vis_codec::json::to_string(&added)?,
                    new.len(),
                ))?;
            }
            old = new;
        }
    }
    Ok(())
}

fn migrate_measurements(db: &Connection, schema: &str) -> Result<()> {
    if db.query_row(
        "SELECT EXISTS(SELECT 1 FROM pragma_table_info('session_turn_contribution')
         WHERE name='measured_branch')",
        [],
        |r| r.get::<_, bool>(0),
    )? {
        return Ok(());
    }
    let (ddl, _) = schema
        .split_once("-- BEGIN MEASUREMENT INDEXES")
        .and_then(|(_, tail)| tail.split_once("-- END MEASUREMENT INDEXES"))
        .ok_or(Error::Invalid("Missing measurement indexes."))?;
    db.execute_batch(
        "ALTER TABLE session_turn_contribution ADD COLUMN measured_branch TEXT;
         DROP VIEW session_turn_contribution_source;
         DROP TRIGGER trg_session_turn_contribution_au;
         DROP TRIGGER trg_session_turn_stats_turn_iteration_ai;
         DROP TRIGGER trg_session_turn_stats_turn_iteration_ad;
         DROP TRIGGER trg_session_turn_stats_turn_iteration_au;",
    )?;
    db.execute_batch(ddl)?;
    // The partial index already grouped positive iterations by attempt. Touch only
    // contributions whose newest attempt has a measurement, including running ones.
    db.execute_batch(
        "UPDATE session_turn_contribution AS c SET measured_branch=q.session_state_id
         FROM (SELECT DISTINCT session_turn_state_id FROM session_turn_iteration
               INDEXED BY idx_iteration_measured WHERE input_tokens>0) i
         CROSS JOIN session_turn_state s ON s.id=i.session_turn_state_id
         CROSS JOIN session_turn_soul q ON q.id=s.session_turn_soul_id
         WHERE c.turn_id=q.id AND NOT EXISTS (
             SELECT 1 FROM session_turn_state newer
             WHERE newer.session_turn_soul_id=q.id AND newer.version>s.version
         );",
    )?;
    Ok(())
}

fn migrate_turn_facts(db: &Connection) -> Result<()> {
    let columns = rows(
        db,
        "SELECT name FROM pragma_table_info('session_turn_state')",
        [],
        |r| r.get::<_, String>(0),
    )?;
    let has = |name: &str| columns.iter().any(|column| column == name);
    for (name, definition) in [
        ("fold_intents", "TEXT"),
        ("fold_revision", "INTEGER CHECK (fold_revision >= 0)"),
        ("pressure_measurement", "TEXT"),
        ("pressure_stale", "INTEGER CHECK (pressure_stale IN (0, 1))"),
        ("image_reinspections", "TEXT"),
        ("fact_branch", "TEXT"),
        ("fact_position", "INTEGER"),
    ] {
        if !has(name) {
            db.execute_batch(&format!(
                "ALTER TABLE session_turn_state ADD COLUMN {name} {definition};"
            ))?;
        }
    }
    if !has("ctx") {
        return Ok(());
    }
    // Finish each read before updating its row. Keep only one decoded snapshot in memory.
    let mut start = Some(i64::MIN);
    while let Some(first) = start {
        let Some((id, snapshot)) = one(
            db,
            "SELECT rowid,ctx FROM session_turn_state
             WHERE rowid>=?1 AND ctx IS NOT NULL ORDER BY rowid LIMIT 1",
            [first],
            |r| {
                let mut cells = Cells::new(r);
                Ok((
                    cells.get::<i64>()?,
                    cells.packed(|text| serde_json::from_slice(text))?,
                ))
            },
        )?
        else {
            break;
        };
        if let Some(value) = snapshot.filter(|v: &serde_json::Value| !v.is_null()) {
            write_turn_facts(db, id, &value)?;
        }
        start = id.checked_add(1);
    }
    db.execute_batch("ALTER TABLE session_turn_state DROP COLUMN ctx;")?;
    Ok(())
}

/// The step that showed an image again. An old row can lack its state.
#[derive(Default, Deserialize)]
#[serde(default)]
struct OldShown<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    turn_id: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "foreign::given")]
    state_id: Option<serde_json::Value>,
    #[serde(deserialize_with = "foreign::integer")]
    iteration: Option<i64>,
}

fn migrate_reinspections(
    db: &Connection,
    id: i64,
    images: &serde_json::Value,
) -> Result<Option<serde_json::Value>> {
    let scopes = images
        .as_object()
        .ok_or(Error::Invalid("Invalid turn facts."))?;
    if scopes.is_empty() {
        return Ok(None);
    }
    let (state, turn, version): (TurnStateId, String, i64) = db.query_row(
        "SELECT id,session_turn_soul_id,version FROM session_turn_state WHERE rowid=?1",
        [id],
        |r| {
            Ok((
                TurnStateId::new(r.get::<_, String>(0)?),
                r.get(1)?,
                r.get(2)?,
            ))
        },
    )?;
    let mut committed = db.prepare_cached(
        "SELECT 1 FROM session_turn_iteration
         WHERE session_turn_state_id=?1 AND position=?2 AND status='done'",
    )?;
    let mut delta = serde_json::Map::new();
    for (attachment, scope) in scopes {
        let scope: OldShown = foreign::view(scope);
        if scope.turn_id.as_deref() != Some(turn.as_str()) {
            continue;
        }
        // A retry can inherit a scope and reuse its iteration number.
        let is_own = match &scope.state_id {
            Some(owner) => owner.as_str() == Some(state.as_str()),
            None => version == 0,
        };
        let position = scope.iteration.filter(|_| is_own);
        let Some(position) = position.and_then(|position| u64::try_from(position).ok()) else {
            continue;
        };
        if committed.exists(rusqlite::params![state.as_str(), position])? {
            delta.insert(
                attachment.clone(),
                serde_json::json!(Shown::new(&turn, &state, position)),
            );
        }
    }
    Ok((!delta.is_empty()).then_some(serde_json::Value::Object(delta)))
}

fn migrate_pressure(utilization: Option<&serde_json::Value>) -> Result<Option<serde_json::Value>> {
    use serde_json::Value;

    // Keep only the reading and its limits. Fold hints depend on the current replay.
    let mut measurement = serde_json::Map::new();
    if let Some(utilization) = utilization {
        let utilization = utilization
            .as_object()
            .ok_or(Error::Invalid("Invalid session utilization."))?;
        for key in [
            "latest_measured_input_tokens",
            "model_input_limit",
            "auto_compress_above",
        ] {
            let Some(number) = utilization.get(key).filter(|v| !v.is_null()) else {
                continue;
            };
            let number = number
                .as_u64()
                .ok_or(Error::Invalid("Invalid pressure measurement."))?;
            measurement.insert(key.into(), Value::from(number));
        }
    }
    Ok(measurement
        .contains_key("latest_measured_input_tokens")
        .then_some(Value::Object(measurement)))
}

fn write_turn_facts(db: &Connection, id: i64, value: &serde_json::Value) -> Result<()> {
    use serde_json::Value;

    let fields = value
        .as_object()
        .ok_or(Error::Invalid("Invalid turn snapshot."))?;
    let fact = |key: &str| fields.get(key).filter(|v| !v.is_null());
    let intents = fact("session_summaries");
    let images = match fact("image_reinspections") {
        Some(images) => migrate_reinspections(db, id, images)?,
        None => None,
    };
    if intents.is_some_and(|v| !v.is_array()) {
        return Err(Error::Invalid("Invalid turn facts."));
    }
    let revision = fact("session_summaries_revision")
        .map(|v| v.as_i64().ok_or(Error::Invalid("Invalid fold revision.")))
        .transpose()?;
    let stale = fact("pressure_stale")
        .map(|v| v.as_bool().ok_or(Error::Invalid("Invalid pressure flag.")))
        .transpose()?;
    let measurement = migrate_pressure(fact("session_utilization"))?;
    if intents.is_none()
        && revision.is_none()
        && measurement.is_none()
        && stale.is_none()
        && images.is_none()
    {
        return Ok(());
    }
    let pack = |v: Option<&Value>| v.map(crate::payload::pack).transpose();
    crate::execute_cached(
        db,
        "UPDATE session_turn_state SET ctx=NULL,fold_intents=?2,fold_revision=?3,
         pressure_measurement=?4,pressure_stale=?5,image_reinspections=?6,
         (fact_branch,fact_position)=(SELECT session_state_id,position FROM session_turn_soul
             WHERE id=session_turn_state.session_turn_soul_id) WHERE rowid=?1",
        rusqlite::params![
            id,
            pack(intents)?,
            revision,
            pack(measurement.as_ref())?,
            stale,
            pack(images.as_ref())?
        ],
    )?;
    Ok(())
}

/// Generation 44: the time of the last model choice and the account of each turn route.
/// Generation 45: the account of the pin.
fn add_route_columns(db: &Connection) -> Result<()> {
    for (table, column) in [
        ("session_soul", "llm_pref_at INTEGER"),
        ("session_turn_state", "llm_root_account TEXT"),
        ("session_soul", "llm_pref_account TEXT"),
    ] {
        let name = column.split_once(' ').map_or(column, |(name, _)| name);
        if !db.query_row(
            "SELECT EXISTS(SELECT 1 FROM pragma_table_info(?1) WHERE name=?2)",
            [table, name],
            |r| r.get::<_, bool>(0),
        )? {
            db.execute_batch(&format!("ALTER TABLE {table} ADD COLUMN {column};"))?;
        }
    }
    Ok(())
}

/// Generation 47: the start of the running team work is `busy_started_at`.
fn rename_team_busy_start(db: &Connection) -> Result<()> {
    if db.query_row(
        "SELECT EXISTS(SELECT 1 FROM pragma_table_info('session_team') WHERE name='busy_since')",
        [],
        |r| r.get::<_, bool>(0),
    )? {
        db.execute_batch("ALTER TABLE session_team RENAME COLUMN busy_since TO busy_started_at;")?;
    }
    Ok(())
}

/// Generation 46: a ping belongs to its recipient. Old unseen plain pings were
/// bound to turns that are gone, so they become `unavailable`, not a flood.
fn migrate_council_pings(db: &Connection) -> Result<()> {
    if !db.query_row(
        "SELECT EXISTS(SELECT 1 FROM pragma_table_info('council_ping') WHERE name='activation_id')",
        [],
        |r| r.get::<_, bool>(0),
    )? {
        return Ok(());
    }
    let schema = schema()?;
    let table = schema
        .find("CREATE TABLE council_ping (")
        .and_then(|start| schema.get(start..))
        .and_then(|tail| tail.split_once("-- END COUNCIL PING"))
        .ok_or(Error::Invalid("Missing Council ping table."))?;
    db.execute_batch(
        "DROP INDEX idx_council_ping_entry;
        ALTER TABLE council_ping RENAME TO old_council_ping;",
    )?;
    db.execute_batch(table.0)?;
    db.execute_batch(
        "INSERT OR IGNORE INTO council_ping(recipient_sid,space_id,entry_id,state,reply_entry_id)
        SELECT p.recipient_sid,p.space_id,p.entry_id,
               CASE WHEN p.state='pending' AND e.reply_to IS NULL THEN 'unavailable' ELSE p.state END,
               p.reply_entry_id
        FROM old_council_ping p JOIN council_entry e ON e.id=p.entry_id
        ORDER BY p.entry_id,p.state='pending';
        DROP TABLE old_council_ping;",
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
mod pressure_tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn migration_rejects_bad_limits_even_without_a_reading() {
        let db = Connection::open_in_memory().unwrap();
        for utilization in [
            json!({"model_input_limit": -1}),
            json!({"auto_compress_above": "100"}),
            json!({"latest_measured_input_tokens": 1.5}),
        ] {
            let snapshot = json!({"session_utilization": utilization});
            assert!(matches!(
                write_turn_facts(&db, 1, &snapshot),
                Err(Error::Invalid("Invalid pressure measurement."))
            ));
        }
    }
}

#[cfg(test)]
#[path = "connection_tests.rs"]
mod tests;
