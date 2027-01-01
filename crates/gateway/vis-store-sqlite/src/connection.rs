use crate::{Error, Result, StoreVersion, now_ms, one};
use rusqlite::{Connection, TransactionBehavior, config::DbConfig};
use serde::{Deserialize, Serialize};
use std::borrow::Cow;
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, PoisonError, Weak};
use std::time::Duration;

#[cfg(all(unix, feature = "authority"))]
mod bound;

use crate::schema::schema;
use crate::sql::{EMPTY, GENERATION_READ, GENERATION_TABLE, GENERATION_WRITE};
/// The generation of the vendored `schema.sql`. Raise it with each change of a table or of a saved
/// record. A store of another generation does not open.
pub const GENERATION: i64 = 61;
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
    pub(crate) fn mismatch(stored: Option<i64>, generation: i64) -> Error {
        let kind = if stored.is_some_and(|value| value > generation) {
            "persistance/newer-schema"
        } else {
            "persistance/older-schema"
        };
        Error::Schema(Self {
            kind: kind.into(),
            user_error: true,
            stored_generation: stored,
            generation: stored.map(|_| generation),
        })
    }

    pub fn message(&self) -> &'static str {
        if self.stored_generation.is_none() {
            "The store.db path points to the old vis.db. Use a new store directory."
        } else if self.kind == "persistance/newer-schema" {
            "This Vis database is from a newer version. Use a newer Vis."
        } else {
            "This Vis database is from an older version, which this Vis cannot read. It did not change. Move it away or use a new store directory."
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
    spaces: Mutex<BTreeMap<String, Weak<crate::handoff::SpaceGate>>>,
    #[cfg(feature = "authority")]
    session_gates: Mutex<BTreeMap<String, Weak<Mutex<u64>>>>,
    #[cfg(feature = "authority")]
    assignments: Mutex<BTreeMap<String, u64>>,
    #[cfg(feature = "authority")]
    session_tree: std::sync::RwLock<()>,
    compaction: Mutex<crate::attachments::Compaction>,
    readers: Vec<Mutex<Connection>>,
}

#[derive(Debug)]
pub struct SqliteStore {
    pool: Option<Arc<Pool>>,
    /// The connection of a reader. It makes each read of this handle.
    own: Option<Mutex<Connection>>,
    #[cfg(all(unix, feature = "authority"))]
    binding: Option<Arc<crate::ownership::session::Binding>>,
}

impl From<Arc<Pool>> for SqliteStore {
    fn from(pool: Arc<Pool>) -> Self {
        Self {
            pool: Some(pool),
            own: None,
            #[cfg(all(unix, feature = "authority"))]
            binding: None,
        }
    }
}

impl vis_store::Reader for SqliteStore {
    fn snapshot(&self, f: &mut dyn FnMut(&dyn vis_store::Store)) -> vis_store::Result<()> {
        #[cfg(all(unix, feature = "authority"))]
        if self.binding.is_some() {
            self.pool()?;
        }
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

/// A new store is for its user alone: it has the transcripts and the variables of sessions.
/// SQLite gives its log files the same mode.
fn create_private(file: &Path) -> std::io::Result<()> {
    let mut options = fs::OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    std::os::unix::fs::OpenOptionsExt::mode(&mut options, 0o600);
    match options.open(file) {
        Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => Ok(()),
        made => made.map(drop),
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
            return Err(SchemaError::mismatch(None, GENERATION));
        }
        let mut pools = POOLS.lock().unwrap_or_else(PoisonError::into_inner);
        pools.retain(|_, pool| pool.strong_count() > 0);
        if let Some(pool) = pools.get(&file).and_then(Weak::upgrade)
            && pool.identity == Identity::read(&file).ok()
        {
            return Ok(pool.into());
        }
        create_private(&file)?;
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
        let pool = Arc::new(Pool::new(
            Some(Identity::read(&file)?),
            Some(file.clone()),
            cipher,
            writer,
            readers,
        ));
        pools.insert(file, Arc::downgrade(&pool));
        Ok(pool.into())
    }

    /// Each memory handle has its own database. Reads and writes share the gate.
    pub fn memory() -> Result<Self> {
        let mut writer = configure(Connection::open_in_memory()?)?;
        install(&mut writer)?;
        let cipher = crate::cipher::Cipher::ephemeral(now_ms())?;
        Ok(Arc::new(Pool::new(None, None, cipher, writer, Vec::new())).into())
    }

    /// Another handle of the same database. A test starts a second gateway on a store in memory.
    pub fn share(&self) -> Self {
        Self {
            pool: self.pool.clone(),
            own: None,
            #[cfg(all(unix, feature = "authority"))]
            binding: self.binding.clone(),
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
    pub(crate) fn space_gate(&self, id: &str) -> Result<Arc<crate::handoff::SpaceGate>> {
        let mut spaces = self.pool()?.spaces.lock().map_err(|_| Error::Closed)?;
        if let Some(gate) = spaces.get(id).and_then(Weak::upgrade) {
            return Ok(gate);
        }
        spaces.retain(|_, g| g.strong_count() > 0);
        let gate = Arc::new(crate::handoff::SpaceGate::default());
        spaces.insert(id.to_owned(), Arc::downgrade(&gate));
        Ok(gate)
    }
    #[cfg(feature = "authority")]
    pub(crate) fn session_gate(&self, id: &str) -> Result<Arc<Mutex<u64>>> {
        let mut gates = self
            .pool()?
            .session_gates
            .lock()
            .map_err(|_| Error::Closed)?;
        if let Some(gate) = gates.get(id).and_then(Weak::upgrade) {
            return Ok(gate);
        }
        gates.retain(|_, g| g.strong_count() > 0);
        let gate = Arc::new(Mutex::new(0));
        gates.insert(id.to_owned(), Arc::downgrade(&gate));
        Ok(gate)
    }
    #[cfg(feature = "authority")]
    pub(crate) fn session_tree(&self) -> Result<&std::sync::RwLock<()>> {
        Ok(&self.pool()?.session_tree)
    }
    /// An in-process assignment mark for a session handoff.
    /// A dropped pool or invalidated assignment must never reuse the old value.
    #[cfg(feature = "authority")]
    pub fn steering_assignment(&self, id: &str) -> Result<u64> {
        static NEXT: AtomicU64 = AtomicU64::new(1);
        let mut assignments = self.pool()?.assignments.lock().map_err(|_| Error::Closed)?;
        if let Some(mark) = assignments.get(id) {
            return Ok(*mark);
        }
        let mark = NEXT
            .try_update(Ordering::Relaxed, Ordering::Relaxed, |n| n.checked_add(1))
            .map_err(|_| Error::Closed)?;
        assignments.insert(id.to_owned(), mark);
        Ok(mark)
    }
    #[cfg(feature = "authority")]
    pub(crate) fn invalidate_assignment(&self, id: &str) -> Result<()> {
        self.pool()?
            .assignments
            .lock()
            .map_err(|_| Error::Closed)?
            .remove(id);
        Ok(())
    }
    fn pool(&self) -> Result<&Pool> {
        let pool = self.pool.as_deref().ok_or(Error::Closed)?;
        if let Some(path) = &pool.path {
            #[cfg(all(unix, feature = "authority"))]
            if self.binding.is_some() {
                pool.identity
                    .as_ref()
                    .ok_or(Error::Closed)?
                    .check_path(path)?;
                return Ok(pool);
            }
            if pool.identity != Identity::read(path).ok() {
                return Err(Error::Closed);
            }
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
    fn new(
        identity: Option<Identity>,
        path: Option<PathBuf>,
        cipher: crate::cipher::Cipher,
        writer: Connection,
        readers: Vec<Mutex<Connection>>,
    ) -> Self {
        Self {
            id: pool_id(),
            identity,
            path,
            cipher,
            writer: Mutex::new(writer),
            revisions: Mutex::default(),
            compaction: Mutex::default(),
            #[cfg(feature = "authority")]
            spaces: Mutex::default(),
            #[cfg(feature = "authority")]
            session_gates: Mutex::default(),
            #[cfg(feature = "authority")]
            assignments: Mutex::default(),
            #[cfg(feature = "authority")]
            session_tree: Default::default(),
            readers,
        }
    }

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
        #[cfg(all(unix, feature = "authority"))]
        let connection = if let Some(binding) = &self.binding {
            pool.identity
                .as_ref()
                .ok_or(Error::Closed)?
                .bound_reader(path, binding)?
        } else {
            read_connection(path)?
        };
        #[cfg(not(all(unix, feature = "authority")))]
        let connection = read_connection(path)?;
        Ok(Some(Box::new(Self {
            own: Some(Mutex::new(connection)),
            pool: Some(pool.clone()),
            #[cfg(all(unix, feature = "authority"))]
            binding: self.binding.clone(),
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

    fn maintain_prompt_cache(&self) -> vis_store::Result<bool> {
        self.try_write_maintenance(crate::request_data::maintain)
            .map(|more| more.unwrap_or(true))
    }

    /// Release this handle. Other handles to the same file remain open.
    fn close(&mut self) {
        self.pool = None;
        self.own = None;
        #[cfg(all(unix, feature = "authority"))]
        {
            self.binding = None;
        }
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
    configure_reader(Connection::open(file)?)
}

fn configure_reader(reader: Connection) -> Result<Connection> {
    let reader = configure(reader)?;
    reader.pragma_update(None, "query_only", true)?;
    Ok(reader)
}

fn empty(conn: &Connection) -> Result<bool> {
    Ok(conn.query_row(EMPTY, [], |row| row.get(0))?)
}

/// Install in an empty file. A store of another generation stays as it is.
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
        check_generation(tx)
    })
}

fn check_generation(db: &Connection) -> Result<()> {
    let table = one(db, GENERATION_TABLE, [], |r| r.get::<_, i64>(0))?;
    let stored = if table.is_none() {
        0
    } else {
        one(db, GENERATION_READ, [], |r| r.get::<_, Option<i64>>(0))?
            .flatten()
            .unwrap_or(0)
    };
    if stored == GENERATION {
        Ok(())
    } else {
        Err(SchemaError::mismatch(Some(stored), GENERATION))
    }
}

#[cfg(test)]
#[path = "connection_tests.rs"]
mod tests;
