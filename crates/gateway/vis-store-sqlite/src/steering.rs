//! Private steering state. Use one directory and one independent, durable
//! anchor per session. The host supplies the bound scope and holds its authority
//! lock through the operation and any dispatch based on the result.

pub mod outputs;
#[cfg(test)]
mod tests;

use crate::{Error, Result, credentials::Anchor};
use rusqlite::{Connection, TransactionBehavior, params};
use serde::{Deserialize, Serialize};
use std::sync::{Arc, Mutex, MutexGuard};
use std::{
    collections::{BTreeMap, VecDeque},
    io,
    num::NonZeroU64,
    path::Path,
};
use vis_codec::etag::Sha256;

/// A session pin drains synchronous provider and reader handoffs. Never hold
/// it across await. Tree deletion also fences descendants, not just the root.
#[derive(Debug)]
pub struct SessionGate(Arc<Mutex<u64>>);
#[derive(Debug)]
pub struct SessionPin<'a> {
    _tree: std::sync::RwLockReadGuard<'a, ()>,
    epoch: MutexGuard<'a, u64>,
}
#[derive(Clone, Debug)]
pub struct SessionEpoch {
    gate: Arc<Mutex<u64>>,
    epoch: u64,
}
impl SessionGate {
    pub fn open(store: &crate::SqliteStore, id: &str) -> Result<Self> {
        Ok(Self(store.session_gate(id)?))
    }
    pub fn pin<'a>(&'a self, store: &'a crate::SqliteStore) -> Result<SessionPin<'a>> {
        Ok(SessionPin {
            _tree: store.session_tree()?.read().map_err(|_| denied())?,
            epoch: self.0.lock().map_err(|_| denied())?,
        })
    }
    pub fn capture(&self, pin: &SessionPin<'_>) -> SessionEpoch {
        SessionEpoch {
            gate: self.0.clone(),
            epoch: *pin.epoch,
        }
    }
    pub fn current(&self, pin: &SessionPin<'_>, saved: &SessionEpoch) -> bool {
        Arc::ptr_eq(&self.0, &saved.gate) && *pin.epoch == saved.epoch
    }
}
/// Live selections do not survive restart. Navigation changes drain the
/// current handoff before writing and invalidate even on uncertain failure.
#[derive(Default, Debug)]
pub(crate) struct SpaceGate(Mutex<Arc<()>>);
impl SpaceGate {
    pub(crate) fn changing(&self) -> Result<SpacePin<'_>> {
        let mut guard = self.0.lock().map_err(|_| denied())?;
        *guard = Arc::new(());
        Ok(SpacePin { _guard: guard })
    }
}
#[derive(Debug)]
pub struct SpaceLease {
    gate: Arc<SpaceGate>,
    epoch: std::sync::Weak<()>,
}
#[derive(Debug)]
pub struct SpacePin<'a> {
    _guard: MutexGuard<'a, Arc<()>>,
}
impl SpaceLease {
    pub fn capture(store: &crate::SqliteStore, id: &str) -> Result<Self> {
        let gate = store.space_gate(id)?;
        let epoch = Arc::downgrade(&*gate.0.lock().map_err(|_| denied())?);
        Ok(Self { gate, epoch })
    }
    /// A negative check for policies that may already hold a pin. Handoffs still pin.
    pub fn retired(&self) -> bool {
        self.gate.0.is_poisoned() || self.epoch.strong_count() == 0
    }
    pub fn pin(&self) -> Result<SpacePin<'_>> {
        let guard = self.gate.0.lock().map_err(|_| denied())?;
        if self.retired() {
            return Err(denied());
        }
        Ok(SpacePin { _guard: guard })
    }
}
pub(crate) fn changing(gate: &Mutex<u64>) -> Result<MutexGuard<'_, u64>> {
    let mut guard = gate.lock().map_err(|_| denied())?;
    *guard = guard.checked_add(1).ok_or_else(denied)?;
    Ok(guard)
}

pub const FILE: &str = "steering.sqlite";
const SCHEMA: &str = "CREATE TABLE steering (
    id INTEGER PRIMARY KEY CHECK(id=1),
    scope BLOB NOT NULL CHECK(length(scope)=32),
    previous BLOB NOT NULL CHECK(length(previous)=32),
    snapshot BLOB NOT NULL
) STRICT, WITHOUT ROWID";
const MAX_SNAPSHOT: usize = 8 * 1024 * 1024;
const INITIAL: &[u8] = br#"{"revision":0,"grants":[],"receipts":[]}"#;
const ROOT: [u8; 32] = [0; 32];

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SpaceBinding {
    pub generation: u64,
    pub audience: [u8; 32],
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct State {
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub attachments: BTreeMap<String, SpaceBinding>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    finished: Option<[u8; 32]>,
    pub revision: u64,
    pub grants: Vec<Grant>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub invitations: Vec<Invitation>,
    #[serde(with = "receipt_rows")]
    pub receipts: BTreeMap<[u8; 32], Receipt>,
    #[serde(default, skip_serializing_if = "VecDeque::is_empty")]
    queue: VecDeque<Lane>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    window: Option<Window>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    executor: Option<NonZeroU64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    project: Option<Project>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct Project {
    #[serde(default)]
    assignment: u64,
    boot: [u8; 32],
    epoch: u64,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct Lane {
    person: [u8; 32],
    pending: VecDeque<[u8; 32]>,
}

impl State {
    fn enqueue(&mut self, person: [u8; 32], id: [u8; 32]) {
        if let Some(lane) = self.queue.iter_mut().find(|lane| lane.person == person) {
            lane.pending.push_back(id);
        } else {
            self.queue.push_back(Lane {
                person,
                pending: VecDeque::from([id]),
            });
        }
    }

    // Snapshots without arrival order can only use deterministic ID order.
    // Never infer permission or start work during migration.
    fn restore_order(&mut self) {
        if self.queue.is_empty() {
            let pending: Vec<_> = self
                .receipts
                .iter()
                .filter(|(_, r)| r.phase == Phase::Pending)
                .map(|(id, r)| (r.person, *id))
                .collect();
            for (person, id) in pending {
                self.enqueue(person, id);
            }
        }
    }

    fn prune_queue(&mut self) {
        self.queue.retain_mut(|lane| {
            lane.pending.retain(|id| {
                self.receipts
                    .get(id)
                    .is_some_and(|r| r.phase == Phase::Pending)
            });
            !lane.pending.is_empty()
        });
    }

    /// Scheduling hint only. The host must authorize the exact input again.
    pub fn next_pending(&self) -> Option<[u8; 32]> {
        if self.receipts.values().any(|r| r.phase == Phase::Started) {
            return None;
        }
        self.queue.front()?.pending.front().copied()
    }

    /// One running turn. Rotate the sender, not its devices or origins.
    pub fn claim(&mut self, id: [u8; 32]) -> Option<()> {
        if self.next_pending()? != id {
            return None;
        }
        let receipt = self.receipts.get_mut(&id)?;
        if receipt.phase != Phase::Pending || receipt.person != self.queue.front()?.person {
            return None;
        }
        let mut lane = self.queue.pop_front()?;
        lane.pending.pop_front();
        if !lane.pending.is_empty() {
            self.queue.push_back(lane);
        }
        receipt.phase = Phase::Started;
        Some(())
    }

    pub fn withdraw(&mut self, id: [u8; 32]) -> Option<()> {
        let r = self.receipts.get_mut(&id)?;
        if r.phase != Phase::Pending {
            return None;
        }
        r.phase = Phase::Withdrawn;
        self.prune_queue();
        Some(())
    }

    pub fn withdraw_revoked(&mut self, removed: &std::collections::BTreeSet<([u8; 32], u64)>) {
        for (id, r) in &mut self.receipts {
            if removed.contains(&(r.person, r.revision)) {
                if r.phase == Phase::Pending {
                    r.phase = Phase::Withdrawn;
                } else if r.phase == Phase::Started && self.finished == Some(*id) {
                    r.phase = Phase::PublicationDenied;
                    self.finished = None;
                }
            }
        }
        self.prune_queue();
    }

    /// The worker has exited. Revocation can now discard the unpublished result.
    pub fn finished(&mut self, id: [u8; 32]) -> Option<()> {
        if self.receipts.get(&id)?.phase != Phase::Started || self.finished.is_some() {
            return None;
        }
        self.finished = Some(id);
        Some(())
    }

    /// Record a confirmed outcome. This does not cancel a running worker.
    pub fn settle(&mut self, id: [u8; 32], phase: Phase) -> Option<()> {
        let r = self.receipts.get_mut(&id)?;
        if r.phase != Phase::Started
            || !matches!(
                phase,
                Phase::Released | Phase::Failed | Phase::Canceled | Phase::PublicationDenied
            )
        {
            return None;
        }
        self.finished = None;
        r.phase = phase;
        Some(())
    }
}

// A host-issued ID consists of a namespace, a non-repeating admission window
// and a fresh caller nonce. Persist the entire ID before dispatch; never stamp
// a retry again. No wall clock or remote counter can advance the window.
const WINDOW_SIZE: usize = 128;
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct Window {
    namespace: u64,
    number: u64,
}

impl Window {
    fn prefix(self) -> [u8; 16] {
        let mut prefix = [0; 16];
        prefix[..8].copy_from_slice(&self.namespace.to_be_bytes());
        prefix[8..].copy_from_slice(&self.number.to_be_bytes());
        prefix
    }
}

impl State {
    /// The project counter is local to one gateway process. Only a fenced
    /// executor change may cross a process boundary. A project change alone
    /// cannot certify that an already running worker stopped.
    pub fn enter_project(
        &mut self,
        executor: NonZeroU64,
        boot: [u8; 32],
        epoch: u64,
        assignment: u64,
    ) -> Option<()> {
        if !epoch.is_multiple_of(2)
            || self.project.is_some_and(|old| {
                if old.boot == boot {
                    old.epoch > epoch || old.assignment > assignment
                } else {
                    self.executor.is_none_or(|previous| executor <= previous)
                }
            })
        {
            return None;
        }
        let project = Project {
            boot,
            epoch,
            assignment,
        };
        let changed = self.project != Some(project);
        let needs_rotation = self.executor == Some(executor);
        self.enter_executor(executor)?;
        if changed {
            // Legacy grants cannot prove continuity. Close unused IDs too.
            if needs_rotation {
                self.rotate_window()?;
            }
            self.revision = self.revision.checked_add(1)?;
            if let Some(id) = self.finished {
                self.settle(id, Phase::PublicationDenied)?;
            }
            self.attachments.clear();
            self.grants.clear();
            self.invitations.clear();
            for receipt in self.receipts.values_mut() {
                if receipt.phase == Phase::Pending {
                    receipt.phase = Phase::Withdrawn;
                }
            }
            self.prune_queue();
            self.project = Some(project);
        }
        Some(())
    }

    fn rotate_window(&mut self) -> Option<()> {
        let mut window = self.current_window()?;
        window.number = window.number.checked_add(1)?;
        self.compact(window);
        self.window = Some(window);
        Some(())
    }

    /// The caller holds the exclusive lease through enter_project.
    pub fn next_executor(&self) -> Option<NonZeroU64> {
        self.executor
            .map_or(Some(NonZeroU64::MIN), |last| last.checked_add(1))
    }
    /// A new host lease must advance even if the previous executor was clean.
    pub fn accepts_fresh_executor(&self, executor: NonZeroU64) -> bool {
        self.executor.is_none_or(|old| executor > old)
    }

    /// The host fences the previous worker before advancing this generation.
    /// A reconnect reuses the same generation. Never infer one from a clock,
    /// a peer, or a reopened database. Unmarked snapshots predate fencing.
    pub fn enter_executor(&mut self, generation: NonZeroU64) -> Option<()> {
        if self.executor == Some(generation) {
            return Some(());
        }
        if self.executor.is_some_and(|old| old > generation) {
            return None;
        }
        // Close unused IDs. Compact before retiring active work so even old
        // starts retain their unknown outcome through this transition.
        if self.executor.is_some() || self.window.is_some() || !self.receipts.is_empty() {
            self.rotate_window()?;
        }
        let direct: std::collections::BTreeSet<_> = self
            .grants
            .iter()
            .filter(|g| g.space.is_none())
            .map(|g| g.revision)
            .collect();
        for receipt in self.receipts.values_mut() {
            match receipt.phase {
                Phase::Started => receipt.phase = Phase::OutcomeUnknown,
                Phase::Pending if !direct.contains(&receipt.revision) => {
                    receipt.phase = Phase::Withdrawn
                }
                _ => {}
            }
        }
        self.prune_queue();
        // Monotonic invitation deadlines are local to one executor.
        self.invitations.clear();
        self.finished = None;
        self.executor = Some(generation);
        Some(())
    }

    fn compact(&mut self, window: Window) {
        let active = window.prefix();
        let previous = Window {
            number: window.number - 1,
            ..window
        }
        .prefix();
        let revisions: std::collections::BTreeSet<_> =
            self.grants.iter().map(|g| g.revision).collect();
        self.receipts.retain(|key, r| {
            key.starts_with(&active)
                || key.starts_with(&previous)
                || r.phase == Phase::Started
                || (r.phase == Phase::Pending && revisions.contains(&r.revision))
        });
        self.prune_queue();
    }

    fn current_window(&self) -> Option<Window> {
        if let Some(window) = self.window {
            return Some(window);
        }
        // Previous snapshots used opaque IDs. Select a namespace absent from
        // every old receipt before pruning any, including withdrawn records.
        let mut namespace = 1u64;
        for id in self.receipts.keys() {
            if id.starts_with(&namespace.to_be_bytes()) {
                namespace = namespace.checked_add(1)?;
            }
        }
        Some(Window {
            namespace,
            number: 1,
        })
    }

    /// For fresh sends only. A stale ID is not a request for a new ID.
    pub fn operation(&self, nonce: [u8; 16]) -> Option<[u8; 32]> {
        if nonce == [0; 16] {
            return None;
        }
        let mut id = [0; 32];
        id[..16].copy_from_slice(&self.current_window()?.prefix());
        id[16..].copy_from_slice(&nonce);
        Some(id)
    }

    /// Called only after checking existing receipts and live admission policy.
    /// A closed window never accepts an unknown ID, even after compaction.
    pub fn admit(&mut self, id: [u8; 32], receipt: Receipt) -> Option<()> {
        let mut window = self.current_window()?;
        let prefix = window.prefix();
        if !id.starts_with(&prefix)
            || id[16..] == [0; 16]
            || receipt.phase != Phase::Pending
            || self.receipts.contains_key(&id)
        {
            return None;
        }
        let rotate = self
            .receipts
            .keys()
            .filter(|key| key.starts_with(&prefix))
            .count()
            + 1
            >= WINDOW_SIZE;
        if rotate {
            window.number = window.number.checked_add(1)?;
        }
        if rotate || self.window.is_none() {
            self.compact(window);
        }
        self.window = Some(window);
        self.enqueue(receipt.person, id);
        self.receipts.insert(id, receipt);
        Some(())
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Invitation {
    pub proposed: Grant,
    pub issued_at_ms: u64,
    pub issued_ticks_ms: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SeatPins {
    pub participant: [u8; 32],
    pub bindings: [u8; 32],
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Grant {
    /// Both current admissions and pinned rows. Legacy grants cannot prove them.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub admissions: Option<SeatPins>,
    pub person: [u8; 32],
    pub space: Option<String>,
    #[serde(deserialize_with = "read_rights")]
    pub rights: Vec<Right>,
    pub epoch: NonZeroU64,
    pub revision: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Receipt {
    pub person: [u8; 32],
    pub revision: u64,
    pub digest: [u8; 32],
    pub phase: Phase,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum Right {
    Send,
    /// Session history and live activity. Never implied by Send.
    #[serde(rename = "ReadLive")]
    Read,
    Interrupt,
    Approve,
}

// Old grants may authorize history or observation alone. Neither may grow
// into both without fresh consent. Preserve unrelated rights and decode the
// original combined grant without relying on the order of its fields.
fn read_rights<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> std::result::Result<Vec<Right>, D::Error> {
    #[derive(Deserialize)]
    enum Stored {
        Send,
        Read,
        Observe,
        ReadLive,
        Interrupt,
        Approve,
    }
    let mut history = false;
    let mut observe = false;
    let mut rights = Vec::new();
    for value in Vec::<Stored>::deserialize(input)? {
        match value {
            Stored::Read => history = true,
            Stored::Observe => observe = true,
            Stored::Send => rights.push(Right::Send),
            Stored::ReadLive => rights.push(Right::Read),
            Stored::Interrupt => rights.push(Right::Interrupt),
            Stored::Approve => rights.push(Right::Approve),
        }
    }
    if history && observe && !rights.contains(&Right::Read) {
        rights.push(Right::Read)
    }
    Ok(rights)
}
impl Right {
    pub const SHARED: [Self; 2] = [Self::Send, Self::Read];
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum Phase {
    Pending,
    Started,
    Released,
    Withdrawn,
    OutcomeUnknown,
    Failed,
    Canceled,
    PublicationDenied,
}

// Array keys are encoded as a sorted list, not as JSON object keys.
mod receipt_rows {
    use super::Receipt;
    use serde::{Deserialize, Deserializer, Serializer, de::Error, ser::SerializeSeq};
    use std::collections::BTreeMap;

    pub(super) fn serialize<S: Serializer>(
        rows: &BTreeMap<[u8; 32], Receipt>,
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        let mut seq = serializer.serialize_seq(Some(rows.len()))?;
        for entry in rows {
            seq.serialize_element(&entry)?;
        }
        seq.end()
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<BTreeMap<[u8; 32], Receipt>, D::Error> {
        let mut receipts = BTreeMap::new();
        for (id, receipt) in Vec::<([u8; 32], Receipt)>::deserialize(deserializer)? {
            if receipts
                .last_key_value()
                .is_some_and(|(last, _)| *last >= id)
            {
                return Err(D::Error::custom(
                    "Steering receipt keys are not strictly ordered",
                ));
            }
            receipts.insert(id, receipt);
        }
        Ok(receipts)
    }
}

/// The bytes that the table keeps.
fn snapshot_of(state: &State) -> Result<Vec<u8>> {
    let bytes = vis_codec::json::to_vec(state)?;
    if bytes.len() > MAX_SNAPSHOT {
        let text = "Steering snapshot limit exceeded";
        return Err(Error::Io(io::Error::other(text)));
    }
    Ok(bytes)
}

fn denied() -> Error {
    Error::Invalid("Steering unavailable")
}

fn seal(scope: [u8; 32], previous: [u8; 32], snapshot: &[u8]) -> [u8; 32] {
    Sha256::new()
        .chain_update(b"vis:steering\0")
        .chain_update(scope)
        .chain_update(previous)
        .chain_update(snapshot)
        .finalize()
}

/// Provision the independent anchor only at installation, never on a failed open.
pub fn empty_seal(scope: [u8; 32]) -> [u8; 32] {
    seal(scope, ROOT, INITIAL)
}

// Check the open VFS handle, not just two independent path lookups. A
// Unix VFS without this operation cannot safely dispatch steering work.
fn attached(db: &Connection) -> Result<()> {
    #[cfg(unix)]
    {
        use rusqlite::ffi;
        let mut moved: std::ffi::c_int = 1;
        // SAFETY: the live connection owns the handle. HAS_MOVED writes one
        // int synchronously, and the database name is a static C string.
        let rc = unsafe {
            ffi::sqlite3_file_control(
                db.handle(),
                c"main".as_ptr(),
                ffi::SQLITE_FCNTL_HAS_MOVED,
                (&raw mut moved).cast(),
            )
        };
        if rc != ffi::SQLITE_OK || moved != 0 {
            return Err(denied());
        }
    }
    #[cfg(not(unix))]
    let _ = db;
    Ok(())
}

// Reject any additional object, including triggers or indexes.
fn check_schema(db: &Connection) -> Result<()> {
    let mut query = db.prepare("SELECT type,name,tbl_name,sql FROM main.sqlite_schema")?;
    let mut rows = query.query([])?;
    let row = rows.next()?.ok_or_else(denied)?;
    if row.get_ref(0)?.as_str().ok() != Some("table")
        || row.get_ref(1)?.as_str().ok() != Some("steering")
        || row.get_ref(2)?.as_str().ok() != Some("steering")
        || row.get_ref(3)?.as_str().ok() != Some(SCHEMA)
        || rows.next()?.is_some()
    {
        return Err(denied());
    }
    Ok(())
}

fn load(
    db: &Connection,
    scope: [u8; 32],
    anchor: &dyn Anchor,
) -> Result<([u8; 32], Vec<u8>, State)> {
    check_schema(db)?;
    let mut query = db.prepare(
        "SELECT id,scope,previous,CASE WHEN length(snapshot)<=?1 THEN snapshot END FROM main.steering",
    )?;
    let mut rows = query.query([MAX_SNAPSHOT])?;
    let row = rows.next()?.ok_or_else(denied)?;
    if row.get::<_, i64>(0)? != 1 || row.get::<_, [u8; 32]>(1)? != scope {
        return Err(denied());
    }
    let previous = row.get(2)?;
    let snapshot = row.get_ref(3)?.as_blob().map_err(|_| denied())?;
    let head = seal(scope, previous, snapshot);
    if !anchor.current(head) {
        return Err(denied());
    }
    let mut state: State = serde_json::from_slice(snapshot)?;
    state.grants.retain(|g| !g.rights.is_empty());
    state.invitations.retain(|i| !i.proposed.rights.is_empty());
    state.restore_order();
    let snapshot = snapshot.to_vec();
    if rows.next()?.is_some() {
        return Err(denied());
    }
    Ok((head, snapshot, state))
}

pub struct Ledger {
    db: Connection,
    scope: [u8; 32],
    anchor: Box<dyn Anchor>,
}

impl std::fmt::Debug for Ledger {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Ledger(..)")
    }
}

impl Ledger {
    pub fn open(dir: &Path, scope: [u8; 32], anchor: impl Anchor + 'static) -> Result<Self> {
        Self::attach(crate::private::open(dir, FILE)?, scope, anchor, true)
    }

    /// A restart must not recreate a missing file or schema, even when the
    /// private anchor still holds the initial seal.
    pub fn existing(dir: &Path, scope: [u8; 32], anchor: impl Anchor + 'static) -> Result<Self> {
        Self::attach(crate::private::existing(dir, FILE)?, scope, anchor, false)
    }

    fn attach(
        mut db: Connection,
        scope: [u8; 32],
        anchor: impl Anchor + 'static,
        initialize: bool,
    ) -> Result<Self> {
        attached(&db)?;
        let tx = db.transaction_with_behavior(TransactionBehavior::Immediate)?;
        if !tx.query_row(
            "SELECT EXISTS(SELECT 1 FROM main.sqlite_schema)",
            [],
            |row| row.get::<_, bool>(0),
        )? {
            if !initialize || !anchor.current(empty_seal(scope)) {
                return Err(denied());
            }
            tx.execute_batch(SCHEMA)?;
            tx.execute(
                "INSERT INTO main.steering VALUES (1,?1,?2,?3)",
                params![scope, ROOT, INITIAL],
            )?;
        }
        load(&tx, scope, &anchor)?;
        attached(&tx)?;
        tx.commit()?;
        Ok(Self {
            db,
            scope,
            anchor: Box::new(anchor),
        })
    }

    pub fn still_attached(&self) -> bool {
        attached(&self.db).is_ok()
    }

    pub fn scope(&self) -> [u8; 32] {
        self.scope
    }

    /// Run `change` only against verified state. `None` denies and rolls back.
    /// A failed transaction after anchor advance fences the old state; never
    /// reset the anchor to make an older SQLite snapshot usable again.
    pub fn update<T>(
        &mut self,
        current: impl Fn() -> bool,
        change: impl FnOnce(&mut State) -> Option<T>,
    ) -> Result<T> {
        self.update_guarded(current, || None, |state, _| change(state))
    }

    /// Check a one-shot decision deadline immediately before the irreversible
    /// advance. Only live authority, not the offer, must survive the advance.
    pub fn update_guarded<'i, T>(
        &mut self,
        current: impl Fn() -> bool,
        expired: impl FnOnce() -> Option<&'i Invitation>,
        change: impl FnOnce(&mut State, &dyn Fn() -> bool) -> Option<T>,
    ) -> Result<T> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let (prior, before, mut state) = load(&tx, self.scope, self.anchor.as_ref())?;
        if !current() {
            return Err(denied());
        }
        attached(&tx)?;
        // Repeat at the actual synchronous handoff, after any wait for a
        // vault or other pin. Check the leased VFS handle last.
        let live = || self.anchor.current(prior) && current() && attached(&tx).is_ok();
        let output = change(&mut state, &live).ok_or_else(denied)?;
        let after = snapshot_of(&state)?;
        if before == after {
            if !live() || expired().is_some() {
                return Err(denied());
            }
            tx.rollback()?;
            return Ok(output);
        }
        let stage = |snapshot: &[u8]| -> Result<[u8; 32]> {
            let next = seal(self.scope, prior, snapshot);
            if tx.execute(
                "UPDATE main.steering SET previous=?1,snapshot=?2 WHERE id=1",
                params![prior, snapshot],
            )? != 1
                || !current()
            {
                return Err(denied());
            }
            Ok(next)
        };
        let mut next = stage(&after)?;
        let late = expired();
        if let Some(offer) = late {
            // Discard the proposed grant and all its side effects. Consume only
            // the expired invitation in the original verified state, even if
            // wall time subsequently moves backwards.
            let mut original: State = serde_json::from_slice(&before)?;
            let pos = original
                .invitations
                .iter()
                .position(|i| i == offer)
                .ok_or_else(denied)?;
            original.invitations.swap_remove(pos);
            original.revision = original.revision.checked_add(1).ok_or_else(denied)?;
            next = stage(&snapshot_of(&original)?)?;
        }
        attached(&tx)?;
        if !self.anchor.advance(prior, next) || !current() {
            return Err(denied());
        }
        tx.commit()?;
        attached(&self.db)?;
        if late.is_some() {
            return Err(denied());
        }
        Ok(output)
    }
}
