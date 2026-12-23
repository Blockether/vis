use super::*;
use crate::attach::{ATTACH_MAX_SESSIONS, AttachRequest, LiveTurn};
use std::future::poll_fn;

pub(crate) const LIVE_REFERENCE_BYTES: usize = 256 * 1024;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AttachError {
    Closed,
    OldId,
    TooMany,
}

#[derive(Debug)]
pub(crate) struct Capture {
    pub request: AttachRequest,
    pub head: u64,
    pub floor: u64,
    pub step: Option<Rc<LiveTurn>>,
}

#[derive(Debug)]
pub(crate) enum AttachItem {
    Wire(Value),
    Live(Rc<Event>),
    Reference(Weak<Event>, Event),
    Fleet(Rc<Value>),
    Snapshot(Capture),
    Forget(String),
}

impl AttachItem {
    fn sid(&self) -> Option<&str> {
        match self {
            Self::Snapshot(capture) => Some(&capture.request.session_id),
            Self::Live(event) => Some(event.sid()),
            Self::Reference(_, event) => Some(event.sid()),
            Self::Wire(value) => value["session_id"].as_str(),
            Self::Fleet(_) | Self::Forget(_) => None,
        }
    }
}

type Waiter = RefCell<Option<Waker>>;

/// A lease label and an authenticated binding are separate namespaces.
#[derive(PartialEq, Eq)]
pub enum AttachOwner {
    Lease(String),
    Bound {
        gateway: String,
        subject: String,
        client: String,
        credential_id: String,
    },
}

impl std::fmt::Debug for AttachOwner {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("AttachOwner(..)")
    }
}

#[derive(Debug)]
pub(super) struct AttachQueue {
    epoch: Rc<str>,
    owner: Option<AttachOwner>,
    fleet: bool,
    first: Option<Value>,
    queue: VecDeque<(u64, AttachItem)>,
    watches: HashMap<String, u64>,
    last_id: u64,
    max_queue: usize,
    closed: bool,
    writer: Option<Waker>,
    control: bool,
    waiters: VecDeque<Weak<Waiter>>,
}

impl AttachQueue {
    fn push(&mut self, id: u64, item: AttachItem) -> Vec<Waker> {
        if self.queue.len() >= self.max_queue {
            return self.close();
        }
        self.queue.push_back((id, item));
        self.writer.take().into_iter().collect()
    }

    fn close(&mut self) -> Vec<Waker> {
        self.closed = true;
        self.first = None;
        self.queue.clear();
        self.watches.clear();
        self.waiters
            .drain(..)
            .filter_map(|waiter| waiter.upgrade()?.borrow_mut().take())
            .chain(self.writer.take())
            .collect()
    }

    /// Queue a session event for a watch of its session.
    fn offer_session(&mut self, event: &Rc<Event>, reference: Option<&Event>) -> Vec<Waker> {
        let Some(&id) = self.watches.get(event.sid()) else {
            return Vec::new();
        };
        if event.kind() != Some(Kind::SessionDeleted) {
            let item = reference.map_or_else(
                || AttachItem::Live(event.clone()),
                |stub| AttachItem::Reference(Rc::downgrade(event), stub.clone()),
            );
            return self.push(id, item);
        }
        let mut wakes = self.unwatch(event.sid());
        if !self.closed {
            wakes.extend(self.push(0, AttachItem::Live(event.clone())));
        }
        wakes
    }

    fn unwatch(&mut self, sid: &str) -> Vec<Waker> {
        if let Some(id) = self.watches.remove(sid) {
            self.queue
                .retain(|(old, item)| *old != id || item.sid() != Some(sid));
            self.push(0, AttachItem::Forget(sid.into()))
        } else {
            Vec::new()
        }
    }
}

/// The SSE body owns the queue. Control requests and the registry hold weak references.
pub struct Attachment {
    key: String,
    hub: Hub,
    queue: Rc<RefCell<AttachQueue>>,
}

// These handles must not expose the capability or include the queue in logs.
macro_rules! redacted_debug {
    ($($name:ident),*) => { $(impl std::fmt::Debug for $name {
        fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            out.debug_struct(stringify!($name)).finish_non_exhaustive()
        }
    })* };
}
redacted_debug!(
    Attachment,
    AttachHandle,
    AttachControl,
    AttachGeneration,
    AttachDeleteFence
);

impl Attachment {
    pub(crate) fn hub(&self) -> &Hub {
        &self.hub
    }

    pub(crate) fn epoch(&self) -> Rc<str> {
        self.queue.borrow().epoch.clone()
    }

    pub(crate) fn current(&self, cx: &Context<'_>, sid: &str, id: u64) -> bool {
        let mut queue = self.queue.borrow_mut();
        if queue.closed || queue.watches.get(sid) != Some(&id) {
            return false;
        }
        queue.writer = Some(cx.waker().clone());
        true
    }

    pub(crate) fn poll_item(&mut self, cx: &mut Context<'_>) -> Poll<Option<(u64, AttachItem)>> {
        let mut queue = self.queue.borrow_mut();
        if let Some(first) = queue.first.take() {
            return Poll::Ready(Some((0, AttachItem::Wire(first))));
        }
        while let Some((id, item)) = queue.queue.pop_front() {
            if id == 0
                || item
                    .sid()
                    .is_some_and(|sid| queue.watches.get(sid) == Some(&id))
            {
                return Poll::Ready(Some((id, item)));
            }
        }
        if queue.closed {
            return Poll::Ready(None);
        }
        queue.writer = Some(cx.waker().clone());
        Poll::Pending
    }
}

impl Drop for Attachment {
    fn drop(&mut self) {
        let mut state = self.hub.state.borrow_mut();
        if state
            .attach
            .get(&self.key)
            .is_some_and(|queue| queue.ptr_eq(&Rc::downgrade(&self.queue)))
        {
            state.attach.remove(&self.key);
        }
        drop(state);
        let wakes = self.queue.borrow_mut().close();
        wake(wakes);
    }
}

/// An authenticated, non-owning handle to one open stream.
pub struct AttachHandle {
    queue: Weak<RefCell<AttachQueue>>,
}

impl AttachHandle {
    /// Serialize the validation and registration of control requests on this stream.
    pub async fn control(&self) -> Result<AttachControl, AttachError> {
        let waiter = Rc::new(Waiter::default());
        let mut listed = false;
        poll_fn(|cx| {
            let Some(queue) = self.queue.upgrade() else {
                return Poll::Ready(Err(AttachError::Closed));
            };
            let mut queue = queue.borrow_mut();
            if queue.closed {
                return Poll::Ready(Err(AttachError::Closed));
            }
            if !queue.control {
                queue.control = true;
                return Poll::Ready(Ok(AttachControl {
                    queue: self.queue.clone(),
                }));
            }
            *waiter.borrow_mut() = Some(cx.waker().clone());
            if !listed {
                queue.waiters.retain(|w| w.strong_count() > 0);
                queue.waiters.push_back(Rc::downgrade(&waiter));
                listed = true;
            }
            Poll::Pending
        })
        .await
    }
}

pub struct AttachControl {
    queue: Weak<RefCell<AttachQueue>>,
}

impl Drop for AttachControl {
    fn drop(&mut self) {
        let Some(queue) = self.queue.upgrade() else {
            return;
        };
        let wakes: Vec<_> = {
            let mut queue = queue.borrow_mut();
            queue.control = false;
            queue.waiters.retain(|w| w.strong_count() > 0);
            queue
                .waiters
                .iter()
                .filter_map(|w| w.upgrade()?.borrow_mut().take())
                .collect()
        };
        wake(wakes);
    }
}

impl AttachControl {
    fn queue(&self) -> Result<Rc<RefCell<AttachQueue>>, AttachError> {
        self.queue
            .upgrade()
            .filter(|queue| !queue.borrow().closed)
            .ok_or(AttachError::Closed)
    }

    pub fn is_open(&self) -> bool {
        self.queue().is_ok()
    }

    /// Check the whole request before changing watches. Returns detached IDs in request order.
    pub fn begin(
        &self,
        requests: &[AttachRequest],
        detach: &[String],
    ) -> Result<Vec<String>, AttachError> {
        let queue = self.queue()?;
        let mut queue = queue.borrow_mut();
        let mut last_id = queue.last_id;
        let mut count = queue.watches.len();
        let detached: Vec<_> = detach
            .iter()
            .filter(|sid| queue.watches.contains_key(*sid))
            .cloned()
            .collect();
        count = count.saturating_sub(detached.len());
        for entry in requests {
            let previous = queue.watches.get(&entry.session_id);
            if previous == Some(&entry.attach_id) {
                continue;
            }
            if entry.attach_id <= last_id {
                return Err(AttachError::OldId);
            }
            last_id = entry.attach_id;
            count = count.saturating_add(usize::from(previous.is_none()));
        }
        if count > ATTACH_MAX_SESSIONS {
            return Err(AttachError::TooMany);
        }
        queue.last_id = last_id;
        let wakes = detached.iter().flat_map(|sid| queue.unwatch(sid)).collect();
        let closed = queue.closed;
        drop(queue);
        wake(wakes);
        if closed {
            Err(AttachError::Closed)
        } else {
            Ok(detached)
        }
    }

    /// Invalidate a replaced generation before doing any asynchronous host work.
    pub fn prepare(&self, request: &AttachRequest) -> Result<bool, AttachError> {
        let queue = self.queue()?;
        let mut queue = queue.borrow_mut();
        if queue.watches.get(&request.session_id) == Some(&request.attach_id) {
            return Ok(true);
        }
        let wakes = queue.unwatch(&request.session_id);
        let closed = queue.closed;
        drop(queue);
        wake(wakes);
        if closed {
            Err(AttachError::Closed)
        } else {
            Ok(false)
        }
    }

    /// Queue the capture and register the live sink at one publication order point.
    pub fn register(
        &self,
        hub: &Hub,
        request: AttachRequest,
        exists: bool,
        retry: bool,
    ) -> Result<bool, AttachError> {
        let queue = self.queue()?;
        let mut queue = queue.borrow_mut();
        let state = hub.state.borrow();
        let sid = &request.session_id;
        let session = state
            .sessions
            .get(sid)
            .filter(|session| exists && !session.attach_deleted && !state.fenced.contains_key(sid));
        let Some(session) = session else {
            let wakes = queue.unwatch(sid);
            drop(state);
            drop(queue);
            wake(wakes);
            return Ok(false);
        };
        let id = request.attach_id;
        if retry {
            return Ok(queue.watches.get(sid) == Some(&id));
        }
        queue.watches.insert(sid.clone(), id);
        let wakes = queue.push(
            id,
            AttachItem::Snapshot(Capture {
                head: session.head,
                floor: session.floor,
                step: session.live_turn.clone(),
                request,
            }),
        );
        let closed = queue.closed;
        drop(state);
        drop(queue);
        wake(wakes);
        if closed {
            Err(AttachError::Closed)
        } else {
            Ok(true)
        }
    }

    pub fn generation(&self, sid: String, id: u64) -> AttachGeneration {
        AttachGeneration {
            queue: self.queue.clone(),
            sid,
            id,
        }
    }
}

/// The detail producer may wait for host data, but cannot keep a stream alive.
pub struct AttachGeneration {
    queue: Weak<RefCell<AttachQueue>>,
    sid: String,
    id: u64,
}

impl AttachGeneration {
    pub fn sid(&self) -> &str {
        &self.sid
    }
    pub fn current(&self) -> bool {
        self.queue
            .upgrade()
            .is_some_and(|queue| queue.borrow().watches.get(&self.sid) == Some(&self.id))
    }
    pub fn emit(&self, hub: &Hub) {
        let (sid, id) = (self.sid(), self.id);
        let Some(queue) = self.queue.upgrade() else {
            return;
        };
        let mut queue = queue.borrow_mut();
        if queue.watches.get(sid) != Some(&id) {
            return;
        }
        let state = hub.state.borrow();
        let Some(session) = state.sessions.get(sid) else {
            return;
        };
        let metadata = &session.metadata;
        let mut frame =
            json!({"type":"session.detail","session_id":sid,"attach_id":id,"goal":metadata.goal});
        let Some(fields) = frame.as_object_mut() else {
            return;
        };
        if let Some(name) = &metadata.agent_name {
            fields.insert("agent_name".into(), json!(name));
        }
        let (seq, tasks) = metadata
            .tasks
            .as_ref()
            .map_or((session.head, &[][..]), |(seq, rows)| {
                (*seq, rows.as_slice())
            });
        fields.insert("tasks".into(), json!(tasks));
        fields.insert("tasks_seq".into(), json!(seq));
        fields.insert("agents".into(), json!(metadata.agents));
        fields.insert("team_clocks".into(), json!(metadata.team_clocks));
        let wakes = queue.push(id, AttachItem::Wire(frame));
        drop(state);
        drop(queue);
        wake(wakes);
    }
}

impl Hub {
    /// Return the epoch shared by attach streams and HTTP snapshots.
    pub fn snapshot_epoch(&self, fresh: Rc<str>) -> Rc<str> {
        self.state
            .borrow_mut()
            .attach_epoch
            .get_or_insert(fresh)
            .clone()
    }

    /// Open with an opaque secret supplied by the host. A collision never replaces a stream.
    pub fn open_attach(
        &self,
        key: String,
        fresh_epoch: Rc<str>,
        owner: Option<AttachOwner>,
        fleet: bool,
        ts: u64,
    ) -> Option<Attachment> {
        let mut state = self.state.borrow_mut();
        if state.attach.get(&key).is_some_and(|q| q.strong_count() > 0) {
            return None;
        }
        let epoch = state.attach_epoch.get_or_insert(fresh_epoch).clone();
        let first = json!({"type":"stream.ready","stream_id":key,"epoch":&*epoch,"server_time_ms":ts,"max_sessions":ATTACH_MAX_SESSIONS});
        let queue = Rc::new(RefCell::new(AttachQueue {
            epoch,
            owner,
            fleet,
            first: Some(first),
            queue: VecDeque::new(),
            watches: HashMap::new(),
            last_id: 0,
            max_queue: self.limits.queue_count,
            closed: false,
            writer: None,
            control: false,
            waiters: VecDeque::new(),
        }));
        state.attach.insert(key.clone(), Rc::downgrade(&queue));
        Some(Attachment {
            key,
            hub: self.clone(),
            queue,
        })
    }

    pub fn attach_handle(&self, key: &str, owner: Option<&AttachOwner>) -> Option<AttachHandle> {
        let state = self.state.borrow();
        let queue = state.attach.get(key)?;
        let live = queue.upgrade()?;
        let live = live.borrow();
        // A private unleased stream accepts a lease, never an unrelated actor.
        let matches = match (&live.owner, owner) {
            (None, None | Some(AttachOwner::Lease(_))) => true,
            _ => live.owner.as_ref() == owner,
        };
        (!live.closed && matches).then(|| AttachHandle {
            queue: queue.clone(),
        })
    }

    pub fn attach_fenced(&self, sid: &str) -> bool {
        self.state.borrow().fenced.contains_key(sid)
    }

    pub(super) fn offer_attach(
        state: &mut State,
        message: &Message,
        reference: Option<&Event>,
    ) -> Vec<Waker> {
        let mut wakes = Vec::new();
        state.attach.retain(|_, entry| {
            let Some(queue) = entry.upgrade() else {
                return false;
            };
            let mut queue = queue.borrow_mut();
            match message {
                Message::Session(event) => wakes.extend(queue.offer_session(event, reference)),
                Message::Fleet(value) if queue.fleet => {
                    wakes.extend(queue.push(0, AttachItem::Fleet(value.clone())))
                }
                Message::Fleet(_) => (),
            }
            !queue.closed
        });
        wakes
    }

    pub(super) fn forget_attach(state: &mut State, sid: &str) -> Vec<Waker> {
        state
            .attach
            .values()
            .filter_map(Weak::upgrade)
            .flat_map(|queue| queue.borrow_mut().unwatch(sid))
            .collect()
    }

    pub(super) fn release_attach(state: &mut State, client: &str) -> Vec<Waker> {
        let mut wakes = Vec::new();
        state.attach.retain(|_, entry| {
            let Some(queue) = entry.upgrade() else {
                return false;
            };
            let mut queue = queue.borrow_mut();
            if matches!(&queue.owner, Some(AttachOwner::Lease(id)) if id == client) {
                wakes.extend(queue.close());
            }
            !queue.closed
        });
        wakes
    }

    pub(super) fn has_attach_fleet(state: &State) -> bool {
        state.attach.values().filter_map(Weak::upgrade).any(|q| {
            let q = q.borrow();
            !q.closed && q.fleet
        })
    }

    pub(super) fn has_attach_watcher(state: &State, sid: &str) -> bool {
        state.attach.values().filter_map(Weak::upgrade).any(|q| {
            let q = q.borrow();
            !q.closed && q.watches.contains_key(sid)
        })
    }

    pub(super) fn attach_count(state: &State) -> usize {
        state
            .attach
            .values()
            .filter_map(Weak::upgrade)
            .filter(|q| !q.borrow().closed)
            .count()
    }

    /// Fence a known tree across a host delete. Overlapping deletes own separate references.
    pub fn attach_delete_fence(&self, sids: &[String]) -> AttachDeleteFence {
        let mut state = self.state.borrow_mut();
        for sid in sids {
            let count = state.fenced.entry(sid.clone()).or_default();
            *count = count.saturating_add(1);
        }
        AttachDeleteFence {
            hub: self.clone(),
            sids: sids.to_vec(),
        }
    }
}

pub struct AttachDeleteFence {
    hub: Hub,
    sids: Vec<String>,
}

impl Drop for AttachDeleteFence {
    fn drop(&mut self) {
        let mut state = self.hub.state.borrow_mut();
        for sid in &self.sids {
            let Some(count) = state.fenced.get_mut(sid) else {
                continue;
            };
            *count = count.saturating_sub(1);
            if *count == 0 {
                state.fenced.remove(sid);
            }
        }
    }
}
