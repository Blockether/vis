//! The gateway thread binds workers. Only callback threads wait for a build.
use super::{CallId, CallbackCancel, HostFailure, Services, Value, json};
use std::{
    cell::RefCell,
    path::{Path, PathBuf},
    rc,
    sync::{Arc, Condvar, Mutex, PoisonError, Weak},
    time::{Duration, Instant},
};
use vis_gateway_core::Gateway;
use vis_policy::Policy;

type Registry = Vec<(rc::Weak<Gateway>, Weak<Queue>)>;
thread_local! { static QUEUES: RefCell<Registry> = const { RefCell::new(Vec::new()) }; }

struct Queue {
    root: PathBuf,
    policy: Policy,
    journal: super::history::Journal,
    schedule: Arc<Schedule>,
}

struct Schedule {
    checkout: PathBuf,
    state: Mutex<State>,
    changed: Condvar,
}

#[derive(Default)]
struct State {
    next: u64,
    workers: std::collections::BTreeSet<u64>,
    active: Option<Key>,
    waiting: Vec<(Key, bool)>,
    burst: usize,
}

impl State {
    /// Keep arrival order within each class. After three overtakes, run a build.
    fn next_position(&self) -> usize {
        let prefer_fast = self.burst < 3;
        self.waiting
            .iter()
            .position(|(_, fast)| *fast == prefer_fast)
            .unwrap_or(0)
    }

    fn start(&mut self, pos: usize) {
        let (key, fast) = self.waiting.remove(pos);
        self.burst = if fast && self.waiting.iter().any(|(_, fast)| !fast) {
            self.burst.saturating_add(1)
        } else {
            0
        };
        self.active = Some(key);
    }
}

/// Never look for a common checkout above an explicit grant. A nested Git
/// checkout has its own queue, even when both trees have the same grants.
fn checkout<'a>(root: &'a Path, policy: &Policy) -> &'a Path {
    let roots = || policy.read_only.iter().chain(&policy.read_write);
    if policy.deny_read.is_empty() && roots().any(|p| root != p && root.starts_with(p)) {
        for dir in root
            .ancestors()
            .take_while(|dir| roots().any(|p| dir.starts_with(p)))
        {
            match dir.join(".git").symlink_metadata() {
                Ok(_) => return dir,
                Err(e) if e.kind() == std::io::ErrorKind::NotFound => (),
                Err(_) => break,
            }
        }
    }
    root
}

#[derive(Clone, PartialEq, Eq)]
struct Key(u64, String);

pub(super) struct Worker {
    queue: Arc<Queue>,
    id: u64,
}

impl Services {
    pub(in super::super) fn with_language(
        mut self,
        host: &super::super::HostContext,
        root: Option<&Path>,
        policy: &Policy,
        discovered: bool,
    ) -> Self {
        if !discovered
            && !host.session.is_empty()
            && host.gateway.strong_count() > 0
            && let Some(root) = root
        {
            self.language = Worker::bind(&host.gateway, root, policy);
        }
        self
    }
}

impl Worker {
    fn bind(gateway: &rc::Weak<Gateway>, root: &Path, policy: &Policy) -> Option<Self> {
        if !policy.enabled
            || !policy
                .read_only
                .iter()
                .chain(&policy.read_write)
                .any(|p| p == root)
        {
            return None;
        }
        let checkout = checkout(root, policy);
        let queue = QUEUES.with_borrow_mut(|entries| {
            entries.retain(|(_, q)| q.strong_count() > 0);
            let mut matching = entries
                .iter()
                .filter(|(owner, _)| owner.ptr_eq(gateway))
                .filter_map(|(_, weak)| weak.upgrade())
                .filter(|queue| queue.policy == *policy && queue.schedule.checkout == checkout);
            let mut schedule = None;
            let existing = matching.find(|queue| {
                schedule = Some(queue.schedule.clone());
                queue.root == root
            });
            if let Some(queue) = existing {
                return queue;
            }
            let queue = Arc::new(Queue {
                root: root.to_owned(),
                policy: policy.clone(),
                journal: Default::default(),
                schedule: schedule.unwrap_or_else(|| {
                    Arc::new(Schedule {
                        checkout: checkout.to_owned(),
                        state: Mutex::default(),
                        changed: Condvar::new(),
                    })
                }),
            });
            entries.push((gateway.clone(), Arc::downgrade(&queue)));
            queue
        });
        let id = {
            let mut state = queue.schedule.state.lock().ok()?;
            state.next = state.next.checked_add(1)?;
            state.next
        };
        Some(Self { queue, id })
    }

    fn register(&self) {
        self.queue
            .schedule
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .workers
            .insert(self.id);
    }

    pub(super) fn changes(&self, since: Option<&str>) -> Value {
        self.register();
        self.queue.journal.changes(&self.queue.root, since)
    }

    pub(super) fn affected(
        &self,
        payload: &Value,
        cancel: &CallbackCancel,
    ) -> Result<Value, HostFailure> {
        match payload {
            Value::Null => Ok(self.changes(None)),
            Value::String(token) if token.len() <= 64 => Ok(self.changes(Some(token))),
            Value::Object(args) if args.len() == 2 => {
                let since = args
                    .get("since")
                    .and_then(Value::as_str)
                    .filter(|s| s.len() <= 64)
                    .ok_or(HostFailure)?;
                let ms = args
                    .get("wait_ms")
                    .and_then(Value::as_u64)
                    .filter(|n| *n <= 30_000)
                    .ok_or(HostFailure)?;
                self.register();
                self.queue
                    .journal
                    .wait(&self.queue.root, since, ms, cancel)
                    .ok_or(HostFailure)
            }
            Value::String(_)
            | Value::Object(_)
            | Value::Bool(_)
            | Value::Number(_)
            | Value::Array(_) => Err(HostFailure),
        }
    }

    pub(super) fn close(&self, call: Option<&CallId>) {
        let mut state = self
            .queue
            .schedule
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        let owned = |key: &Key| key.0 == self.id && call.is_none_or(|id| id.0 == key.1);
        state.active.take_if(|key| owned(key));
        state.waiting.retain(|(key, _)| !owned(key));
        if call.is_none() {
            state.workers.remove(&self.id);
        }
        self.queue.schedule.changed.notify_all();
    }

    pub(super) fn build(
        &self,
        call: &CallId,
        op: &str,
        cancel: &CallbackCancel,
    ) -> Result<Value, HostFailure> {
        self.build_with_timeout(call, op, cancel, Duration::from_secs(120))
    }

    fn build_with_timeout(
        &self,
        call: &CallId,
        op: &str,
        cancel: &CallbackCancel,
        timeout: Duration,
    ) -> Result<Value, HostFailure> {
        if op == "release" {
            self.close(Some(call));
            return Ok(Value::Null);
        }
        let start = Instant::now();
        let schedule = &self.queue.schedule;
        let mut state = schedule.state.lock().map_err(|_| HostFailure)?;
        if cancel.is_cancelled() {
            return Err(HostFailure);
        }
        let interactive = match op {
            "status" => {
                state.workers.insert(self.id);
                return Ok(
                    json!({"active":state.active.is_some(),"waiting":state.waiting.len(),"workers":state.workers.len()}),
                );
            }
            "interactive" => true,
            "acquire" => false,
            _ => return Err(HostFailure),
        };
        state.workers.insert(self.id);
        let key = Key(self.id, call.0.clone());
        if state.active.as_ref() == Some(&key) {
            return Ok(Value::Null);
        }
        if state.waiting.iter().any(|(k, _)| *k == key) {
            return Err(HostFailure);
        }
        state.waiting.push((key.clone(), interactive));
        loop {
            let pos = state
                .waiting
                .iter()
                .position(|(k, _)| *k == key)
                .ok_or(HostFailure)?;
            let remaining = timeout.saturating_sub(start.elapsed());
            if cancel.is_cancelled() || remaining.is_zero() {
                state.waiting.remove(pos);
                schedule.changed.notify_all();
                return Err(HostFailure);
            }
            if state.active.is_none() && pos == state.next_position() {
                state.start(pos);
                return Ok(Value::Null);
            }
            state = schedule
                .changed
                .wait_timeout(state, remaining.min(Duration::from_millis(100)))
                .map_err(|_| HostFailure)?
                .0;
        }
    }
}

impl Drop for Worker {
    fn drop(&mut self) {
        self.close(None);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn language_queue_counts_workers_before_their_first_build() {
        let root = Path::new("/project");
        let gateway = rc::Weak::new();
        let policy = Policy {
            enabled: true,
            read_only: vec![root.into()],
            ..Policy::default()
        };
        let observer = Worker::bind(&gateway, root, &policy).unwrap();
        let live = Worker::bind(&gateway, root, &policy).unwrap();
        let status = || {
            observer
                .build(
                    &CallId("status".into()),
                    "status",
                    &CallbackCancel::default(),
                )
                .unwrap()
        };
        live.changes(None);
        assert_eq!(status()["workers"], 2);
        live.close(None);
        assert_eq!(status()["workers"], 1);
    }

    #[test]
    fn language_queue_shares_only_the_checkout_with_matching_grants() {
        let base = std::env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(format!("vis-queue-{}", std::process::id()));
        std::fs::create_dir(&base).unwrap();
        let child = base.join("child");
        let nested = base.join("nested");
        std::fs::create_dir(base.join(".git")).unwrap();
        std::fs::create_dir(&child).unwrap();
        std::fs::create_dir_all(nested.join(".git")).unwrap();
        let gateway = rc::Weak::new();
        let mut policy = Policy {
            enabled: true,
            read_only: vec![base.clone(), child.clone(), nested.clone()],
            ..Policy::default()
        };
        let first = Worker::bind(&gateway, &base, &policy).unwrap();
        let next = Worker::bind(&gateway, &child, &policy).unwrap();
        let isolated = Worker::bind(&gateway, &nested, &policy).unwrap();
        policy.read_only.remove(0);
        let narrow = Worker::bind(&gateway, &child, &policy).unwrap();
        std::fs::remove_dir_all(&base).unwrap();
        let call = CallId("build".into());
        let token = CallbackCancel::default();
        first.build(&call, "acquire", &token).unwrap();
        let status = |worker: &Worker| worker.build(&call, "status", &token).unwrap();
        assert_eq!(status(&next)["active"], true);
        assert_eq!(status(&isolated)["active"], false);
        assert_eq!(status(&narrow)["active"], false);
        assert_ne!(first.queue.root, next.queue.root);
    }

    #[test]
    fn language_queue_caps_interactive_bursts_and_preserves_fifo() {
        let mut state = State::default();
        let push = |state: &mut State, id, fast| state.waiting.push((Key(id, String::new()), fast));
        push(&mut state, 0, false);
        push(&mut state, 1, false);
        for id in 2..7 {
            push(&mut state, id, true);
        }
        let mut order = Vec::new();
        while !state.waiting.is_empty() {
            let pos = state.next_position();
            state.start(pos);
            order.push(state.active.take().unwrap().0);
        }
        assert_eq!(order, [2, 3, 4, 0, 5, 6, 1]);
    }

    #[test]
    fn language_queue_timeout_leaves_the_owner_in_place() {
        let root = Path::new("/project");
        let gateway = rc::Weak::new();
        let policy = Policy {
            enabled: true,
            read_only: vec![root.into()],
            ..Policy::default()
        };
        let owner = Worker::bind(&gateway, root, &policy).unwrap();
        let waiter = Worker::bind(&gateway, root, &policy).unwrap();
        let call = CallId("build".into());
        let token = CallbackCancel::default();
        owner.build(&call, "acquire", &token).unwrap();
        assert!(
            waiter
                .build_with_timeout(&call, "interactive", &token, Duration::from_millis(5))
                .is_err()
        );
        assert_eq!(
            owner.build(&call, "status", &token).unwrap(),
            json!({"active":true,"waiting":0,"workers":2})
        );
        owner.close(None);
        waiter.build(&call, "acquire", &token).unwrap();
    }

    #[test]
    fn language_queue_scopes_workers_and_prioritizes_interactive_calls() {
        let root = Path::new("/project");
        let gateway = rc::Weak::new();
        let mut policy = Policy {
            enabled: true,
            ..Policy::default()
        };
        assert!(Worker::bind(&gateway, root, &policy).is_none());
        policy.read_only.push(root.into());
        let bind = || Worker::bind(&gateway, root, &policy).unwrap();
        let first = bind();
        let next = bind();
        let fast = bind();
        let call = CallId("same".into());
        let token = CallbackCancel::default();
        let status = || first.build(&call, "status", &token).unwrap();
        let wait_for = |n: usize| {
            let start = std::time::Instant::now();
            while status()["waiting"] != n {
                assert!(start.elapsed() < Duration::from_secs(5));
                std::thread::yield_now();
            }
        };
        assert!(first.build(&call, "bogus", &token).is_err());
        first.build(&call, "acquire", &token).unwrap();
        first.build(&call, "interactive", &token).unwrap();
        next.close(Some(&call));
        assert_eq!(status()["active"], true);
        let mut other = policy.clone();
        other.read_only.push("/other".into());
        let isolated = Worker::bind(&gateway, root, &other).unwrap();
        assert_eq!(
            isolated.build(&call, "status", &token).unwrap()["active"],
            false
        );
        let stop = CallbackCancel::default();
        std::thread::scope(|s| {
            let cancelled = s.spawn(|| next.build(&call, "acquire", &stop));
            wait_for(1);
            stop.cancel();
            assert!(cancelled.join().unwrap().is_err());
            let slow = s.spawn(|| next.build(&call, "acquire", &token));
            wait_for(1);
            let urgent = s.spawn(|| fast.build(&call, "interactive", &token));
            wait_for(2);
            let snapshot = status();
            assert_eq!(snapshot, json!({"workers":3,"waiting":2,"active":true}));
            vis_testkit::assert_schema(
                "extension-host",
                "language-build_service",
                &json!({"payload":"status","result":snapshot}),
            );
            first.close(Some(&call));
            urgent.join().unwrap().unwrap();
            assert_eq!(status()["waiting"], 1);
            fast.close(None);
            slow.join().unwrap().unwrap();
        });
        drop(next);
        assert_eq!(status(), json!({"workers":1,"waiting":0,"active":false}));
    }
}
