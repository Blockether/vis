//! The gateway thread binds workers. Only callback threads wait for a build.
use super::{CallId, CallbackCancel, HostFailure, Services, Value, json};
use std::{
    cell::RefCell,
    path::{Path, PathBuf},
    rc,
    sync::{Arc, Condvar, Mutex, PoisonError, Weak},
    time::Duration,
};
use vis_gateway_core::Gateway;
use vis_policy::Policy;

type Registry = Vec<(rc::Weak<Gateway>, Weak<Queue>)>;
thread_local! { static QUEUES: RefCell<Registry> = const { RefCell::new(Vec::new()) }; }

struct Queue {
    root: PathBuf,
    policy: Policy,
    state: Mutex<State>,
    changed: Condvar,
}

#[derive(Default)]
struct State {
    next: u64,
    workers: std::collections::BTreeSet<u64>,
    active: Option<Key>,
    waiting: Vec<(Key, bool)>,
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
        let queue = QUEUES.with_borrow_mut(|entries| {
            entries.retain(|(_, q)| q.strong_count() > 0);
            let existing = entries
                .iter()
                .filter(|(owner, _)| owner.ptr_eq(gateway))
                .filter_map(|(_, weak)| weak.upgrade())
                .find(|queue| queue.root == root && queue.policy == *policy);
            if let Some(queue) = existing {
                return queue;
            }
            let queue = Arc::new(Queue {
                root: root.to_owned(),
                policy: policy.clone(),
                state: Mutex::default(),
                changed: Condvar::new(),
            });
            entries.push((gateway.clone(), Arc::downgrade(&queue)));
            queue
        });
        let id = {
            let mut state = queue.state.lock().ok()?;
            state.next = state.next.checked_add(1)?;
            state.next
        };
        Some(Self { queue, id })
    }

    pub(super) fn changes(&self) -> Value {
        crate::review::language_changes(&self.queue.root)
    }

    pub(super) fn close(&self, call: Option<&CallId>) {
        let mut state = self
            .queue
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        let owned = |key: &Key| key.0 == self.id && call.is_none_or(|id| id.0 == key.1);
        state.active.take_if(|key| owned(key));
        state.waiting.retain(|(key, _)| !owned(key));
        if call.is_none() {
            state.workers.remove(&self.id);
        }
        self.queue.changed.notify_all();
    }

    pub(super) fn build(
        &self,
        call: &CallId,
        op: &str,
        cancel: &CallbackCancel,
    ) -> Result<Value, HostFailure> {
        if op == "release" {
            self.close(Some(call));
            return Ok(Value::Null);
        }
        let mut state = self.queue.state.lock().map_err(|_| HostFailure)?;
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
        let index = if interactive {
            state.waiting.partition_point(|(_, priority)| *priority)
        } else {
            state.waiting.len()
        };
        state.waiting.insert(index, (key.clone(), interactive));
        loop {
            let pos = state
                .waiting
                .iter()
                .position(|(k, _)| *k == key)
                .ok_or(HostFailure)?;
            if cancel.is_cancelled() {
                state.waiting.remove(pos);
                self.queue.changed.notify_all();
                return Err(HostFailure);
            }
            if state.active.is_none() && pos == 0 {
                state.waiting.remove(0);
                state.active = Some(key);
                return Ok(Value::Null);
            }
            state = self
                .queue
                .changed
                .wait_timeout(state, Duration::from_millis(100))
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
