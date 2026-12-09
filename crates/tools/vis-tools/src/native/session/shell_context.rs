use super::{ActorCall, Command, Dispatcher};
use serde_json::{Map, Value, json};
use std::{
    collections::BTreeMap,
    sync::{
        Arc, Mutex, PoisonError,
        atomic::{AtomicU64, Ordering},
        mpsc,
    },
};
use vis_core::{ApiError, services::WorkCall};

static OWNERS: AtomicU64 = AtomicU64::new(0);
const MAX_ENTRIES: usize = 16;

#[derive(Debug, Default)]
struct Session {
    owners: BTreeMap<u64, mpsc::Sender<Command>>,
    current: Map<String, Value>,
    finished: Vec<Value>,
}

/// The session view outlives individual shell actors, including a reaped worker.
#[derive(Clone, Debug, Default)]
pub struct ShellContext(Arc<Mutex<BTreeMap<String, Session>>>);

pub(super) struct Registration {
    context: ShellContext,
    session: String,
    owner: u64,
}

impl ShellContext {
    pub(super) fn register(&self, session: &str, sender: &mpsc::Sender<Command>) -> Registration {
        let owner = OWNERS.fetch_add(1, Ordering::Relaxed);
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .entry(session.into())
            .or_default()
            .owners
            .insert(owner, sender.clone());
        Registration {
            context: self.clone(),
            session: session.into(),
            owner,
        }
    }

    fn owners(&self, session: &str) -> Vec<mpsc::Sender<Command>> {
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .get(session)
            .map(|state| state.owners.values().cloned().collect())
            .unwrap_or_default()
    }

    pub async fn owner_ended(&self, session: &str) -> Result<Value, ApiError> {
        for owner in self.owners(session) {
            match Dispatcher::ask(&owner, ActorCall::Work(WorkCall::OwnerEnded)).await {
                // A closing actor settles its own tasks before it unregisters.
                Err(error) if error.status != 503 => return Err(error),
                _ => (),
            }
        }
        Ok(json!({}))
    }

    pub async fn refresh(&self, session: &str) -> Value {
        let mut running = Vec::new();
        for owner in self.owners(session) {
            if let Ok(mut view) =
                Dispatcher::ask(&owner, ActorCall::Work(WorkCall::SessionShells)).await
                && let Some(rows) = view["running"].as_array_mut()
            {
                running.append(rows);
            }
        }
        let current = project(running);
        let mut sessions = self.0.lock().unwrap_or_else(PoisonError::into_inner);
        let result = if let Some(state) = sessions.get_mut(session) {
            let previous = std::mem::replace(&mut state.current, current.clone());
            let finished = std::mem::take(&mut state.finished);
            json!({"shells":current,"previous":previous,"finished":finished})
        } else {
            json!({"shells":{},"previous":{},"finished":[]})
        };
        if sessions.get(session).is_some_and(Session::empty) {
            sessions.remove(session);
        }
        result
    }

    pub fn current(&self, session: &str) -> Value {
        let sessions = self.0.lock().unwrap_or_else(PoisonError::into_inner);
        Value::Object(
            sessions
                .get(session)
                .map(|state| state.current.clone())
                .unwrap_or_default(),
        )
    }
}

impl Session {
    fn empty(&self) -> bool {
        self.owners.is_empty() && self.current.is_empty() && self.finished.is_empty()
    }
}

impl Registration {
    pub(super) fn keep_finished(&self, view: &mut Value) {
        if let Some(rows) = view["finished"]
            .as_array_mut()
            .filter(|rows| !rows.is_empty())
            && let Some(session) = self
                .context
                .0
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .get_mut(&self.session)
        {
            session.finished.append(rows);
        }
    }
}

impl Drop for Registration {
    fn drop(&mut self) {
        let mut sessions = self
            .context
            .0
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        if let Some(session) = sessions.get_mut(&self.session) {
            session.owners.remove(&self.owner);
            if session.empty() {
                sessions.remove(&self.session);
            }
        }
    }
}

fn project(mut running: Vec<Value>) -> Map<String, Value> {
    running.sort_by_key(|item| {
        (
            item["row"]["started_at"].as_u64(),
            item["id"]
                .as_str()
                .and_then(|id| id.strip_prefix('t')?.parse::<u64>().ok()),
        )
    });
    let mut shells = Map::new();
    let mut more = Vec::new();
    for (index, mut item) in running.into_iter().rev().enumerate() {
        if let Some(id) = item["id"].as_str().map(str::to_owned) {
            if index < MAX_ENTRIES {
                shells.insert(id, item["row"].take());
            } else {
                more.push(json!({"id":id,"log_path":item["row"]["log_path"].take()}));
            }
        }
    }
    if !more.is_empty() {
        shells.insert("_more".into(), json!({"count":more.len(),"items":more}));
    }
    shells
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dropped_actor_keeps_one_final_notice_for_its_session() {
        use std::{
            future::Future,
            pin::pin,
            task::{Context, Poll, Waker},
        };
        let registry = ShellContext::default();
        let (sender, _) = mpsc::channel();
        let registration = registry.register("s", &sender);
        let row = json!({"id":"t1","exit":143,"log_path":"log","tail":"end"});
        registry
            .0
            .lock()
            .unwrap()
            .get_mut("s")
            .unwrap()
            .current
            .insert("t1".into(), json!({}));
        registration.keep_finished(&mut json!({"finished":[row]}));
        drop(registration);
        let snapshot = |session: &str| match pin!(registry.refresh(session))
            .poll(&mut Context::from_waker(Waker::noop()))
        {
            Poll::Ready(value) => value,
            Poll::Pending => panic!("a released actor has no work to wait for"),
        };
        assert_eq!(snapshot("other")["finished"], json!([]));
        let result = snapshot("s");
        assert_eq!(result["shells"], json!({}));
        assert_eq!(result["previous"], json!({"t1":{}}));
        assert_eq!(result["finished"], json!([row]));
        assert_eq!(snapshot("s")["finished"], json!([]));
    }

    #[test]
    fn newest_sixteen_survive_and_overflow_is_small() {
        let rows: Vec<_> = (1..=18).map(|id| {
            json!({"id":format!("t{id}"),"row":{"started_at":42,"log_path":"log","command":"test"}})
        }).collect();
        let view = project(rows.clone());
        assert_eq!(view.len(), MAX_ENTRIES + 1);
        assert!(view.contains_key("t18"));
        assert!(!view.contains_key("t2"));
        assert_eq!(
            view["_more"],
            json!({"count":2,"items":[
                {"id":"t2","log_path":"log"},{"id":"t1","log_path":"log"},
            ]})
        );
        // t18 exited. Remove it before choosing the sixteen so t2 can move up.
        let view = project(rows.into_iter().take(17).collect());
        assert!(view.contains_key("t2"));
        assert_eq!(view["_more"]["count"], 1);
    }
}
