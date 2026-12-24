//! The client features that a server definition turns on: roots and sampling.

use serde_json::{Value, json};
use std::{
    future::poll_fn,
    sync::Arc,
    task::{Poll, Waker},
};
use vis_codec::lock::Lock;
use vis_gateway_core::{mcp::CallInput, ports::Clock};

/// How long a call waits for a server to read roots that changed.
const ROOTS_GRACE_MS: u64 = 500;

pub(crate) const ELICITATION: &str = "elicitation/create";
pub(crate) const ROOTS: &str = "roots/list";
pub(crate) const SAMPLING: &str = "sampling/createMessage";

pub(crate) struct Features {
    roots: Option<Lock<Roots>>,
    sampling: bool,
    clock: Arc<dyn Clock>,
}

/// One list for each connection: with calls from two sessions at the same
/// time, the server sees the list of the newest call.
#[derive(Default)]
struct Roots {
    list: Vec<Value>,
    reads: u64,
    waker: Option<Waker>,
}

impl Features {
    /// Roots default to on for a stdio server only: a remote server has no use
    /// for local paths. Sampling defaults to off.
    pub(crate) fn new(spec: &Value, clock: Arc<dyn Clock>) -> Arc<Self> {
        let option = |key: &str, default: bool| match spec.get(key) {
            None | Some(Value::Null) => default,
            Some(value) => *value == true,
        };
        let stdio = spec.get("transport").and_then(Value::as_str) == Some("stdio");
        Arc::new(Self {
            roots: option("roots", stdio).then(Lock::default),
            sampling: option("sampling", false),
            clock,
        })
    }

    pub(crate) fn capabilities(&self) -> Value {
        let mut capabilities = json!({"elicitation":{"form":{}}});
        if let Some(fields) = capabilities.as_object_mut() {
            if self.roots.is_some() {
                fields.insert("roots".into(), json!({"listChanged":true}));
            }
            if self.sampling {
                fields.insert("sampling".into(), json!({}));
            }
        }
        capabilities
    }

    /// Whether the client declared the input request `method`.
    pub(crate) fn declares(&self, method: &str) -> bool {
        match method {
            ELICITATION => true,
            ROOTS => self.roots.is_some(),
            SAMPLING => self.sampling,
            _ => false,
        }
    }

    /// Whether `frame` is a request for an input that only a call with a
    /// person can give.
    pub(crate) fn person_input(&self, frame: &Value) -> bool {
        frame.get("jsonrpc").and_then(Value::as_str) == Some("2.0")
            && frame
                .get("method")
                .and_then(Value::as_str)
                .is_some_and(|method| method == ELICITATION || method == SAMPLING && self.sampling)
            && frame
                .get("id")
                .is_some_and(|id| id.is_string() || id.is_number())
    }

    /// The result of `roots/list`, or `None` when the client has no roots.
    pub(crate) fn read_roots(&self) -> Option<Value> {
        let mut roots = self.roots.as_ref()?.lock();
        roots.reads = roots.reads.wrapping_add(1);
        let list = roots.list.clone();
        let waker = roots.waker.take();
        drop(roots);
        if let Some(waker) = waker {
            waker.wake();
        }
        Some(json!({"roots":list}))
    }

    /// Keep `list` for the next `roots/list`. When the list changed, the value
    /// says how often the server read the lists before it.
    pub(crate) fn set_roots(&self, list: Vec<Value>) -> Option<u64> {
        let mut roots = self.roots.as_ref()?.lock();
        if roots.list == list {
            return None;
        }
        roots.list = list;
        Some(roots.reads)
    }

    /// Give the server a short time to read the list that `set_roots` kept
    /// after `before` reads.
    pub(crate) async fn await_read(&self, before: u64) {
        let Some(roots) = self.roots.as_ref() else {
            return;
        };
        let mut timer = self.clock.sleep(ROOTS_GRACE_MS);
        poll_fn(|cx| {
            let is_late = timer.as_mut().poll(cx).is_ready();
            let mut roots = roots.lock();
            if is_late || roots.reads != before {
                roots.waker = None;
                return Poll::Ready(());
            }
            roots.waker = Some(cx.waker().clone());
            Poll::Pending
        })
        .await;
    }
}

/// The refusal of a sampling request that no person allowed.
pub(crate) fn refused_sampling(id: &Value) -> Value {
    json!({"jsonrpc":"2.0","id":id,"error":{"code":-1,"message":"User rejected sampling request"}})
}

/// The reply of the calling turn to the person input `frame`: a form answer
/// for an elicitation, or a model answer that the person allowed.
pub(crate) async fn answer(input: &dyn CallInput, mut frame: Value) -> Value {
    let id = frame.get("id").cloned().unwrap_or_default();
    let params = frame.get_mut("params").map(Value::take).unwrap_or_default();
    if frame.get("method").and_then(Value::as_str) == Some(SAMPLING) {
        let result = if params.is_object() {
            input.sample(params).await.unwrap_or_default()
        } else {
            Value::Null
        };
        return if result.is_object() {
            json!({"jsonrpc":"2.0","id":id,"result":result})
        } else {
            refused_sampling(&id)
        };
    }
    let mut answer = input
        .form(params)
        .await
        .unwrap_or_else(|_| json!({"action":"cancel"}));
    if !matches!(
        answer.get("action").and_then(Value::as_str),
        Some("accept" | "decline" | "cancel")
    ) {
        answer = json!({"action":"cancel"});
    }
    json!({"jsonrpc":"2.0","id":id,"result":answer})
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_gateway_core::testing::{ManualClock, ready};

    #[test]
    fn a_read_before_the_wait_counts() {
        let clock = Arc::new(ManualClock::default());
        let features = Features::new(&json!({"transport":"stdio"}), clock);
        features.read_roots();
        let before = features.set_roots(vec![json!("new")]).expect("a new list");
        assert_eq!(features.read_roots(), Some(json!({"roots":["new"]})));
        ready(features.await_read(before));
    }
}
