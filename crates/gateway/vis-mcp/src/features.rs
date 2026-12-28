//! The client features that a server definition turns on: roots and sampling.

use serde::Serialize;
use serde_json::{Value, json};
use std::{
    future::poll_fn,
    sync::Arc,
    task::{Poll, Waker},
};
use vis_codec::lock::Lock;
use vis_contract::config::McpServer;
use vis_gateway_core::{
    mcp::{
        CallInput, FormAnswer, Root, Sampled,
        rpc::{Answer, Empty, Fault, Message},
    },
    ports::Clock,
};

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

/// What the client tells a server that it can do.
#[derive(Serialize)]
pub(crate) struct Capabilities {
    elicitation: Elicitation,
    #[serde(skip_serializing_if = "Option::is_none")]
    roots: Option<RootEvents>,
    #[serde(skip_serializing_if = "Option::is_none")]
    sampling: Option<Empty>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) extensions: Option<Extensions>,
}

/// Vis shows forms, and it opens no pages for a server.
#[derive(Serialize)]
struct Elicitation {
    form: Empty,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct RootEvents {
    list_changed: bool,
}

#[derive(Serialize)]
pub(crate) struct Extensions {
    #[serde(rename = "io.modelcontextprotocol/tasks")]
    pub(crate) tasks: Empty,
}

/// The client that a server sees.
#[derive(Serialize)]
pub(crate) struct ClientInfo {
    name: &'static str,
    version: &'static str,
}

pub(crate) const CLIENT: ClientInfo = ClientInfo {
    name: "vis",
    version: "0.1.0",
};

/// What Vis answers to a request of a server.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum Given {
    Form(FormAnswer),
    Roots { roots: Vec<Root> },
    Sampled(Sampled),
    Pong(Empty),
}

/// One list for each connection: with calls from two sessions at the same
/// time, the server sees the list of the newest call.
#[derive(Default)]
struct Roots {
    list: Vec<Root>,
    reads: u64,
    waker: Option<Waker>,
}

impl Features {
    /// Roots default to on for a stdio server only: a remote server has no use
    /// for local paths. Sampling defaults to off.
    pub(crate) fn new(spec: &McpServer, clock: Arc<dyn Clock>) -> Arc<Self> {
        let roots = spec.roots.unwrap_or_else(|| spec.stdio().is_some());
        Arc::new(Self {
            roots: roots.then(Lock::default),
            sampling: spec.sampling == Some(true),
            clock,
        })
    }

    pub(crate) fn capabilities(&self) -> Capabilities {
        Capabilities {
            elicitation: Elicitation { form: Empty {} },
            roots: self
                .roots
                .as_ref()
                .map(|_| RootEvents { list_changed: true }),
            sampling: self.sampling.then_some(Empty {}),
            extensions: None,
        }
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

    /// Whether `message` is a request for an input that only a call with a
    /// person can give.
    pub(crate) fn person_input(&self, message: &Message) -> bool {
        let method = message.request().map(|(method, _)| method);
        method == Some(ELICITATION) || method == Some(SAMPLING) && self.sampling
    }

    /// The result of `roots/list`, or `None` when the client has no roots.
    pub(crate) fn read_roots(&self) -> Option<Given> {
        let mut kept = self.roots.as_ref()?.lock();
        kept.reads = kept.reads.wrapping_add(1);
        let roots = kept.list.clone();
        let waker = kept.waker.take();
        drop(kept);
        if let Some(waker) = waker {
            waker.wake();
        }
        Some(Given::Roots { roots })
    }

    /// Keep `list` for the next `roots/list`. When the list changed, the value
    /// says how often the server read the lists before it.
    pub(crate) fn set_roots(&self, list: Vec<Root>) -> Option<u64> {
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
pub(crate) fn refused_sampling() -> Fault {
    Fault::new(-1, "User rejected sampling request")
}

/// The reply of the calling turn to the person input `message`: a form answer
/// for an elicitation, or a model answer that the person allowed.
pub(crate) async fn answer(input: &dyn CallInput, mut message: Message) -> Value {
    let params = message.params.take();
    let (method, id) = message.request().unwrap_or(("", &Value::Null));
    if method == SAMPLING {
        let sampled = if params.is_object() {
            input.sample(params).await.unwrap_or_default()
        } else {
            None
        };
        let sampled = sampled.map(Given::Sampled).ok_or_else(refused_sampling);
        return json!(Answer::new(id.clone(), sampled));
    }
    let answer = input.form(params).await.unwrap_or(FormAnswer::Cancel);
    json!(Answer::new(id.clone(), Ok(Given::Form(answer))))
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_gateway_core::testing::{ManualClock, ready};

    #[test]
    fn a_read_before_the_wait_counts() {
        let clock = Arc::new(ManualClock::default());
        let server = json!({"transport":"stdio","command":"fixture"});
        let server = McpServer::read(&server).expect("a definition");
        let features = Features::new(&server, clock);
        features.read_roots();
        let root = Root {
            uri: "file:///new".into(),
            name: "new".into(),
        };
        let before = features.set_roots(vec![root]).expect("a new list");
        assert_eq!(
            json!(features.read_roots()),
            json!({"roots":[{"uri":"file:///new","name":"new"}]})
        );
        ready(features.await_read(before));
    }
}
