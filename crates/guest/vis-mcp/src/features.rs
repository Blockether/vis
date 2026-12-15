//! The client features that a server definition turns on: roots and sampling.

use serde_json::{Value, json};
use std::{
    cell::{Cell, RefCell},
    future::poll_fn,
    rc::Rc,
    task::{Poll, Waker},
};
use vis_gateway_core::{mcp::CallInput, ports::Clock};

/// How long a call waits for a server to read roots that changed.
const ROOTS_GRACE_MS: u64 = 500;

pub(crate) const ELICITATION: &str = "elicitation/create";
pub(crate) const ROOTS: &str = "roots/list";
pub(crate) const SAMPLING: &str = "sampling/createMessage";

pub(crate) struct Features {
    roots: Option<Roots>,
    sampling: bool,
    clock: Rc<dyn Clock>,
}

/// One list for each connection: with calls from two sessions at the same
/// time, the server sees the list of the newest call.
#[derive(Default)]
struct Roots {
    list: RefCell<Vec<Value>>,
    reads: Cell<u64>,
    waker: RefCell<Option<Waker>>,
}

impl Features {
    /// Roots default to on for a stdio server only: a remote server has no use
    /// for local paths. Sampling defaults to off.
    pub(crate) fn new(spec: &Value, clock: Rc<dyn Clock>) -> Rc<Self> {
        let option = |key: &str, default: bool| match spec.get(key) {
            None | Some(Value::Null) => default,
            Some(value) => *value == true,
        };
        let stdio = spec.get("transport").and_then(Value::as_str) == Some("stdio");
        Rc::new(Self {
            roots: option("roots", stdio).then(Roots::default),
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
        let roots = self.roots.as_ref()?;
        roots.reads.set(roots.reads.get().saturating_add(1));
        if let Some(waker) = roots.waker.borrow_mut().take() {
            waker.wake();
        }
        Some(json!({"roots":roots.list.borrow().clone()}))
    }

    /// Keep `list` for the next `roots/list`. The value says whether the list
    /// changed and whether the server read the old list before.
    pub(crate) fn set_roots(&self, list: Vec<Value>) -> Option<bool> {
        let roots = self.roots.as_ref()?;
        if *roots.list.borrow() == list {
            return None;
        }
        *roots.list.borrow_mut() = list;
        Some(roots.reads.get() > 0)
    }

    /// Give a server that read the old list a short time to read it again.
    pub(crate) async fn await_read(&self) {
        let Some(roots) = self.roots.as_ref() else {
            return;
        };
        let before = roots.reads.get();
        let mut timer = self.clock.sleep(ROOTS_GRACE_MS);
        poll_fn(|cx| {
            if roots.reads.get() != before || timer.as_mut().poll(cx).is_ready() {
                roots.waker.borrow_mut().take();
                return Poll::Ready(());
            }
            *roots.waker.borrow_mut() = Some(cx.waker().clone());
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
