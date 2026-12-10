use crate::{Caller, Error, Random, integer};
use serde_json::{Map, Value, json};
use std::{
    collections::VecDeque,
    sync::{Arc, Mutex, PoisonError},
};

#[derive(Clone, Debug)]
pub(crate) struct Replay {
    pub tool: String,
    pub args: Vec<Value>,
    pub options: Map<String, Value>,
}

impl Replay {
    pub fn new(tool: &str, args: Vec<Value>, options: Map<String, Value>) -> Self {
        Self {
            tool: tool.into(),
            args,
            options,
        }
    }

    pub fn arg(&self, i: usize) -> &Value {
        self.args.get(i).unwrap_or(&Value::Null)
    }

    pub fn options_after(&self, count: usize) -> Map<String, Value> {
        let mut options = self.arg(count).as_object().cloned().unwrap_or_default();
        options.extend(self.options.clone());
        options
    }
}

pub(crate) enum Window {
    Value(Value),
    Page(Box<Page>),
}

pub(crate) struct Page {
    pub text: String,
    pub cursor: Value,
    pub next: Option<Replay>,
    pub all: Replay,
    pub data: Value,
}

struct Saved {
    token: String,
    owner: String,
    namespace: vis_guest::Namespace,
    replay: Replays,
}

#[derive(Clone)]
pub(crate) struct Replays {
    pub next: Option<Replay>,
    pub all: Replay,
}

#[derive(Clone, Default)]
pub(crate) struct Pages(Arc<Mutex<VecDeque<Saved>>>);

impl Pages {
    pub fn seal(&self, random: &dyn Random, caller: &Caller, page: Page) -> Result<Value, Error> {
        let token = random
            .uuid()
            .ok_or_else(|| Error::tool("The host could not make a page token."))?;
        let next = page
            .next
            .is_some()
            .then(|| json!({"door":"page_next", "token":token}));
        let all = json!({"door":"page_all", "token":token});
        let mut saved = self.0.lock().unwrap_or_else(PoisonError::into_inner);
        if saved.iter().any(|entry| entry.token == token) {
            return Err(Error::tool("The host could not make a page token."));
        }
        if saved.len() == 256 {
            saved.pop_front();
        }
        saved.push_back(Saved {
            token,
            owner: caller.session.clone(),
            namespace: caller.namespace.clone(),
            replay: Replays {
                next: page.next,
                all: page.all,
            },
        });
        drop(saved);
        Ok(
            json!({"__vis_page__":{"text":page.text,"next_offset":page.cursor,"next":next,"all":all,"data":page.data}}),
        )
    }

    pub fn admit(&self, caller: &Caller, request: &Value) -> Result<Replays, Error> {
        if request.get("replay").is_some() {
            return Err(expired());
        }
        let token = request["token"].as_str().ok_or_else(expired)?;
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .iter()
            .find(|saved| {
                saved.token == token
                    && saved.owner == caller.session
                    && saved.namespace == caller.namespace
            })
            .map(|saved| saved.replay.clone())
            .ok_or_else(expired)
    }
}

pub(crate) fn page_count(value: Option<&Value>) -> Result<Option<usize>, Error> {
    match value {
        None | Some(Value::Null) => Ok(None),
        Some(value) => integer(value)
            .filter(|s| *s != "0")
            .map(|s| Some(s.parse().unwrap_or(usize::MAX)))
            .ok_or_else(|| Error::file("ValueError", "The page count must be positive.")),
    }
}

pub(crate) fn expired() -> Error {
    Error::file(
        "ValueError",
        "The page is not available in this session. Start the tool again.",
    )
}
