use crate::{Caller, Error, Random, integer};
use serde::{Deserialize, Deserializer};
use serde_json::{Map, Value, json};
use std::{
    collections::{BTreeMap, VecDeque},
    sync::{Arc, Mutex, PoisonError},
};

use vis_contract::runtime::{
    FileErrorKind, PageAll, PageAllDoor, PageEnvelope, PageNext, PageNextDoor, PageReply,
    PageReplyNextOffset,
};

#[derive(Clone, Debug)]
pub(crate) struct Replay {
    pub tool: String,
    pub args: Vec<Value>,
    pub options: Map<String, Value>,
}

impl Replay {
    pub(crate) fn new(tool: &str, args: Vec<Value>, options: Map<String, Value>) -> Self {
        Self {
            tool: tool.into(),
            args,
            options,
        }
    }

    pub(crate) fn arg(&self, i: usize) -> &Value {
        self.args.get(i).unwrap_or(&Value::Null)
    }

    pub(crate) fn options_after(&self, count: usize) -> Map<String, Value> {
        let mut options = self.arg(count).as_object().cloned().unwrap_or_default();
        options.extend(self.options.clone());
        options
    }
}

pub(crate) enum Window {
    Value(Value),
    /// The preview of a finished `edit`.
    Edited(String),
    Page(Box<Page>),
}

impl Window {
    pub(crate) const fn text(text: String) -> Self {
        Self::Value(Value::String(text))
    }
}

pub(crate) struct Page {
    pub text: String,
    pub cursor: Option<PageReplyNextOffset>,
    pub next: Option<Replay>,
    pub all: Replay,
    pub data: BTreeMap<String, Value>,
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

/// What a runtime asks of a page token.
#[derive(Clone, Copy, Deserialize)]
pub(crate) enum Door {
    #[serde(rename = "page_next")]
    Next,
    #[serde(rename = "page_all")]
    All,
    #[serde(rename = "page_pages")]
    Pages,
}

#[derive(Deserialize)]
pub(crate) struct PageCall {
    pub door: Door,
    token: String,
    /// A null is not the same as no count.
    #[serde(default, deserialize_with = "present")]
    pub max_pages: Option<Value>,
    /// Only a forged request has it: the host keeps the call.
    #[serde(default, deserialize_with = "present")]
    replay: Option<Value>,
}

fn present<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Value>, D::Error> {
    Value::deserialize(from).map(Some)
}

impl PageCall {
    pub(crate) fn read(request: &Value) -> Result<Self, Error> {
        Self::deserialize(request)
            .ok()
            .filter(|call| call.replay.is_none())
            .ok_or_else(expired)
    }
}

#[derive(Clone, Default)]
pub(crate) struct Pages(Arc<Mutex<VecDeque<Saved>>>);

impl Pages {
    pub(crate) fn seal(
        &self,
        random: &dyn Random,
        caller: &Caller,
        page: Page,
    ) -> Result<Value, Error> {
        let token = random
            .uuid()
            .ok_or_else(|| Error::tool("The host could not make a page token."))?;
        let reply = PageEnvelope {
            vis_page__: PageReply {
                text: page.text,
                next_offset: page.cursor,
                next: page.next.is_some().then(|| PageNext {
                    door: PageNextDoor::PageNext,
                    token: token.clone(),
                }),
                all: PageAll {
                    door: PageAllDoor::PageAll,
                    token: token.clone(),
                },
                data: page.data,
            },
        };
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
        Ok(json!(reply))
    }

    pub(crate) fn admit(&self, caller: &Caller, call: &PageCall) -> Result<Replays, Error> {
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .iter()
            .find(|saved| {
                saved.token == call.token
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
            .ok_or_else(|| {
                Error::file(
                    FileErrorKind::ValueError,
                    "The page count must be positive.",
                )
            }),
    }
}

pub(crate) fn expired() -> Error {
    Error::file(
        FileErrorKind::ValueError,
        "The page is not available in this session. Start the tool again.",
    )
}
