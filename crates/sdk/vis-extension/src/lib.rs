//! Build a dedicated Vis extension worker. The host owns admission and policy.

// A panic here would end a tool call, or a thread of the gateway. Return an error.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

mod base64;
mod error;
pub mod frame;
mod local;
mod macros;
#[cfg(feature = "manifest")]
pub mod manifest;
mod peer;
pub mod services;
mod wire;

use std::{
    collections::{BTreeMap, BTreeSet},
    fmt,
    future::Future,
    pin::Pin,
    rc::Rc,
};

use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::Value;
use vis_contract::worker::Bound;

pub use error::{Error, Fault, Result};
mod host_exec;
pub use host_exec::{ExecOutput, HomeMode, HostExec};
pub use local::{Input, Local, Output, is_contained, serve_local};
pub use peer::{CallContext, serve, serve_on};
#[cfg(feature = "manifest")]
#[doc(hidden)]
pub use schemars;
#[cfg(feature = "macros")]
pub use vis_extension_macros::{ExtensionArgs, tool};

#[doc(hidden)]
pub type Json = Value;
#[doc(hidden)]
pub type HandlerFuture<'a> = Pin<Box<dyn Future<Output = Result<Value>> + 'a>>;
type Handler = Rc<dyn for<'a> Fn(&'a CallContext, Value) -> HandlerFuture<'a>>;

/// Implemented by `#[tool]`. Call arguments are the host's canonical JSON object.
pub trait Tool {
    fn id(&self) -> &'static str;
    fn namespace(&self) -> Option<&'static str> {
        None
    }
    fn call<'a>(&'a self, context: &'a CallContext, arguments: Value) -> HandlerFuture<'a>;
    #[cfg(feature = "manifest")]
    fn declaration(&self) -> Result<Value>;
}

/// A dedicated worker with flat and grouped tools, a fixed prompt and an optional
/// context callback.
#[derive(Default)]
pub struct Extension {
    tools: BTreeMap<String, Rc<dyn Tool>>,
    prompt: Option<String>,
    context: Option<Handler>,
    hooks: BTreeMap<String, Handler>,
    duplicates: BTreeSet<String>,
}

impl fmt::Debug for Extension {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("Extension")
            .field("tools", &self.tools.keys())
            .finish_non_exhaustive()
    }
}

impl Extension {
    pub fn new() -> Self {
        Self::default()
    }

    #[must_use]
    pub fn tool(mut self, tool: impl Tool + 'static) -> Self {
        let id = target(tool.namespace(), tool.id());
        if self.tools.insert(id.clone(), Rc::new(tool)).is_some() {
            self.duplicates.insert(id);
        }
        self
    }

    /// Bind an operation hook declared by ID in the package manifest.
    #[must_use]
    pub fn hook<F>(mut self, id: &str, handler: F) -> Self
    where
        F: for<'a> Fn(&'a CallContext, Value) -> HandlerFuture<'a> + 'static,
    {
        if self.hooks.insert(id.to_owned(), Rc::new(handler)).is_some() {
            self.duplicates.insert(format!("hooks/{id}"));
        }
        self
    }

    /// Sets the fixed prompt. The manifest carries it, so Vis shows it
    /// without starting the worker.
    #[must_use]
    pub fn prompt(mut self, text: impl Into<String>) -> Self {
        self.prompt = Some(text.into());
        self
    }

    /// Registers the `context` callback. Vis calls it before each turn and adds
    /// the text after the fixed prompt. Return `None` to add nothing.
    /// Use `Box::pin(async move { ... })`.
    #[must_use]
    pub fn context<F>(mut self, handler: F) -> Self
    where
        F: for<'a> Fn(
                &'a CallContext,
                ContextFacts,
            ) -> Pin<Box<dyn Future<Output = Result<Option<String>>> + 'a>>
            + 'static,
    {
        let handler = Rc::new(handler);
        self.context = Some(Rc::new(move |context, arguments| {
            let facts = decode_args(arguments);
            let handler = handler.clone();
            Box::pin(async move { context_value(handler(context, facts?).await?) })
        }));
        self
    }

    fn validate(&self) -> Result<()> {
        if !self.duplicates.is_empty()
            || self.tools.len() > 256
            || self.tools.values().any(|tool| {
                !identifier(tool.id()) || tool.namespace().is_some_and(|group| !identifier(group))
            })
            || self
                .tools
                .values()
                .filter_map(|tool| tool.namespace())
                .collect::<BTreeSet<_>>()
                .len()
                > 64
        {
            return Err(Error::Declaration(
                "Expected at most 256 distinct tool identifiers.".into(),
            ));
        }
        if self.hooks.keys().any(|id| !identifier(id)) {
            return Err(Error::Declaration("Expected a hook identifier.".into()));
        }
        // The keys are the IDs that the author gives the tools.
        // ast-grep-ignore: json-read-by-name
        if self.context.is_some() && self.tools.contains_key("context") {
            return Err(Error::Declaration(
                "A context callback and a tool cannot share the same ID.".into(),
            ));
        }
        if self
            .prompt
            .as_ref()
            .is_some_and(|text| text.trim().is_empty() || text.len() > 32_768)
        {
            return Err(Error::Declaration(
                "The prompt must hold text, at most 32 KiB.".into(),
            ));
        }

        Ok(())
    }

    fn bind(&self, declaration: &serde_json::Map<String, Value>) -> Result<Bound> {
        let Declared {
            tools,
            groups,
            hooks,
        } = Declared::deserialize(declaration)
            .map_err(|error| Error::Declaration(format!("Check the declaration: {error}")))?;
        let mut declared: Vec<String> = tools.into_iter().map(|row| row.id).collect();
        for Group { namespace, methods } in groups {
            declared.extend(methods.iter().map(|row| target(Some(&namespace), &row.id)));
        }
        declared.sort_unstable();
        if !self.tools.keys().eq(&declared) {
            return Err(Error::fault(
                "missing-tool",
                "The declared and registered tool sets differ.",
                None,
            ));
        }
        let mut hooks: Vec<String> = hooks.into_iter().map(|row| row.id).collect();
        hooks.sort_unstable();
        if !self.hooks.keys().eq(&hooks) {
            return Err(Error::fault(
                "missing-hook",
                "The declared and registered hook sets differ.",
                None,
            ));
        }
        let mut bound: Vec<_> = self.tools.keys().cloned().collect();
        bound.extend(hooks.iter().map(|id| format!("hooks/{id}")));
        if self.context.is_some() {
            bound.push("context".into());
        }
        Ok(Bound {
            bound,
            grants: None,
        })
    }
}

/// The names that a declaration binds. The host reads its other keys.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Declared {
    tools: Vec<Row>,
    groups: Vec<Group>,
    hooks: Vec<Row>,
}

#[derive(Deserialize)]
struct Group {
    namespace: String,
    #[serde(default)]
    methods: Vec<Row>,
}

/// A tool or a hook.
#[derive(Deserialize)]
struct Row {
    id: String,
}

fn target(namespace: Option<&str>, id: &str) -> String {
    namespace.map_or_else(|| id.into(), |name| format!("{name}.{id}"))
}

fn context_value(text: Option<String>) -> Result<Value> {
    match text {
        Some(text) if text.len() > 16_384 => Err(Error::InvalidResult),
        Some(text) => Ok(Value::String(text)),
        None => Ok(Value::Null),
    }
}

fn identifier(id: &str) -> bool {
    let mut bytes = id.bytes();
    id.len() <= 128
        && bytes
            .next()
            .is_some_and(|ch| ch.is_ascii_alphabetic() || ch == b'_')
        && bytes.all(|ch| ch.is_ascii_alphanumeric() || ch == b'_')
}

/// The session facts that the host gives the context callback.
#[derive(Debug, serde::Deserialize)]
#[non_exhaustive]
pub struct ContextFacts {
    pub cwd: String,
    pub session_root: String,
    pub project_root: String,
    pub session_id: String,
    pub channel: String,
}

#[doc(hidden)]
pub fn decode_args<A: DeserializeOwned>(arguments: Value) -> Result<A> {
    serde_json::from_value(arguments).map_err(|_| Error::BadArguments)
}

#[doc(hidden)]
pub fn encode_result<T: Serialize>(value: T) -> Result<Value> {
    serde_json::to_value(value).map_err(|_| Error::InvalidResult)
}
