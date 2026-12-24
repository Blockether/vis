//! The parts of the native Clojure extension that do not need a host.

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

pub mod answer;
pub mod bridge;
pub mod declaration;
pub mod jvm;
pub mod map;
pub mod request;
pub mod tools;
pub mod wire;
use declaration::Row;
use serde_json::{Map, Value};
use vis_extension::{CallContext, Extension, HandlerFuture, Result, Tool, manifest};

/// The namespace every Clojure tool answers under.
const NAMESPACE: &str = "clj";

/// One declared tool: its row of `tools.json`, and the call behind it.
struct CljTool {
    row: &'static Row,
}

impl Tool for CljTool {
    fn namespace(&self) -> Option<&'static str> {
        Some(NAMESPACE)
    }

    fn id(&self) -> &'static str {
        &self.row.id
    }

    fn call<'a>(&'a self, context: &'a CallContext, arguments: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args = declaration::normalize(self.row, arguments)?;
            tools::call(context, self.id(), args)
                .await
                .map(vis_lang::present)
        })
    }

    fn declaration(&self) -> Result<Value> {
        Ok(self.row.declaration.clone())
    }
}

/// All declared Clojure tools.
pub fn extension() -> Extension {
    declaration::ROWS
        .iter()
        .fold(Extension::new(), |extension, row| {
            extension.tool(CljTool { row })
        })
        .prompt(vis_lang::PROMPT)
}

#[expect(
    clippy::expect_used,
    reason = "The text ships in the binary, and a test reads it."
)]
pub fn declaration() -> Value {
    let mut metadata: Map<String, Value> =
        serde_json::from_str(vis_lang::language_text!("src/package.json")).expect("valid metadata");
    metadata.insert("version".into(), env!("CARGO_PKG_VERSION").into());
    manifest::declaration(&extension(), metadata.into()).expect("valid Clojure tools")
}
