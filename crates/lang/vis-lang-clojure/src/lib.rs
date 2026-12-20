//! The parts of the native Clojure extension that do not need a host.

pub mod bridge;
pub mod declaration;
pub mod hooks;
pub mod jvm;
pub mod map;
pub mod request;
pub mod tools;
pub mod wire;
use serde_json::Value;
use vis_extension::{CallContext, Extension, HandlerFuture, Result, Tool, manifest};

/// The namespace every Clojure tool answers under.
const NAMESPACE: &str = "clj";

/// One declared tool: its row of `tools.json`, and the call behind it.
struct CljTool {
    row: &'static Value,
}

impl Tool for CljTool {
    fn namespace(&self) -> Option<&'static str> {
        Some(NAMESPACE)
    }

    fn id(&self) -> &'static str {
        self.row["id"]
            .as_str()
            .expect("a declared tool names itself")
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
        Ok(self.row.clone())
    }
}

/// The extension: every declared tool, the edit hooks and the prompt beside them.
pub fn extension() -> Extension {
    declaration::ROWS
        .iter()
        .fold(Extension::new(), |extension, row| {
            extension.tool(CljTool { row })
        })
        .hook("before_block", |cx, _args| {
            Box::pin(async move { hooks::before_block(cx).await })
        })
        .hook("after_edit", |cx, args| {
            Box::pin(async move {
                let _ = &args;
                hooks::after_edit(cx).await
            })
        })
        .prompt(include_str!("prompt.txt"))
        .context(|cx, _facts| Box::pin(async move { hooks::context(cx).await }))
}

pub fn declaration() -> Value {
    let mut metadata: Value =
        serde_json::from_str(include_str!("package.json")).expect("valid metadata");
    metadata["version"] = env!("CARGO_PKG_VERSION").into();
    manifest::declaration(&extension(), metadata).expect("valid Clojure tools")
}
