//! Python formatting, lint, tests and a managed project REPL.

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

mod bytecode;
pub mod coverage;
pub mod environment;
pub mod errors;
pub mod interpreter;
pub mod junit;
mod manifest;
mod mypy_cache;
pub mod project;
pub mod provision;
pub mod pytest;
pub mod repair;
pub mod repl;
pub mod ruff;
pub mod scanner;
pub mod shell;
pub mod tools;
mod typecheck;
mod version;

use serde_json::{Map, Value};
use vis_extension::Extension;

use tools::{
    CheckTool, FormatTool, ReadCoverageTool, ReplEvalTool, ReplRefreshTool, ReplStartTool,
    ReplStatusTool, ReplStopTool, RunTestsTool,
};

/// Python tools with the shared language prompt.
pub fn extension() -> Extension {
    Extension::new()
        .prompt(vis_lang::PROMPT)
        .tool(FormatTool)
        .tool(CheckTool)
        .tool(RunTestsTool)
        .tool(ReadCoverageTool)
        .tool(ReplRefreshTool)
        .tool(ReplStartTool)
        .tool(ReplStatusTool)
        .tool(ReplStopTool)
        .tool(ReplEvalTool)
}

/// Package metadata and tool declarations. The host adds `implementations`.
#[expect(
    clippy::expect_used,
    reason = "The text ships in the binary, and a test reads it."
)]
pub fn declaration() -> Value {
    let mut metadata: Map<String, Value> =
        serde_json::from_str(vis_lang::language_text!("src/package.json")).expect("valid metadata");
    metadata.insert("version".into(), env!("CARGO_PKG_VERSION").into());
    vis_extension::manifest::declaration(&extension(), metadata.into())
        .expect("the Python worker declaration is valid")
}
