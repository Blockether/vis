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

use serde_json::{Value, json};
use vis_extension::Extension;

use tools::{
    CheckTool, FormatTool, ReadCoverageTool, ReplEvalTool, ReplRefreshTool, ReplStartTool,
    ReplStatusTool, ReplStopTool, RunTestsTool,
};

/// Package metadata shown at install time.
fn metadata() -> Value {
    json!({
        "contract_version": 2,
        "name": "vis-lang-python",
        "version": env!("CARGO_PKG_VERSION"),
        "description": "Python tools: ruff formatting and lint, pytest runs and a managed project REPL.",
        "category": "tools",
        "alias": "py",
        "settings": [{
            "id": environment::SETTING, "label": "Install Python project dependencies",
            "type": "boolean", "default": true, "scopes": ["global"]
        }],
        "permissions": {
            "files": [{
                "path": "${workspace}",
                "mode": "read_write",
                "reason": "Check and format Python source files."
            }, {
                "path": "~/.local",
                "mode": "read_write",
                "reason": "Install ruff, pytest or coverage into the user site of a system Python."
            }, {
                "path": "~/Library/Python",
                "mode": "read_write",
                "reason": "Install ruff, pytest or coverage into the macOS user site of a system Python."
            }, {
                "path": "~/AppData/Roaming/Python",
                "mode": "read_write",
                "reason": "Install ruff, pytest or coverage into the Windows user site of a system Python."
            }],
            "env": [
                vis_lang::Var::UvCacheDir.name(),
                "UV_PYTHON_INSTALL_DIR",
                vis_lang::Var::PoetryCacheDir.name(),
                vis_lang::Var::PipCacheDir.name(),
                vis_lang::Var::UvOffline.name()
            ]
        },
        "skills": []
    })
}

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
    vis_extension::manifest::declaration(&extension(), metadata())
        .expect("the Python worker declaration is valid")
}
