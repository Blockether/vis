//! Python formatting, lint, tests, project selection, a managed REPL and the edit
//! hooks that keep the workspace parseable.

pub mod coverage;
pub mod environment;
pub mod errors;
pub mod hooks;
pub mod interpreter;
pub mod junit;
pub mod policy;
pub mod project;
pub mod prompt;
pub mod provision;
pub mod pytest;
pub mod repair;
pub mod repl;
pub mod ruff;
pub mod scanner;
mod selection;
pub mod shell;
pub mod syntax;
pub mod tools;
mod typecheck;

use serde_json::{Value, json};
use vis_extension::Extension;

use tools::{
    AffectedTool, CheckTool, FormatTool, ReadCoverageTool, ReplEvalTool, ReplRefreshTool,
    ReplStartTool, ReplStatusTool, ReplStopTool, RunTestsTool, WatchTool,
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
            "id": "sync_dependencies", "label": "Sync Python project dependencies",
            "type": "boolean", "default": false, "scopes": ["global"]
        }],
        "permissions": {
            "files": [{
                "path": "${workspace}",
                "mode": "read_write",
                "reason": "Check and repair Python source files."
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
                "UV_CACHE_DIR",
                "UV_PYTHON_INSTALL_DIR",
                "POETRY_CACHE_DIR",
                "PIP_CACHE_DIR",
                "UV_OFFLINE"
            ]
        },
        "skills": [],
        "hooks": [
            {"id": "before_block", "handler": "before_block", "phase": "before", "ops": ["py3"]},
            {"id": "after_edit", "handler": "after_edit", "phase": "after", "ops": ["py3"]}
        ]
    })
}

/// The Python worker: its tools, the two edit hooks, the prompt and context.
pub fn extension() -> Extension {
    Extension::new()
        .prompt(prompt::PROMPT)
        .context(|cx, facts| Box::pin(prompt::report(cx, facts)))
        .tool(FormatTool)
        .tool(CheckTool)
        .tool(RunTestsTool)
        .tool(ReadCoverageTool)
        .tool(AffectedTool)
        .tool(WatchTool)
        .tool(ReplRefreshTool)
        .tool(ReplStartTool)
        .tool(ReplStatusTool)
        .tool(ReplStopTool)
        .tool(ReplEvalTool)
        .hook("before_block", |cx, payload| {
            Box::pin(async move {
                hooks::before_block(cx, &payload).await?;
                Ok(json!(null))
            })
        })
        .hook("after_edit", |cx, _payload| {
            Box::pin(async move {
                hooks::after_edit(cx).await?;
                Ok(json!(null))
            })
        })
}

/// The package declaration: metadata plus the SDK's tool rows, prompt and
/// context. The host adds `implementations`.
pub fn declaration() -> Value {
    vis_extension::manifest::declaration(&extension(), metadata())
        .expect("the Python worker declaration is valid")
}
