//! Rust project tools and the session compiler.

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

mod cargo_json;
mod cargo_tools;
mod checks;
mod coverage;
mod errors;
mod ipc;
#[expect(
    clippy::unwrap_used,
    clippy::string_slice,
    reason = "The driver is a process of its own. A panic ends only that REPL."
)]
mod live;
mod regions;
mod repl;
mod toolchain;
mod tools;
pub mod wire;
mod workspace;

use serde_json::{Map, Value};

use vis_extension::Extension;

fn encoded(result: impl vis_lang::Present) -> vis_extension::Result<Value> {
    vis_extension::encode_result(vis_lang::present(result))
}

pub fn extension() -> Extension {
    Extension::new()
        .prompt(vis_lang::PROMPT)
        .tool(workspace::WorkspaceTool)
        .tool(cargo_tools::CheckTool)
        .tool(cargo_tools::TestTool)
        .tool(cargo_tools::BuildTool)
        .tool(checks::FormatTool)
        .tool(tools::ReplStartTool)
        .tool(tools::ReplStatusTool)
        .tool(tools::ReplRefreshTool)
        .tool(tools::ReplStopTool)
        .tool(tools::ReplEvalTool)
}
#[expect(
    clippy::expect_used,
    reason = "The text ships in the binary, and a test reads it."
)]
pub fn declaration() -> Value {
    let mut metadata: Map<String, Value> =
        serde_json::from_str(include_str!("package.json")).expect("valid metadata");
    metadata.insert("version".into(), env!("CARGO_PKG_VERSION").into());
    vis_extension::manifest::declaration(&extension(), metadata.into()).expect("valid Rust tools")
}
pub fn driver() -> anyhow::Result<()> {
    Ok(live::serve(live::connect()?)?)
}

#[cfg(test)]
mod tests {
    #[test]
    fn the_package_names_the_setting_and_the_variable_of_the_code() {
        let declaration = super::declaration();
        assert_eq!(declaration["settings"][0]["id"], super::toolchain::SETTING);
        assert_eq!(
            declaration["permissions"]["env"][0],
            vis_lang::Var::LangIdleS.name()
        );
        assert_eq!(declaration["version"], env!("CARGO_PKG_VERSION"));
    }

    #[test]
    fn rust_tools_expose_project_commands_and_session_repls() {
        let declaration = super::declaration();
        let mut tools: Vec<_> = declaration["groups"][0]["methods"]
            .as_array()
            .unwrap()
            .iter()
            .map(|tool| tool["id"].as_str().unwrap())
            .collect();
        tools.sort_unstable();
        assert_eq!(
            tools,
            [
                "build",
                "check",
                "format",
                "repl_eval",
                "repl_refresh",
                "repl_start",
                "repl_status",
                "repl_stop",
                "run_tests",
                "workspace",
            ]
        );
    }
}
