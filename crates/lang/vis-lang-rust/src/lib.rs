//! Rust project tools and the session compiler.
mod affected;
mod cargo_tools;
mod checks;
#[cfg(not(all(target_os = "macos", feature = "live-repl")))]
mod driver;
mod errors;
mod ipc;
#[cfg(all(target_os = "macos", feature = "live-repl"))]
mod live;
mod repl;
mod tools;
pub mod wire;
mod workspace;

use serde_json::json;

use vis_extension::Extension;

fn encoded<T: serde::Serialize>(result: T) -> vis_extension::Result<serde_json::Value> {
    vis_extension::encode_result(result).map(vis_lang::present)
}

pub fn extension() -> Extension {
    Extension::new()
        .prompt("Use rs.repl_eval directly. For a low-priority preheat use rs.repl_start(background=True); it returns while the compiler warms. Bindings persist in this session. Use rs.workspace for Cargo members and rs.affected for changed packages. Use rs.run_tests(affected=True) to test changed packages and their dependents. rs.repl_refresh reports checkout freshness and preserves bindings by default. Library paths load on demand. Use rs.check for type and lint diagnostics, rs.run_tests for tests and rs.build to compile. Use rs.format to write named .rs files, dry=True to preview, or source to format text in memory. Print results directly. Rust projects warm automatically. Stop with rs.repl_stop.")
        .tool(workspace::WorkspaceTool)
        .tool(affected::ToolImpl)
        .tool(affected::WatchTool)
        .tool(tools::BuildStatusTool)
        .tool(cargo_tools::CheckTool)
        .tool(cargo_tools::TestTool)
        .tool(cargo_tools::BuildTool)
        .tool(checks::FormatTool)
        .hook("before_block", |cx, payload| {
            Box::pin(async move {
                if let Some(code)=payload["args"][0].as_str() && repl::relevant(code) {
                    let _ = repl::warm(cx).await;
                }
                Ok(json!(null))
            })
        })
        .tool(tools::ReplStartTool)
        .tool(tools::ReplStatusTool)
        .tool(tools::ReplRefreshTool)
        .tool(tools::ReplStopTool)
        .tool(tools::ReplEvalTool)
}
pub fn declaration() -> serde_json::Value {
    let metadata = json!({
        "contract_version": 2,
        "name": "vis-lang-rust",
        "version": env!("CARGO_PKG_VERSION"),
        "description": "Workspace-aware Rust REPL, Cargo checks, tests, builds, rustfmt and Clippy.",
        "category": "tools", "alias": "rs",
        "permissions": {"env":["VIS_LANG_IDLE_S"],"files":[{"path":"${workspace}", "mode":"read_write", "reason":"Run Rust code in the project directory."}]},
        "skills": [], "hooks": [{"id":"before_block", "handler":"before_block", "phase":"before", "ops":["py3"]}],
    });
    vis_extension::manifest::declaration(&extension(), metadata).expect("valid Rust tools")
}
pub fn runtime_hook() {
    #[cfg(not(all(target_os = "macos", feature = "live-repl")))]
    evcxr::runtime_hook();
}
pub fn driver() -> anyhow::Result<()> {
    #[cfg(not(all(target_os = "macos", feature = "live-repl")))]
    return driver::run();
    #[cfg(all(target_os = "macos", feature = "live-repl"))]
    Ok(live::serve(ipc::connect()?)?)
}
