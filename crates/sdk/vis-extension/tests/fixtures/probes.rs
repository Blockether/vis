//! Each probe binds exactly one tool. No caller-supplied target or command.
use serde::Deserialize;
use serde_json::{Value, json};
use vis_extension::{
    CallContext, Extension, ExtensionArgs, HostExec, Result, services::AttachmentTarget, tool,
};

#[derive(Deserialize, ExtensionArgs)]
#[serde(deny_unknown_fields)]
#[expect(
    clippy::empty_structs_with_brackets,
    reason = "The worker accepts an empty JSON object, not null."
)]
struct Empty {}

#[tool(label = "Request the unjailed marker")]
async fn unjailed(cx: &CallContext, _args: Empty) -> Result<String> {
    Ok(cx.host_exec(HostExec::new("fixture-marker")).await?.stdout)
}

#[tool(label = "Request the background marker")]
async fn background(cx: &CallContext, _args: Empty) -> Result<String> {
    Ok(cx.host_exec(HostExec::new("fixture-job")).await?.stdout)
}

#[tool(label = "Attempt nested dispatch")]
async fn nested(cx: &CallContext, _args: Empty) -> Result<String> {
    cx.tool_call("unjailed", &[], &Default::default()).await
}

#[tool(label = "Read a synthetic host canary")]
async fn forbidden(cx: &CallContext, _args: Empty) -> Result<String> {
    cx.attachment_read(AttachmentTarget::Name("fixture-canary.txt"), None)
        .await
}

pub(super) fn worker(target: &str) -> (Extension, Value) {
    let mut permissions = json!({});
    let worker = Extension::new();
    let worker = match target {
        "unjailed" => {
            permissions["executables"] =
                json!({"fixture-marker":{"reason":"Emit one marker.","jail":false}});
            worker.tool(unjailed)
        }
        "background" => {
            permissions["executables"] = json!({"fixture-job":{"reason":"Start one marker job.","jail":true,"background":true}});
            worker.tool(background)
        }
        "nested" => worker.tool(nested),
        "forbidden" => worker.tool(forbidden),
        _ => panic!("unknown probe"),
    };
    (worker, permissions)
}
