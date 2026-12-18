#![cfg(all(feature = "manifest", feature = "macros"))]

use serde::{Deserialize, Serialize};
use serde_json::json;
use vis_extension::{CallContext, Extension, ExtensionArgs, Result, manifest, schemars, tool};

#[derive(Deserialize, ExtensionArgs)]
#[serde(rename_all = "snake_case")]
struct Arguments {
    /// A required name.
    #[serde(rename = "display_name", alias = "name")]
    label: String,
    #[serde(default = "default_count")]
    count: u32,
    note: Option<String>,
}

fn default_count() -> u32 {
    3
}

#[derive(Serialize, schemars::JsonSchema)]
#[schemars(crate = "::vis_extension::schemars")]
struct Payload {
    #[serde(rename(serialize = "wire_name"))]
    name: String,
}

#[tool(label = "Make a payload")]
#[expect(
    clippy::unused_async,
    reason = "The declaration fixture does not need a reverse service call."
)]
async fn payload(cx: &CallContext, args: Arguments) -> Result<Payload> {
    cx.check_cancelled()?;
    Ok(Payload {
        name: format!("{} {} {:?}", args.label, args.count, args.note),
    })
}

#[test]
fn emits_contract_parameter_rows_and_result_shape() {
    let extension = Extension::new()
        .tool(payload)
        .prompt("Use payload.")
        .context(|_, _| Box::pin(async { Ok(Some("Branch main.".into())) }));
    let metadata = json!({"contract_version":2,"name":"test-manifest","description":"Test manifest","implementations":{"native":"bin/test-manifest"}});
    let output = manifest::declaration(&extension, metadata.clone()).expect("manifest");
    assert_eq!(output["prompt"], "Use payload.");
    assert_eq!(output["context"], json!({"handler":"context"}));
    let silent = Extension::new().tool(payload);
    assert!(manifest::declaration(&silent, metadata).is_err());
    let tool = &output["tools"][0];
    assert_eq!(tool["doc"], "Make a payload");
    assert_eq!(
        tool["parameters"],
        json!([
            {"name":"count","type":"integer","required":false,"default":3},
            {"name":"display_name","type":"string","required":true,"aliases":["name"],"doc":"A required name."},
            {"name":"note","type":["null","string"],"required":false}
        ])
    );
    assert_eq!(tool["result"]["properties"]["wire_name"]["type"], "string");
}

#[test]
fn rejects_duplicate_tools() {
    let extension = Extension::new().tool(payload).tool(payload);
    assert!(manifest::declaration(&extension, json!({})).is_err());
}

#[derive(Deserialize, ExtensionArgs)]
struct Waiting {
    #[expect(dead_code, reason = "The fixture checks only the declared name.")]
    wait_ms: Option<u64>,
}

#[tool]
#[expect(
    clippy::unused_async,
    reason = "The declaration fixture does not need a reverse service call."
)]
async fn waits(_cx: &CallContext, _args: Waiting) -> Result<bool> {
    Ok(true)
}

#[test]
fn refuses_a_time_unit_in_a_parameter_name() {
    let extension = Extension::new().tool(waits);
    let error = manifest::declaration(&extension, json!({})).expect_err("unit name");
    let message = error.to_string();
    assert!(
        message.contains("wait_ms") && message.contains("seconds") && message.contains("timeout"),
        "{message}"
    );
}

#[derive(Serialize, schemars::JsonSchema)]
#[schemars(crate = "::vis_extension::schemars")]
struct Envelope {
    payload: Payload,
}

#[tool(namespace = "sample", id = "wrap")]
async fn wrap(cx: &CallContext, args: Arguments) -> Result<Envelope> {
    Ok(Envelope {
        payload: __vis_payload(cx, args).await?,
    })
}

#[test]
fn grouped_tool_lifts_result_definitions() {
    let extension = Extension::new().tool(wrap).prompt("Use sample.wrap.");
    let output = manifest::declaration(&extension, json!({})).expect("manifest");
    let fixture: serde_json::Value =
        serde_json::from_str(include_str!("fixtures/grouped.json")).expect("fixture");
    assert_eq!(output, fixture);
}
