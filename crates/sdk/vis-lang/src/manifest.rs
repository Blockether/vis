//! The declaration row of a tool.
use serde::Serialize;
use serde_json::Value;
use vis_contract::activity::{Declaration, Signal};
use vis_extension::manifest::{self, ExtensionArgs as ArgsSchema};

/// What the SDK derives, and what a language pack adds.
#[derive(Serialize)]
struct Row {
    #[serde(flatten)]
    derived: Value,
    activity: Declaration,
    tag: Signal,
}

/// A method row: the schema the SDK derives, plus the Activity and the tag.
///
/// # Errors
/// The SDK cannot derive the schema.
pub fn tool_row<A: ArgsSchema, T: schemars::JsonSchema>(
    id: &str,
    doc: &str,
    activity: Declaration,
    tag: Signal,
) -> vis_extension::Result<Value> {
    let derived = manifest::tool_declaration::<A, T>(id, doc)?;
    vis_extension::encode_result(Row {
        derived,
        activity,
        tag,
    })
}
