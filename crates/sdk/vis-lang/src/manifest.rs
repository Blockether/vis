//! The declaration row of a tool.
use serde::Serialize;
use serde_json::{Map, Value};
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

/// The metadata file of a language package, with what the crate knows.
#[derive(Serialize)]
struct Package<'a> {
    #[serde(flatten)]
    file: Map<String, Value>,
    version: &'a str,
}

/// The metadata of a language package: its file and the version of its crate.
///
/// # Errors
/// The text is not a JSON object.
pub fn package(file: &str, version: &str) -> serde_json::Result<Value> {
    let file = serde_json::from_str(file)?;
    serde_json::to_value(Package { file, version })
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
