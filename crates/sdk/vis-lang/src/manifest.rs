//! The declaration row of a tool.
use serde_json::{Value, json};
use vis_extension::{
    Error,
    manifest::{self, ExtensionArgs as ArgsSchema},
};

/// A method row: the schema the SDK derives, plus the Activity and the tag.
///
/// # Errors
/// The SDK cannot derive the schema.
pub fn tool_row<A: ArgsSchema, T: schemars::JsonSchema>(
    id: &str,
    doc: &str,
    activity: Value,
    tag: &str,
) -> vis_extension::Result<Value> {
    let mut row = manifest::tool_declaration::<A, T>(id, doc)?;
    let fields = row.as_object_mut().ok_or(Error::InvalidResult)?;
    fields.insert("activity".into(), activity);
    fields.insert("tag".into(), json!(tag));
    Ok(row)
}
