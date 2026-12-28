//! The declaration row of a tool.
use serde_json::Value;
use vis_contract::activity::{Declaration, Signal};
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
    activity: Declaration,
    tag: Signal,
) -> vis_extension::Result<Value> {
    let mut row = manifest::tool_declaration::<A, T>(id, doc)?;
    let fields = row.as_object_mut().ok_or(Error::InvalidResult)?;
    let activity = serde_json::to_value(activity).map_err(|_| Error::InvalidResult)?;
    fields.insert("activity".into(), activity);
    fields.insert("tag".into(), tag.wire().into());
    Ok(row)
}
