//! Only canonical named arguments. Never run the installed-tool alias resolver
//! or combine this input with a second positional or keyword argument source.

use super::{Descriptor, Map, Value};
use std::collections::{BTreeMap, BTreeSet};

pub(super) mod input;

pub type Fields = BTreeMap<String, Argument>;

/// The provider reviews one source per key. A scalar cannot hide extra keys.
#[derive(Clone, PartialEq, Eq)]
pub enum Argument {
    Fixed(Value),
    CallerScalar,
    Object(Fields),
    Array(Box<Argument>),
}

impl std::fmt::Debug for Argument {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("Argument { .. }")
    }
}

impl Descriptor<'_> {
    pub(super) fn check_arguments(&self) -> Option<()> {
        check_fields(self.arguments, self.input_schema, false)
    }

    /// Use the original bounded JSON bytes, before any lossy map decoding.
    /// Validate the resulting types and required fields before dispatch.
    #[must_use]
    pub fn bind_arguments(&self, raw: &[u8]) -> Option<Map<String, Value>> {
        bind_raw(
            self.arguments,
            self.input_schema,
            self.limits.input_bytes.get(),
            raw,
        )
    }
}

pub(super) fn bind_raw(
    fields: &Fields,
    schema: &Map<String, Value>,
    limit: u64,
    raw: &[u8],
) -> Option<Map<String, Value>> {
    if raw.len() as u64 > limit {
        return None;
    }
    check_fields(fields, schema, false)?;
    let mut args = input::object(raw)?;
    merge(fields, &mut args)?;
    (vis_codec::json::to_vec(&args).ok()?.len() as u64 <= limit).then_some(args)
}

fn check_fields(fields: &Fields, schema: &Map<String, Value>, repeated: bool) -> Option<()> {
    if schema.get("type")? != "object" {
        return None;
    }
    if fields.is_empty() {
        return Some(());
    }
    let properties = schema.get("properties")?.as_object()?;
    // An alias of even an unexported parameter must not shadow a canonical key.
    let mut aliases = BTreeSet::new();
    for property in properties.values() {
        if let Some(names) = property.get("x-vis-aliases") {
            for name in names.as_array()? {
                aliases.insert(name.as_str()?);
            }
        }
    }
    for (name, source) in fields {
        if name.is_empty() || name.contains('*') || aliases.contains(name.as_str()) {
            return None;
        }
        check(source, properties.get(name)?, repeated)?;
    }
    Some(())
}

fn check(source: &Argument, schema: &Value, repeated: bool) -> Option<()> {
    match source {
        // Never amplify provider data by a caller-controlled array length.
        Argument::Fixed(v) => (!repeated && !v.is_object() && !v.is_array()).then_some(()),
        Argument::CallerScalar => Some(()),
        Argument::Object(fields) => check_fields(fields, schema.as_object()?, repeated),
        Argument::Array(item) => {
            if schema.get("type")? != "array" {
                return None;
            }
            check(item, schema.get("items")?, true)
        }
    }
}

fn merge(fields: &Fields, args: &mut Map<String, Value>) -> Option<()> {
    for (name, value) in args.iter_mut() {
        bind(fields.get(name)?, value)?;
    }
    for (name, source) in fields {
        match source {
            Argument::Fixed(value) => {
                args.insert(name.clone(), value.clone());
            }
            Argument::Object(children) if !args.contains_key(name) => {
                let mut nested = Map::new();
                merge(children, &mut nested)?;
                if !nested.is_empty() {
                    args.insert(name.clone(), Value::Object(nested));
                }
            }
            _ => {}
        }
    }
    Some(())
}

fn bind(source: &Argument, value: &mut Value) -> Option<()> {
    match source {
        Argument::Fixed(_) => None,
        Argument::CallerScalar => (!value.is_array() && !value.is_object()).then_some(()),
        Argument::Object(fields) => merge(fields, value.as_object_mut()?),
        Argument::Array(item) => value
            .as_array_mut()?
            .iter_mut()
            .try_for_each(|v| bind(item, v)),
    }
}

#[cfg(test)]
mod tests;
