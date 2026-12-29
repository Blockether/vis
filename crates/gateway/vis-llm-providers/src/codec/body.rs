//! The body of a request. A field keeps its typed value until the encoder writes it.
use super::*;
use crate::reasoning::{BlockBinding, Thinking};
use serde::Serializer;

/// An object whose fields the options of the user can replace. The order of the fields is the
/// order on the wire, and a cache of a provider reads the bytes: each change here must keep it.
#[derive(Default)]
pub(super) struct Fields<'a>(Vec<(Name<'a>, Field<'a>)>);

#[derive(Serialize)]
#[serde(untagged)]
pub(super) enum Field<'a> {
    /// An option of the user, as it came.
    Given(&'a Value),
    /// A field of another body.
    Same(&'a Field<'a>),
    Text(Cow<'a, str>),
    Number(u64),
    Flag(bool),
    Include([&'static str; 1]),
    Fields(Fields<'a>),
    Thinking(Thinking),
    Binding(BlockBinding),
    Tools(Vec<ToolRow<'a>>),
    Choice(Choice<'a>),
    Functions([gemini::Functions<'a>; 1]),
    Calling(gemini::ToolConfig<'a>),
    Messages(messages::Conversation<'a>),
    Blocks(messages::System<'a>),
    Chat(chat::Conversation<'a>),
    Usage(chat::StreamOptions),
    Input(responses::Input<'a>),
    Rest(responses::Rest<'a>),
    Contents(gemini::Contents<'a>),
    Instruction(gemini::SystemInstruction<'a>),
}

impl<'a> From<&'a str> for Field<'a> {
    fn from(text: &'a str) -> Self {
        Self::Text(Cow::Borrowed(text))
    }
}

impl From<String> for Field<'_> {
    fn from(text: String) -> Self {
        Self::Text(Cow::Owned(text))
    }
}

impl<'a> From<Cow<'a, str>> for Field<'a> {
    fn from(text: Cow<'a, str>) -> Self {
        Self::Text(text)
    }
}

impl From<u64> for Field<'_> {
    fn from(number: u64) -> Self {
        Self::Number(number)
    }
}

impl From<bool> for Field<'_> {
    fn from(flag: bool) -> Self {
        Self::Flag(flag)
    }
}

impl<'a> From<&'a Value> for Field<'a> {
    fn from(value: &'a Value) -> Self {
        Self::Given(value)
    }
}

impl From<Thinking> for Field<'_> {
    fn from(thinking: Thinking) -> Self {
        Self::Thinking(thinking)
    }
}

impl Serialize for Fields<'_> {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_map(self.0.iter().map(|(name, field)| (name, field)))
    }
}

impl<'a> Field<'a> {
    /// The option of the user.
    pub(super) fn given(&self) -> Option<&'a Value> {
        let Self::Given(value) = self else {
            return None;
        };
        Some(value)
    }
}

impl<'a> Fields<'a> {
    /// Add the field, or replace it in its place.
    pub(super) fn set(&mut self, key: Key, field: impl Into<Field<'a>>) {
        self.put(key.into(), field.into());
    }

    pub(super) fn set_some(&mut self, key: Key, field: Option<impl Into<Field<'a>>>) {
        if let Some(field) = field {
            self.set(key, field);
        }
    }

    fn put(&mut self, name: Name<'a>, field: Field<'a>) {
        match self.0.iter_mut().find(|(other, _)| *other == name) {
            Some((_, old)) => *old = field,
            None => self.0.push((name, field)),
        }
    }

    pub(super) fn get(&self, key: Key) -> Option<&Field<'a>> {
        let mut fields = self.0.iter();
        fields.find_map(|(name, field)| name.is(key).then_some(field))
    }

    pub(super) fn has(&self, key: Key) -> bool {
        self.get(key).is_some()
    }

    /// An option of the user in this body.
    pub(super) fn given(&self, key: Key) -> Option<&'a Value> {
        self.get(key)?.given()
    }

    /// The last field takes the free place. The wire has had this order since the first body.
    pub(super) fn remove(&mut self, key: Key) -> Option<Field<'a>> {
        let at = self.0.iter().position(|(name, _)| name.is(key))?;
        Some(self.0.swap_remove(at).1)
    }

    /// The same fields, for a body that adds some.
    pub(super) fn view(&'a self) -> Self {
        let mut fields = Vec::with_capacity(self.0.len().saturating_add(6));
        fields.extend(
            self.0
                .iter()
                .map(|(name, field)| (*name, Field::Same(field))),
        );
        Self(fields)
    }

    pub(super) fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// Only the fields `keys` stay.
    pub(super) fn keep(&mut self, keys: &[Key]) {
        self.0.retain(|(name, _)| name.is_one_of(keys));
    }

    pub(super) fn iter(&self) -> impl Iterator<Item = (Name<'a>, &Field<'a>)> {
        self.0.iter().map(|(name, field)| (*name, field))
    }

    /// The options of the user, but the ones that a codec sends in another way.
    pub(super) fn merge(&mut self, extra: &'a Object, excluded: &[Key]) {
        for (name, value) in extra {
            let name = Name::from(name.as_str());
            if !name.is_one_of(excluded) {
                self.put(name, value.into());
            }
        }
    }

    /// Set a field in the object `key`. An object replaces a value of another type.
    pub(super) fn set_in(&mut self, key: Key, inner: Key, field: impl Into<Field<'a>>) {
        let mut fields = self.0.iter_mut();
        let old = fields.find_map(|(name, field)| name.is(key).then_some(field));
        let mut section = match old {
            Some(Field::Fields(fields)) => core::mem::take(fields),
            Some(
                Field::Given(Value::Object(given))
                | Field::Same(Field::Given(Value::Object(given))),
            ) => Self::from(given),
            Some(Field::Same(Field::Fields(fields))) => fields.view(),
            _ => Self::default(),
        };
        section.set(inner, field);
        self.set(key, Field::Fields(section));
    }
}

impl<'a> From<&'a Object> for Fields<'a> {
    fn from(given: &'a Object) -> Self {
        let mut fields = Self(Vec::with_capacity(given.len().saturating_add(1)));
        fields.merge(given, &[]);
        fields
    }
}

/// The input schema of a tool as the providers take it. `strict` and, on request,
/// `additionalProperties` go from every keyword position. A key under `properties`,
/// `patternProperties`, `$defs`, `definitions`, `dependentSchemas` or draft-07 `dependencies`
/// is a schema NAME the caller chose, so it stays even when it reads like one of those keywords.
#[derive(Clone, Copy)]
pub(super) struct Schema<'a> {
    schema: &'a Value,
    strip_additional: bool,
    /// The keys of this object are names.
    names: bool,
}

/// The schema of a tool that takes nothing.
#[derive(Serialize)]
struct NoInput {
    r#type: &'static str,
    properties: Fields<'static>,
}

const SCHEMA_NAME_MAPS: [&str; 6] = [
    "properties",
    "patternproperties",
    "$defs",
    "definitions",
    "dependentschemas",
    "dependencies",
];

fn named_schema_map(key: &str) -> bool {
    SCHEMA_NAME_MAPS
        .iter()
        .any(|name| key.eq_ignore_ascii_case(name))
}

fn tool_field(name: &str, strip_additional: bool) -> bool {
    name.eq_ignore_ascii_case("strict")
        || strip_additional && name.eq_ignore_ascii_case("additionalProperties")
}

impl<'a> Schema<'a> {
    pub(super) fn of(tool: &'a ToolDefinition, strip_additional: bool) -> Self {
        Self {
            schema: &tool.schema,
            strip_additional,
            names: false,
        }
    }

    fn within(self, schema: &'a Value, names: bool) -> SchemaPart<'a> {
        SchemaPart(Self {
            schema,
            names,
            ..self
        })
    }
}

impl Serialize for Schema<'_> {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        if self.schema.is_null() {
            let empty = NoInput {
                r#type: "object",
                properties: Fields::default(),
            };
            return empty.serialize(out);
        }
        SchemaPart(*self).serialize(out)
    }
}

/// A schema in a schema. Only the outer one can be absent.
struct SchemaPart<'a>(Schema<'a>);

impl Serialize for SchemaPart<'_> {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        let part = self.0;
        match part.schema {
            Value::Array(rows) => {
                out.collect_seq(rows.iter().map(|row| part.within(row, part.names)))
            }
            Value::Object(fields) => {
                let kept = fields
                    .iter()
                    .filter(|(name, _)| part.names || !tool_field(name, part.strip_additional));
                out.collect_map(kept.map(|(name, value)| {
                    // Each value of a name map is a schema, whatever its name.
                    let names = !part.names && named_schema_map(name);
                    (name, part.within(value, names))
                }))
            }
            plain @ (Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_)) => {
                plain.serialize(out)
            }
        }
    }
}

/// A text in a data URL.
#[derive(Clone, Copy)]
pub(super) struct DataUrl<'a> {
    pub media_type: &'a str,
    pub data: &'a str,
}

impl Serialize for DataUrl<'_> {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_str(&format_args!(
            "data:{};base64,{}",
            self.media_type, self.data
        ))
    }
}

/// JSON in a text, as the arguments of a call.
#[derive(Clone, Copy)]
pub(super) struct JsonText<'a>(pub &'a Value);

impl Serialize for JsonText<'_> {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_str(self.0)
    }
}
