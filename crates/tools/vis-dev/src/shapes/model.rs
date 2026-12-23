//! Reads one object schema into a struct, or names the place that it cannot read.
use std::{collections::BTreeMap, fmt, io, path::Path};

use serde_json::{Map, Value};

use super::Shape;
use crate::vocab::VOCABULARIES;

pub(super) const NOTES: &[&str] = &["$comment", "description", "title"];
pub(super) const BOUNDS: &[&str] = &[
    "format",
    "maxItems",
    "maxLength",
    "maximum",
    "minItems",
    "minLength",
    "minimum",
    "pattern",
    "uniqueItems",
];

pub(super) type Result<T> = std::result::Result<T, String>;

#[cfg_attr(test, derive(Clone))]
pub(super) struct Documents(BTreeMap<String, Value>);

impl Documents {
    pub(super) fn read(root: &Path) -> io::Result<Self> {
        let mut documents = BTreeMap::new();
        for entry in std::fs::read_dir(root.join("contract/schema"))? {
            let path = entry?.path();
            let name = path.file_name().and_then(|name| name.to_str());
            if let Some(name) = name.and_then(|name| name.strip_suffix(".json")) {
                let schema = serde_json::from_slice(&std::fs::read(&path)?)?;
                documents.insert(name.to_owned(), schema);
            }
        }
        Ok(Self(documents))
    }

    pub(super) fn value(&self, at: &At) -> Result<&Value> {
        let file = self.0.get(&at.file);
        file.and_then(|file| file.pointer(&at.pointer))
            .map_or_else(|| at.refuse("no schema is here"), Ok)
    }

    /// The places of the definitions in one file.
    pub(super) fn definitions(&self, file: &str) -> Vec<At> {
        let at = At::new(file, "").child("$defs");
        let rows = self.value(&at).ok().and_then(Value::as_object);
        rows.map_or_else(Vec::new, |rows| {
            rows.keys().map(|name| at.child(name)).collect()
        })
    }

    #[cfg(test)]
    pub(super) fn file(&mut self, name: &str) -> &mut Value {
        self.0.get_mut(name).unwrap()
    }
}

/// A place in the contract, as `agents.json/$defs/role`.
#[derive(Clone, Eq, Ord, PartialEq, PartialOrd)]
pub(super) struct At {
    pub file: String,
    pub pointer: String,
}

impl fmt::Display for At {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(out, "{}.json{}", self.file, self.pointer)
    }
}

impl At {
    pub(super) fn new(file: &str, pointer: &str) -> Self {
        Self {
            file: file.to_owned(),
            pointer: pointer.to_owned(),
        }
    }

    pub(super) fn child(&self, key: &str) -> Self {
        let key = key.replace('~', "~0").replace('/', "~1");
        Self::new(&self.file, &format!("{}/{key}", self.pointer))
    }

    pub(super) fn is_in(&self, outer: &Self) -> bool {
        let rest = self.pointer.strip_prefix(outer.pointer.as_str());
        self.file == outer.file && rest.is_some_and(|rest| rest.starts_with('/'))
    }

    pub(super) fn refuse<T>(&self, why: impl fmt::Display) -> Result<T> {
        Err(format!("{self}: {why}"))
    }
}

pub(super) struct Structure {
    pub name: &'static str,
    pub place: String,
    pub doc: Option<String>,
    pub derives: &'static [&'static str],
    pub fields: Vec<Field>,
}

pub(super) struct Field {
    pub name: String,
    pub doc: Option<String>,
    pub bounds: Vec<String>,
    pub is_required: bool,
    pub is_nullable: bool,
    pub kind: Kind,
}

pub(super) enum Kind {
    Text,
    Id(&'static str),
    Bool,
    Signed,
    Unsigned,
    List {
        item: Box<Self>,
        is_nullable: bool,
    },
    Named {
        module: &'static str,
        name: &'static str,
    },
}

/// What one value schema says after its references are followed.
struct Read {
    kind: Kind,
    is_nullable: bool,
    doc: Option<String>,
    bounds: Vec<String>,
}

pub(super) struct Model<'a> {
    pub documents: &'a Documents,
    pub shapes: &'a [Shape],
}

impl Model<'_> {
    pub(super) fn structure(&self, shape: &Shape) -> Result<Structure> {
        let at = At::new(shape.file, shape.pointer);
        let schema = self.object(&at)?;
        let mut known = vec!["type", "properties", "required", "additionalProperties"];
        if at.pointer.is_empty() {
            known.extend(["$schema", "$id", "$defs"]);
        }
        only(&at, schema, &known, false)?;
        let kind = schema.get("type").unwrap_or(&Value::Null);
        if without_null(kind) != Some("object") {
            return at.refuse("this listed shape is not an object");
        }
        self.openness(&at, schema, shape.is_open)?;
        let Some(properties) = schema.get("properties").and_then(Value::as_object) else {
            return at.refuse("this object has no properties");
        };
        let required = required(&at, schema)?;
        if let Some(name) = required
            .iter()
            .find(|name| !properties.contains_key(**name))
        {
            return at.refuse(format_args!("required {name:?} is not a property"));
        }
        if let Some((name, _)) = shape
            .ids
            .iter()
            .find(|(id, _)| !properties.contains_key(*id))
        {
            return at.refuse(format_args!(
                "the list gives an id type to {name:?}, which is not a property"
            ));
        }
        let fields = properties
            .keys()
            .map(|name| self.field(&at, shape, name, required.contains(&name.as_str())))
            .collect::<Result<Vec<_>>>()?;
        Ok(Structure {
            name: shape.name,
            place: format!(
                "`{}.json` `{}`",
                shape.file,
                if shape.pointer.is_empty() {
                    "/"
                } else {
                    shape.pointer
                }
            ),
            doc: note(schema),
            derives: shape.derives,
            fields,
        })
    }

    fn openness(&self, at: &At, schema: &Map<String, Value>, is_listed_open: bool) -> Result<()> {
        let is_open = match schema.get("additionalProperties") {
            None | Some(Value::Bool(true)) => true,
            Some(Value::Bool(false)) => false,
            Some(_) => {
                return at
                    .child("additionalProperties")
                    .refuse("a map beside fields is not supported");
            }
        };
        match (is_open, is_listed_open) {
            (true, false) => {
                at.refuse("this object allows other keys, but the list does not say `is_open`")
            }
            (false, true) => at.refuse("this object is closed, but the list says `is_open`"),
            _ => Ok(()),
        }
    }

    fn field(&self, shape_at: &At, shape: &Shape, name: &str, is_required: bool) -> Result<Field> {
        let at = shape_at.child("properties").child(name);
        let is_plain = name.starts_with(|c: char| c.is_ascii_lowercase())
            && name
                .bytes()
                .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'_');
        if !is_plain {
            return at.refuse("this key is not a plain field name");
        }
        let mut read = self.value(&at, &mut Vec::new())?;
        if let Some((_, id)) = shape.ids.iter().find(|(field, _)| *field == name) {
            let text = match &mut read.kind {
                Kind::List { item, .. } => &mut **item,
                kind => kind,
            };
            if !matches!(text, Kind::Text) {
                return at.refuse(format_args!(
                    "the list gives it the id type {id}, but it is not text"
                ));
            }
            *text = Kind::Id(id);
        }
        Ok(Field {
            name: name.to_owned(),
            doc: read.doc,
            bounds: read.bounds,
            is_required,
            is_nullable: read.is_nullable,
            kind: read.kind,
        })
    }

    /// `seen` holds the references that led here.
    fn value(&self, at: &At, seen: &mut Vec<At>) -> Result<Read> {
        let schema = self.object(at)?;
        if schema.contains_key("$ref") {
            return self.reference(at, schema, seen);
        }
        if let Some(kind) = self.listed(at) {
            return self.named(at, schema, kind);
        }
        for union in ["anyOf", "oneOf"] {
            if schema.contains_key(union) {
                return self.nullable(at, schema, union, seen);
            }
        }
        let Some(kind) = schema.get("type") else {
            let form = schema.keys().find(|key| !NOTES.contains(&key.as_str()));
            return at.refuse(match form {
                Some(form) => format!("{form:?} without a listed type is not supported"),
                None => "this value has no type".to_owned(),
            });
        };
        let Some(word) = without_null(kind) else {
            return at.refuse(format_args!("the type {kind} is not supported"));
        };
        if word == "object" {
            return at.refuse("this object is not in the list of shapes");
        }
        let known: &[&str] = if word == "array" {
            &["type", "items"]
        } else {
            &["type"]
        };
        only(at, schema, known, true)?;
        let mut bounds = bounds(schema);
        let kind = match word {
            "string" => Kind::Text,
            "boolean" => Kind::Bool,
            "integer" if schema.get("minimum").and_then(Value::as_u64).is_some() => {
                bounds.retain(|bound| bound != "`minimum` 0");
                Kind::Unsigned
            }
            "integer" => Kind::Signed,
            "array" if schema.contains_key("items") => {
                let item = self.value(&at.child("items"), seen)?;
                bounds.extend(item.bounds.into_iter().map(|bound| format!("each {bound}")));
                Kind::List {
                    item: Box::new(item.kind),
                    is_nullable: item.is_nullable,
                }
            }
            "array" => return at.refuse("this array has no items"),
            word => return at.refuse(format_args!("the type {word:?} is not supported")),
        };
        Ok(Read {
            kind,
            is_nullable: has_null(schema),
            doc: note(schema),
            bounds,
        })
    }

    fn reference(&self, at: &At, schema: &Map<String, Value>, seen: &mut Vec<At>) -> Result<Read> {
        only(at, schema, &["$ref"], false)?;
        let Some((file, pointer)) = schema["$ref"]
            .as_str()
            .and_then(|text| text.split_once('#'))
        else {
            return at.child("$ref").refuse("a reference needs a `#`");
        };
        let file = if file.is_empty() {
            Some(at.file.as_str())
        } else {
            file.strip_suffix(".json")
        };
        let Some(file) = file.filter(|_| !pointer.contains('%')) else {
            return at.child("$ref").refuse("this reference is not supported");
        };
        let target = At::new(file, pointer);
        if seen.contains(&target) {
            return at.child("$ref").refuse("this reference leads to itself");
        }
        seen.push(target.clone());
        let read = self.value(&target, seen);
        seen.pop();
        let mut read = read?;
        read.doc = note(schema).or(read.doc);
        Ok(read)
    }

    /// `anyOf` or `oneOf` of one value and null. Each other union is refused.
    fn nullable(
        &self,
        at: &At,
        schema: &Map<String, Value>,
        union: &str,
        seen: &mut Vec<At>,
    ) -> Result<Read> {
        only(at, schema, &[union], false)?;
        let here = at.child(union);
        let rows = schema[union].as_array().map_or(&[][..], Vec::as_slice);
        let is_null = |row: &Value| {
            row.as_object().is_some_and(|row| {
                row.len() == 1 && row.get("type").is_some_and(|kind| kind == "null")
            })
        };
        let values: Vec<usize> = (0..rows.len())
            .filter(|index| !is_null(&rows[*index]))
            .collect();
        let (&[value], 2) = (values.as_slice(), rows.len()) else {
            return here.refuse("only a union of one value and null is supported");
        };
        let mut read = self.value(&here.child(&value.to_string()), seen)?;
        read.is_nullable = true;
        read.doc = note(schema).or(read.doc);
        Ok(read)
    }

    fn named(&self, at: &At, schema: &Map<String, Value>, kind: Kind) -> Result<Read> {
        // `structure` checks a shape. A word list has no other check.
        if self.is_word_list(at) {
            only(at, schema, &["enum", "oneOf", "type"], false)?;
            if schema.get("type").is_some_and(|kind| kind != "string") {
                return at
                    .child("type")
                    .refuse("a word list has the type \"string\"");
            }
        }
        Ok(Read {
            kind,
            is_nullable: has_null(schema),
            doc: note(schema),
            bounds: Vec::new(),
        })
    }

    fn is_word_list(&self, at: &At) -> bool {
        VOCABULARIES
            .iter()
            .any(|(_, file, pointer)| at.file == *file && at.pointer == *pointer)
    }

    fn listed(&self, at: &At) -> Option<Kind> {
        let words = VOCABULARIES
            .iter()
            .find(|(_, file, pointer)| at.file == *file && at.pointer == *pointer)
            .map(|(name, ..)| Kind::Named {
                module: "vocab",
                name,
            });
        words.or_else(|| {
            let shape = self
                .shapes
                .iter()
                .find(|shape| at.file == shape.file && at.pointer == shape.pointer)?;
            Some(Kind::Named {
                module: shape.module,
                name: shape.name,
            })
        })
    }

    fn object(&self, at: &At) -> Result<&Map<String, Value>> {
        match self.documents.value(at)? {
            Value::Object(schema) => Ok(schema),
            _ => at.refuse("this is not a schema with a type"),
        }
    }
}

/// Refuse each key that is not in `known`, a note, or a bound where bounds are allowed.
fn only(at: &At, schema: &Map<String, Value>, known: &[&str], has_bounds: bool) -> Result<()> {
    let unknown = schema.keys().map(String::as_str).find(|key| {
        !known.contains(key) && !NOTES.contains(key) && !(has_bounds && BOUNDS.contains(key))
    });
    unknown.map_or(Ok(()), |key| {
        at.child(key).refuse("this keyword is not supported here")
    })
}

pub(super) fn required<'a>(at: &At, schema: &'a Map<String, Value>) -> Result<Vec<&'a str>> {
    let Some(rows) = schema.get("required") else {
        return Ok(Vec::new());
    };
    rows.as_array()
        .and_then(|rows| rows.iter().map(Value::as_str).collect())
        .map_or_else(
            || at.child("required").refuse("this is not a list of names"),
            Ok,
        )
}

/// The one type word of `"x"`, `["x"]` or `["x", "null"]`.
fn without_null(kind: &Value) -> Option<&str> {
    if let Some(rows) = kind.as_array() {
        let mut words = rows.iter().filter(|row| *row != "null");
        return words.next()?.as_str().filter(|_| words.next().is_none());
    }
    kind.as_str()
}

fn has_null(schema: &Map<String, Value>) -> bool {
    let rows = schema.get("type").and_then(Value::as_array);
    rows.is_some_and(|rows| rows.iter().any(|row| row == "null"))
}

pub(super) fn note(schema: &Map<String, Value>) -> Option<String> {
    let text = schema
        .get("description")
        .or_else(|| schema.get("$comment"))?;
    text.as_str().map(str::to_owned)
}

fn bounds(schema: &Map<String, Value>) -> Vec<String> {
    let rows = BOUNDS
        .iter()
        .filter_map(|key| Some((key, schema.get(*key)?)));
    rows.map(|(key, value)| match value.as_str() {
        Some(text) => format!("`{key}` `{text}`"),
        None => format!("`{key}` {value}"),
    })
    .collect()
}
