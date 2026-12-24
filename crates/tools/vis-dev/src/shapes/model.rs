//! Reads the schemas of the contract, and gives each place in them one name.
use std::{collections::BTreeMap, fmt, io, path::Path};

use serde_json::{Map, Value};

pub(super) const NOTES: &[&str] = &["$comment", "description", "title"];
/// Keys that tell about a value and do not limit it.
pub(super) const ABOUT: &[&str] = &[
    "$defs",
    "$id",
    "$schema",
    "contentEncoding",
    "contentMediaType",
    "contentSchema",
    "default",
    "examples",
    "readOnly",
];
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
/// Keys that limit a value inside its type, beside `BOUNDS`.
pub(super) const LIMITS: &[&str] = &[
    "contains",
    "exclusiveMaximum",
    "exclusiveMinimum",
    "maxContains",
    "maxProperties",
    "minContains",
    "minProperties",
    "multipleOf",
];
/// Keys that tie fields together. A type has the true fields, but it cannot say the rule.
pub(super) const RULES: &[&str] = &["dependentRequired", "else", "if", "not", "then"];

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

    pub(super) fn object(&self, at: &At) -> Result<&Map<String, Value>> {
        let schema = self.value(at)?.as_object();
        schema.map_or_else(|| at.refuse("this is not a schema with a type"), Ok)
    }

    /// The place that `at` tells about, after its references.
    pub(super) fn resolved(&self, at: &At) -> Result<At> {
        let mut seen = vec![at.clone()];
        let mut here = at.clone();
        while let Some(schema) = self.value(&here)?.as_object()
            && schema.contains_key("$ref")
        {
            let next = target(&here, schema)?;
            if seen.contains(&next) {
                return here.child("$ref").refuse("this reference leads to itself");
            }
            seen.push(next.clone());
            here = next;
        }
        Ok(here)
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
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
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

    /// The place around this one, and the last key.
    pub(super) fn parent(&self) -> Option<(Self, String)> {
        let (outer, key) = self.pointer.rsplit_once('/')?;
        let key = key.replace("~1", "/").replace("~0", "~");
        Some((Self::new(&self.file, outer), key))
    }

    pub(super) fn refuse<T>(&self, why: impl fmt::Display) -> Result<T> {
        Err(format!("{self}: {why}"))
    }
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

/// The place that the `$ref` of `schema` names.
pub(super) fn target(at: &At, schema: &Map<String, Value>) -> Result<At> {
    let place = schema["$ref"]
        .as_str()
        .filter(|text| !text.contains('%'))
        .map(|text| text.split_once('#').unwrap_or((text, "")))
        .and_then(|(file, pointer)| match file {
            "" => Some(At::new(&at.file, pointer)),
            file => Some(At::new(file.strip_suffix(".json")?, pointer)),
        });
    place.map_or_else(
        || at.child("$ref").refuse("this reference is not supported"),
        Ok,
    )
}

/// A schema for any JSON with bounds at each depth: its items and its values are itself.
pub(super) fn is_any_json(at: &At, schema: &Map<String, Value>) -> bool {
    ["items", "additionalProperties"].iter().all(|key| {
        let inner = schema.get(*key).and_then(Value::as_object);
        inner.is_some_and(|inner| {
            inner.contains_key("$ref") && target(at, inner).is_ok_and(|target| target == *at)
        })
    })
}

pub(super) fn note(schema: &Map<String, Value>) -> Option<String> {
    let text = schema
        .get("description")
        .or_else(|| schema.get("$comment"))?;
    text.as_str().map(str::to_owned)
}

/// `turn_view` is `TurnView`.
pub(super) fn title(name: &str) -> String {
    name.split(|c: char| !c.is_ascii_alphanumeric())
        .map(|word| {
            let mut letters = word.chars();
            let first = letters.next().map(|c| c.to_ascii_uppercase());
            first.into_iter().chain(letters).collect::<String>()
        })
        .collect()
}
