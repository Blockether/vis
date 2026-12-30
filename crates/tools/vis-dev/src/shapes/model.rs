//! Reads the schemas of the contract, and gives each place in them one name.
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt, io,
    path::Path,
};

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
    "writeOnly",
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
/// Keys that make a type.
pub(super) const SHAPE: &[&str] = &[
    "$ref",
    "additionalProperties",
    "allOf",
    "anyOf",
    "const",
    "enum",
    "items",
    "oneOf",
    "properties",
    "propertyNames",
    "required",
    "type",
];
/// The schema of the gateway. The names of its definitions stand alone.
pub(super) const GATEWAY: &str = "gateway";

pub(super) type Result<T> = std::result::Result<T, String>;

#[cfg_attr(test, derive(Clone))]
pub(super) struct Documents(BTreeMap<String, Value>);

impl Documents {
    pub(super) fn plugins(&self) -> impl Iterator<Item = &String> {
        self.0.iter().filter_map(|(name, schema)| {
            (schema
                .pointer("/$defs/plugin/properties/id/const")
                .is_some()
                && schema.pointer("/$defs/invocation").is_some())
            .then_some(name)
        })
    }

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

    /// The places that the routes of the gateway take as a body.
    pub(super) fn requests(&self) -> BTreeSet<At> {
        let gateway = self.0.get(GATEWAY);
        let routes = gateway.and_then(|gateway| gateway.get("x-vis-routes")?.as_array());
        let operations = routes
            .into_iter()
            .flatten()
            .filter_map(|route| route.get("operations")?.as_object())
            .flat_map(Map::values);
        let names = operations.filter_map(|operation| operation.get("request_schema")?.as_str());
        // The signed identity portal is not in the SDK route catalog.
        let identity_chat = [
            "space_room",
            "space_share",
            "space_write",
            "space_open",
            "space_session_ref",
            "space_session_turn",
            "space_session_interrupt",
        ];
        names
            .chain(identity_chat)
            .map(|name| match name.split_once(".json#") {
                Some((file, pointer)) => At::new(file, pointer),
                None => At::new(GATEWAY, "").child("$defs").child(name),
            })
            .map(|at| self.resolved(&at).unwrap_or(at))
            .collect()
    }

    /// For each type of node: the keys that a `set` of a patch changes.
    pub(super) fn patch_targets(&self) -> BTreeMap<String, Vec<String>> {
        let at = At::new("view", "/$defs/live_op/x-vis-patch-targets/set");
        let rows = self.value(&at).ok().and_then(Value::as_object);
        let keys = |keys: &Value| {
            let keys = keys.as_array().into_iter().flatten();
            keys.filter_map(Value::as_str).map(str::to_owned).collect()
        };
        let rows = rows.into_iter().flatten();
        rows.map(|(kind, row)| (kind.clone(), keys(row))).collect()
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
        self.0.entry(name.to_owned()).or_default()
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

    pub(super) fn is_definition(&self) -> bool {
        let outer = self.pointer.rsplit_once('/').map(|(outer, _)| outer);
        outer == Some("/$defs")
    }

    /// The keys that lead from the file to this place.
    pub(super) fn keys(&self) -> Vec<String> {
        let keys = self.pointer.split('/').skip(1);
        keys.map(|key| key.replace("~1", "/").replace("~0", "~"))
            .collect()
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

/// Whether `key` says nothing about the type.
pub(super) fn is_about(key: &str) -> bool {
    key.starts_with("x-")
        || [NOTES, ABOUT, BOUNDS, LIMITS, RULES]
            .iter()
            .any(|keys| keys.contains(&key))
}

/// Refuse a key that is not in `known` and that can change the type.
pub(super) fn check_keys(at: &At, schema: &Map<String, Value>, known: &[&str]) -> Result<()> {
    let mut keys = schema.keys().map(String::as_str);
    keys.find(|key| !known.contains(key) && !is_about(key))
        .map_or(Ok(()), |key| {
            at.child(key).refuse("this keyword is not supported")
        })
}

/// The words of `type`.
pub(super) fn types<'a>(at: &At, schema: &'a Map<String, Value>) -> Result<Vec<&'a str>> {
    match schema.get("type") {
        None => Ok(Vec::new()),
        Some(Value::String(kind)) => Ok(vec![kind]),
        Some(Value::Array(rows)) => Ok(rows.iter().filter_map(Value::as_str).collect()),
        Some(_) => at.child("type").refuse("this is not a type"),
    }
}

pub(super) fn list<'a>(at: &At, value: &'a Value) -> Result<&'a [Value]> {
    match value.as_array() {
        Some(rows) if !rows.is_empty() => Ok(rows),
        _ => at.refuse("this is not a list with values"),
    }
}

/// The fields that `not` keeps out of an object, or nothing when `not` is another rule.
pub(super) fn absent(schema: &Map<String, Value>) -> Option<Vec<&str>> {
    fn one(rule: &Value) -> Option<&str> {
        match only_required(rule).as_slice() {
            [name] => Some(name),
            _ => None,
        }
    }
    let Some(rule) = schema.get("not") else {
        return Some(Vec::new());
    };
    let rows = rule.as_object().filter(|rule| rule.len() == 1);
    let rows = rows.and_then(|rule| rule.get("anyOf")?.as_array());
    rows.map_or_else(
        || one(rule).map(|name| vec![name]),
        |rows| rows.iter().map(one).collect(),
    )
}

/// The keys that `row` needs, when it says nothing else.
pub(super) fn only_required(row: &Value) -> Vec<&str> {
    let row = row.as_object().filter(|row| row.len() == 1);
    let names = row.and_then(|row| row.get("required")?.as_array());
    names
        .into_iter()
        .flatten()
        .filter_map(Value::as_str)
        .collect()
}

/// No other branch of a `oneOf` may match an object with the fields `mine`. So the one key that
/// another branch adds is absent.
pub(super) fn excluded<'a>(
    mine: &[&str],
    rows: impl IntoIterator<Item = &'a Value>,
) -> Vec<&'a str> {
    let added = rows.into_iter().filter_map(|other| {
        let others = only_required(other);
        let mut added = others.into_iter().filter(|name| !mine.contains(name));
        added.next().filter(|_| added.next().is_none())
    });
    added.collect()
}

/// The fields that the branch of a rule names.
pub(super) fn named_fields(branch: &Value) -> impl Iterator<Item = &str> {
    let fields = branch.get("properties").and_then(Value::as_object);
    let needed = branch.get("required").and_then(Value::as_array);
    let fields = fields.into_iter().flatten().map(|(name, _)| name.as_str());
    fields.chain(needed.into_iter().flatten().filter_map(Value::as_str))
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

/// The definition that `at` only points to.
pub(super) fn wrapped(documents: &Documents, at: &At) -> Result<Option<At>> {
    let Some(schema) = documents.value(at)?.as_object() else {
        return at.refuse("this is not an object");
    };
    let is_wrapper = schema
        .keys()
        .all(|key| key == "$ref" || NOTES.contains(&key.as_str()));
    match schema.get("$ref") {
        Some(_) if is_wrapper => target(at, schema).map(Some),
        _ => Ok(None),
    }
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

/// `gateway.json/$defs/turn_view` is `TurnView`. Each other file puts its name before it.
pub(super) fn type_name(at: &At) -> String {
    let name = at.pointer.rsplit('/').next().unwrap_or_default();
    if at.file == GATEWAY {
        title(name)
    } else {
        title(&format!("{} {name}", at.file))
    }
}
