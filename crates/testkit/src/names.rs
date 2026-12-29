//! Find the names in a value that its schema does not have.
//!
//! JSON Schema takes an unknown name in an object unless the object is closed. An answer that a
//! test makes must not have one: a client cannot read a name that the contract does not have.
use crate::schemas::{self, BASE};
use serde_json::{Map, Value};

const CONTRACT: &str = "gateway.json";
/// An event of a session. Its word says which other definition has the rest of its fields.
const EVENT: &str = "/$defs/session_event";

type Schema = Map<String, Value>;

/// One schema: its text, its file and the JSON pointer in it.
#[derive(Clone, Debug)]
struct Place {
    schema: &'static Value,
    file: &'static str,
    pointer: String,
}

impl Place {
    fn at(file: &'static str, pointer: String) -> Result<Self, String> {
        let schema = schemas::document(file)?.pointer(&pointer);
        let schema = schema.ok_or_else(|| format!("{file}#{pointer} is not in the contract"))?;
        Ok(Self {
            schema,
            file,
            pointer,
        })
    }

    /// The schema under a keyword, a name or an index of this one.
    fn child(&self, key: &str) -> Option<Self> {
        let schema = if let Value::Array(items) = self.schema {
            items.get(key.parse::<usize>().ok()?)?
        } else {
            self.schema.get(key)?
        };
        let key = key.replace('~', "~0").replace('/', "~1");
        Some(Self {
            schema,
            file: self.file,
            pointer: format!("{}/{key}", self.pointer),
        })
    }

    /// Each schema in the list under a keyword.
    fn branches(&self, key: &str) -> Vec<Self> {
        let list = self.child(key);
        let count = list
            .as_ref()
            .and_then(|list| list.schema.as_array())
            .map_or(0, Vec::len);
        let row = |index: usize| list.as_ref()?.child(&index.to_string());
        (0..count).filter_map(row).collect()
    }

    /// The branches of a choice that take the value.
    fn chosen(&self, value: &Value) -> Result<Vec<Self>, String> {
        let choices = ["anyOf", "oneOf"]
            .into_iter()
            .flat_map(|key| self.branches(key));
        let rest = ["then", "else"]
            .into_iter()
            .filter_map(|key| self.child(key));
        let mut chosen = Vec::new();
        for branch in choices.chain(rest) {
            if branch.takes(value)? {
                chosen.push(branch);
            }
        }
        Ok(chosen)
    }

    fn takes(&self, value: &Value) -> Result<bool, String> {
        let reference = format!("{BASE}{}#{}", self.file, self.pointer);
        Ok(schemas::validator(&reference)?.is_valid(value))
    }

    /// The place that `$ref` names.
    fn follow(&self, reference: &'static str) -> Result<Self, String> {
        let (file, pointer) = reference.split_once('#').unwrap_or((reference, ""));
        let file = match file.strip_prefix(BASE).unwrap_or(file) {
            "" => self.file,
            file => file,
        };
        Self::at(file, pointer.to_owned())
    }

    /// The schema of the payload of an event.
    fn payload(&self, event: &Value) -> Result<Self, String> {
        let words = Self::at(self.file, "/$defs/session_event_type/oneOf".to_owned())?;
        let mut words = words.schema.as_array().into_iter().flatten();
        let word = words.find(|word| word.get("const") == event.get("type"));
        let name = word.and_then(|word| word.get("x-vis-payload"));
        let name = name.and_then(Value::as_str);
        let name = name.ok_or("the contract has no payload for this event")?;
        Self::at(self.file, format!("/$defs/{name}"))
    }

    /// This schema and each schema that describes the same value: a reference, each part of
    /// `allOf`, and the branches that take the value.
    fn parts(self, value: &Value, parts: &mut Vec<(Self, &'static Schema)>) -> Result<(), String> {
        let Value::Object(schema) = self.schema else {
            return Ok(());
        };
        if let Some(reference) = schema.get("$ref").and_then(Value::as_str) {
            self.follow(reference)?.parts(value, parts)?;
        }
        for branch in self.branches("allOf") {
            branch.parts(value, parts)?;
        }
        for branch in self.chosen(value)? {
            branch.parts(value, parts)?;
        }
        if self.file == CONTRACT && self.pointer == EVENT {
            self.payload(value)?.parts(value, parts)?;
        }
        parts.push((self, schema));
        Ok(())
    }
}

/// The names in an answer of a route that the schema of its status does not have, as paths.
pub(crate) fn check_answer(
    method: &str,
    path: &str,
    status: u16,
    answer: &[u8],
) -> Result<Vec<String>, String> {
    let answer: Value = serde_json::from_slice(answer).map_err(|e| e.to_string())?;
    let contract = schemas::document(CONTRACT)?;
    let route = contract.get("x-vis-routes").and_then(|rows| {
        let mut rows = rows.as_array()?.iter();
        let row = rows.find(|row| row.get("path").and_then(Value::as_str) == Some(path))?;
        row.get("operations")?.get(method.to_lowercase())
    });
    let route = route.ok_or("the contract has no such route")?;
    let own = route.pointer(&format!("/statuses/{status}/schema"));
    // A route can refuse with a status that the contract does not list for it.
    let refusal = Value::from("error_response");
    let name = own.or_else(|| match status {
        400.. => Some(&refusal),
        _ => route.get("response_schema"),
    });
    let name = name
        .and_then(Value::as_str)
        .ok_or("the route has no JSON answer")?;
    crate::validate_schema(CONTRACT, name, &answer)?;
    let mut found = Vec::new();
    let place = Place::at(CONTRACT, format!("/$defs/{name}"))?;
    walk(vec![place], &answer, "", &mut found)?;
    Ok(found)
}

fn walk(
    places: Vec<Place>,
    value: &Value,
    at: &str,
    found: &mut Vec<String>,
) -> Result<(), String> {
    // A plain value has no names below it.
    if !(value.is_object() || value.is_array()) {
        return Ok(());
    }
    let mut parts = Vec::new();
    for place in places {
        place.parts(value, &mut parts)?;
    }
    match value {
        Value::Object(fields) => fields.iter().try_for_each(|(name, value)| {
            let at = format!("{at}/{name}");
            if let Some(places) = field(&parts, name) {
                return walk(places, value, &at, found);
            }
            found.push(at);
            Ok(())
        }),
        Value::Array(items) => {
            let places = below(&parts, "items");
            let own = |index: usize| {
                let index = index.to_string();
                let row = |(place, _): &(Place, _)| place.child("prefixItems")?.child(&index);
                parts.iter().filter_map(row).collect::<Vec<_>>()
            };
            let mut rows = items.iter().enumerate();
            rows.try_for_each(|(index, value)| {
                let places = [places.clone(), own(index)].concat();
                walk(places, value, &format!("{at}/{index}"), found)
            })
        }
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => Ok(()),
    }
}

/// The schemas under one keyword of each part.
fn below(parts: &[(Place, &Schema)], key: &str) -> Vec<Place> {
    let rows = parts.iter().filter_map(|(place, _)| place.child(key));
    rows.filter(|place| place.schema.is_object()).collect()
}

/// The schemas of a field. `None` when the parts have fields and this is not one of them.
fn field(parts: &[(Place, &Schema)], name: &str) -> Option<Vec<Place>> {
    let named: Vec<_> = parts
        .iter()
        .filter_map(|(place, _)| place.child("properties")?.child(name))
        .collect();
    if !named.is_empty() {
        return Some(named);
    }
    let has = |key| parts.iter().any(|(_, schema)| schema.contains_key(key));
    let is_open = parts.iter().any(|(_, schema)| {
        let rest = schema.get("additionalProperties");
        rest.is_some_and(|rest| *rest != Value::Bool(false))
    });
    (is_open || has("patternProperties") || !has("properties"))
        .then(|| below(parts, "additionalProperties"))
}
