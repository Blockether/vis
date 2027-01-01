//! Refuse a schema of the contract that says something else than its author meant.
//!
//! A reader of JSON Schema skips a keyword that it does not know, so a misspelt one limits
//! nothing. This check knows each keyword, type and `x-vis-` key, follows each reference, and
//! looks for the property of each required name.
//!
//! Vis gives its own data a shape. Only data of someone else stays open, and then the description
//! says who chooses it, for example "The model chooses these arguments of the tool."
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};

use serde_json::{Map, Value};

use crate::{contract_names, openapi};

/// Who can own data that the contract does not describe.
const OWNERS: &[&str] = &[
    "author",
    "caller",
    "client",
    "extension",
    "model",
    "operation",
    "person",
    "provider",
    "server",
    "setting",
    "standard",
    "tool",
];
/// What the owner does with it.
const VERBS: &[&str] = &["chooses", "defines", "keeps"];
const TYPES: &[&str] = &[
    "array", "boolean", "integer", "null", "number", "object", "string",
];
/// Keywords that hold one schema of the same value.
const BRANCH: &[&str] = &["else", "if", "not", "then"];
/// Keywords that hold a list of schemas of the same value.
const BRANCHES: &[&str] = &["allOf", "anyOf", "oneOf"];
/// Keywords that hold one schema of a part of the value.
const PART: &[&str] = &[
    "additionalProperties",
    "contains",
    "contentSchema",
    "items",
    "propertyNames",
];
/// Keywords that hold schemas by a name.
const NAMED: &[&str] = &["$defs", "patternProperties", "properties"];
/// Keywords that tell about a value and do not limit it.
const NOTES: &[&str] = &[
    "$comment",
    "$id",
    "$schema",
    "contentEncoding",
    "contentMediaType",
    "default",
    "description",
    "examples",
    "readOnly",
    "title",
    "writeOnly",
];
/// The other keywords. Each one limits the value.
const LIMITS: &[&str] = &[
    "$ref",
    "const",
    "dependentRequired",
    "enum",
    "exclusiveMaximum",
    "exclusiveMinimum",
    "format",
    "maxContains",
    "maxItems",
    "maxLength",
    "maxProperties",
    "maximum",
    "minContains",
    "minItems",
    "minLength",
    "minProperties",
    "minimum",
    "multipleOf",
    "pattern",
    "prefixItems",
    "required",
    "type",
    "uniqueItems",
];
/// The keys that Vis adds to JSON Schema. A key that no code reads does not belong here.
const EXTENSIONS: &[&str] = &[
    "x-vis-attach-limits",
    "x-vis-client",
    "x-vis-client-id",
    "x-vis-client-lease",
    "x-vis-client-pid",
    "x-vis-client-version",
    "x-vis-declaration-errors",
    "x-vis-direction",
    "x-vis-elide-above-chars",
    "x-vis-enum-aliases",
    "x-vis-error-messages",
    "x-vis-extensions",
    "x-vis-faces",
    "x-vis-fill",
    "x-vis-fold-at",
    "x-vis-form",
    "x-vis-frames",
    "x-vis-gateway-secret",
    "x-vis-group",
    "x-vis-group-labels",
    "x-vis-header-kinds",
    "x-vis-key",
    "x-vis-light",
    "x-vis-limits",
    "x-vis-magic",
    "x-vis-max-active-children",
    "x-vis-max-bytes",
    "x-vis-max-depth",
    "x-vis-max-descriptor-bytes",
    "x-vis-max-event-bytes",
    "x-vis-max-line-length",
    "x-vis-max-lines",
    "x-vis-max-media-bytes",
    "x-vis-max-nodes",
    "x-vis-max-picture-bytes",
    "x-vis-max-pixels",
    "x-vis-media-errors",
    "x-vis-min-gateway-protocol",
    "x-vis-palette-key",
    "x-vis-patch-targets",
    "x-vis-path-parameters",
    "x-vis-pattern",
    "x-vis-payload",
    "x-vis-picture-errors",
    "x-vis-pipe-transport",
    "x-vis-prefix",
    "x-vis-protocol",
    "x-vis-result-schema-children",
    "x-vis-route-sections",
    "x-vis-routes",
    "x-vis-runtime",
    "x-vis-sdk",
    "x-vis-session-tools",
    "x-vis-services",
    "x-vis-source",
    "x-vis-sse-frame-max-bytes",
    "x-vis-suppress-registry-recovery",
    "x-vis-turn-stream",
    "x-vis-turn-terminal",
    "x-vis-turn-wait-end",
    "x-vis-vertices",
    "x-vis-voice-limits",
];
/// The rules for a schema. A package can have a schema of its own.
const DRAFT: &str = "https://json-schema.org/draft/2020-12/schema";

type Documents = BTreeMap<String, Value>;

/// Check every schema in `contract/schema`.
pub(crate) fn check(root: &Path) -> std::io::Result<()> {
    let names = contract_names(root)?.into_iter();
    let documents = names
        .map(|name| {
            let schema = openapi::read_schema(root, &name);
            (name, schema)
        })
        .collect();
    let mut found = problems(&documents);
    let used: BTreeSet<_> = documents.values().flat_map(extensions).collect();
    let unused = EXTENSIONS.iter().filter(|key| !used.contains(**key));
    found.extend(unused.map(|key| format!("{key}: no schema has this key. Remove it here.")));
    if found.is_empty() {
        Ok(())
    } else {
        Err(std::io::Error::other(found.join("\n")))
    }
}

fn problems(documents: &Documents) -> Vec<String> {
    let mut check = Check {
        documents,
        problems: Vec::new(),
    };
    for (file, schema) in documents {
        let place = Place { file, schema };
        check.visit(place, &format!("{file}.json#"), &[]);
        let routes = schema.get("x-vis-routes").and_then(Value::as_array);
        for route in routes.into_iter().flatten() {
            check.route(file, route);
        }
    }
    check.problems
}

/// The `x-vis-` keys at any depth.
fn extensions(node: &Value) -> Vec<&str> {
    match node {
        Value::Array(rows) => rows.iter().flat_map(extensions).collect(),
        Value::Object(fields) => {
            let own = fields.keys().map(String::as_str);
            let own = own.filter(|key| key.starts_with("x-vis-"));
            own.chain(fields.values().flat_map(extensions)).collect()
        }
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => Vec::new(),
    }
}

/// A schema and the file that its references start from.
#[derive(Clone, Copy)]
struct Place<'a> {
    file: &'a str,
    schema: &'a Value,
}

impl<'a> Place<'a> {
    fn inner(self, schema: &'a Value) -> Self {
        Self { schema, ..self }
    }

    fn get(self, key: &str) -> Option<Self> {
        Some(self.inner(self.schema.get(key)?))
    }

    /// Each schema in a list or in a table.
    fn rows(self, key: &str) -> impl Iterator<Item = Self> {
        let rows = self.schema.get(key);
        let list = rows.and_then(Value::as_array).into_iter().flatten();
        list.map(move |schema| self.inner(schema))
    }
}

struct Check<'a> {
    documents: &'a Documents,
    problems: Vec<String>,
}

impl<'a> Check<'a> {
    fn refuse(&mut self, at: &str, why: &str) {
        self.problems.push(format!("{at}: {why}"));
    }

    /// The place that a reference names.
    fn target(&self, from: Place<'a>, path: &str) -> Option<Place<'a>> {
        let (file, pointer) = path.split_once('#').unwrap_or((path, ""));
        let file = match file.strip_suffix(".json") {
            Some(file) => file,
            None if file.is_empty() => from.file,
            None => return None,
        };
        let (file, document) = self.documents.get_key_value(file)?;
        let schema = document.pointer(pointer)?;
        Some(Place { file, schema })
    }

    /// Add `place` and each schema in it that tells about the same value.
    fn join(&self, place: Place<'a>, same: &mut Vec<Place<'a>>) {
        if same
            .iter()
            .any(|one| std::ptr::eq(one.schema, place.schema))
        {
            return;
        }
        same.push(place);
        let path = place.schema.get("$ref").and_then(Value::as_str);
        if let Some(target) = path.and_then(|path| self.target(place, path)) {
            self.join(target, same);
        }
        for branch in ["if", "then", "else"]
            .iter()
            .filter_map(|key| place.get(key))
        {
            self.join(branch, same);
        }
        for branch in BRANCHES.iter().flat_map(|key| place.rows(key)) {
            self.join(branch, same);
        }
    }

    /// The schemas of one part of a value, from each schema of the whole.
    fn part(
        &self,
        same: &[Place<'a>],
        part: impl Fn(Place<'a>) -> Option<Place<'a>>,
    ) -> Vec<Place<'a>> {
        let mut parts = Vec::new();
        for place in same.iter().filter_map(|place| part(*place)) {
            self.join(place, &mut parts);
        }
        parts
    }

    fn route(&mut self, file: &'a str, route: &'a Value) {
        let path = route.get("path").and_then(Value::as_str).unwrap_or("?");
        let operations = route.get("operations").and_then(Value::as_object);
        for (method, operation) in operations.into_iter().flatten() {
            let place = Place {
                file,
                schema: operation,
            };
            for row in place.rows("parameters") {
                let name = row.schema.get("name").and_then(Value::as_str);
                let at = format!("{method} {path}, the parameter {}", name.unwrap_or("?"));
                match row.get("schema") {
                    Some(schema) => self.visit(schema, &at, &[]),
                    None => self.refuse(&at, "a parameter needs a schema."),
                }
            }
        }
    }

    /// Check one schema. `outer` has the other schemas of the same value.
    fn visit(&mut self, place: Place<'a>, at: &str, outer: &[Place<'a>]) {
        let Some(schema) = place.schema.as_object() else {
            if !place.schema.is_boolean() {
                self.refuse(at, "a schema is an object or a boolean.");
            }
            return;
        };
        let mut same = outer.to_vec();
        self.join(place, &mut same);
        self.words(schema, at);
        self.names(schema, at, &same);
        let path = schema.get("$ref").and_then(Value::as_str);
        if path.is_some_and(|path| path != DRAFT && self.target(place, path).is_none()) {
            self.refuse(at, "this reference leads to nothing.");
        }
        if is_open(schema) && !names_an_owner(schema) {
            self.refuse(at, &closed("name the keys of this object"));
        }
        let has_items = |place: &Place<'_>| {
            ["items", "prefixItems"]
                .iter()
                .any(|key| place.schema.get(key).is_some())
        };
        if takes(schema, "array") && !same.iter().any(has_items) && !names_an_owner(schema) {
            self.refuse(at, &closed("give the items of this list a type"));
        }
        for key in schema.keys().map(String::as_str) {
            let at = format!("{at}/{key}");
            if BRANCH.contains(&key) {
                self.inside(place.get(key), &at, &same);
            } else if BRANCHES.contains(&key) {
                self.list(place.rows(key), &at, &same);
            } else if key == "prefixItems" {
                self.list(place.rows(key), &at, &[]);
            } else if PART.contains(&key) {
                self.of_any_part(place, key, &at, &same);
            } else if NAMED.contains(&key) {
                self.table(place, key, &at, &same);
            }
        }
    }

    fn inside(&mut self, place: Option<Place<'a>>, at: &str, same: &[Place<'a>]) {
        if let Some(place) = place {
            self.visit(place, at, same);
        }
    }

    /// Schemas in a list. `same` has the other schemas of the value that each of them tells about.
    fn list(&mut self, rows: impl Iterator<Item = Place<'a>>, at: &str, same: &[Place<'a>]) {
        for (index, row) in rows.enumerate() {
            let at = format!("{at}/{index}");
            self.value(row, &at);
            self.visit(row, &at, same);
        }
    }

    /// One schema for each item, or for each other key.
    fn of_any_part(&mut self, place: Place<'a>, key: &str, at: &str, same: &[Place<'a>]) {
        let Some(inner) = place.get(key) else { return };
        if key != "additionalProperties" {
            self.value(inner, at);
        }
        let parts = self.part(same, |place| place.get(key));
        self.visit(inner, at, &parts);
    }

    /// Schemas by a name.
    fn table(&mut self, place: Place<'a>, key: &str, at: &str, same: &[Place<'a>]) {
        let rows = place.schema.get(key).and_then(Value::as_object);
        for (name, schema) in rows.into_iter().flatten() {
            let (inner, at) = (place.inner(schema), format!("{at}/{name}"));
            self.value(inner, &at);
            let parts = match key {
                "properties" => self.part(same, |place| place.get(key)?.get(name)),
                _ => Vec::new(),
            };
            self.visit(inner, &at, &parts);
        }
    }

    /// The keywords and the types.
    fn words(&mut self, schema: &Map<String, Value>, at: &str) {
        let known = [BRANCH, BRANCHES, PART, NAMED, NOTES, LIMITS, EXTENSIONS];
        for key in schema.keys().map(String::as_str) {
            if !known.iter().any(|keys| keys.contains(&key)) {
                self.refuse(at, &format!("the keyword `{key}` is not known."));
            }
        }
        let one = schema.get("type");
        let types = one.and_then(Value::as_array).map(Vec::as_slice);
        for kind in types.or(one.map(std::slice::from_ref)).unwrap_or_default() {
            if !kind.as_str().is_some_and(|kind| TYPES.contains(&kind)) {
                self.refuse(at, &format!("the type {kind} is not known."));
            }
        }
    }

    /// Each name that a rule needs is a property.
    fn names(&mut self, schema: &Map<String, Value>, at: &str, same: &[Place<'a>]) {
        let required = schema.get("required").and_then(Value::as_array);
        let table = schema.get("dependentRequired").and_then(Value::as_object);
        let table = table.into_iter().flatten();
        let depending = table.flat_map(|(name, others)| {
            let others = others.as_array().into_iter().flatten();
            std::iter::once(name.as_str()).chain(others.filter_map(Value::as_str))
        });
        let required = required.into_iter().flatten().filter_map(Value::as_str);
        for name in required.chain(depending) {
            let is_property = |place: &Place<'_>| {
                let fields = place.schema.get("properties");
                fields.is_some_and(|fields| fields.get(name).is_some())
            };
            if !same.iter().any(is_property) {
                self.refuse(at, &format!("the required `{name}` is not a property."));
            }
        }
    }

    /// A schema that takes any JSON says whose data it is.
    fn value(&mut self, place: Place<'a>, at: &str) {
        let is_any = match place.schema {
            Value::Bool(is_any) => *is_any,
            Value::Object(schema) => {
                let is_note =
                    |key: &String| NOTES.contains(&key.as_str()) || key.starts_with("x-vis-");
                schema.keys().all(is_note) && !names_an_owner(schema)
            }
            Value::Null | Value::Number(_) | Value::String(_) | Value::Array(_) => false,
        };
        if is_any {
            self.refuse(at, &closed("give this value a type"));
        }
    }
}

fn closed(what: &str) -> String {
    format!(
        "{what}. If the data belongs to someone else, say so in the description: \"The <owner> \
         chooses ...\" or \"The <owner> defines ...\". An owner is one of: {}.",
        OWNERS.join(", ")
    )
}

/// Whether the schema takes an object and says nothing about its keys and their values.
fn is_open(schema: &Map<String, Value>) -> bool {
    let is_free = schema.get("additionalProperties").is_none_or(|values| {
        values == &Value::Bool(true) || values.as_object().is_some_and(Map::is_empty)
    });
    let is_empty = |rows: &Value| rows.as_object().is_some_and(Map::is_empty);
    let has_shape = ["patternProperties", "properties"]
        .iter()
        .any(|key| schema.get(*key).is_some_and(|rows| !is_empty(rows)))
        || ["$ref", "const", "enum", "if"]
            .iter()
            .chain(BRANCHES)
            .any(|key| schema.contains_key(*key));
    takes(schema, "object") && is_free && !has_shape
}

fn takes(schema: &Map<String, Value>, kind: &str) -> bool {
    schema.get("type").is_some_and(|own| {
        let list = own.as_array().map(Vec::as_slice);
        list.unwrap_or(std::slice::from_ref(own))
            .iter()
            .any(|own| own == kind)
    })
}

fn names_an_owner(schema: &Map<String, Value>) -> bool {
    let text = schema.get("description").and_then(Value::as_str);
    let words: Vec<&str> = text.unwrap_or_default().split_whitespace().collect();
    words
        .windows(2)
        .any(|pair| matches!(pair, [owner, verb] if OWNERS.contains(owner) && VERBS.contains(verb)))
}

#[cfg(test)]
mod tests {
    use serde_json::{Value, json};

    /// The problems of `case.json`, beside a file with one definition.
    fn problems(schema: &Value) -> Vec<String> {
        let other = json!({"$defs": {"word": {"type": "string"}}});
        let files = [("case", schema.clone()), ("other", other)];
        super::problems(&files.map(|(name, schema)| (name.to_owned(), schema)).into())
    }

    fn refuses(cases: &[(Value, &str)]) {
        for (schema, start) in cases {
            let found = problems(schema);
            assert!(
                matches!(found.as_slice(), [one] if one.starts_with(start)),
                "{schema}: {found:?}"
            );
        }
    }

    #[test]
    fn a_misspelt_word_is_refused() {
        refuses(&[
            (
                json!({"type":"string","maxLenght":4}),
                "case.json#: the keyword `maxLenght` is not known",
            ),
            (
                json!({"$defs":{"a":{"type":"array","items":{"type":"text"}}}}),
                "case.json#/$defs/a/items: the type \"text\" is not known",
            ),
            (
                json!({"type":["string","nil"]}),
                "case.json#: the type \"nil\" is not known",
            ),
            (
                json!({"type":"string","x-vis-unknown":4}),
                "case.json#: the keyword `x-vis-unknown` is not known",
            ),
            (
                json!({"properties":{"a":{"$ref":"other.json#/$defs/wrod"}}}),
                "case.json#/properties/a: this reference leads to nothing",
            ),
            (
                json!({"properties":{"a":{"$ref":"another.json#/$defs/word"}}}),
                "case.json#/properties/a: this reference leads to nothing",
            ),
            (
                json!({"x-vis-routes":[{"path":"/a","operations":{"get":{"parameters":[
                    {"name":"b","schema":{"type":"int"}}]}}}]}),
                "get /a, the parameter b: the type \"int\" is not known",
            ),
        ]);
    }

    #[test]
    fn a_required_name_is_a_property() {
        refuses(&[
            (
                json!({"properties":{"id":{"type":"string"}},"required":["idd"]}),
                "case.json#: the required `idd` is not a property",
            ),
            (
                json!({"properties":{"a":{"type":"string"}},"dependentRequired":{"a":["b"]}}),
                "case.json#: the required `b` is not a property",
            ),
            (
                json!({"properties":{"a":{"type":"string"}},"oneOf":[{"required":["b"]}]}),
                "case.json#/oneOf/0: the required `b` is not a property",
            ),
        ]);
        let deep = json!({
            "properties": {"a": {"$ref": "#/$defs/a"}},
            "if": {"required": ["a"]},
            "then": {"properties": {"a": {"required": ["b"]}}},
            "$defs": {"a": {"properties": {"b": {"type": "string"}}}},
        });
        assert_eq!(problems(&deep), Vec::<String>::new());
    }

    #[test]
    fn open_data_without_an_owner_is_refused() {
        refuses(&[
            (json!({"type":"object"}), "case.json#: name the keys"),
            (
                json!({"type":["object","null"]}),
                "case.json#: name the keys",
            ),
            (
                json!({"type":"object","additionalProperties":true}),
                "case.json#: name the keys",
            ),
            (
                json!({"type":"object","additionalProperties":{}}),
                "case.json#: name the keys",
            ),
            (
                json!({"type":"object","properties":{}}),
                "case.json#: name the keys",
            ),
            (
                json!({"type":"object","description":"The facts of a call."}),
                "case.json#: name the keys",
            ),
            (
                json!({"$defs":{"type":{"type":"array","items":{"type":"object"}}}}),
                "case.json#/$defs/type/items: name the keys",
            ),
            (
                json!({"type":"object","properties":{"default":{"type":"object"}}}),
                "case.json#/properties/default: name the keys",
            ),
            (
                json!({"properties":{"a":{}}}),
                "case.json#/properties/a: give this value a type",
            ),
            (
                json!({"properties":{"a":true}}),
                "case.json#/properties/a: give this value a type",
            ),
            (
                json!({"type":"array","items":{}}),
                "case.json#/items: give this value a type",
            ),
            (
                json!({"properties":{"a":{"type":["array","null"]}}}),
                "case.json#/properties/a: give the items of this list a type",
            ),
            (
                json!({"$defs":{"a":{"description":"The answer.","default":1}}}),
                "case.json#/$defs/a: give this value a type",
            ),
        ]);
    }

    #[test]
    fn a_shape_or_an_owner_is_enough() {
        for schema in [
            json!({"type":"object","additionalProperties":false}),
            json!({"type":"object","properties":{},"additionalProperties":false}),
            json!({"type":"object","additionalProperties":{"type":"string"}}),
            json!({"type":"object","description":"The model chooses these arguments."}),
            json!({"type":"object","description":"Free data. The MCP standard defines it."}),
            json!({"properties":{"a":{"description":"The extension keeps this value."}}}),
            json!({"type":"string"}),
            json!({"const":{"type":"object"}}),
            json!({"type":"integer","default":{"type":"object"}}),
            json!({"type":"array","items":{"type":"string"},"oneOf":[{"type":"array"}]}),
            json!({"properties":{"a":{"type":"string"}},"if":{"properties":{"a":{"minLength":1}}}}),
        ] {
            assert_eq!(problems(&schema), Vec::<String>::new(), "{schema}");
        }
    }
}
