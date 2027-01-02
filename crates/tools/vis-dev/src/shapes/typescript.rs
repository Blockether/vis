//! Prints every definition of the gateway wire schemas as TypeScript types for the Companion.
//!
//! The types say what a value holds. They do not check a value, and they leave no code in the
//! bundle. A form of the schema without a rule here is an error with its place.
use std::{
    cell::RefCell,
    collections::{BTreeMap, BTreeSet, VecDeque},
};

use serde::Deserialize;
use serde_json::{Map, Value};
use vis_dev::route_words::{Audience, Method, RequestBody, ResponseKind};

use super::events;
use super::model::{
    At, Documents, GATEWAY, Result, SHAPE, absent, check_keys, excluded, is_any_json, list,
    named_fields, note, only_required, required, target, type_name, types, wrapped,
};

/// The keys of a type that only this printer knows.
const MORE: &[&str] = &["patternProperties", "prefixItems"];

/// The definitions whose own name is the name of a gateway definition.
const NAMES: &[(&str, &str, &str)] = &[
    ("provider", "/$defs/models", "ProviderModelRows"),
    ("task", "/$defs/status", "TaskStatusRecord"),
];

/// The files that the Companion reads beside the answers of the gateway: its dev server finds a
/// running gateway in the registry.
const FILES: &[&str] = &["state"];

/// The map from the word of an event to its payload.
const EVENTS: &str = "EventPayloads";
const ROUTES: &str = "GatewayJsonRoutes";

#[derive(Deserialize)]
struct Route {
    audience: Audience,
    path: String,
    operations: BTreeMap<Method, Operation>,
}

#[derive(Deserialize)]
struct Operation {
    request: RequestBody,
    request_schema: Option<String>,
    request_media: Option<Vec<String>>,
    body_required: Option<bool>,
    response: ResponseKind,
    response_schema: Option<String>,
    statuses: BTreeMap<String, Status>,
}

#[derive(Deserialize)]
struct Status {
    transport: Option<ResponseKind>,
    schema: Option<String>,
    media: Option<Vec<String>>,
}

impl Operation {
    /// Each successful status must return the same JSON type.
    fn json_response(&self) -> Option<&str> {
        let response = self.response_schema.as_deref()?;
        if self.response != ResponseKind::Json || self.request_media.is_some() {
            return None;
        }
        let mixed = self.statuses.iter().any(|(code, status)| {
            code.starts_with('2')
                && (status.media.is_some()
                    || status
                        .transport
                        .is_some_and(|kind| kind != ResponseKind::Json)
                    || status
                        .schema
                        .as_deref()
                        .is_some_and(|name| name != response))
        });
        (!mixed).then_some(response)
    }
}

#[derive(Clone, PartialEq)]
enum Type {
    /// A name, a literal or a scalar.
    Word(String),
    List(Box<Self>),
    Tuple(Vec<Item>),
    Map {
        key: Option<Box<Self>>,
        value: Box<Self>,
    },
    Object(Vec<Field>),
    Union(Vec<Self>),
    Both(Vec<Self>),
}

#[derive(Clone, PartialEq)]
struct Item {
    kind: Type,
    mark: Mark,
}

#[derive(Clone, Copy, PartialEq)]
enum Mark {
    Required,
    Optional,
    Rest,
}

#[derive(Clone, PartialEq)]
struct Field {
    name: String,
    doc: Option<String>,
    is_required: bool,
    kind: Type,
}

struct Printer<'a> {
    documents: &'a Documents,
    /// The type name of each definition.
    names: BTreeMap<At, String>,
    /// The places where the schema allows any JSON.
    open: RefCell<BTreeSet<String>>,
    /// The references without a name that this place goes through.
    inlined: RefCell<Vec<At>>,
}

fn definitions_for_sdk(documents: &Documents, files: &[String]) -> Result<Vec<At>> {
    let mut result = Vec::new();
    for file in files {
        let root = At::new(file, "");
        if file != GATEWAY && has_shape(documents.value(&root)?) {
            result.push(root);
        }
        result.extend(documents.definitions(file));
    }
    for key in ["handle", "shell_wait_request"] {
        result.push(At::new("session-services", &format!("/$defs/{key}")));
    }
    Ok(result)
}

/// The source of the types file.
pub(super) fn print(documents: &Documents) -> Result<String> {
    let files = reached(documents)?;
    let mut names = BTreeMap::new();
    let mut owners: BTreeMap<String, At> = BTreeMap::new();
    let mut definitions = Vec::new();
    for at in definitions_for_sdk(documents, &files)? {
        let wrapped = wrapped(documents, &at)?;
        let name = title(&at);
        names.insert(at.clone(), name.clone());
        if wrapped.is_some_and(|target| title(&target) == name) {
            continue;
        }
        if let Some(other) = owners.insert(name.clone(), at.clone()) {
            return at.refuse(format_args!("{other} has the name {name} too"));
        }
        definitions.push((name, at));
    }
    let printer = Printer {
        documents,
        names,
        open: RefCell::new(BTreeSet::new()),
        inlined: RefCell::new(Vec::new()),
    };
    let mut body = String::new();
    for (name, at) in definitions {
        body.push('\n');
        printer.definition(&mut body, &name, &at)?;
    }
    if let Some(at) = owners.get(EVENTS) {
        return at.refuse(format_args!(
            "{EVENTS} is the name of the map of the events"
        ));
    }
    printer.events(&mut body)?;
    if let Some(at) = owners.get(ROUTES) {
        return at.refuse(format_args!("{ROUTES} is the name of the SDK route map"));
    }
    printer.routes(&mut body)?;
    let mut out = String::from(
        "// @generated by `cargo run --bin vis-gen` from contract/schema/. Do not edit.\n\
         // These types tell what the gateway sends. They do not check a value.\n//\n\
         // The contract leaves these places open, so their type is any JSON:\n",
    );
    for place in printer.open.into_inner() {
        out.push_str(&format!("//   {place}\n"));
    }
    out.push_str(
        "\nexport type JsonValue =\n  | string\n  | number\n  | boolean\n  | null\n  \
         | JsonValue[]\n  | { [key: string]: JsonValue };\n",
    );
    out.push_str(&body);
    Ok(out)
}

/// The source of the types of one schema file, for a package that has no other part of the
/// contract. Each closed word list is a value too, so that an app can show the choices.
pub(super) fn print_file(documents: &Documents, file: &str) -> Result<String> {
    let definitions = documents.definitions(file);
    let names = definitions.iter().map(|at| (at.clone(), title(at)));
    let printer = Printer {
        documents,
        names: names.collect(),
        open: RefCell::new(BTreeSet::new()),
        inlined: RefCell::new(Vec::new()),
    };
    let mut out = format!(
        "// @generated by `cargo run --bin vis-gen` from contract/schema/{file}.json. Do not edit.\n"
    );
    for at in &definitions {
        out.push('\n');
        let name = title(at);
        let schema = documents.object(at)?;
        if let Some(words) = schema.get("enum") {
            let list = at.pointer.rsplit('/').next().unwrap_or_default();
            let list = format!("{file}_{list}s").to_ascii_uppercase();
            doc(&mut out, "", note(schema).as_deref());
            out.push_str(&format!("export const {list} = [\n"));
            for word in self::list(at, words)? {
                out.push_str(&format!("  {},\n", quoted(word)));
            }
            out.push_str(&format!(
                "] as const;\n\nexport type {name} = (typeof {list})[number];\n"
            ));
        } else {
            printer.definition(&mut out, &name, at)?;
        }
    }
    if let Some(place) = printer.open.into_inner().first() {
        return Err(format!("{place}: a package needs a type here"));
    }
    Ok(out)
}

/// The names of `GATEWAY`, of [`FILES`] and of each schema file that these lead to.
fn reached(documents: &Documents) -> Result<Vec<String>> {
    fn references(value: &Value, found: &mut VecDeque<String>) {
        match value {
            Value::Object(rows) => {
                for (key, row) in rows {
                    let reference =
                        matches!(key.as_str(), "$ref" | "request_schema" | "response_schema");
                    match row.as_str().and_then(|text| text.split_once(".json")) {
                        Some((file, _)) if reference => found.push_back(file.to_owned()),
                        _ => references(row, found),
                    }
                }
            }
            Value::Array(rows) => rows.iter().for_each(|row| references(row, found)),
            Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => {}
        }
    }
    let mut others = BTreeSet::new();
    let mut found: VecDeque<_> = FILES.iter().map(|file| (*file).to_owned()).collect();
    references(documents.value(&At::new(GATEWAY, ""))?, &mut found);
    while let Some(file) = found.pop_front() {
        if file != GATEWAY && !others.contains(&file) {
            references(documents.value(&At::new(&file, ""))?, &mut found);
            others.insert(file);
        }
    }
    Ok(std::iter::once(GATEWAY.to_owned()).chain(others).collect())
}

fn title(at: &At) -> String {
    let is_here =
        |(file, pointer, _): &&(&str, &str, &str)| at.file == *file && at.pointer == *pointer;
    let own = NAMES.iter().find(is_here);
    own.map_or_else(|| type_name(at), |(.., name)| (*name).to_owned())
}

fn has_shape(schema: &Value) -> bool {
    schema.as_object().is_some_and(|schema| {
        let has = |key: &String| {
            [SHAPE, MORE]
                .iter()
                .any(|keys| keys.contains(&key.as_str()))
        };
        schema.keys().any(has) || absent(schema).is_some_and(|names| !names.is_empty())
    })
}

impl Printer<'_> {
    fn route_name(&self, schema: &str) -> Result<&str> {
        let at = schema.split_once(".json#").map_or_else(
            || At::new(GATEWAY, "/$defs").child(schema),
            |(file, pointer)| At::new(file, pointer),
        );
        self.names.get(&at).map_or_else(
            || at.refuse("a route needs a named schema"),
            |name| Ok(name.as_str()),
        )
    }

    fn route(&self, out: &mut String, path: &str, method: Method, op: &Operation) -> Result<()> {
        let Some(response) = op.json_response() else {
            return Ok(());
        };
        let mark = if op.body_required == Some(false) {
            "?"
        } else {
            ""
        };
        let body = match (op.request, op.request_schema.as_deref()) {
            (RequestBody::None, None) => String::new(),
            (RequestBody::Json, Some(schema)) => {
                format!("body{mark}: {}; ", self.route_name(schema)?)
            }
            _ => return Ok(()),
        };
        let key = quoted(&Value::String(format!("{} {path}", method.as_str())));
        let name = self.route_name(response)?;
        out.push_str(&format!("  {key}: {{ {body}response: {name} }};\n"));
        Ok(())
    }

    fn routes(&self, out: &mut String) -> Result<()> {
        let at = At::new(GATEWAY, "/x-vis-routes");
        let routes = Vec::<Route>::deserialize(self.documents.value(&at)?)
            .or_else(|error| at.refuse(error))?;
        out.push_str(&format!("\nexport interface {ROUTES} {{\n"));
        for route in routes
            .into_iter()
            .filter(|row| row.audience == Audience::Sdk)
        {
            for (method, op) in route.operations {
                self.route(out, &route.path, method, &op)?;
            }
        }
        out.push_str("}\n");
        Ok(())
    }

    fn definition(&self, out: &mut String, name: &str, at: &At) -> Result<()> {
        let schema = self.documents.value(at)?;
        let kind = self.value(at, &[])?;
        doc(out, "", schema.as_object().and_then(note).as_deref());
        // Closed tool argument objects must be assignable to JSON map values.
        if let Type::Object(fields) = &kind
            && at.file != "session-services"
            && !fields.is_empty()
        {
            out.push_str(&format!("export interface {name} "));
            object(out, fields, "");
            out.push('\n');
        } else {
            alias(out, name, &kind);
        }
        Ok(())
    }

    /// The payload of each session event, from `session_event_type`.
    fn events(&self, out: &mut String) -> Result<()> {
        let mut fields = Vec::new();
        for row in events::rows(self.documents)? {
            let Some(name) = self.names.get(&row.payload) else {
                return row.at.refuse("the payload of an event needs a name");
            };
            fields.push(Field {
                name: row.wire.to_owned(),
                doc: note(row.schema),
                is_required: true,
                kind: word(name),
            });
        }
        out.push_str(&format!(
            "\n/** The payload of each session event. */\nexport interface {EVENTS} "
        ));
        object(out, &fields, "");
        out.push('\n');
        Ok(())
    }

    /// The type at `at`. `around` holds the schemas that apply to the same value.
    fn value(&self, at: &At, around: &[At]) -> Result<Type> {
        Ok(self.told(at, around)?.unwrap_or_else(|| self.open(at)))
    }

    /// What the schema at `at` says about the type, or nothing.
    fn told(&self, at: &At, around: &[At]) -> Result<Option<Type>> {
        let schema = match self.documents.value(at)? {
            Value::Bool(true) => return Ok(None),
            Value::Bool(false) => return Ok(Some(word("never"))),
            Value::Object(schema) => schema,
            Value::Null | Value::Number(_) | Value::String(_) | Value::Array(_) => {
                return at.refuse("this is not a schema");
            }
        };
        check_keys(at, schema, &[SHAPE, MORE].concat())?;
        let around: Vec<At> = [around, std::slice::from_ref(at)].concat();
        let mut parts = Vec::new();
        if schema.contains_key("$ref") {
            parts.push(self.reference(at, schema)?);
        }
        if let Some(rows) = schema.get("allOf") {
            let here = at.child("allOf");
            for (index, row) in list(&here, rows)?.iter().enumerate() {
                let place = here.child(&index.to_string());
                self.check_rule(&place, row, &around)?;
                parts.extend(self.told(&place, &around)?);
            }
        }
        for union in ["anyOf", "oneOf"] {
            if let Some(rows) = schema.get(union) {
                parts.extend(self.union(&at.child(union), rows, union, &around)?);
            }
        }
        self.check_rule(at, &Value::Object(schema.clone()), &around)?;
        let own = self.own(at, schema, &around, !parts.is_empty())?;
        let mut kinds: Vec<Type> = Vec::new();
        for part in own.into_iter().chain(parts) {
            if let Type::Both(rows) = part {
                kinds.extend(rows);
            } else {
                kinds.push(part);
            }
        }
        kinds.dedup();
        // Any JSON beside a more exact part says nothing new.
        if kinds.iter().any(|kind| !self.is_any(kind)) {
            kinds.retain(|kind| !self.is_any(kind));
        }
        match kinds.len() {
            0 => Ok(None),
            1 => Ok(Some(kinds.remove(0))),
            _ => Ok(Some(Type::Both(kinds))),
        }
    }

    fn open(&self, at: &At) -> Type {
        self.open.borrow_mut().insert(at.to_string());
        word("JsonValue")
    }

    fn reference(&self, at: &At, schema: &Map<String, Value>) -> Result<Type> {
        let target = target(at, schema)?;
        if let Some(name) = self.names.get(&target) {
            return Ok(word(name));
        }
        // A reference into a definition, such as `#/$defs/turn/properties/status`.
        if self.inlined.borrow().contains(&target) {
            return at.child("$ref").refuse("this reference leads to itself");
        }
        self.inlined.borrow_mut().push(target.clone());
        let kind = self.value(&target, &[]);
        self.inlined.borrow_mut().pop();
        kind
    }

    fn union(&self, at: &At, rows: &Value, union: &str, around: &[At]) -> Result<Option<Type>> {
        let rows = list(at, rows)?;
        let mut kinds: Vec<Type> = Vec::new();
        for (index, row) in rows.iter().enumerate() {
            let place = at.child(&index.to_string());
            let Some(mut kind) = self.told(&place, around)? else {
                // This branch takes each value of the parts around the union.
                return Ok(None);
            };
            let mine = only_required(row);
            if let Type::Object(fields) = &mut kind
                && union == "oneOf"
                && !mine.is_empty()
            {
                fields.extend(excluded(&mine, rows).into_iter().map(never));
            }
            if let Type::Union(rows) = kind {
                kinds.extend(rows);
            } else {
                kinds.push(kind);
            }
        }
        Ok(Some(one_of(kinds)))
    }

    /// The type that the keys of this schema say without its references and unions.
    fn own(
        &self,
        at: &At,
        schema: &Map<String, Value>,
        around: &[At],
        has_parts: bool,
    ) -> Result<Option<Type>> {
        let types = types(at, schema)?;
        if let Some(value) = schema.get("const") {
            return literal(at, std::slice::from_ref(value), &types).map(Some);
        }
        if let Some(values) = schema.get("enum") {
            return literal(at, list(&at.child("enum"), values)?, &types).map(Some);
        }
        let has = |keys: &[&str]| keys.iter().any(|key| schema.contains_key(*key));
        if types.is_empty() && is_any_json(at, schema) {
            // Any JSON with bounds at each depth.
            return Ok(Some(self.open(at)));
        }
        let is_object = has(&[
            "additionalProperties",
            "patternProperties",
            "properties",
            "propertyNames",
            "required",
        ]) || absent(schema).is_some_and(|names| !names.is_empty());
        let is_array = has(&["items", "prefixItems"]);
        if types.is_empty() {
            let is_part = has_parts || around.len() > 1;
            return match (is_object, is_array) {
                (true, _) if is_part => self.object(at, schema, around, true),
                (true, _) => at.refuse("fields without the type \"object\""),
                (false, true) if is_part => self.array(at, schema, around).map(Some),
                (false, true) => at.refuse("items without the type \"array\""),
                (false, false) => self.other_types(at, schema, around),
            };
        }
        // `type` beside a more exact part says nothing new.
        if has_parts && types.len() == 1 && !is_object && !is_array {
            return Ok(None);
        }
        let kinds = types
            .iter()
            .map(|kind| self.typed(at, schema, around, kind, has_parts))
            .collect::<Result<Vec<_>>>()?;
        let kinds: Vec<Type> = kinds.into_iter().flatten().collect();
        Ok((!kinds.is_empty()).then(|| one_of(kinds)))
    }

    /// The types that `not` leaves for a value.
    fn other_types(
        &self,
        at: &At,
        schema: &Map<String, Value>,
        around: &[At],
    ) -> Result<Option<Type>> {
        let Some(kind) = schema.get("not").and_then(|not| not.get("type")) else {
            return Ok(None);
        };
        let kinds = ["string", "number", "boolean", "null", "array", "object"];
        let kinds = kinds.iter().filter(|word| *kind != **word);
        let kinds = kinds.map(|kind| self.typed(at, schema, around, kind, false));
        let kinds = kinds.collect::<Result<Vec<_>>>()?;
        Ok(Some(one_of(kinds.into_iter().flatten().collect())))
    }

    fn typed(
        &self,
        at: &At,
        schema: &Map<String, Value>,
        around: &[At],
        kind: &str,
        has_parts: bool,
    ) -> Result<Option<Type>> {
        Ok(Some(match kind {
            "string" | "boolean" | "null" => word(kind),
            "integer" | "number" => word("number"),
            "array" => self.array(at, schema, around)?,
            "object" => return self.object(at, schema, around, has_parts),
            kind => {
                return at
                    .child("type")
                    .refuse(format_args!("the type {kind:?} is not supported"));
            }
        }))
    }

    fn array(&self, at: &At, schema: &Map<String, Value>, around: &[At]) -> Result<Type> {
        if let Some(rows) = schema.get("prefixItems") {
            return self.tuple(at, schema, rows);
        }
        let base = self.base(at, around, &["items"])?;
        let told = if schema.contains_key("items") {
            self.told(&at.child("items"), base.as_slice())?
        } else {
            None
        };
        let item = match (told, base) {
            (Some(item), _) => item,
            (None, Some(base)) => self.value(&base, &[])?,
            (None, None) => self.open(&at.child("items")),
        };
        Ok(Type::List(Box::new(item)))
    }

    fn tuple(&self, at: &At, schema: &Map<String, Value>, rows: &Value) -> Result<Type> {
        let here = at.child("prefixItems");
        let rows = list(&here, rows)?;
        let bound = |key| schema.get(key).and_then(Value::as_u64);
        let mut kinds = Vec::new();
        for (index, count) in (0..rows.len()).zip(1..) {
            let mark = if bound("minItems").is_some_and(|least| least >= count) {
                Mark::Required
            } else {
                Mark::Optional
            };
            kinds.push(Item {
                kind: self.value(&here.child(&index.to_string()), &[])?,
                mark,
            });
        }
        let is_exact = schema.get("items") == Some(&Value::Bool(false))
            || bound("maxItems") == u64::try_from(rows.len()).ok();
        if !is_exact {
            let kind = if schema.contains_key("items") {
                self.value(&at.child("items"), &[])?
            } else {
                self.open(&here)
            };
            kinds.push(Item {
                kind,
                mark: Mark::Rest,
            });
        }
        Ok(Type::Tuple(kinds))
    }

    /// `is_part` is true when other schemas tell more about the same value.
    fn object(
        &self,
        at: &At,
        schema: &Map<String, Value>,
        around: &[At],
        is_part: bool,
    ) -> Result<Option<Type>> {
        let properties = schema.get("properties").and_then(Value::as_object);
        let required = required(at, schema)?;
        let mut fields = Vec::new();
        for (name, value) in properties.into_iter().flatten() {
            let place = at.child("properties").child(name);
            let is_required = required.contains(&name.as_str());
            // This schema can tell more about a field that a schema around it declares.
            let base = self.base(at, around, &["properties", name])?;
            let kind = match (self.told(&place, base.as_slice())?, base) {
                (Some(kind), _) => kind,
                (None, None) => self.open(&place),
                (None, Some(base)) if is_required => self.value(&base, &[])?,
                (None, Some(_)) => continue,
            };
            fields.push(Field {
                name: name.clone(),
                doc: value.as_object().and_then(note),
                is_required,
                kind,
            });
        }
        for name in required.iter().copied() {
            if properties.is_some_and(|rows| rows.contains_key(name)) {
                continue;
            }
            let Some(place) = self.field(around, name)? else {
                return at.refuse(format_args!("no schema for the required {name:?}"));
            };
            fields.push(Field {
                name: name.to_owned(),
                doc: None,
                is_required: true,
                kind: self.value(&place, &[])?,
            });
        }
        for name in absent(schema).unwrap_or_default() {
            if required.contains(&name) {
                return at.refuse(format_args!("{name:?} is required and not allowed"));
            }
            fields.retain(|field: &Field| field.name != name);
            fields.push(never(name));
        }
        let is_closed = schema.get("additionalProperties") == Some(&Value::Bool(false));
        let has_patterns = schema
            .get("patternProperties")
            .is_some_and(Value::is_object);
        if fields.is_empty() && (has_patterns || !is_closed) {
            return self.map(at, schema, is_part);
        }
        if has_patterns {
            return at.refuse("patterns beside fields");
        }
        self.with_extra(at, schema, fields).map(Some)
    }

    /// An object with `fields` and the other keys that `additionalProperties` gives a type.
    fn with_extra(&self, at: &At, schema: &Map<String, Value>, fields: Vec<Field>) -> Result<Type> {
        if !schema
            .get("additionalProperties")
            .is_some_and(Value::is_object)
        {
            return Ok(Type::Object(fields));
        }
        let extra = self.value(&at.child("additionalProperties"), &[])?;
        // Extra keys with any JSON say no more than an open object.
        if self.is(&extra, "JsonValue") {
            return Ok(Type::Object(fields));
        }
        if fields.iter().any(|field| field.kind != extra) {
            return at.refuse("extra keys with another type than the fields");
        }
        let extra = Type::Map {
            key: None,
            value: Box::new(extra),
        };
        Ok(Type::Both(vec![Type::Object(fields), extra]))
    }

    /// An object that lists no field.
    fn map(&self, at: &At, schema: &Map<String, Value>, is_part: bool) -> Result<Option<Type>> {
        let extra = schema.get("additionalProperties");
        let patterns = schema.get("patternProperties").and_then(Value::as_object);
        let mut kinds = Vec::new();
        for name in patterns.into_iter().flatten().map(|(name, _)| name) {
            kinds.push(self.value(&at.child("patternProperties").child(name), &[])?);
        }
        match extra {
            Some(Value::Bool(false)) => {}
            Some(Value::Object(_)) => {
                kinds.push(self.value(&at.child("additionalProperties"), &[])?);
            }
            _ if patterns.is_some() => return at.refuse("open keys beside patterns"),
            _ if is_part && !schema.contains_key("propertyNames") => return Ok(None),
            _ => kinds.push(self.open(at)),
        }
        let key = match schema.get("propertyNames").filter(|rule| has_shape(rule)) {
            None => None,
            Some(_) => match self.value(&at.child("propertyNames"), std::slice::from_ref(at)) {
                Ok(kind) if self.is(&kind, "string") => None,
                kind => Some(Box::new(kind?)),
            },
        };
        Ok(Some(Type::Map {
            key,
            value: Box::new(one_of(kinds)),
        }))
    }

    /// Whether `kind` is `word`, or the name of a definition that is only that.
    fn is(&self, kind: &Type, text: &str) -> bool {
        let Type::Word(name) = kind else {
            return false;
        };
        name == text
            || self.names.iter().any(|(at, title)| {
                title == name && self.value(at, &[]).is_ok_and(|kind| kind == word(text))
            })
    }

    /// Whether `kind` is any JSON, or the name of a definition that only bounds any JSON.
    fn is_any(&self, kind: &Type) -> bool {
        let Type::Word(name) = kind else {
            return false;
        };
        name == "JsonValue"
            || self.names.iter().any(|(at, title)| {
                title == name
                    && self
                        .documents
                        .object(at)
                        .is_ok_and(|schema| !schema.contains_key("type") && is_any_json(at, schema))
            })
    }

    /// The schema of the field `name` in one of the schemas that apply to the same value.
    fn field(&self, places: &[At], name: &str) -> Result<Option<At>> {
        self.inner(places, &["properties", name], &["allOf"], None)
    }

    /// What the schemas around `at` say at `path`, without `at` itself.
    fn base(&self, at: &At, around: &[At], path: &[&str]) -> Result<Option<At>> {
        self.inner(around, path, &["allOf", "anyOf", "oneOf"], Some(at))
    }

    fn inner(
        &self,
        places: &[At],
        path: &[&str],
        parts: &[&str],
        without: Option<&At>,
    ) -> Result<Option<At>> {
        for at in places.iter().rev() {
            let Some(schema) = self.documents.value(at)?.as_object() else {
                continue;
            };
            let mut place = at.clone();
            let mut value = Some(self.documents.value(at)?);
            for key in path {
                place = place.child(key);
                value = value.and_then(|value| value.get(key));
            }
            if value.is_some() && Some(at) != without {
                return Ok(Some(place));
            }
            let mut inner = Vec::new();
            if schema.contains_key("$ref") {
                inner.push(target(at, schema)?);
            }
            // The other branches of a union say nothing about this branch.
            let is_other = |key: &str| {
                key != "allOf" && without.is_some_and(|part| part.is_in(&at.child(key)))
            };
            for key in parts.iter().filter(|key| !is_other(key)) {
                let rows = schema.get(*key).and_then(Value::as_array);
                inner.extend(
                    (0..rows.map_or(0, Vec::len))
                        .map(|index| at.child(key).child(&index.to_string()))
                        .filter(|part| !places.contains(part)),
                );
            }
            if let Some(found) = self.inner(&inner, path, parts, without)? {
                return Ok(Some(found));
            }
        }
        Ok(None)
    }

    /// A rule may not add a field to an object that lists its fields.
    fn check_rule(&self, at: &At, schema: &Value, around: &[At]) -> Result<()> {
        let mut places = around.iter().map(|at| self.documents.value(at));
        if !places.any(|schema| schema.is_ok_and(|schema| schema.get("properties").is_some())) {
            return Ok(());
        }
        for branch in ["then", "else"] {
            let Some(rule) = schema.get(branch) else {
                continue;
            };
            let places = [around, std::slice::from_ref(at)].concat();
            if let Some(name) = self.first_new(&places, named_fields(rule))? {
                return at
                    .child(branch)
                    .refuse(format_args!("it adds the field {name:?}"));
            }
        }
        Ok(())
    }

    /// The first name that no place has as a field.
    fn first_new<'n>(
        &self,
        places: &[At],
        names: impl Iterator<Item = &'n str>,
    ) -> Result<Option<&'n str>> {
        for name in names {
            if self.field(places, name)?.is_none() {
                return Ok(Some(name));
            }
        }
        Ok(None)
    }
}

fn word(text: &str) -> Type {
    Type::Word(text.to_owned())
}

fn never(name: &str) -> Field {
    Field {
        name: name.to_owned(),
        doc: None,
        is_required: false,
        kind: word("never"),
    }
}

/// One union without a second copy of a member. `null` is last.
fn one_of(kinds: Vec<Type>) -> Type {
    let mut rows: Vec<Type> = Vec::new();
    for kind in kinds {
        let inner = if let Type::Union(inner) = kind {
            inner
        } else {
            vec![kind]
        };
        for kind in inner {
            if !rows.contains(&kind) {
                rows.push(kind);
            }
        }
    }
    rows.sort_by_key(|kind| *kind == word("null"));
    if rows.len() == 1 {
        rows.remove(0)
    } else {
        Type::Union(rows)
    }
}

fn literal(at: &At, values: &[Value], types: &[&str]) -> Result<Type> {
    let mut kinds = Vec::new();
    for value in values {
        let names: &[&str] = match value {
            Value::Null => &["null"],
            Value::Bool(_) => &["boolean"],
            Value::Number(_) => &["integer", "number"],
            Value::String(_) => &["string"],
            Value::Array(_) | Value::Object(_) => {
                return at.refuse(format_args!("no literal type for {value}"));
            }
        };
        if types.is_empty() || types.iter().any(|kind| names.contains(kind)) {
            kinds.push(word(&quoted(value)));
        }
    }
    if kinds.is_empty() {
        return at.refuse("no value can match this schema");
    }
    Ok(one_of(kinds))
}

fn quoted(value: &Value) -> String {
    match value.as_str() {
        Some(text) if !text.contains(['\'', '\\', '\n']) => format!("'{text}'"),
        _ => value.to_string(),
    }
}

fn alias(out: &mut String, name: &str, kind: &Type) {
    out.push_str(&format!("export type {name} ="));
    value_of(out, kind, "");
    out.push_str(";\n");
}

/// A type after a `:` or a `=`. A long union starts on the next line.
fn value_of(out: &mut String, kind: &Type, indent: &str) {
    let mut text = String::new();
    write(&mut text, kind, indent);
    if !text.starts_with('\n') {
        out.push(' ');
    }
    out.push_str(&text);
}

fn object(out: &mut String, fields: &[Field], indent: &str) {
    let inner = format!("{indent}  ");
    out.push_str("{\n");
    for field in fields {
        doc(out, &inner, field.doc.as_deref());
        let is_plain = !field.name.starts_with(|c: char| c.is_ascii_digit())
            && field
                .name
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'$'));
        let name = if is_plain {
            field.name.clone()
        } else {
            quoted(&Value::String(field.name.clone()))
        };
        let mark = if field.is_required { "" } else { "?" };
        out.push_str(&format!("{inner}{name}{mark}:"));
        value_of(out, &field.kind, &inner);
        out.push_str(";\n");
    }
    out.push_str(indent);
    out.push('}');
}

/// A type inside a list or an intersection.
fn grouped(out: &mut String, kind: &Type, indent: &str) {
    if matches!(kind, Type::Union(_) | Type::Both(_)) {
        let mut text = String::new();
        write(&mut text, kind, indent);
        out.push('(');
        out.push_str(&text);
        if text.starts_with('\n') {
            out.push('\n');
            out.push_str(indent);
        }
        out.push(')');
    } else {
        write(out, kind, indent);
    }
}

/// One line, or a line for each member when that is too long.
fn union(out: &mut String, kinds: &[Type], indent: &str) {
    let line: Vec<String> = kinds
        .iter()
        .map(|kind| {
            let mut text = String::new();
            write(&mut text, kind, indent);
            text
        })
        .collect();
    let line = line.join(" | ");
    if !line.contains('\n') && indent.len().saturating_add(line.len()) < 80 {
        out.push_str(&line);
        return;
    }
    let inner = format!("{indent}  ");
    for kind in kinds {
        out.push_str(&format!("\n{inner}| "));
        write(out, kind, &format!("{inner}  "));
    }
}

fn write(out: &mut String, kind: &Type, indent: &str) {
    match kind {
        Type::Word(text) => out.push_str(text),
        Type::List(item) => {
            grouped(out, item, indent);
            out.push_str("[]");
        }
        Type::Tuple(items) => {
            out.push('[');
            for (index, item) in items.iter().enumerate() {
                out.push_str(if index == 0 { "" } else { ", " });
                match item.mark {
                    Mark::Required => write(out, &item.kind, indent),
                    Mark::Optional => {
                        grouped(out, &item.kind, indent);
                        out.push('?');
                    }
                    Mark::Rest => {
                        out.push_str("...");
                        grouped(out, &item.kind, indent);
                        out.push_str("[]");
                    }
                }
            }
            out.push(']');
        }
        Type::Map { key, value } => {
            out.push_str("{ [key");
            match key {
                Some(key) => {
                    out.push_str(" in ");
                    write(out, key, indent);
                    out.push_str("]?:");
                }
                None => out.push_str(": string]:"),
            }
            value_of(out, value, indent);
            out.push_str(" }");
        }
        Type::Object(fields) if fields.is_empty() => out.push_str("Record<PropertyKey, never>"),
        Type::Object(fields) => object(out, fields, indent),
        Type::Union(kinds) => union(out, kinds, indent),
        Type::Both(kinds) => {
            for (index, kind) in kinds.iter().enumerate() {
                out.push_str(if index == 0 { "" } else { " & " });
                grouped(out, kind, indent);
            }
        }
    }
}

/// The first sentence of a note. The schema holds the whole text.
fn doc(out: &mut String, indent: &str, text: Option<&str>) {
    let text = text.unwrap_or_default().split_whitespace();
    let text = text.collect::<Vec<_>>().join(" ").replace("*/", "* /");
    let end = text
        .match_indices(". ")
        .map(|(index, _)| index)
        .find(|index| {
            let before = text.get(..*index).unwrap_or_default();
            let word = before.rsplit(' ').next().unwrap_or_default();
            !matches!(word, "e.g" | "i.e" | "etc" | "vs")
        });
    let first = end.map_or(Some(text.as_str()), |end| text.get(..=end));
    if let Some(first) = first.filter(|first| !first.is_empty()) {
        out.push_str(&format!("{indent}/** {first} */\n"));
    }
}

#[test]
fn sdk_routes_pair_json_bodies_with_unambiguous_json_results() {
    vis_dev::run(|root, _| {
        let source = print(&Documents::read(root)?).unwrap();
        let (_, routes) = source
            .split_once("export interface GatewayJsonRoutes {")
            .unwrap();
        for field in [
            "'GET /v1/plugins': { response: PluginCatalog };",
            "'GET /v1/plugins/:name': { response: PluginPackage };",
            "'POST /v1/plugins/actions/run': { body: PluginCommand; response: PluginSnapshot };",
            "'POST /v1/sessions/:sid/agents': { body: AgentsSpawn; response: AgentSpawned };",
            "'POST /v1/sessions': { body?: SessionCreateRequest; response: SessionCreated };",
        ] {
            assert!(routes.contains(field), "{field}");
        }
        for mixed in [
            "POST /v1/views/live",
            "POST /v1/speech",
            "GET /v1/views/live/:view-id/events",
        ] {
            assert!(!routes.contains(&format!("'{mixed}':")));
        }
        Ok(())
    })
    .unwrap();
}
