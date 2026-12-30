//! Reads the listed shapes, and each shape that they lead to, into Rust types.
//!
//! A type may not lose a field, a word or a form of the schema. A form that would is an error
//! with its place. Bounds and rules between fields are no part of a type: they become comments.
use std::collections::{BTreeMap, BTreeSet};

use serde_json::{Map, Value};

use super::{
    Shape, list,
    model::{
        self, At, BOUNDS, Documents, LIMITS, NOTES, RULES, Result, SHAPE, check_keys, is_about,
        is_any_json, note, required, target, title,
    },
};
use crate::variant;

pub(super) struct Item {
    pub module: String,
    pub name: String,
    pub place: At,
    pub doc: Option<String>,
    pub bounds: Vec<String>,
    pub derives: &'static [&'static str],
    pub form: Form,
}

impl Item {
    /// Whether a tool declares the schema of this type.
    pub(super) fn is_declared(&self) -> bool {
        list::DECLARED.contains(&self.place.file.as_str())
    }
}

pub(super) enum Form {
    Structure {
        fields: Vec<Field>,
        /// The schema allows other keys. The struct drops them.
        is_open: bool,
        /// The map of the other keys, when their values have a type.
        others: Option<Kind>,
        /// An open object whose fields join this one through `allOf`.
        embedded: Option<(String, Kind)>,
    },
    Words(Vec<Word>),
    /// Objects that one word tells apart.
    Tagged {
        tag: String,
        variants: Vec<Variant>,
        reader: Reader,
    },
    /// Values of different JSON types.
    Either(Vec<Branch>),
}

impl Form {
    /// The names of the fields that an object of this form can have.
    fn names(&self) -> Vec<&str> {
        let (tag, fields): (_, Vec<&Field>) = match self {
            Self::Structure { fields, .. } => (None, fields.iter().collect()),
            Self::Tagged { tag, variants, .. } => {
                let fields = variants.iter().flat_map(|row| &row.fields);
                (Some(tag.as_str()), fields.collect())
            }
            Self::Words(_) | Self::Either(_) => (None, Vec::new()),
        };
        let fields = fields.iter().map(|field| field.name.as_str());
        tag.into_iter().chain(fields).collect()
    }
}

#[derive(Clone)]
pub(super) struct Word {
    pub wire: String,
    pub doc: Option<String>,
}

pub(super) struct Variant {
    pub wire: String,
    /// The name of its struct, when it does not follow from the union.
    pub name: Option<&'static str>,
    pub doc: Option<String>,
    pub fields: Vec<Field>,
    /// The schema allows other keys. The variant drops them.
    pub is_open: bool,
}

impl Item {
    /// The place of each type that this one names.
    pub(super) fn named(&self) -> impl Iterator<Item = &At> {
        let kinds = kinds(self).into_iter().flat_map(Kind::all);
        kinds.filter_map(|kind| {
            if let Kind::Named(at) = kind {
                Some(at)
            } else {
                None
            }
        })
    }
}

impl Variant {
    /// A variant that can leave fields out has its own struct, so that code can make one from
    /// the required fields.
    pub(super) fn is_struct(&self) -> bool {
        self.name.is_some() || self.fields.iter().any(|field| !field.is_required())
    }
}

/// How Rust reads objects that one word tells apart.
pub(super) enum Reader {
    /// All fields into one struct, before the word is known. It has each field name once.
    Joined(Vec<Joined>),
    /// The word first, then the fields of its variant. One struct for so many fields would be
    /// mostly empty.
    Word,
}

/// The most field names of a union that Rust reads into one struct.
const JOINED: usize = 40;

/// A field of one or more variants.
pub(super) struct Joined {
    pub field: Field,
    /// Only the word of the object says whether the field has this type.
    pub is_mixed: bool,
}

pub(super) struct Branch {
    pub json: Json,
    pub kind: Kind,
    /// The field that only this object has, when more forms of the union are objects.
    pub mark: Option<String>,
}

/// The type of a JSON value.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Json {
    Text,
    Number,
    Flag,
    List,
    Object,
}

#[derive(Clone)]
pub(super) struct Field {
    pub name: String,
    pub doc: Option<String>,
    pub bounds: Vec<String>,
    pub presence: Presence,
    pub is_nullable: bool,
    pub print: Print,
    pub kind: Kind,
}

/// What an absent field means.
#[derive(Clone, Copy, Eq, PartialEq)]
pub(super) enum Presence {
    Required,
    /// An absent field has its own value.
    Optional,
    /// An absent field has the empty value of its type.
    Default,
}

impl Field {
    pub(super) fn is_required(&self) -> bool {
        self.presence == Presence::Required
    }

    pub(super) fn has_default(&self) -> bool {
        self.presence == Presence::Default
    }
}

/// What `Debug` shows of a field.
#[derive(Clone, Copy, Eq, PartialEq)]
pub(super) enum Print {
    Value,
    /// The field holds a secret.
    Nothing,
}

#[derive(Clone, Eq, PartialEq)]
pub(super) enum Kind {
    Text,
    Id(&'static str),
    Bool,
    /// The one flag that a strict reader takes.
    True,
    Signed,
    Unsigned,
    /// A whole number of 32 bits, by its bounds.
    Unsigned32,
    Float,
    /// A number that keeps whether it came as a whole one.
    Number,
    /// A place that the contract leaves open.
    Any,
    /// An object that the contract leaves open.
    Object,
    List {
        item: Box<Self>,
        is_nullable: bool,
    },
    Map {
        value: Box<Self>,
        is_nullable: bool,
        /// Its rows keep the order in which they came.
        is_ordered: bool,
    },
    Named(At),
}

impl Kind {
    /// The kind itself and each kind inside it.
    fn all(&self) -> Vec<&Self> {
        let mut found = vec![self];
        if let Self::List { item: inner, .. } | Self::Map { value: inner, .. } = self {
            found.extend(inner.all());
        }
        found
    }
}

/// The maps that keep their order: an extension and a model read the values of a form as the person
/// saw its fields.
const ORDERED: &[(&str, &str)] = &[
    ("view", "/$defs/answer/properties/values"),
    ("gateway", "/$defs/sdk_view_event/properties/values"),
];

/// The files whose numbers Vis passes on. A whole number has to stay one there.
const EXACT: &[&str] = &["view"];

/// What one value schema says after its references are followed.
#[derive(Clone)]
struct Read {
    kind: Kind,
    is_nullable: bool,
    doc: Option<String>,
    bounds: Vec<String>,
}

pub(super) struct Types<'a> {
    documents: &'a Documents,
    shapes: &'a [Shape],
    /// The shape that each copy of it stands for.
    same: &'a [(&'static str, &'static str, &'static str)],
    /// The places that Rust reads as this kind, not as their own type.
    plain: &'a [(&'static str, &'static str, Kind)],
    /// `None` while the shape is read.
    items: BTreeMap<At, Option<Item>>,
}

impl<'a> Types<'a> {
    pub(super) fn read(
        documents: &'a Documents,
        shapes: &'a [Shape],
        same: &'a [(&'static str, &'static str, &'static str)],
        plain: &'a [(&'static str, &'static str, Kind)],
    ) -> Result<Vec<Item>> {
        let mut types = Self {
            documents,
            shapes,
            same,
            plain,
            items: BTreeMap::new(),
        };
        for shape in shapes {
            let at = At::new(shape.file, shape.pointer);
            let read = types.value(&at, &mut Vec::new())?;
            if read.kind != Kind::Named(at.clone()) {
                return at.refuse("this listed shape is no struct, word list or union");
            }
        }
        types.check_same()?;
        let items: Vec<Item> = types.items.into_values().flatten().collect();
        let mut names = BTreeMap::new();
        let mut lists = BTreeMap::new();
        for item in &items {
            if RESERVED.contains(&item.name.as_str()) {
                return item.place.refuse(format_args!(
                    "{} is a name of Rust. Give it another one in the list",
                    item.name
                ));
            }
            if let Form::Words(words) = &item.form
                && words.len() > 1
                && let Some(other) = lists.insert((&item.place.file, spelled(words)), &item.place)
            {
                return item.place.refuse(format_args!(
                    "{other} has the same words. Define them once and refer to them"
                ));
            }
            if let Some(other) = names.insert((&item.module, &item.name), &item.place) {
                return item
                    .place
                    .refuse(format_args!("{other} has the name {} too", item.name));
            }
        }
        Ok(items)
    }

    /// The type of the value at `at`. `seen` holds the references that led here.
    fn value(&mut self, at: &At, seen: &mut Vec<At>) -> Result<Read> {
        if self.documents.value(at)? == &Value::Bool(true) {
            return Ok(Read::of(Kind::Any));
        }
        let mut plain = self.plain.iter();
        if let Some((_, _, kind)) =
            plain.find(|(file, pointer, _)| at.file == *file && at.pointer == *pointer)
        {
            return Ok(Read::of(kind.clone()));
        }
        let schema = self.documents.object(at)?;
        check_keys(at, schema, SHAPE)?;
        if self.shape_of_copy(at).is_some() {
            let mut read = Read::of(self.named(at)?);
            read.is_nullable = has_null(schema);
            return Ok(read);
        }
        let union = ["anyOf", "oneOf"].into_iter().find(|key| {
            schema.contains_key(*key) && !(is_rule(schema, key) && schema.contains_key("type"))
        });
        let mut read = if schema.contains_key("$ref") {
            self.reference(at, schema, seen)?
        } else if let Some(union) = union {
            self.union(at, schema, union, seen)?
        } else if words(self.documents, at)?.is_some() {
            Read::of(self.named(at)?)
        } else {
            self.typed(at, schema, seen)?
        };
        read.is_nullable |= has_null(schema);
        // The type itself has the note and the bounds of its schema.
        let is_named = matches!(read.kind, Kind::Named(_));
        if !is_named || schema.contains_key("$ref") {
            read.doc = note(schema).or(read.doc);
            let mut own = bounds(at, schema)?;
            own.append(&mut read.bounds);
            own.dedup();
            read.bounds = own;
        }
        Ok(read)
    }

    fn reference(
        &mut self,
        at: &At,
        schema: &Map<String, Value>,
        seen: &mut Vec<At>,
    ) -> Result<Read> {
        let target = target(at, schema)?;
        if schema.contains_key("properties") {
            // The reference only bounds the values that the fields leave open.
            let inner = self.documents.object(&target)?;
            if is_any_json(&target, inner) {
                return self.typed(at, schema, seen);
            }
            if !has_only_bounds(&schema["properties"]) {
                return at.refuse("fields beside a reference are not supported");
            }
        }
        only(at, schema, &["$ref", "required", "properties"])?;
        if seen.contains(&target) {
            return at.child("$ref").refuse("this reference leads to itself");
        }
        seen.push(target.clone());
        let read = self.value(&target, seen);
        seen.pop();
        let mut read = read?;
        let needed = required(at, schema)?;
        if !needed.is_empty() {
            let needed = needed.iter().map(|name| format!("`{name}`"));
            read.bounds
                .push(format!("needs {}", needed.collect::<Vec<_>>().join(", ")));
        }
        Ok(read)
    }

    /// The map of the keys that have no field, when their values have a type.
    fn others(&mut self, at: &At, schema: &Map<String, Value>) -> Result<Option<Kind>> {
        if !schema
            .get("additionalProperties")
            .is_some_and(Value::is_object)
        {
            return Ok(None);
        }
        if schema["properties"].get("others").is_some() {
            return at.refuse("\"others\" is the map of the other keys");
        }
        let value = self.value(&at.child("additionalProperties"), &mut Vec::new())?;
        Ok((value.kind != Kind::Any).then(|| Kind::Map {
            value: Box::new(value.kind),
            is_nullable: value.is_nullable,
            is_ordered: false,
        }))
    }

    /// The type that `type` says.
    fn typed(&mut self, at: &At, schema: &Map<String, Value>, seen: &mut Vec<At>) -> Result<Read> {
        if let Some(numbers) = numbers(schema) {
            only(at, schema, &["enum", "type"])?;
            let mut read = Read::of(Kind::Unsigned);
            read.bounds.push(format!("only {}", numbers.join(" or ")));
            return Ok(read);
        }
        if let Some(word) = schema.get("const").and_then(Value::as_bool) {
            only(at, schema, &["const", "type"])?;
            if word && list::STRICT.contains(&at.file.as_str()) {
                return Ok(Read::of(Kind::True));
            }
            let mut read = Read::of(Kind::Bool);
            read.bounds.push(format!("only `{word}`"));
            return Ok(read);
        }
        if let Some(number) = schema.get("const").and_then(Value::as_u64)
            && schema.get("type") == Some(&Value::from("integer"))
        {
            only(at, schema, &["const", "type"])?;
            let mut read = Read::of(Kind::Unsigned);
            read.bounds.push(format!("only {number}"));
            return Ok(read);
        }
        let types = model::types(at, schema)?;
        let types: Vec<&str> = types.into_iter().filter(|kind| *kind != "null").collect();
        match types.as_slice() {
            [] => {
                let form = schema.keys().find(|key| !is_about(key));
                match form {
                    Some(_) if is_any_json(at, schema) => Ok(Read::of(Kind::Any)),
                    Some(form) => at.refuse(format_args!("{form:?} without a type")),
                    None => Ok(Read::of(Kind::Any)),
                }
            }
            [kind] => Ok(Read::of(self.one(at, schema, kind, seen)?)),
            // A scalar of foreign JSON. A float would change the digits of a whole number.
            [..] if types.contains(&"number") => Ok(Read::of(Kind::Any)),
            [..] => Ok(Read::of(self.named(at)?)),
        }
    }

    fn one(
        &mut self,
        at: &At,
        schema: &Map<String, Value>,
        kind: &str,
        seen: &mut Vec<At>,
    ) -> Result<Kind> {
        if kind == "object" {
            return self.object(at, schema, seen);
        }
        let known: &[&str] = if kind == "array" {
            &["type", "items"]
        } else {
            &["type"]
        };
        only(at, schema, known)?;
        Ok(match kind {
            "string" => Kind::Text,
            "boolean" => Kind::Bool,
            "number" if EXACT.contains(&at.file.as_str()) => Kind::Number,
            "number" => Kind::Float,
            "integer" if schema.get("minimum").and_then(Value::as_u64).is_some() => {
                let most = schema.get("maximum").and_then(Value::as_u64);
                if most == Some(u32::MAX.into()) {
                    Kind::Unsigned32
                } else {
                    Kind::Unsigned
                }
            }
            "integer" => Kind::Signed,
            "array" if schema.contains_key("items") => {
                let item = self.value(&at.child("items"), seen)?;
                Kind::List {
                    item: Box::new(item.kind),
                    is_nullable: item.is_nullable,
                }
            }
            "array" => return at.refuse("this array has no items"),
            kind => return at.refuse(format_args!("the type {kind:?} is not supported")),
        })
    }

    fn object(&mut self, at: &At, schema: &Map<String, Value>, seen: &mut Vec<At>) -> Result<Kind> {
        if schema.contains_key("properties") {
            return self.named(at);
        }
        only(
            at,
            schema,
            &["type", "additionalProperties", "propertyNames"],
        )?;
        match schema.get("additionalProperties") {
            None | Some(Value::Bool(true)) => Ok(Kind::Object),
            Some(Value::Object(_)) => {
                let value = self.value(&at.child("additionalProperties"), seen)?;
                let place = (at.file.as_str(), at.pointer.as_str());
                Ok(Kind::Map {
                    value: Box::new(value.kind),
                    is_nullable: value.is_nullable,
                    is_ordered: ORDERED.contains(&place),
                })
            }
            Some(_) => at.refuse("this object has no fields"),
        }
    }

    /// The type of a union: a value or null, words, tagged objects, or different JSON types.
    fn union(
        &mut self,
        at: &At,
        schema: &Map<String, Value>,
        union: &str,
        seen: &mut Vec<At>,
    ) -> Result<Read> {
        only(at, schema, &[union, "type"])?;
        let (rows, has_null) = rows(at, schema, union)?;
        let mut read = if self.is_json(at, &rows)? {
            Read::of(Kind::Any)
        } else if let [row] = rows.as_slice() {
            self.value(row, seen)?
        } else {
            Read::of(self.named(at)?)
        };
        read.is_nullable |= has_null;
        Ok(read)
    }

    /// Whether the union at `at` takes each JSON type, and lists of itself.
    fn is_json(&self, at: &At, rows: &[At]) -> Result<bool> {
        let mut kinds = BTreeSet::new();
        let mut holds_itself = false;
        for row in rows {
            let place = self.documents.resolved(row)?;
            let schema = self.documents.object(&place)?;
            kinds.extend(model::types(&place, schema)?);
            let items = schema.get("items").and_then(Value::as_object);
            holds_itself |= items.is_some_and(|items| {
                items.contains_key("$ref")
                    && target(&place, items).is_ok_and(|target| target == *at)
            });
        }
        let json = ["boolean", "number", "string", "array", "object"];
        Ok(holds_itself && json.iter().all(|kind| kinds.contains(kind)))
    }

    /// The name of the type at `at`, which is read once.
    fn named(&mut self, at: &At) -> Result<Kind> {
        let at = self.shape_of_copy(at).unwrap_or_else(|| at.clone());
        if !self.items.contains_key(&at) {
            self.items.insert(at.clone(), None);
            let item = self.item(&at)?;
            self.items.insert(at.clone(), Some(item));
        }
        Ok(Kind::Named(at))
    }

    /// The shape that the copy at `at` stands for.
    fn shape_of_copy(&self, at: &At) -> Option<At> {
        let mut same = self.same.iter();
        let (file, _, shape) =
            same.find(|(file, copy, _)| at.file == *file && at.pointer == *copy)?;
        Some(At::new(file, shape))
    }

    fn item(&mut self, at: &At) -> Result<Item> {
        let schema = self.documents.object(at)?;
        let shape = self.shape(at);
        let form = if let Some(words) = words(self.documents, at)? {
            Form::Words(words)
        } else if schema.contains_key("properties") {
            Form::Structure {
                fields: self.fields(at, shape.map_or(&[], |shape| shape.ids), None, true)?,
                is_open: is_open(at, schema)?,
                others: self.others(at, schema)?,
                embedded: self.embedded(at, schema)?,
            }
        } else if let Some(union) = ["anyOf", "oneOf"]
            .iter()
            .find(|key| schema.contains_key(**key))
        {
            let (rows, _) = rows(at, schema, union)?;
            match self.tag(&rows)? {
                Some(tag) => self.tagged(at, tag, &rows)?,
                None => self.either(at, &rows)?,
            }
        } else {
            types_of(at, schema)?
        };
        let (module, name) = self.name(at)?;
        Ok(Item {
            module,
            name,
            place: at.clone(),
            doc: note(schema),
            bounds: bounds(at, schema)?,
            derives: shape.map_or(&[], |shape| shape.derives),
            form,
        })
    }

    /// A single open object reference can contribute its own disjoint fields.
    fn embedded_at(&self, at: &At, schema: &Map<String, Value>) -> Result<Option<At>> {
        let Some([row]) = schema
            .get("allOf")
            .and_then(Value::as_array)
            .map(Vec::as_slice)
        else {
            return Ok(None);
        };
        let part = at.child("allOf").child("0");
        let Some(reference) = row
            .as_object()
            .filter(|row| row.len() == 1 && row.contains_key("$ref"))
        else {
            return Ok(None);
        };
        let place = self.documents.resolved(&target(&part, reference)?)?;
        let base = self.documents.object(&place)?;
        let open = |node: &Map<String, Value>| {
            matches!(
                node.get("additionalProperties"),
                None | Some(Value::Bool(true))
            ) && !node.contains_key("propertyNames")
        };
        let Some(base_fields) = base.get("properties").and_then(Value::as_object) else {
            return part.refuse("the referenced object has no fields");
        };
        let own = schema.get("properties").and_then(Value::as_object);
        if place == *at
            || !open(schema)
            || !open(base)
            || base.contains_key("allOf")
            || base_fields
                .keys()
                .any(|key| own.is_some_and(|own| own.contains_key(key)))
        {
            return part.refuse("the two open objects must have disjoint fields");
        }
        Ok(Some(place))
    }

    fn embedded(&mut self, at: &At, schema: &Map<String, Value>) -> Result<Option<(String, Kind)>> {
        self.embedded_at(at, schema)?
            .map(|place| {
                let name = place
                    .pointer
                    .rsplit('/')
                    .next()
                    .unwrap_or_default()
                    .to_owned();
                if schema["properties"].get(&name).is_some() {
                    return at.refuse(format_args!(
                        "the embedded object needs the field name {name:?}"
                    ));
                }
                self.named(&place).map(|kind| (name, kind))
            })
            .transpose()
    }

    /// The fields of the object at `at`, without `tag`.
    fn fields(
        &mut self,
        at: &At,
        ids: &[(&'static str, &'static str)],
        tag: Option<&str>,
        can_embed: bool,
    ) -> Result<Vec<Field>> {
        let schema = self.documents.object(at)?;
        let mut known = vec![
            "$ref",
            "type",
            "properties",
            "required",
            "additionalProperties",
            "propertyNames",
        ];
        known.extend(["anyOf", "oneOf"].iter().filter(|key| is_rule(schema, key)));
        if can_embed && self.embedded_at(at, schema)?.is_some() {
            known.push("allOf");
        }
        only(at, schema, &known)?;
        if types(schema) != ["object"] {
            return at.refuse("fields without the type \"object\"");
        }
        let Some(properties) = schema.get("properties").and_then(Value::as_object) else {
            return at.refuse("this object has no properties");
        };
        let required = required(at, schema)?;
        let is_missing = |name: &&str| !properties.contains_key(*name);
        if let Some(name) = names_in_rules(schema).into_iter().find(is_missing) {
            return at.refuse(format_args!(
                "a rule names {name:?}, which is not a property"
            ));
        }
        if let Some(name) = required.iter().copied().find(is_missing) {
            return at.refuse(format_args!("required {name:?} is not a property"));
        }
        if let Some(name) = ids.iter().map(|(name, _)| *name).find(is_missing) {
            return at.refuse(format_args!(
                "the list gives an id type to {name:?}, which is not a property"
            ));
        }
        let names = properties.keys().filter(|name| Some(name.as_str()) != tag);
        names
            .map(|name| self.field(at, ids, name, required.contains(&name.as_str())))
            .collect()
    }

    fn field(
        &mut self,
        shape: &At,
        ids: &[(&'static str, &'static str)],
        name: &str,
        is_required: bool,
    ) -> Result<Field> {
        let at = shape.child("properties").child(name);
        let mut read = self.value(&at, &mut Vec::new())?;
        let listed = ids.iter().find(|(field, _)| *field == name);
        if let Some(id) = listed.map(|(_, id)| *id).or_else(|| id_of(name)) {
            let text = if let Kind::List { item, .. } = &mut read.kind {
                &mut **item
            } else {
                &mut read.kind
            };
            if matches!(text, Kind::Text) {
                *text = Kind::Id(id);
            } else if listed.is_some() {
                return at.refuse(format_args!(
                    "the list gives it the id type {id}, but it is not text"
                ));
            }
        }
        if matches!(read.kind, Kind::Unsigned | Kind::Unsigned32) {
            read.bounds.retain(|bound| bound != "`minimum` 0");
        }
        if read.kind == Kind::Unsigned32 {
            let most = format!("`maximum` {}", u32::MAX);
            read.bounds.retain(|bound| *bound != most);
        }
        let presence = if is_required {
            Presence::Required
        } else if self.has_default(&at, &read.kind)? {
            read.bounds.retain(|bound| !bound.starts_with("`default` "));
            Presence::Default
        } else {
            Presence::Optional
        };
        Ok(Field {
            name: name.to_owned(),
            doc: read.doc,
            bounds: read.bounds,
            presence,
            // Null is one of the values of any JSON.
            is_nullable: read.is_nullable || read.kind == Kind::Any,
            print: match self.documents.value(&at)?.get("writeOnly") {
                Some(Value::Bool(true)) => Print::Nothing,
                _ => Print::Value,
            },
            kind: read.kind,
        })
    }

    /// Whether the field at `at` of a declared type has a `default`. Rust writes the empty value.
    fn has_default(&self, at: &At, kind: &Kind) -> Result<bool> {
        let default = self.documents.value(at)?.get("default");
        let Some(default) = default.filter(|_| list::DECLARED.contains(&at.file.as_str())) else {
            return Ok(false);
        };
        let empty = match self.json(kind) {
            Some(Json::Text) => "".into(),
            Some(Json::Number) => 0.into(),
            Some(Json::Flag) => false.into(),
            Some(Json::List) => Value::Array(Vec::new()),
            Some(Json::Object) | None => Value::Null,
        };
        if *default == empty {
            Ok(true)
        } else {
            at.child("default")
                .refuse("this is not the empty value of the type")
        }
    }

    /// The field whose words tell the objects at `rows` apart.
    fn tag(&self, rows: &[At]) -> Result<Option<String>> {
        let mut places = Vec::new();
        for row in rows {
            places.push(self.documents.resolved(row)?);
        }
        let Some(first) = places.first() else {
            return Ok(None);
        };
        let names = self.documents.object(first)?.get("properties");
        for name in names
            .and_then(Value::as_object)
            .into_iter()
            .flatten()
            .map(|(name, _)| name)
        {
            let mut seen = BTreeSet::new();
            let mut is_tag = true;
            for place in &places {
                let schema = self.documents.object(place)?;
                let field = place.child("properties").child(name);
                let is_required = required(place, schema)?.contains(&name.as_str());
                let words = match self.documents.value(&field) {
                    Ok(_) if is_required => words(self.documents, &field)?,
                    _ => None,
                };
                is_tag &=
                    words.is_some_and(|rows| rows.into_iter().all(|row| seen.insert(row.wire)));
            }
            if is_tag {
                return Ok(Some(name.clone()));
            }
        }
        Ok(None)
    }

    fn tagged(&mut self, union: &At, tag: String, rows: &[At]) -> Result<Form> {
        let mut variants = Vec::new();
        let mut envelopes = list::ENVELOPES.iter();
        let envelope =
            envelopes.find(|(file, place, _)| union.file == *file && union.pointer == *place);
        let envelope = envelope.map_or(&[][..], |(_, _, keys)| *keys);
        for row in rows {
            let at = self.documents.resolved(row)?;
            let mut fields = self.fields(&at, &[], Some(&tag), false)?;
            fields.retain(|field| !envelope.contains(&field.name.as_str()));
            let mut forms = list::FORMS.iter();
            let form = forms.find(|(file, place, _)| at.file == *file && at.pointer == *place);
            let name = form.map(|(_, _, name)| *name);
            let schema = self.documents.object(&at)?;
            let (doc, is_open) = (note(schema), is_open(&at, schema)?);
            let field = at.child("properties").child(&tag);
            self.never_null(&at)?;
            self.never_null(&self.documents.resolved(&field)?)?;
            for word in words(self.documents, &field)?.unwrap_or_default() {
                variants.push(Variant {
                    wire: word.wire,
                    name,
                    doc: doc.clone(),
                    fields: fields.clone(),
                    is_open,
                });
            }
        }
        let names = variants.iter().flat_map(|variant| &variant.fields);
        let names: BTreeSet<&str> = names.map(|field| field.name.as_str()).collect();
        // The strict reader reads each variant separately, so its fields need not be joinable.
        let is_strict = list::STRICT.contains(&union.file.as_str())
            || list::STRICT_SHAPES.contains(&(union.file.as_str(), union.pointer.as_str()));
        let reader = if is_strict || names.len() > JOINED {
            Reader::Word
        } else {
            Reader::Joined(fields_of_all(union, &variants)?)
        };
        Ok(Form::Tagged {
            tag,
            variants,
            reader,
        })
    }

    fn never_null(&self, at: &At) -> Result<()> {
        if has_null(self.documents.object(at)?) {
            return at.refuse("null is no form of a union with a word");
        }
        Ok(())
    }

    fn either(&mut self, at: &At, rows: &[At]) -> Result<Form> {
        let mut branches: Vec<Branch> = Vec::new();
        for row in rows {
            let read = self.value(row, &mut Vec::new())?;
            // Two rows can say which fields of one object go together.
            let is_object = matches!(read.kind, Kind::Named(_));
            if is_object && branches.iter().any(|other| other.kind == read.kind) {
                continue;
            }
            let json = self.json(&read.kind);
            let is_new = json.is_some_and(|json| branches.iter().all(|other| other.json != json));
            let mark = if is_new {
                None
            } else {
                self.mark(row, &branches)?
            };
            let is_known = (is_new || mark.is_some()) && !read.is_nullable;
            let Some(json) = json.filter(|_| is_known) else {
                return at.refuse("no field and no JSON type tells the values of this union apart");
            };
            let kind = read.kind;
            branches.push(Branch { json, kind, mark });
        }
        Ok(Form::Either(branches))
    }

    /// A field that the object at `row` always has, and no object of `others` ever.
    fn mark(&self, row: &At, others: &[Branch]) -> Result<Option<String>> {
        let place = self.documents.resolved(row)?;
        let others = others.iter().filter_map(|other| {
            let Kind::Named(at) = &other.kind else {
                return None;
            };
            self.items.get(at)?.as_ref()
        });
        let known: BTreeSet<&str> = others
            .flat_map(|item| {
                let embedded = if let Form::Structure {
                    embedded: Some((_, Kind::Named(at))),
                    ..
                } = &item.form
                {
                    self.items.get(at).and_then(Option::as_ref)
                } else {
                    None
                };
                item.form
                    .names()
                    .into_iter()
                    .chain(embedded.into_iter().flat_map(|base| base.form.names()))
            })
            .collect();
        let mut own = required(&place, self.documents.object(&place)?)?.into_iter();
        let mark = own.find(|name| !known.contains(name));
        Ok(mark.map(str::to_owned))
    }

    /// The JSON type of each value of `kind`, if it has one.
    fn json(&self, kind: &Kind) -> Option<Json> {
        Some(match kind {
            Kind::Text | Kind::Id(_) => Json::Text,
            Kind::Bool | Kind::True => Json::Flag,
            Kind::Signed | Kind::Unsigned | Kind::Unsigned32 | Kind::Float | Kind::Number => {
                Json::Number
            }
            Kind::List { .. } => Json::List,
            Kind::Object | Kind::Map { .. } => Json::Object,
            Kind::Any => return None,
            Kind::Named(at) => match &self.items.get(at)?.as_ref()?.form {
                Form::Structure { .. } | Form::Tagged { .. } => Json::Object,
                Form::Words(_) => Json::Text,
                Form::Either(_) => return None,
            },
        })
    }

    fn shape(&self, at: &At) -> Option<&'a Shape> {
        let mut shapes = self.shapes.iter();
        shapes.find(|shape| at.file == shape.file && at.pointer == shape.pointer)
    }

    /// The module and the name of the type at `at`: the names of the definition and of the
    /// fields that lead to it. The list can name a place on that way.
    fn name(&self, at: &At) -> Result<(String, String)> {
        if let Some(shape) = self.shape(at) {
            return Ok((shape.module.to_owned(), shape.name.to_owned()));
        }
        let Some((outer, key)) = at.parent() else {
            return Ok((at.file.clone(), title(&at.file)));
        };
        let Some((around, group)) = outer.parent() else {
            return self.name(&outer);
        };
        match group.as_str() {
            // `gateway.json` holds many domains, so its name says nothing about a type.
            "$defs" if at.file == "gateway" => Err(format!(
                "Name the module of `/$defs/{key}` of `gateway.json` in `shapes/list.rs`."
            )),
            "$defs" => Ok((at.file.clone(), title(&key))),
            "properties" => {
                let (module, name) = self.name(&around)?;
                Ok((module, format!("{name}{}", title(&key))))
            }
            "anyOf" | "oneOf" => {
                let (module, name) = self.name(&around)?;
                let schema = self.documents.object(&around)?;
                let (rows, _) = rows(&around, schema, &group)?;
                if rows.len() == 1 {
                    return Ok((module, name));
                }
                let Some(tag) = self.tag(&rows)? else {
                    let kind = types(self.documents.object(at)?).join(" ");
                    return Ok((module, format!("{name}{}", title(&kind))));
                };
                let field = self.documents.resolved(at)?.child("properties").child(&tag);
                let words = words(self.documents, &field)?.unwrap_or_default();
                let words: String = words.iter().map(|word| title(&word.wire)).collect();
                Ok((module, format!("{name}{words}")))
            }
            _ => self.name(&outer),
        }
    }

    fn check_form(&self, union: &At, schema: &Map<String, Value>, shape: &At) -> Result<()> {
        let (forms, _) = rows(union, schema, "oneOf")?;
        let forms = forms.iter().map(|form| self.documents.resolved(form));
        if forms.collect::<Result<Vec<_>>>()?.contains(shape) {
            return Ok(());
        }
        union.refuse(format_args!("{shape} is no form of this union"))
    }

    /// The shape that `at` bounds without another field: `$ref` or `allOf` leads to it.
    fn bounds_shape(&self, at: &At, shape: &At) -> Result<bool> {
        let mut here = self.documents.resolved(at)?;
        let mut seen = BTreeSet::new();
        while &here != shape
            && let Some(rows) = self.documents.object(&here)?.get("allOf")
            && rows.pointer("/0/$ref").is_some()
        {
            if !seen.insert(here.clone()) {
                return here.refuse("this composition leads to itself");
            }
            here = self.documents.resolved(&here.child("allOf").child("0"))?;
        }
        Ok(&here == shape)
    }

    /// A copy of a shape bounds it, has the same words, or has fewer optional fields and no other
    /// difference. A union stands for one of its own forms.
    fn check_same(&mut self) -> Result<()> {
        for (file, copy, shape) in self.same {
            let (copy, shape) = (At::new(file, copy), At::new(file, shape));
            if !self.items.contains_key(&shape) {
                continue;
            }
            if self.bounds_shape(&copy, &shape)? {
                continue;
            }
            let schema = self.documents.object(&copy)?;
            let own = words(self.documents, &copy)?;
            let known = words(self.documents, &shape)?.unwrap_or_default();
            if own
                .as_ref()
                .is_some_and(|own| spelled(own) != spelled(&known))
            {
                return copy.refuse(format_args!("{shape} has other words"));
            }
            if own.is_some() {
                continue;
            }
            if schema.contains_key("oneOf") {
                self.check_form(&copy, schema, &shape)?;
                continue;
            }
            let fields = self.fields(&shape, &[], None, false)?;
            let copies = self.fields(&copy, &[], None, false)?;
            let is_equal = |a: &Field, b: &Field| {
                a.name == b.name
                    && a.kind == b.kind
                    && (a.is_required(), a.is_nullable) == (b.is_required(), b.is_nullable)
            };
            let has = |rows: &[Field], field: &Field| rows.iter().any(|row| is_equal(row, field));
            let lost = copies.iter().find(|field| !has(&fields, field));
            let new = fields
                .iter()
                .find(|field| field.is_required() && !has(&copies, field));
            if let Some(field) = lost.or(new) {
                return copy.refuse(format_args!(
                    "{:?} is not the same as in {shape}",
                    field.name
                ));
            }
        }
        Ok(())
    }
}

fn spelled(words: &[Word]) -> Vec<&str> {
    let mut words: Vec<&str> = words.iter().map(|word| word.wire.as_str()).collect();
    words.sort_unstable();
    words
}

/// Each field name of the variants once.
///
/// A variant that allows other keys can hold the name of another variant's field with any value.
/// So the type of such a field counts only where the variant has the field.
fn fields_of_all(union: &At, variants: &[Variant]) -> Result<Vec<Joined>> {
    let mut rows: Vec<Joined> = Vec::new();
    for field in variants.iter().flat_map(|variant| &variant.fields) {
        let row = rows.iter_mut().find(|row| row.field.name == field.name);
        let Some(row) = row else {
            let has = |variant: &Variant| variant.fields.iter().any(|own| own.name == field.name);
            let is_loose = variants
                .iter()
                .any(|variant| variant.is_open && !has(variant));
            rows.push(Joined {
                field: field.clone(),
                is_mixed: is_loose && field.kind != Kind::Any,
            });
            continue;
        };
        row.is_mixed |= row.field.kind != field.kind;
        if row.field.is_nullable != field.is_nullable {
            return union.refuse(format_args!(
                "only one form of this union allows null for {:?}",
                field.name
            ));
        }
    }
    let null = rows
        .iter()
        .find(|row| row.is_mixed && row.field.is_nullable);
    if let Some(Joined { field, .. }) = null {
        return union.refuse(format_args!(
            "{:?} can be null, but its type depends on the form",
            field.name
        ));
    }
    Ok(rows)
}

/// Whether each of these fields says nothing about its type.
fn has_only_bounds(fields: &Value) -> bool {
    let is_bound = |field: &Value| {
        let field = field.as_object();
        field.is_some_and(|field| field.keys().all(|key| is_about(key)))
    };
    let fields = fields.as_object();
    fields.is_some_and(|fields| fields.values().all(is_bound))
}

/// The fields that the rules between fields name.
fn names_in_rules(schema: &Map<String, Value>) -> BTreeSet<&str> {
    fn add<'a>(rule: &'a Value, found: &mut BTreeSet<&'a str>) {
        let Some(rule) = rule.as_object() else {
            return;
        };
        let rows = rule.get("required").and_then(Value::as_array);
        found.extend(rows.into_iter().flatten().filter_map(Value::as_str));
        let fields = rule.get("properties").and_then(Value::as_object);
        found.extend(fields.into_iter().flat_map(Map::keys).map(String::as_str));
        found.extend(names_in_rules(rule));
    }
    let mut found = BTreeSet::new();
    let rows = ["allOf", "anyOf", "oneOf"]
        .iter()
        .filter_map(|key| schema.get(*key)?.as_array());
    let parts = ["not", "if", "then", "else"]
        .iter()
        .filter_map(|key| schema.get(*key));
    for rule in rows.flatten().chain(parts) {
        add(rule, &mut found);
    }
    let needs = schema.get("dependentRequired").and_then(Value::as_object);
    for (name, others) in needs.into_iter().flatten() {
        found.insert(name);
        let others = others.as_array().into_iter().flatten();
        found.extend(others.filter_map(Value::as_str));
    }
    found
}

/// The rows of a union without null, and whether null is one.
fn rows(at: &At, schema: &Map<String, Value>, union: &str) -> Result<(Vec<At>, bool)> {
    let here = at.child(union);
    let rows = schema[union].as_array().map_or(&[][..], Vec::as_slice);
    let is_null = |row: &&Value| row.get("type").is_some_and(|kind| kind == "null");
    let places = (0..rows.len()).map(|index| here.child(&index.to_string()));
    let values: Vec<At> = places
        .zip(rows)
        .filter(|(_, row)| !is_null(row))
        .map(|(place, _)| place)
        .collect();
    if values.is_empty() {
        return here.refuse("this union has no value");
    }
    let has_null = values.len() < rows.len();
    Ok((values, has_null))
}

/// The names that generated code uses itself.
const RESERVED: &[&str] = &[
    "Err", "None", "Ok", "Option", "Result", "Self", "Some", "String", "Vec",
];

impl Read {
    const fn of(kind: Kind) -> Self {
        Self {
            kind,
            is_nullable: false,
            doc: None,
            bounds: Vec::new(),
        }
    }
}

/// The places whose types hold a float, so they have no `Eq`.
pub(super) fn floats(items: &[Item]) -> BTreeSet<At> {
    let mut found = BTreeSet::new();
    loop {
        let before = found.len();
        for item in items {
            let mut inner = kinds(item).into_iter().flat_map(Kind::all);
            let has = inner.any(|kind| {
                matches!(kind, Kind::Float | Kind::Number)
                    || matches!(kind, Kind::Named(at) if found.contains(at))
            });
            if has {
                found.insert(item.place.clone());
            }
        }
        if found.len() == before {
            return found;
        }
    }
}

fn kinds(item: &Item) -> Vec<&Kind> {
    match &item.form {
        Form::Structure {
            fields,
            others,
            embedded,
            ..
        } => {
            let fields = fields.iter().map(|field| &field.kind);
            fields
                .chain(others)
                .chain(embedded.iter().map(|(_, kind)| kind))
                .collect()
        }
        Form::Words(_) => Vec::new(),
        Form::Tagged { variants, .. } => {
            let fields = variants.iter().flat_map(|variant| &variant.fields);
            fields.map(|field| &field.kind).collect()
        }
        Form::Either(branches) => branches.iter().map(|branch| &branch.kind).collect(),
    }
}

/// The id type of a field by its name. A listed shape can name others.
fn id_of(name: &str) -> Option<&'static str> {
    let name = name.strip_suffix('s').unwrap_or(name);
    let ids = [
        ("voice_session_id", "VoiceSessionId"),
        ("session_id", "SessionId"),
        ("step_id", "StepId"),
        ("turn_id", "TurnId"),
    ];
    ids.into_iter()
        .find(|(id, _)| name == *id || name.ends_with(&format!("_{id}")))
        .map(|(_, id)| id)
}

/// One value per JSON type for `"type": ["integer", "string"]`.
fn types_of(at: &At, schema: &Map<String, Value>) -> Result<Form> {
    only(at, schema, &["type"])?;
    let mut branches: Vec<Branch> = Vec::new();
    for kind in types(schema) {
        let (json, kind) = match kind {
            "string" => (Json::Text, Kind::Text),
            "integer" => (Json::Number, Kind::Signed),
            "boolean" => (Json::Flag, Kind::Bool),
            kind => {
                return at.child("type").refuse(format_args!(
                    "{kind:?} beside another type is not supported"
                ));
            }
        };
        let mark = None;
        branches.push(Branch { json, kind, mark });
    }
    Ok(Form::Either(branches))
}

/// The whole numbers of an `enum` that has nothing else.
fn numbers(schema: &Map<String, Value>) -> Option<Vec<String>> {
    let rows = schema.get("enum")?.as_array()?;
    let numbers = rows.iter().map(|row| Some(row.as_u64()?.to_string()));
    numbers
        .collect::<Option<Vec<_>>>()
        .filter(|rows| !rows.is_empty())
}

/// The types without null.
fn types(schema: &Map<String, Value>) -> Vec<&str> {
    let types = match schema.get("type") {
        Some(Value::String(kind)) => vec![kind.as_str()],
        Some(Value::Array(rows)) => rows.iter().filter_map(Value::as_str).collect(),
        _ => Vec::new(),
    };
    types.into_iter().filter(|kind| *kind != "null").collect()
}

fn has_null(schema: &Map<String, Value>) -> bool {
    let has = |key: &str, null: &Value| {
        let rows = schema.get(key).and_then(Value::as_array);
        rows.is_some_and(|rows| rows.contains(null))
    };
    has("type", &Value::from("null")) || has("enum", &Value::Null)
}

/// The words of an `enum`, of a `const`, or of a union of them. `None` for any other form.
pub(super) fn words(documents: &Documents, at: &At) -> Result<Option<Vec<Word>>> {
    let at = documents.resolved(at)?;
    let Some(schema) = documents.value(&at)?.as_object() else {
        return Ok(None);
    };
    let of = |value: &Value| {
        value.as_str().map(|wire| Word {
            wire: wire.to_owned(),
            doc: None,
        })
    };
    let rows = if let Some(value) = schema.get("const") {
        of(value).map(|word| vec![word])
    } else if let Some(values) = schema.get("enum").and_then(Value::as_array) {
        let values = values.iter().filter(|value| !value.is_null());
        values.map(of).collect()
    } else if let Some((union, rows)) = ["anyOf", "oneOf"]
        .iter()
        .find_map(|key| Some((*key, schema.get(*key)?.as_array()?)))
    {
        joined(documents, &at.child(union), rows)?
    } else {
        None
    };
    let Some(rows) = rows.filter(|rows| !rows.is_empty()) else {
        let is_mixed = schema.contains_key("enum") && numbers(schema).is_none();
        return if is_mixed {
            at.child("enum").refuse("this is not a list of words")
        } else {
            Ok(None)
        };
    };
    let is_word = |word: &Word| {
        let has_letters = |b: u8| b.is_ascii_alphanumeric() || b"_-./+".contains(&b);
        word.wire.is_empty()
            || word.wire.starts_with(|c: char| c.is_ascii_alphabetic())
                && word.wire.bytes().all(has_letters)
    };
    let unique: BTreeSet<String> = rows
        .iter()
        .map(|word| variant("", &plain(&word.wire)))
        .collect();
    if !rows.iter().all(is_word) || unique.len() != rows.len() {
        return at.refuse("a word cannot be the name of a variant");
    }
    Ok(Some(rows))
}

/// The words of each row of a union. `None` when a row has no words.
fn joined(documents: &Documents, here: &At, rows: &[Value]) -> Result<Option<Vec<Word>>> {
    let mut all = Vec::new();
    for (index, row) in rows.iter().enumerate() {
        if row.get("type").is_some_and(|kind| kind == "null") {
            continue;
        }
        let is_union = row.get("anyOf").is_some() || row.get("oneOf").is_some();
        let Some(mut words) =
            words(documents, &here.child(&index.to_string()))?.filter(|_| !is_union)
        else {
            return Ok(None);
        };
        let place = documents.resolved(&here.child(&index.to_string()))?;
        if has_null(documents.object(&place)?) {
            return place.refuse("null in a part of a union is not supported. Give it a part");
        }
        if let ([word], Some(_)) = (words.as_mut_slice(), row.get("const")) {
            let text = row.get("description").or_else(|| row.get("title"));
            let text = text.and_then(Value::as_str);
            // A title that only repeats the word says nothing.
            let is_new = |text: &&str| !plain(text).eq_ignore_ascii_case(&plain(&word.wire));
            word.doc = text.filter(is_new).map(str::to_owned);
        }
        all.append(&mut words);
    }
    Ok(Some(all))
}

/// `live-view` as `live_view`, and the empty word as `empty`.
pub(super) fn plain(word: &str) -> String {
    if word.is_empty() {
        return "empty".to_owned();
    }
    word.replace(|c: char| !c.is_ascii_alphanumeric(), "_")
}

fn is_open(at: &At, schema: &Map<String, Value>) -> Result<bool> {
    match schema.get("additionalProperties") {
        None | Some(Value::Bool(true) | Value::Object(_)) => Ok(true),
        Some(Value::Bool(false)) => Ok(false),
        Some(_) => at
            .child("additionalProperties")
            .refuse("this is not a schema"),
    }
}

/// A union that only says which fields go together, or which form a known field has then. A row
/// with a word for a field is a form of its own.
fn is_rule(schema: &Map<String, Value>, union: &str) -> bool {
    let known = [&["properties", "required"], LIMITS, RULES, NOTES].concat();
    let fields = schema.get("properties").and_then(Value::as_object);
    let is_known = |(name, field): (&String, &Value)| {
        fields.is_some_and(|fields| fields.contains_key(name))
            && field.get("const").is_none()
            && field.get("enum").is_none()
    };
    let is_part = |row: &Value| {
        let Some(row) = row.as_object() else {
            return false;
        };
        let own = row.get("properties").and_then(Value::as_object);
        row.keys().all(|key| known.contains(&key.as_str()))
            && own.is_none_or(|own| own.iter().all(is_known))
    };
    let rows = schema.get(union).and_then(Value::as_array);
    rows.is_some_and(|rows| rows.iter().all(is_part))
}

/// Refuse each key that is not in `known` and that says something about the type.
fn only(at: &At, schema: &Map<String, Value>, known: &[&str]) -> Result<()> {
    let is_limit = |key: &str| key == "allOf" && is_limits(&schema["allOf"]);
    let unknown = schema
        .keys()
        .map(String::as_str)
        .find(|key| !known.contains(key) && !is_about(key) && !is_limit(key));
    unknown.map_or(Ok(()), |key| {
        at.child(key).refuse("this keyword is not supported here")
    })
}

/// An `allOf` that has only bounds and rules.
fn is_limits(rows: &Value) -> bool {
    let is_part = |row: &Value| {
        row.as_object()
            .is_some_and(|row| row.keys().all(|key| is_about(key)))
    };
    rows.as_array().is_some_and(|rows| rows.iter().all(is_part))
}

/// What the schema says and a type cannot say.
fn bounds(at: &At, schema: &Map<String, Value>) -> Result<Vec<String>> {
    let mut found = Vec::new();
    for (key, value) in schema {
        let name = key.as_str();
        if BOUNDS.contains(&name) || LIMITS.contains(&name) || name == "default" {
            found.push(value.as_str().map_or_else(
                || format!("`{key}` {value}"),
                |text| format!("`{key}` `{text}`"),
            ));
        } else if (name == "allOf" && is_limits(value))
            || (["anyOf", "oneOf"].contains(&name) && is_rule(schema, name))
            || (RULES.contains(&name) && !["then", "else"].contains(&name))
        {
            found.push(format!("a rule in `{key}`"));
        }
    }
    if let Some(name) = schema.get("propertyNames") {
        let Some(name) = name.as_object() else {
            return at.child("propertyNames").refuse("this is not a schema");
        };
        let mut rows = bounds(&at.child("propertyNames"), name)?;
        for key in ["$ref", "enum"] {
            rows.extend(name.get(key).map(|value| format!("`{key}` `{value}`")));
        }
        found.extend(rows.into_iter().map(|row| format!("each key {row}")));
    }
    Ok(found)
}
