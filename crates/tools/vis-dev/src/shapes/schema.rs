//! Joins the schemas that tell about one value into one plain schema.
//!
//! A language without a type for "this and that" needs one object with all the fields, also when
//! the contract spreads them over a reference, an `allOf` and the branches of a union.
use std::{
    collections::{BTreeMap, BTreeSet},
    rc::Rc,
};

use serde_json::{Map, Value};

use super::model::{
    At, Documents, RULES, Result, SHAPE, absent, check_keys, excluded, is_any_json, list,
    named_fields, required, target, types,
};

/// The reference of a value that is itself a schema.
const ANY_SCHEMA: &str = "https://json-schema.org/draft/2020-12/schema";

type Shared<'a> = Rc<Schema<'a>>;
type Fields<'a> = Vec<(&'a str, Shared<'a>)>;

/// The parts of a schema that change a type.
#[derive(Clone)]
pub(super) struct Schema<'a> {
    /// The place that an error names. A joined schema has the place of one of its parts.
    pub at: At,
    pub target: Option<At>,
    all: Vec<Shared<'a>>,
    pub union: Option<Union<'a>>,
    pub types: Vec<&'a str>,
    /// The values of `enum`, or the one of `const`.
    pub values: Option<Vec<&'a Value>>,
    pub items: Option<Shared<'a>>,
    fields: Option<Fields<'a>>,
    pub required: BTreeSet<&'a str>,
    pub extra: Extra<'a>,
    /// What `propertyNames` says.
    pub names: Option<Shared<'a>>,
    pub doc: Option<&'a str>,
    /// The name of a branch in its union.
    pub title: Option<&'a str>,
    /// The keys of the schema that has the rules between the fields.
    rules: Option<&'a Map<String, Value>>,
    least: Option<u64>,
    most: Option<u64>,
}

#[derive(Clone)]
pub(super) struct Union<'a> {
    key: &'static str,
    pub branches: Vec<Shared<'a>>,
}

const PATTERNS: &str = "patternProperties";

/// The keys of an object beside its fields.
#[derive(Clone)]
pub(super) enum Extra<'a> {
    Open,
    Closed,
    Typed(Shared<'a>),
}

impl<'a> Schema<'a> {
    /// A schema that takes each value.
    fn new(at: &At) -> Self {
        Self {
            at: at.clone(),
            target: None,
            all: Vec::new(),
            union: None,
            types: Vec::new(),
            values: None,
            items: None,
            fields: None,
            required: BTreeSet::new(),
            extra: Extra::Open,
            names: None,
            doc: None,
            title: None,
            rules: None,
            least: None,
            most: None,
        }
    }

    pub(super) fn of(at: &At, kind: &'a str) -> Self {
        Self {
            types: vec![kind],
            ..Self::new(at)
        }
    }

    /// This schema for the values of one of its types.
    pub(super) fn only(&self, kind: &'a str) -> Self {
        Self {
            types: vec![kind],
            ..self.clone()
        }
    }

    /// The keys beside the union.
    fn beside_union(&self) -> Self {
        Self {
            union: None,
            title: None,
            ..self.clone()
        }
    }

    fn read(at: &At, value: &'a Value) -> Result<Shared<'a>> {
        let source = match value {
            Value::Bool(true) => return Ok(Rc::new(Self::new(at))),
            // A value that is itself a schema. A type does not say what a schema may hold.
            Value::Object(source)
                if source.get("$ref").and_then(Value::as_str) == Some(ANY_SCHEMA) =>
            {
                return Ok(Rc::new(Self::new(at)));
            }
            Value::Object(source) => source,
            Value::Bool(false)
            | Value::Null
            | Value::Number(_)
            | Value::String(_)
            | Value::Array(_) => return at.refuse("this is not a schema with a type"),
        };
        check_keys(at, source, &[SHAPE, &[PATTERNS]].concat())?;
        let inner = |key: &str| {
            let value = source.get(key);
            value.map(|value| Self::read(&at.child(key), value))
        };
        let values = match (source.get("const"), source.get("enum")) {
            (Some(value), _) => Some(vec![value]),
            (None, Some(values)) => Some(list(&at.child("enum"), values)?.iter().collect()),
            (None, None) => None,
        };
        let number = |key: &str| source.get(key).and_then(Value::as_u64);
        Ok(Rc::new(Self {
            at: at.clone(),
            target: source
                .contains_key("$ref")
                .then(|| target(at, source))
                .transpose()?,
            all: Self::rows(at, source, "allOf")?.unwrap_or_default(),
            union: Self::read_union(at, source)?,
            types: types(at, source)?,
            values,
            items: inner("items").transpose()?,
            fields: Self::read_fields(at, source)?,
            required: required(at, source)?.into_iter().collect(),
            extra: Self::read_extra(at, source)?,
            names: inner("propertyNames").transpose()?,
            doc: source.get("description").and_then(Value::as_str),
            title: source.get("title").and_then(Value::as_str),
            rules: Some(source),
            least: number("minProperties"),
            most: number("maxProperties"),
        }))
    }

    /// The keys beside the fields. A type says nothing about the form of a key.
    fn read_extra(at: &At, source: &'a Map<String, Value>) -> Result<Extra<'a>> {
        let extra = source.get("additionalProperties");
        if let Some(patterns) = source.get(PATTERNS) {
            let at = at.child(PATTERNS);
            let mut rows = patterns.as_object().into_iter().flatten();
            return match (extra, rows.next(), rows.next()) {
                (Some(Value::Bool(false)), Some((name, value)), None) => {
                    Self::read(&at.child(name), value).map(Extra::Typed)
                }
                _ => at.refuse("give one pattern and `\"additionalProperties\": false`"),
            };
        }
        Ok(match extra {
            None | Some(Value::Bool(true)) => Extra::Open,
            Some(Value::Bool(false)) => Extra::Closed,
            Some(value) => Extra::Typed(Self::read(&at.child("additionalProperties"), value)?),
        })
    }

    fn rows(at: &At, source: &'a Map<String, Value>, key: &str) -> Result<Option<Vec<Shared<'a>>>> {
        let Some(rows) = source.get(key) else {
            return Ok(None);
        };
        let here = at.child(key);
        let rows = list(&here, rows)?.iter().enumerate();
        rows.map(|(index, row)| Self::read(&here.child(&index.to_string()), row))
            .collect::<Result<_>>()
            .map(Some)
    }

    fn read_union(at: &At, source: &'a Map<String, Value>) -> Result<Option<Union<'a>>> {
        let any = Self::rows(at, source, "anyOf")?;
        let one = Self::rows(at, source, "oneOf")?;
        let (key, branches) = match (any, one) {
            (None, None) => return Ok(None),
            (Some(rows), None) => ("anyOf", rows),
            (None, Some(rows)) => ("oneOf", rows),
            (Some(_), Some(_)) => return at.refuse("`anyOf` and `oneOf` together"),
        };
        Ok(Some(Union { key, branches }))
    }

    fn read_fields(at: &At, source: &'a Map<String, Value>) -> Result<Option<Fields<'a>>> {
        let here = at.child("properties");
        let Some(rows) = source.get("properties") else {
            return Ok(None);
        };
        let Some(rows) = rows.as_object() else {
            return here.refuse("this is not a map of fields");
        };
        let read = |(name, value): (&'a String, &'a Value)| {
            Ok((name.as_str(), Self::read(&here.child(name), value)?))
        };
        rows.iter().map(read).collect::<Result<_>>().map(Some)
    }

    pub(super) fn fields(&self) -> &[(&'a str, Shared<'a>)] {
        self.fields.as_deref().unwrap_or_default()
    }

    pub(super) fn field(&self, name: &str) -> Option<&Shared<'a>> {
        let mut fields = self.fields().iter();
        fields.find(|(key, _)| *key == name).map(|(_, field)| field)
    }

    pub(super) fn set(&mut self, name: &'a str, field: &Shared<'a>) {
        let fields = self.fields.get_or_insert_default();
        let field = Rc::clone(field);
        match fields.iter_mut().find(|(key, _)| *key == name) {
            Some((_, old)) => *old = field,
            None => fields.push((name, field)),
        }
    }

    pub(super) fn is_record(&self) -> bool {
        self.types == ["object"]
            && (!self.fields().is_empty() || matches!(self.extra, Extra::Closed))
    }

    /// The one type that `not` keeps out.
    pub(super) fn absent_type(&self) -> Option<&'a Value> {
        let rule = self.rule("not")?.as_object()?;
        rule.get("type").filter(|_| rule.len() == 1)
    }

    fn rule(&self, key: &str) -> Option<&'a Value> {
        self.rules?.get(key)
    }

    /// The fields that `not` keeps out, or nothing when `not` is another rule.
    fn absent(&self) -> Option<Vec<&'a str>> {
        self.rules.map_or_else(|| Some(Vec::new()), absent)
    }

    pub(super) fn is_any_json(&self) -> bool {
        self.rules
            .is_some_and(|source| is_any_json(&self.at, source))
    }

    /// Whether the schema says something about the type.
    pub(super) fn has_shape(&self) -> bool {
        self.target.is_some() || !self.all.is_empty() || self.has_own_shape()
    }

    /// Whether `whole` must join the parts of this schema.
    fn has_parts(&self) -> bool {
        !self.all.is_empty() || self.target.is_some() && self.has_own_shape()
    }

    fn has_own_shape(&self) -> bool {
        self.union.is_some()
            || !self.types.is_empty()
            || self.values.is_some()
            || self.items.is_some()
            || self.fields.is_some()
            || !self.required.is_empty()
            || !matches!(self.extra, Extra::Open)
            || self.names.is_some()
    }

    /// Whether both schemas make the same type. Notes, bounds and places do not count.
    pub(super) fn is_same(&self, other: &Self) -> bool {
        self.target == other.target
            && are_same(&self.all, &other.all)
            && self.types == other.types
            && self.values == other.values
            && self.required == other.required
            && is_same_inner(self.items.as_ref(), other.items.as_ref())
            && is_same_inner(self.names.as_ref(), other.names.as_ref())
            && match (&self.union, &other.union) {
                (Some(one), Some(two)) => {
                    one.key == two.key && are_same(&one.branches, &two.branches)
                }
                (one, two) => one.is_none() && two.is_none(),
            }
            && match (&self.extra, &other.extra) {
                (Extra::Typed(one), Extra::Typed(two)) => one.is_same(two),
                (Extra::Open, Extra::Open) | (Extra::Closed, Extra::Closed) => true,
                (Extra::Open | Extra::Closed | Extra::Typed(_), _) => false,
            }
            && self.fields().len() == other.fields().len()
            && self.fields().iter().all(|(name, field)| {
                let same = other.field(name);
                same.is_some_and(|same| field.is_same(same))
            })
    }
}

fn are_same(one: &[Shared<'_>], two: &[Shared<'_>]) -> bool {
    one.len() == two.len() && one.iter().zip(two).all(|(one, two)| one.is_same(two))
}

fn is_same_inner(one: Option<&Shared<'_>>, two: Option<&Shared<'_>>) -> bool {
    match (one, two) {
        (Some(one), Some(two)) => one.is_same(two),
        (one, two) => one.is_none() && two.is_none(),
    }
}

pub(super) struct Reader<'a> {
    pub documents: &'a Documents,
    nodes: BTreeMap<At, Shared<'a>>,
    /// The rules between fields that a type cannot say, by the place of their schema.
    pub loose: BTreeMap<At, Vec<&'static str>>,
    /// The references that are joined now, each with the schema beside it.
    joining: Vec<(At, Shared<'a>)>,
}

impl<'a> Reader<'a> {
    pub(super) const fn new(documents: &'a Documents) -> Self {
        Self {
            documents,
            nodes: BTreeMap::new(),
            loose: BTreeMap::new(),
            joining: Vec::new(),
        }
    }

    pub(super) fn schema(&mut self, at: &At) -> Result<Shared<'a>> {
        if let Some(node) = self.nodes.get(at) {
            return Ok(Rc::clone(node));
        }
        let node = Schema::read(at, self.documents.value(at)?)?;
        self.nodes.insert(at.clone(), Rc::clone(&node));
        Ok(node)
    }

    /// `node` as one plain schema, one reference, or one union of schemas.
    pub(super) fn whole(&mut self, node: &Shared<'a>) -> Result<Shared<'a>> {
        if node.target.is_none() && node.all.is_empty() {
            return self.spread(Rc::clone(node));
        }
        let mut whole = Rc::new(Schema {
            target: None,
            all: Vec::new(),
            ..Schema::clone(node)
        });
        let link = node.target.as_ref().map(|target| link(&node.at, target));
        for part in link.iter().chain(&node.all) {
            let Some(both) = self.both(&whole, part)? else {
                return node
                    .at
                    .refuse("no value can match each part of this schema");
            };
            whole = both;
        }
        if whole.target.is_none() && node.doc.is_some() {
            Rc::make_mut(&mut whole).doc = node.doc;
        }
        if whole.target.is_none() && node.title.is_some() {
            Rc::make_mut(&mut whole).title = node.title;
        }
        self.spread(whole)
    }

    /// Put the keys beside a union into each branch of the union.
    fn spread(&mut self, node: Shared<'a>) -> Result<Shared<'a>> {
        let Some(union) = &node.union else {
            return Ok(node);
        };
        let rest = Rc::new(node.beside_union());
        if !rest.has_shape() {
            return Ok(node);
        }
        let mut branches = Vec::new();
        for branch in &union.branches {
            let Some(mut both) = self.both(&rest, branch)? else {
                continue;
            };
            if union.key == "oneOf" {
                both = self.without_others(both, union)?;
            }
            if branch.title.is_some() {
                Rc::make_mut(&mut both).title = branch.title;
            }
            branches.push(both);
        }
        if branches.is_empty() {
            return node
                .at
                .child(union.key)
                .refuse("no value can match a branch");
        }
        Ok(one_of(&node.at, union.key, branches))
    }

    /// `branch` without the fields that only another branch of `union` allows.
    fn without_others(&self, mut branch: Shared<'a>, union: &Union<'a>) -> Result<Shared<'a>> {
        if branch.fields.is_none() || branch.required.is_empty() {
            return Ok(branch);
        }
        let mine: Vec<&str> = branch.required.iter().copied().collect();
        let rows = union.branches.iter();
        let rows = rows.map(|row| self.documents.value(&row.at));
        let others = excluded(&mine, rows.collect::<Result<Vec<_>>>()?);
        if let Some(fields) = &mut Rc::make_mut(&mut branch).fields {
            fields.retain(|(name, _)| !others.contains(name));
        }
        Ok(branch)
    }

    /// The schema of the values that match `one` and `two`, if there are such values.
    fn both(&mut self, one: &Shared<'a>, two: &Shared<'a>) -> Result<Option<Shared<'a>>> {
        for (left, right) in [(one, two), (two, one)] {
            let has_absent = right.absent().is_some_and(|names| !names.is_empty());
            if right.has_shape() || has_absent {
                continue;
            }
            let has_rule = RULES.iter().any(|key| right.rule(key).is_some());
            if has_rule && left.target.is_none() {
                self.loosen(right, left.fields())?;
            }
            return Ok(Some(Rc::clone(left)));
        }
        if one.has_parts() || two.has_parts() {
            let (one, two) = (self.whole(one)?, self.whole(two)?);
            return self.both(&one, &two);
        }
        for (left, right) in [(one, two), (two, one)] {
            let Some(target) = &left.target else {
                continue;
            };
            if right.target.as_ref() == Some(target) {
                return Ok(Some(Rc::clone(left)));
            }
            return self.with_target(left, target, right);
        }
        for (left, right) in [(one, two), (two, one)] {
            if left.union.is_none() {
                continue;
            }
            if right.union.is_some() {
                return right.at.refuse("a union in a union with other keys");
            }
            let left = self.spread(Rc::clone(left))?;
            let Some(union) = &left.union else {
                continue;
            };
            return self.each(&left.at, union, right);
        }
        self.joined(one, two)
    }

    /// The values of `target` that match `right`. `left` is the reference to `target`.
    fn with_target(
        &mut self,
        left: &Shared<'a>,
        target: &At,
        right: &Shared<'a>,
    ) -> Result<Option<Shared<'a>>> {
        let mut joining = self.joining.iter();
        if joining.any(|(place, beside)| place == target && beside.is_same(right)) {
            return left
                .at
                .child("$ref")
                .refuse("this reference leads to itself");
        }
        self.joining.push((target.clone(), Rc::clone(right)));
        let both = self.target_and(left, target, right);
        self.joining.pop();
        both
    }

    fn target_and(
        &mut self,
        left: &Shared<'a>,
        target: &At,
        right: &Shared<'a>,
    ) -> Result<Option<Shared<'a>>> {
        let node = self.schema(target)?;
        if let Some(union) = &node.union
            && !node.beside_union().has_shape()
        {
            // A branch with the same fields keeps the name of its place.
            let here = target.child(union.key);
            let places = (0..union.branches.len()).map(|index| here.child(&index.to_string()));
            let union = Union {
                key: union.key,
                branches: places.map(|place| link(&left.at, &place)).collect(),
            };
            return self.each(&right.at, &union, right);
        }
        let node = self.whole(&node)?;
        let both = self.both(&node, right)?;
        // A type with the same fields keeps its name.
        let is_same = both.as_ref().is_some_and(|both| both.is_same(&node));
        Ok(if is_same { Some(Rc::clone(left)) } else { both })
    }

    /// The branches of `union` that match `right`.
    fn each(
        &mut self,
        at: &At,
        union: &Union<'a>,
        right: &Shared<'a>,
    ) -> Result<Option<Shared<'a>>> {
        let mut kept = Vec::new();
        for branch in &union.branches {
            let Some(mut both) = self.both(branch, right)? else {
                continue;
            };
            if both.target.is_none() && branch.title.is_some() {
                Rc::make_mut(&mut both).title = branch.title;
            }
            kept.push(both);
        }
        Ok((!kept.is_empty()).then(|| one_of(at, union.key, kept)))
    }

    /// `both` for two schemas without references and unions.
    fn joined(&mut self, one: &Shared<'a>, two: &Shared<'a>) -> Result<Option<Shared<'a>>> {
        let types = shared_types(&one.types, &two.types);
        let values = shared_values(one, two);
        let has_type = !types.is_empty() || one.types.is_empty() && two.types.is_empty();
        if !has_type || values.as_ref().is_some_and(Vec::is_empty) {
            return Ok(None);
        }
        if one.names.is_some() && two.names.is_some() {
            return one.at.refuse("two rules for `propertyNames`");
        }
        let extra = match (&one.extra, &two.extra) {
            (Extra::Typed(_), Extra::Typed(_)) => {
                return one.at.refuse("two types for `additionalProperties`");
            }
            (Extra::Closed, _) | (_, Extra::Closed) => Extra::Closed,
            (Extra::Open, extra) | (extra, Extra::Open) => extra.clone(),
        };
        let required = &one.required | &two.required;
        let Some(fields) = self.joined_fields(one, two, &required)? else {
            return Ok(None);
        };
        let has_fields = one.fields.is_some() || two.fields.is_some();
        let is_field = |name: &&str| fields.iter().any(|(field, _)| field == name);
        if has_fields && matches!(extra, Extra::Closed) && !required.iter().all(is_field) {
            return Ok(None);
        }
        let source = if one.fields.is_some() { one } else { two };
        Ok(Some(Rc::new(Schema {
            types,
            values,
            items: self.joined_items(one, two)?,
            fields: has_fields.then_some(fields),
            required,
            extra,
            names: one.names.as_ref().or(two.names.as_ref()).cloned(),
            doc: one.doc.or(two.doc),
            least: one.least.or(two.least),
            most: one.most.or(two.most),
            ..Schema::new(&source.at)
        })))
    }

    fn joined_items(&mut self, one: &Shared<'a>, two: &Shared<'a>) -> Result<Option<Shared<'a>>> {
        let (Some(left), Some(right)) = (&one.items, &two.items) else {
            return Ok(one.items.as_ref().or(two.items.as_ref()).cloned());
        };
        match self.both(left, right)? {
            None => left.at.refuse("no value can match both `items`"),
            both => Ok(both),
        }
    }

    /// The fields of an object that matches `one` and `two`, if there is such an object.
    fn joined_fields(
        &mut self,
        one: &Shared<'a>,
        two: &Shared<'a>,
        required: &BTreeSet<&'a str>,
    ) -> Result<Option<Fields<'a>>> {
        let mut fields = Vec::new();
        let new = two.fields().iter();
        let new = new.filter(|(name, _)| one.field(name).is_none());
        for (name, _) in one.fields().iter().chain(new) {
            let is_closed = [one, two]
                .iter()
                .any(|node| matches!(node.extra, Extra::Closed) && node.field(name).is_none());
            let field = match (one.field(name), two.field(name)) {
                (Some(left), Some(right)) => self.both(left, right)?,
                (left, right) => left.or(right).cloned(),
            };
            match field.filter(|_| !is_closed) {
                Some(field) => fields.push((*name, field)),
                None if required.contains(name) => return Ok(None),
                None => {}
            }
        }
        for node in [one, two] {
            let absent = node.absent().unwrap_or_default();
            if absent.iter().any(|name| required.contains(name)) {
                return Ok(None);
            }
            fields.retain(|(name, _)| !absent.contains(name));
            if node.most.is_some() && node.most == u64::try_from(required.len()).ok() {
                fields.retain(|(name, _)| required.contains(name));
            }
            self.loosen(node, &fields)?;
        }
        Ok(Some(fields))
    }

    /// Note the rules between `fields` that a type cannot say. A rule may not add a field.
    pub(super) fn loosen(
        &mut self,
        node: &Schema<'a>,
        fields: &[(&'a str, Shared<'a>)],
    ) -> Result<()> {
        let is_field = |name: &&str| fields.iter().any(|(field, _)| field == name);
        // The type says a `not` whose fields it leaves out.
        let is_told = |key: &str| {
            key == "not"
                && node
                    .absent()
                    .is_some_and(|names| !names.iter().any(is_field))
        };
        let mut rules: Vec<&'static str> = RULES.to_vec();
        rules.retain(|key| node.rule(key).is_some() && !is_told(key));
        let count = |count: usize| u64::try_from(count).ok();
        if !fields.is_empty() && node.least > count(node.required.len()) {
            rules.push("minProperties");
        }
        if node.most.is_some() && node.most < count(fields.len()) {
            rules.push("maxProperties");
        }
        for key in ["then", "else"] {
            let mut names = node.rule(key).into_iter().flat_map(named_fields);
            if let Some(name) = names.find(|name| !is_field(name)) {
                let at = node.at.child(key);
                return at.refuse(format_args!("it adds the field {name:?}"));
            }
        }
        if !rules.is_empty() {
            self.loose.insert(node.at.clone(), rules);
        }
        Ok(())
    }
}

/// A reference to `target` that stands at `at`.
fn link<'a>(at: &At, target: &At) -> Shared<'a> {
    Rc::new(Schema {
        target: Some(target.clone()),
        ..Schema::new(at)
    })
}

fn one_of<'a>(at: &At, key: &'static str, branches: Vec<Shared<'a>>) -> Shared<'a> {
    Rc::new(Schema {
        union: Some(Union { key, branches }),
        ..Schema::new(at)
    })
}

/// The types that both lists allow. An empty list allows each type.
fn shared_types<'a>(one: &[&'a str], two: &[&'a str]) -> Vec<&'a str> {
    if one.is_empty() || two.is_empty() {
        return [one, two].concat();
    }
    let has = |kinds: &[&str], kind: &str| {
        kinds.contains(&kind) || kind == "integer" && kinds.contains(&"number")
    };
    let mut shared: Vec<&str> = one.iter().copied().filter(|kind| has(two, kind)).collect();
    if one.contains(&"number") && two.contains(&"integer") {
        shared.push("integer");
    }
    shared
}

/// The values that both schemas allow. `None` allows each value.
fn shared_values<'a>(one: &Schema<'a>, two: &Schema<'a>) -> Option<Vec<&'a Value>> {
    let (Some(left), Some(right)) = (&one.values, &two.values) else {
        return one.values.as_ref().or(two.values.as_ref()).cloned();
    };
    Some(
        left.iter()
            .copied()
            .filter(|value| right.contains(value))
            .collect(),
    )
}
