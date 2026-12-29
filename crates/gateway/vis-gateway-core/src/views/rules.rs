//! The rules of the contract for views, read once into types, and the check of a value against them.

use super::{faults::Fault, ops::Verb};
use serde::{
    Deserialize, Deserializer,
    de::{Error, MapAccess, Visitor, value::MapAccessDeserializer},
};
use serde_json::Value;
use std::{
    collections::HashMap,
    fmt::{self, Display, Formatter},
    iter,
    sync::OnceLock,
};

/// A value that the contract names.
#[derive(Clone, Copy, Debug)]
pub(crate) enum Shape {
    Anchor,
    BadgeItem,
    CodeMarks,
    CodeStartLine,
    CompareRows,
    Component,
    InputView,
    LiveOp,
    LiveView,
    OperatorAction,
    Step,
    Submission,
    TallySegments,
    TallyTotal,
}

impl Shape {
    const fn name(self) -> &'static str {
        match self {
            Self::Anchor => "anchor",
            Self::BadgeItem => "badge_item",
            Self::CodeMarks => "code_marks",
            Self::CodeStartLine => "code_start_line",
            Self::CompareRows => "compare_rows",
            Self::Component => "component",
            Self::InputView => "input_view",
            Self::LiveOp => "live_op",
            Self::LiveView => "live_view",
            Self::OperatorAction => "operator_action",
            Self::Step => "step",
            Self::Submission => "submission",
            Self::TallySegments => "tally_segments",
            Self::TallyTotal => "tally_total",
        }
    }

    fn form(self) -> Option<&'static Form> {
        rules().named.get(self.name())?.form()
    }

    /// True when `value` keeps the rules of the contract.
    pub(crate) fn fits(self, value: &Value) -> bool {
        let rule = rules().named.get(self.name());
        rule.is_some_and(|rule| fits(rule, value))
    }
}

#[derive(Deserialize)]
pub(super) struct Rules {
    #[serde(rename = "$messages")]
    pub(super) messages: Messages,
    #[serde(flatten)]
    named: HashMap<String, Rule>,
}

/// The message table of the contract, `x-vis-error-messages` in `common.json`.
#[derive(Deserialize)]
pub(super) struct Messages {
    pub(super) most_shown: usize,
    pub(super) most_name_chars: usize,
    pub(super) line: String,
    pub(super) node: String,
    pub(super) more: String,
    pub(super) blank: String,
    pub(super) default: String,
    pub(super) keywords: HashMap<String, String>,
}

#[expect(
    clippy::expect_used,
    reason = "the View rules are embedded at build time"
)]
pub(super) fn rules() -> &'static Rules {
    static RULES: OnceLock<Rules> = OnceLock::new();
    RULES.get_or_init(|| {
        let bytes =
            vis_codec::compression::decompress(include_bytes!("rules.gen.json.zst"), 128 * 1024)
                .expect("compressed View rules");
        serde_json::from_slice(&bytes).expect("generated View rules")
    })
}

/// The form of the nodes of the type `kind`.
pub(super) fn component(kind: &str) -> Option<&'static Rule> {
    Shape::Component.form()?.one_of.of_type(kind)
}

/// The fields of such a node.
pub(super) fn component_fields(kind: &str) -> Option<&'static Fields> {
    Some(&component(kind)?.form()?.properties)
}

/// The keys of a node of the type `kind` that the contract lets an operation change.
pub(super) fn patch_targets(op: Verb, kind: &str) -> Option<&'static [String]> {
    let targets = Shape::LiveOp.form()?.targets.as_ref()?;
    let kinds = match op {
        Verb::Set => &targets.set,
        Verb::SetValue => &targets.set_value,
        Verb::Append => &targets.append,
        Verb::Remove => &targets.remove,
        Verb::Clear => &targets.clear,
        Verb::Replace => &targets.replace,
    };
    kinds.get(kind).map(Vec::as_slice)
}

/// For each operation: the types of the nodes that it changes, and their keys.
#[derive(Deserialize)]
#[serde(rename_all = "kebab-case")]
struct Targets {
    set: HashMap<String, Vec<String>>,
    set_value: HashMap<String, Vec<String>>,
    append: HashMap<String, Vec<String>>,
    remove: HashMap<String, Vec<String>>,
    clear: HashMap<String, Vec<String>>,
    replace: HashMap<String, Vec<String>>,
}

/// One rule of the contract.
pub(super) enum Rule {
    /// Each value fits, or none.
    All(bool),
    Of(Box<Form>),
}

/// The keywords that the contract uses. A new one needs its own check here.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase", deny_unknown_fields)]
pub(super) struct Form {
    /// The rule that decides instead of this one.
    #[serde(rename = "$ref")]
    target: Option<Target>,
    #[serde(rename = "type", deserialize_with = "one_or_more")]
    types: Vec<Type>,
    #[serde(rename = "const")]
    pub(super) constant: Option<Box<Value>>,
    #[serde(rename = "enum")]
    allowed: Vec<Value>,
    one_of: Choices,
    all_of: Vec<Rule>,
    not: Option<Rule>,
    #[serde(rename = "if")]
    condition: Option<Rule>,
    then: Option<Rule>,
    #[serde(rename = "else")]
    otherwise: Option<Rule>,
    properties: Fields,
    additional_properties: Option<Rule>,
    required: Vec<String>,
    min_properties: Option<usize>,
    max_properties: Option<usize>,
    items: Option<Rule>,
    min_items: Option<usize>,
    max_items: Option<usize>,
    unique_items: bool,
    min_length: Option<usize>,
    max_length: Option<usize>,
    minimum: Option<f64>,
    maximum: Option<f64>,
    pub(super) default: Option<Box<Value>>,
    #[serde(rename = "x-vis-fill")]
    pub(super) fill: Option<Fill>,
    #[serde(rename = "x-vis-patch-targets")]
    targets: Option<Box<Targets>>,
}

/// Where a key that is left out gets its value.
#[derive(Deserialize)]
#[serde(untagged)]
pub(super) enum Fill {
    /// `true`: from the default of its rule.
    Default(bool),
    /// From another key of the same item.
    Key(String),
}

#[derive(Deserialize)]
#[serde(untagged)]
enum OneOrMore<T> {
    One(T),
    More(Vec<T>),
}

fn one_or_more<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<Type>, D::Error> {
    Ok(match OneOrMore::deserialize(from)? {
        OneOrMore::One(one) => vec![one],
        OneOrMore::More(more) => more,
    })
}

/// A JSON Schema type.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "lowercase")]
enum Type {
    Null,
    Boolean,
    Integer,
    Number,
    String,
    Array,
    Object,
}

impl Type {
    fn of(value: &Value) -> Self {
        match value {
            Value::Null => Self::Null,
            Value::Bool(_) => Self::Boolean,
            Value::Number(n) if n.is_i64() || n.is_u64() => Self::Integer,
            Value::Number(_) => Self::Number,
            Value::String(_) => Self::String,
            Value::Array(_) => Self::Array,
            Value::Object(_) => Self::Object,
        }
    }

    const fn name(self) -> &'static str {
        match self {
            Self::Null => "null",
            Self::Boolean => "boolean",
            Self::Integer => "integer",
            Self::Number => "number",
            Self::String => "string",
            Self::Array => "array",
            Self::Object => "object",
        }
    }

    fn takes(self, found: Self) -> bool {
        self == found || self == Self::Number && found == Self::Integer
    }
}

/// The JSON Schema type of `value`.
pub fn json_type(value: &Value) -> &'static str {
    Type::of(value).name()
}

enum Target {
    /// Text with more than spaces.
    NotBlank,
    /// A named rule, or the rule of one of its fields.
    Named {
        name: String,
        field: Option<String>,
        rule: OnceLock<&'static Rule>,
    },
}

impl<'de> Deserialize<'de> for Target {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        let path = String::deserialize(from)?;
        if path == "common.json#/$defs/non_blank_string" {
            return Ok(Self::NotBlank);
        }
        let place = path.strip_prefix("#/$defs/");
        let place = place.map(|place| match place.split_once("/properties/") {
            Some((name, field)) => (name, Some(field)),
            None => (place, None),
        });
        let is_plain = |name: &str| !name.contains(['/', '~']);
        match place {
            Some((name, field)) if is_plain(name) && field.is_none_or(is_plain) => {
                Ok(Self::Named {
                    name: name.to_owned(),
                    field: field.map(str::to_owned),
                    rule: OnceLock::new(),
                })
            }
            Some(_) | None => Err(D::Error::custom(format!("unknown View rule {path}"))),
        }
    }
}

/// The rules of the fields of an object, in the order of the contract.
#[derive(Default)]
pub(super) struct Fields(Vec<(Box<str>, Rule)>);

impl Fields {
    pub(super) fn get(&self, key: &str) -> Option<&Rule> {
        let field = self.0.iter().find(|(name, _)| **name == *key);
        field.map(|(_, rule)| rule)
    }

    pub(super) fn iter(&self) -> impl Iterator<Item = (&str, &Rule)> {
        self.0.iter().map(|(name, rule)| (&**name, rule))
    }
}

impl<'de> Deserialize<'de> for Fields {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        struct Read;
        impl<'de> Visitor<'de> for Read {
            type Value = Fields;
            fn expecting(&self, out: &mut Formatter<'_>) -> fmt::Result {
                out.write_str("the rules of fields")
            }
            fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Fields, A::Error> {
                let fields = iter::from_fn(|| map.next_entry().transpose());
                fields.collect::<Result<_, _>>().map(Fields)
            }
        }
        from.deserialize_map(Read)
    }
}

/// The rules of which exactly one must hold.
#[derive(Default, Deserialize)]
#[serde(from = "Vec<Rule>")]
struct Choices {
    rules: Vec<Rule>,
    /// The place of the choice for each `type`, when each choice has its own one.
    types: HashMap<String, usize>,
}

impl From<Vec<Rule>> for Choices {
    fn from(rules: Vec<Rule>) -> Self {
        let own = |rule: &Rule| {
            let fixed = rule.form()?.properties.get("type")?.form()?;
            fixed.constant.as_ref()?.as_str().map(str::to_owned)
        };
        let places = rules.iter().enumerate();
        let types = places.map(|(at, rule)| Some((own(rule)?, at)));
        let types: HashMap<_, _> = types.collect::<Option<_>>().unwrap_or_default();
        let is_distinct = types.len() == rules.len();
        Self {
            types: if is_distinct { types } else { HashMap::new() },
            rules,
        }
    }
}

impl Choices {
    fn of_type(&self, kind: &str) -> Option<&Rule> {
        self.rules.get(*self.types.get(kind)?)
    }

    /// The choices that `value` can match. The others fail at its `type`.
    fn for_value(&self, value: &Value) -> &[Rule] {
        let kind = value.get("type").and_then(Value::as_str);
        match kind.filter(|_| !self.types.is_empty()) {
            Some(kind) => self.of_type(kind).map_or(&[], std::slice::from_ref),
            None => &self.rules,
        }
    }
}

impl<'de> Deserialize<'de> for Rule {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        struct Read;
        impl<'de> Visitor<'de> for Read {
            type Value = Rule;
            fn expecting(&self, out: &mut Formatter<'_>) -> fmt::Result {
                out.write_str("a rule")
            }
            fn visit_bool<E: Error>(self, all: bool) -> Result<Rule, E> {
                Ok(Rule::All(all))
            }
            fn visit_map<A: MapAccess<'de>>(self, map: A) -> Result<Rule, A::Error> {
                Form::deserialize(MapAccessDeserializer::new(map)).map(|form| Rule::Of(form.into()))
            }
        }
        from.deserialize_any(Read)
    }
}

impl Rule {
    pub(super) fn form(&self) -> Option<&Form> {
        match self {
            Self::All(_) => None,
            Self::Of(form) => Some(form),
        }
    }

    pub(super) fn default(&self) -> Option<&Value> {
        self.form()?.default.as_deref()
    }

    /// The named form of the items of a list.
    pub(super) fn item_form(&'static self) -> Option<&'static Form> {
        let item = self.form()?.items.as_ref()?.form()?;
        item.target.as_ref()?.rule()?.form()
    }
}

impl Form {
    pub(super) const fn fields(&self) -> &Fields {
        &self.properties
    }

    pub(super) fn required(&self) -> impl Iterator<Item = &str> {
        self.required.iter().map(String::as_str)
    }
}

impl Target {
    /// The named rule. No value fits a name without one.
    fn rule(&'static self) -> Option<&'static Rule> {
        static NONE: Rule = Rule::All(false);
        let Self::Named { name, field, rule } = self else {
            return None;
        };
        Some(rule.get_or_init(|| {
            let named = rules().named.get(name);
            let of_field = |field: &String| named?.form()?.properties.get(field);
            field.as_ref().map_or(named, of_field).unwrap_or(&NONE)
        }))
    }
}

/// The place of a value in the checked one.
#[derive(Clone, Copy)]
enum At<'a> {
    Root,
    Key(&'a Self, &'a str),
    Item(&'a Self, usize),
}

impl Display for At<'_> {
    fn fmt(&self, out: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Self::Root => Ok(()),
            Self::Key(parent, key) => {
                write!(
                    out,
                    "{parent}/{}",
                    key.replace('~', "~0").replace('/', "~1")
                )
            }
            Self::Item(parent, at) => write!(out, "{parent}/{at}"),
        }
    }
}

/// A test stops at the first broken rule.
struct Broken;
type Checked = Result<(), Broken>;

/// A check of one value: a test, or a list of all broken rules.
struct Check {
    faults: Option<Vec<Fault>>,
}

fn fits(rule: &'static Rule, value: &Value) -> bool {
    let mut test = Check { faults: None };
    test.rule(rule, value, At::Root).is_ok()
}

/// The rules that `value` breaks.
pub(super) fn faults(rule: &'static Rule, value: &Value) -> Vec<Fault> {
    let faults = Some(Vec::new());
    let mut check = Check { faults };
    match check.rule(rule, value, At::Root) {
        Ok(()) | Err(Broken) => check.faults.unwrap_or_default(),
    }
}

// One count per thread: each test counts only its own calls.
#[cfg(test)]
thread_local! {
    pub(super) static CALLS: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
}

impl Check {
    fn broken(
        &mut self,
        at: At<'_>,
        keyword: &'static str,
        values: impl FnOnce() -> Vec<(&'static str, String)>,
    ) -> Checked {
        let faults = self.faults.as_mut().ok_or(Broken)?;
        faults.push(Fault {
            path: at.to_string(),
            keyword,
            values: values(),
        });
        Ok(())
    }

    fn rule(&mut self, rule: &'static Rule, value: &Value, at: At<'_>) -> Checked {
        #[cfg(test)]
        CALLS.with(|calls| calls.set(calls.get() + 1));
        let form = match rule {
            Rule::All(true) => return Ok(()),
            Rule::All(false) => return self.broken(at, "false", Vec::new),
            Rule::Of(form) => form,
        };
        if let Some(target) = &form.target {
            return match target.rule() {
                Some(rule) => self.rule(rule, value, at),
                None => self.not_blank(value, at),
            };
        }
        self.one_of(&form.one_of, value, at)?;
        self.words(form, value, at)?;
        let found = Type::of(value);
        if !form.types.is_empty() && !form.types.iter().any(|kind| kind.takes(found)) {
            return self.wrong_type(&form.types, found, at);
        }
        match value {
            Value::Object(fields) => self.object(form, fields, at)?,
            Value::Array(items) => self.array(form, items, at)?,
            Value::String(text) => self.text(form, text, at)?,
            Value::Number(number) => self.number(form, number, at)?,
            Value::Null | Value::Bool(_) => {}
        }
        self.conditions(form, value, at)
    }

    fn wrong_type(&mut self, types: &[Type], found: Type, at: At<'_>) -> Checked {
        self.broken(at, "type", || {
            let types: Vec<_> = types.iter().map(|kind| kind.name()).collect();
            vec![
                ("expected", types.join(" or ")),
                ("actual", found.name().to_owned()),
            ]
        })
    }

    fn not_blank(&mut self, value: &Value, at: At<'_>) -> Checked {
        match value.as_str() {
            None => self.wrong_type(&[Type::String], Type::of(value), at),
            Some(text) if text.trim_matches(|c| c <= ' ').is_empty() => {
                self.broken(at, "blank", Vec::new)
            }
            Some(_) => Ok(()),
        }
    }

    /// A failed `oneOf` gives the faults of the one form whose
    /// discriminator `const` holds, or one line without the faults of its forms.
    fn one_of(&mut self, choices: &'static Choices, value: &Value, at: At<'_>) -> Checked {
        let fit = choices.for_value(value).iter();
        let fit = fit.filter(|rule| fits(rule, value)).take(2).count();
        if choices.rules.is_empty() || fit == 1 {
            return Ok(());
        }
        let is_meant = |rule: &&Rule| {
            let mut fields = rule
                .form()
                .into_iter()
                .flat_map(|form| form.properties.iter());
            fields.all(|(key, field)| {
                let fixed = field.form().and_then(|form| form.constant.as_deref());
                fixed.is_none_or(|fixed| value.get(key).is_none_or(|value| value == fixed))
            })
        };
        let mut meant = choices.rules.iter().filter(is_meant);
        match (meant.next(), meant.next()) {
            (Some(rule), None) if self.faults.is_some() => self.rule(rule, value, at),
            _ => self.broken(at, "oneOf", Vec::new),
        }
    }

    /// The `const` and `enum` rules.
    fn words(&mut self, form: &Form, value: &Value, at: At<'_>) -> Checked {
        if let Some(fixed) = form.constant.as_deref().filter(|fixed| *fixed != value) {
            self.broken(at, "const", || vec![("allowed", shown(fixed))])?;
        }
        if form.allowed.is_empty() || form.allowed.contains(value) {
            return Ok(());
        }
        self.broken(at, "enum", || {
            let allowed: Vec<_> = form.allowed.iter().map(shown).collect();
            vec![("allowed", allowed.join(", "))]
        })
    }

    fn least(
        &mut self,
        keyword: &'static str,
        limit: Option<usize>,
        count: usize,
        at: At<'_>,
    ) -> Checked {
        let limit = limit.filter(|limit| count < *limit);
        limit.map_or(Ok(()), |limit| {
            self.broken(at, keyword, || sizes(limit, count))
        })
    }

    fn most(
        &mut self,
        keyword: &'static str,
        limit: Option<usize>,
        count: usize,
        at: At<'_>,
    ) -> Checked {
        let limit = limit.filter(|limit| count > *limit);
        limit.map_or(Ok(()), |limit| {
            self.broken(at, keyword, || sizes(limit, count))
        })
    }

    fn object(
        &mut self,
        form: &'static Form,
        fields: &serde_json::Map<String, Value>,
        at: At<'_>,
    ) -> Checked {
        self.least("minProperties", form.min_properties, fields.len(), at)?;
        self.most("maxProperties", form.max_properties, fields.len(), at)?;
        for key in form.required().filter(|key| !fields.contains_key(*key)) {
            self.broken(at, "required", || vec![("property", key.to_owned())])?;
        }
        for (key, value) in fields {
            if let Some(rule) = form.properties.get(key) {
                self.rule(rule, value, At::Key(&at, key))?;
                continue;
            }
            match &form.additional_properties {
                Some(Rule::All(false)) => {
                    let property = || vec![("property", key.clone())];
                    self.broken(at, "additionalProperties", property)?;
                }
                Some(rule) => self.rule(rule, value, At::Key(&at, key))?,
                None => {}
            }
        }
        Ok(())
    }

    fn array(&mut self, form: &'static Form, items: &[Value], at: At<'_>) -> Checked {
        self.least("minItems", form.min_items, items.len(), at)?;
        self.most("maxItems", form.max_items, items.len(), at)?;
        if let Some(rule) = &form.items {
            for (place, item) in items.iter().enumerate() {
                self.rule(rule, item, At::Item(&at, place))?;
            }
        }
        let mut rows = items.iter().enumerate();
        let is_twice = |(place, item)| items.iter().take(place).any(|seen| seen == item);
        if form.unique_items && rows.any(is_twice) {
            return self.broken(at, "uniqueItems", Vec::new);
        }
        Ok(())
    }

    fn text(&mut self, form: &Form, text: &str, at: At<'_>) -> Checked {
        if form.min_length.is_none() && form.max_length.is_none() {
            return Ok(());
        }
        let count = text.chars().count();
        self.least("minLength", form.min_length, count, at)?;
        self.most("maxLength", form.max_length, count, at)
    }

    fn number(&mut self, form: &Form, number: &serde_json::Number, at: At<'_>) -> Checked {
        if form.minimum.is_none() && form.maximum.is_none() {
            return Ok(());
        }
        let Some(number) = number.as_f64() else {
            return Ok(());
        };
        if let Some(limit) = form.minimum.filter(|limit| number < *limit) {
            self.broken(at, "minimum", || vec![("limit", limit.to_string())])?;
        }
        if let Some(limit) = form.maximum.filter(|limit| number > *limit) {
            self.broken(at, "maximum", || vec![("limit", limit.to_string())])?;
        }
        Ok(())
    }

    fn conditions(&mut self, form: &'static Form, value: &Value, at: At<'_>) -> Checked {
        if let Some(condition) = &form.condition {
            let branch = if fits(condition, value) {
                &form.then
            } else {
                &form.otherwise
            };
            if let Some(rule) = branch {
                self.rule(rule, value, at)?;
            }
        }
        if form.not.as_ref().is_some_and(|rule| fits(rule, value)) {
            self.broken(at, "not", Vec::new)?;
        }
        form.all_of
            .iter()
            .try_for_each(|rule| self.rule(rule, value, at))
    }
}

fn sizes(limit: usize, count: usize) -> Vec<(&'static str, String)> {
    vec![("limit", limit.to_string()), ("count", count.to_string())]
}

/// A word of the contract as a message shows it.
fn shown(word: &Value) -> String {
    match word {
        Value::Null => String::new(),
        Value::String(text) => text.clone(),
        Value::Bool(_) | Value::Number(_) | Value::Array(_) | Value::Object(_) => word.to_string(),
    }
}
