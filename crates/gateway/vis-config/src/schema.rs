use serde::{
    Deserialize, Deserializer, Serialize,
    de::{MapAccess, Visitor, value::MapAccessDeserializer},
};
use serde_json::{Map, Value};
use std::{borrow::Cow, cmp::Reverse, collections::BTreeMap, fmt, sync::LazyLock};

static SCHEMAS: LazyLock<Schemas> =
    LazyLock::new(|| super::read_generated(include_bytes!("schema.gen.json.zst")));

/// The rules that `vis-gen` keeps of the contract, one JSON Schema document for each file.
#[derive(Deserialize)]
#[serde(rename_all = "kebab-case")]
struct Schemas {
    distribution: Distribution,
    config: Rule,
    gateway: Rule,
    toggle: Rule,
    #[serde(default)]
    runtime: Rule,
    #[serde(default)]
    runtime_package: Rule,
    provider: Rule,
}

/// A part of `distribution.json`.
#[derive(Deserialize)]
struct Distribution {
    runtime: Option<String>,
}

impl Schemas {
    fn document(&self, file: &str) -> Option<&Rule> {
        match file {
            "config.json" => Some(&self.config),
            "gateway.json" => Some(&self.gateway),
            "toggle.json" => Some(&self.toggle),
            "runtime.json" => Some(&self.runtime),
            "runtime-package.json" => Some(&self.runtime_package),
            "provider.json" => Some(&self.provider),
            _ => None,
        }
    }
}

/// The words of JSON Schema that the contract uses. Another word does not load.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase", deny_unknown_fields)]
struct Rule {
    #[serde(rename = "$ref")]
    reference: Option<Reference>,
    #[serde(rename = "$defs")]
    definitions: BTreeMap<String, Rule>,
    #[serde(rename = "type")]
    kinds: Option<Kinds>,
    #[serde(rename = "const")]
    constant: Option<Value>,
    #[serde(rename = "enum")]
    words: Option<Vec<String>>,
    any_of: Option<Vec<Rule>>,
    one_of: Option<Vec<Rule>>,
    all_of: Vec<Rule>,
    not: Option<Box<Rule>>,
    r#if: Option<Box<Rule>>,
    then: Option<Box<Rule>>,
    r#else: Option<Box<Rule>>,
    required: Vec<String>,
    properties: BTreeMap<String, Rule>,
    pattern_properties: BTreeMap<String, Rule>,
    property_names: Option<Box<Rule>>,
    additional_properties: Option<Additional>,
    items: Option<Box<Rule>>,
    unique_items: bool,
    pattern: Option<String>,
    minimum: Option<f64>,
    maximum: Option<f64>,
    min_length: Option<usize>,
    max_length: Option<usize>,
    min_items: Option<usize>,
    max_items: Option<usize>,
    min_properties: Option<usize>,
    max_properties: Option<usize>,
}

/// `file#/$defs/name` or `file#/$defs/name/properties/field`. No file is the same document.
#[derive(Deserialize)]
#[serde(try_from = "Cow<'_, str>")]
struct Reference {
    file: String,
    definition: String,
    property: Option<String>,
}

impl TryFrom<Cow<'_, str>> for Reference {
    type Error = &'static str;

    fn try_from(text: Cow<'_, str>) -> Result<Self, Self::Error> {
        let (file, pointer) = text.split_once("#/$defs/").ok_or("a Vis reference")?;
        let (definition, property) = match pointer.split_once("/properties/") {
            Some((definition, property)) => (definition, Some(property.to_owned())),
            None => (pointer, None),
        };
        Ok(Self {
            file: file.to_owned(),
            definition: definition.to_owned(),
            property,
        })
    }
}

impl Reference {
    /// The document of the rule, and the rule.
    fn find<'a>(&self, document: &'a Rule) -> Option<(&'a Rule, &'a Rule)>
    where
        'static: 'a,
    {
        let document = if self.file.is_empty() {
            document
        } else {
            SCHEMAS.document(&self.file)?
        };
        let rule = document.definitions.get(&self.definition)?;
        let rule = match &self.property {
            Some(property) => rule.properties.get(property)?,
            None => rule,
        };
        Some((document, rule))
    }
}

#[derive(Clone, Copy, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
enum Kind {
    Object,
    Array,
    String,
    Integer,
    Number,
    Null,
    Boolean,
}

impl Kind {
    fn holds(self, value: &Value) -> bool {
        match self {
            Self::Object => value.is_object(),
            Self::Array => value.is_array(),
            Self::String => value.is_string(),
            Self::Integer => value.is_number() && value.as_f64().is_some_and(|n| n.fract() == 0.0),
            Self::Number => value.is_number(),
            Self::Null => value.is_null(),
            Self::Boolean => value.is_boolean(),
        }
    }
}

#[derive(Deserialize, Serialize)]
#[serde(untagged)]
enum Kinds {
    One(Kind),
    Some(Vec<Kind>),
}

impl Kinds {
    fn list(&self) -> &[Kind] {
        match self {
            Self::One(kind) => std::slice::from_ref(kind),
            Self::Some(kinds) => kinds,
        }
    }
}

/// What `additionalProperties` says about a field with no rule of its own.
enum Additional {
    Allowed(bool),
    Rule(Box<Rule>),
}

impl<'de> Deserialize<'de> for Additional {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        // An untagged enum cannot do it: with `arbitrary_precision`, it refuses the numbers of
        // a rule.
        struct Read;
        impl<'de> Visitor<'de> for Read {
            type Value = Additional;

            fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
                out.write_str("a boolean or a rule")
            }
            fn visit_bool<E>(self, is_allowed: bool) -> Result<Additional, E> {
                Ok(Additional::Allowed(is_allowed))
            }
            fn visit_map<A: MapAccess<'de>>(self, rule: A) -> Result<Additional, A::Error> {
                let rule = Rule::deserialize(MapAccessDeserializer::new(rule))?;
                Ok(Additional::Rule(Box::new(rule)))
            }
        }
        from.deserialize_any(Read)
    }
}

#[expect(
    clippy::expect_used,
    reason = "the build embeds the distribution file with a runtime"
)]
pub fn distribution_runtime() -> &'static str {
    let runtime = SCHEMAS.distribution.runtime.as_deref();
    runtime.expect("Default runtime in Vis distribution")
}

/// A config violation. It names the field, never its value.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Problem {
    pub path: String,
    pub message: String,
}

/// Validate a raw YAML map before it is written. Reads can keep some invalid maps.
pub fn validate(config: &Value) -> Result<(), Vec<Problem>> {
    let mut errors = Vec::new();
    let schema = &SCHEMAS.config;
    schema.check(schema, config, "", &mut errors);
    if errors.is_empty() {
        Ok(())
    } else {
        Err(errors)
    }
}

/// Validate `value` as the only member of a config, at the keys of `path`.
pub fn validate_at(path: &[&str], value: impl Into<Value>) -> Result<(), Vec<Problem>> {
    let within = |inner, key: &&str| Value::from_iter([(*key, inner)]);
    validate(&path.iter().rfold(value.into(), within))
}

/// Check a setting value or envelope against a definition in the wire contract.
pub fn validate_setting_value(def: &str, value: &Value) -> bool {
    let gateway = &SCHEMAS.gateway;
    let rule = gateway.definitions.get(def);
    rule.is_some_and(|rule| rule.accepts(gateway, value))
}

fn error(out: &mut Vec<Problem>, path: &str, message: impl Into<String>) {
    out.push(Problem {
        path: path.trim_start_matches('.').into(),
        message: message.into(),
    });
}

#[expect(clippy::indexing_slicing, reason = "row has b.len() + 1 cells")]
fn edit_distance(a: &str, b: &str) -> usize {
    let mut row: Vec<_> = (0..=b.len()).collect();
    for (i, a) in a.bytes().enumerate() {
        let mut previous = row[0];
        row[0] = i + 1;
        for (j, b) in b.bytes().enumerate() {
            let old = row[j + 1];
            row[j + 1] = (previous + usize::from(a != b))
                .min(old + 1)
                .min(row[j] + 1);
            previous = old;
        }
    }
    row[b.len()]
}

/// A size with the lowest and the highest one that a rule accepts.
struct Range<T> {
    size: T,
    min: Option<T>,
    max: Option<T>,
}

impl<T: PartialOrd + fmt::Display> Range<T> {
    fn check(self, path: &str, out: &mut Vec<Problem>) {
        let Self { size, min, max } = self;
        if let Some(min) = min.filter(|min| size < *min) {
            error(out, path, format!("Minimum is {min}"));
        }
        if let Some(max) = max.filter(|max| size > *max) {
            error(out, path, format!("Maximum is {max}"));
        }
    }
}

impl Rule {
    /// `document` has the definitions that this rule names without a file.
    fn accepts(&'static self, document: &'static Self, value: &Value) -> bool {
        let mut errors = Vec::new();
        self.check(document, value, "", &mut errors);
        errors.is_empty()
    }

    #[expect(
        clippy::expect_used,
        reason = "each reference comes from the embedded schemas"
    )]
    fn check(
        &'static self,
        document: &'static Self,
        value: &Value,
        path: &str,
        out: &mut Vec<Problem>,
    ) {
        if let Some(reference) = &self.reference {
            let (document, rule) = reference.find(document).expect("Vis contract reference");
            rule.check(document, value, path, out);
        }
        if let Some(kinds) = &self.kinds
            && !kinds.list().iter().any(|kind| kind.holds(value))
        {
            error(
                out,
                path,
                format!("Expected {}", vis_codec::wire::canonical_json_str(kinds)),
            );
            return;
        }
        let is_known = |words: &Vec<String>| words.iter().any(|word| value == word);
        if self
            .constant
            .as_ref()
            .is_some_and(|constant| constant != value)
            || self.words.as_ref().is_some_and(|words| !is_known(words))
        {
            error(out, path, "Value not in the accepted vocabulary");
        }
        self.check_combinations(document, value, path, out);
        match value {
            Value::Object(fields) => self.check_fields(document, fields, path, out),
            Value::Array(items) => self.check_items(document, items, path, out),
            Value::String(text) => self.check_text(text, path, out),
            Value::Number(number) => {
                if let Some(size) = number.as_f64() {
                    Range {
                        size,
                        min: self.minimum,
                        max: self.maximum,
                    }
                    .check(path, out);
                }
            }
            Value::Null | Value::Bool(_) => {}
        }
    }

    fn check_combinations(
        &'static self,
        document: &'static Self,
        value: &Value,
        path: &str,
        out: &mut Vec<Problem>,
    ) {
        let choices = [(&self.any_of, usize::MAX), (&self.one_of, 1)];
        for (rules, most) in choices
            .iter()
            .filter_map(|(rules, most)| Some((rules.as_ref()?, most)))
        {
            let mut passed = 0;
            let mut best: Option<Vec<Problem>> = None;
            for rule in rules {
                let mut problems = Vec::new();
                rule.check(document, value, path, &mut problems);
                if problems.is_empty() {
                    passed += 1;
                } else if best
                    .as_ref()
                    .is_none_or(|best| rank(&problems) < rank(best))
                {
                    best = Some(problems);
                }
            }
            if passed == 0
                && let Some(best) = best
            {
                out.extend(best);
            } else if passed == 0 || passed > *most {
                error(out, path, "Value must match one accepted form");
            }
        }
        for rule in &self.all_of {
            rule.check(document, value, path, out);
        }
        let holds = |rule: &'static Self| rule.accepts(document, value);
        if self.not.as_deref().is_some_and(holds) {
            error(out, path, "Value is not permitted");
        }
        let next = if self.r#if.as_deref().is_some_and(holds) {
            &self.then
        } else {
            &self.r#else
        };
        if let Some(rule) = next {
            rule.check(document, value, path, out);
        }
    }

    fn check_fields(
        &'static self,
        document: &'static Self,
        fields: &Map<String, Value>,
        path: &str,
        out: &mut Vec<Problem>,
    ) {
        Range {
            size: fields.len(),
            min: self.min_properties,
            max: self.max_properties,
        }
        .check(path, out);
        for key in self
            .required
            .iter()
            .filter(|key| !fields.contains_key(*key))
        {
            error(out, &format!("{path}.{key}"), "Required field");
        }
        for (key, value) in fields {
            let field = format!("{path}.{key}");
            if let Some(rule) = &self.property_names {
                rule.check(document, &Value::String(key.clone()), &field, out);
            }
            let patterns = self.pattern_properties.iter();
            let patterns = patterns.filter(|(re, _)| super::patterns::matches(re, key));
            let mut known = false;
            for rule in self
                .properties
                .get(key)
                .into_iter()
                .chain(patterns.map(|(_, r)| r))
            {
                known = true;
                rule.check(document, value, &field, out);
            }
            match &self.additional_properties {
                Some(Additional::Allowed(false)) if !known => {
                    error(out, &field, self.unknown_field(key));
                }
                Some(Additional::Rule(rule)) if !known => rule.check(document, value, &field, out),
                Some(Additional::Allowed(_) | Additional::Rule(_)) | None => {}
            }
        }
    }

    fn unknown_field(&self, key: &str) -> String {
        let known = self.properties.keys();
        let nearest = known.map(|known| (edit_distance(known, key), known)).min();
        nearest.filter(|(distance, _)| *distance <= 3).map_or_else(
            || "Unknown field".into(),
            |(_, known)| format!("Unknown field. Did you mean {known}?"),
        )
    }

    fn check_items(
        &'static self,
        document: &'static Self,
        items: &[Value],
        path: &str,
        out: &mut Vec<Problem>,
    ) {
        Range {
            size: items.len(),
            min: self.min_items,
            max: self.max_items,
        }
        .check(path, out);
        for (i, item) in items.iter().enumerate() {
            if let Some(rule) = &self.items {
                rule.check(document, item, &format!("{path}[{i}]"), out);
            }
            if self.unique_items && items.iter().take(i).any(|before| before == item) {
                error(out, path, "Items must be distinct");
                break;
            }
        }
    }

    fn check_text(&self, text: &str, path: &str, out: &mut Vec<Problem>) {
        Range {
            size: text.chars().count(),
            min: self.min_length,
            max: self.max_length,
        }
        .check(path, out);
        let pattern = self.pattern.as_deref();
        if let Some(re) = pattern.filter(|re| !super::patterns::matches(re, text)) {
            error(out, path, format!("Expected pattern {re}"));
        }
    }
}

/// The fewest problems first, then the deepest place.
fn rank(problems: &[Problem]) -> (usize, Reverse<usize>) {
    let deepest = problems.iter().map(|problem| problem.path.len()).max();
    (problems.len(), Reverse(deepest.unwrap_or(0)))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `check` and `patterns::matches` stop the process on an unknown
    /// reference or pattern. Every one in the embedded schemas must resolve.
    #[test]
    fn every_embedded_reference_and_pattern_resolves() {
        fn walk(document: &'static Rule, rule: &'static Rule) {
            if let Some(reference) = &rule.reference {
                assert!(
                    reference.find(document).is_some(),
                    "{}",
                    reference.definition
                );
            }
            let patterns = rule.pattern.iter().chain(rule.pattern_properties.keys());
            for re in patterns {
                super::super::patterns::matches(re, "");
            }
            let additional = match &rule.additional_properties {
                Some(Additional::Rule(rule)) => Some(rule),
                Some(Additional::Allowed(_)) | None => None,
            };
            let one = [
                &rule.not,
                &rule.r#if,
                &rule.then,
                &rule.r#else,
                &rule.property_names,
                &rule.items,
            ];
            let some = [&rule.any_of, &rule.one_of].into_iter().flatten().flatten();
            let named = [
                &rule.definitions,
                &rule.properties,
                &rule.pattern_properties,
            ];
            let inner = one
                .into_iter()
                .flatten()
                .chain(additional)
                .map(|rule| &**rule);
            let inner = inner.chain(some).chain(&rule.all_of);
            for rule in inner.chain(named.into_iter().flat_map(BTreeMap::values)) {
                walk(document, rule);
            }
        }
        let Schemas {
            config,
            gateway,
            toggle,
            runtime,
            runtime_package,
            provider,
            ..
        } = &*SCHEMAS;
        for document in [config, gateway, toggle, runtime, runtime_package, provider] {
            walk(document, document);
        }
        assert!(!distribution_runtime().is_empty());
    }
}
