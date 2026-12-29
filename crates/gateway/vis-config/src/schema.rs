use serde::Deserialize;
use serde_json::Value;
use std::sync::LazyLock;

static SCHEMAS: LazyLock<Schemas> =
    LazyLock::new(|| super::read_generated(include_bytes!("schema.gen.json.zst")));

/// The rules that `vis-gen` keeps of the contract, one JSON Schema document for each file.
#[derive(Deserialize)]
#[serde(rename_all = "kebab-case")]
struct Schemas {
    distribution: Distribution,
    config: Value,
    gateway: Value,
    toggle: Value,
    #[serde(default)]
    runtime: Value,
    #[serde(default)]
    runtime_package: Value,
}

/// A part of `distribution.json`.
#[derive(Deserialize)]
struct Distribution {
    runtime: Option<String>,
    legacy_runtime_settings: LegacySettings,
}

/// The old places of the settings of a runtime.
#[derive(Deserialize)]
pub(crate) struct LegacySettings {
    pub(crate) group: String,
    pub(crate) root_alias_key: Option<String>,
    removed_setting: RemovedSetting,
}

#[derive(Deserialize)]
struct RemovedSetting {
    key: String,
    value: String,
    hint: String,
}

impl Schemas {
    fn document(&self, file: &str) -> Option<&Value> {
        match file {
            "config.json" => Some(&self.config),
            "gateway.json" => Some(&self.gateway),
            "toggle.json" => Some(&self.toggle),
            "runtime.json" => Some(&self.runtime),
            "runtime-package.json" => Some(&self.runtime_package),
            _ => None,
        }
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

pub(crate) fn legacy_runtime_settings() -> &'static LegacySettings {
    &SCHEMAS.distribution.legacy_runtime_settings
}

/// A config violation. It names the field, never its value.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Problem {
    pub path: String,
    pub message: String,
}

pub(crate) fn removed_runtime_setting(
    config: &Value,
    expand: impl FnOnce(&str) -> String,
) -> Option<Problem> {
    let spec = legacy_runtime_settings();
    let runtime = &spec.group;
    let RemovedSetting { key, value, hint } = &spec.removed_setting;
    let configured = config
        .get("runtime_settings")?
        .get(runtime)?
        .get(key)?
        .as_str()?;
    (expand(configured) == *value).then(|| Problem {
        path: format!("runtime_settings.{runtime}.{key}"),
        message: format!("{runtime}.{key}: {value} was removed. {hint}"),
    })
}

/// Validate a raw YAML map before it is written. Reads can keep some invalid maps.
pub fn validate(config: &Value) -> Result<(), Vec<Problem>> {
    let mut errors = Vec::new();
    let schema = &SCHEMAS.config;
    check(schema, schema, config, "", &mut errors);
    errors.extend(removed_runtime_setting(config, str::to_owned));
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
    let rules = gateway.get("$defs");
    rules
        .and_then(|rules| rules.get(def))
        .is_some_and(|rule| matches(gateway, rule, value))
}

fn matches(doc: &Value, schema: &Value, value: &Value) -> bool {
    let mut errors = Vec::new();
    check(doc, schema, value, "", &mut errors);
    errors.is_empty()
}

fn expected(kind: &Value, value: &Value) -> bool {
    match kind.as_str() {
        Some("object") => value.is_object(),
        Some("array") => value.is_array(),
        Some("string") => value.is_string(),
        Some("integer") => value.is_number() && value.as_f64().is_some_and(|n| n.fract() == 0.0),
        Some("number") => value.is_number(),
        Some("null") => value.is_null(),
        Some("boolean") => value.is_boolean(),
        _ => kind
            .as_array()
            .is_none_or(|kinds| kinds.iter().any(|k| expected(k, value))),
    }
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

#[expect(
    clippy::expect_used,
    reason = "each reference comes from the embedded schemas"
)]
fn check(doc: &Value, s: &Value, v: &Value, path: &str, out: &mut Vec<Problem>) {
    if let Some(reference) = s.get("$ref").and_then(Value::as_str) {
        let (file, pointer) = reference.split_once('#').expect("Vis contract reference");
        let doc = if file.is_empty() {
            doc
        } else {
            SCHEMAS.document(file).expect("Vis schema")
        };
        check(
            doc,
            doc.pointer(pointer).expect("Vis contract schema pointer"),
            v,
            path,
            out,
        );
    }
    if let Some(kind) = s.get("type").filter(|k| !expected(k, v)) {
        error(out, path, format!("Expected {kind}"));
        return;
    }
    if s.get("const").is_some_and(|c| c != v)
        || s.get("enum")
            .and_then(Value::as_array)
            .is_some_and(|a| !a.contains(v))
    {
        error(out, path, "Value not in the accepted vocabulary");
    }
    for (name, count) in [("anyOf", 1..=usize::MAX), ("oneOf", 1..=1)] {
        if let Some(choices) = s.get(name).and_then(Value::as_array) {
            let mut candidates = Vec::new();
            let mut passed = 0;
            for choice in choices {
                let mut problems = Vec::new();
                check(doc, choice, v, path, &mut problems);
                if problems.is_empty() {
                    passed += 1;
                }
                candidates.push(problems);
            }
            if !count.contains(&passed) {
                let best = candidates
                    .into_iter()
                    .filter(|x| !x.is_empty())
                    .min_by_key(|x| {
                        (
                            x.len(),
                            usize::MAX - x.iter().map(|p| p.path.len()).max().unwrap_or(0),
                        )
                    });
                if passed == 0
                    && let Some(best) = best
                {
                    out.extend(best);
                } else {
                    error(out, path, "Value must match one accepted form");
                }
            }
        }
    }
    if let Some(rules) = s.get("allOf").and_then(Value::as_array) {
        for rule in rules {
            check(doc, rule, v, path, out);
        }
    }
    if s.get("not").is_some_and(|rule| matches(doc, rule, v)) {
        error(out, path, "Value is not permitted");
    }
    if s.get("if").is_some_and(|rule| matches(doc, rule, v)) {
        if let Some(rule) = s.get("then") {
            check(doc, rule, v, path, out);
        }
    } else if let Some(rule) = s.get("else") {
        check(doc, rule, v, path, out);
    }
    if let Some(map) = v.as_object() {
        range(s, path, out, "Properties", map.len() as f64);
        if let Some(required) = s.get("required").and_then(Value::as_array) {
            for key in required.iter().filter_map(Value::as_str) {
                if !map.contains_key(key) {
                    error(out, &format!("{path}.{key}"), "Required field");
                }
            }
        }
        for (key, value) in map {
            let field = format!("{path}.{key}");
            if let Some(rule) = s.get("propertyNames") {
                check(doc, rule, &Value::String(key.clone()), &field, out);
            }
            let mut known = false;
            if let Some(rule) = s.get("properties").and_then(|p| p.get(key)) {
                known = true;
                check(doc, rule, value, &field, out);
            }
            if let Some(rules) = s.get("patternProperties").and_then(Value::as_object) {
                for (re, rule) in rules {
                    if super::patterns::matches(re, key) {
                        known = true;
                        check(doc, rule, value, &field, out);
                    }
                }
            }
            if !known {
                let rule = s.get("additionalProperties");
                if rule.and_then(Value::as_bool) == Some(false) {
                    let nearest = s
                        .get("properties")
                        .and_then(Value::as_object)
                        .into_iter()
                        .flatten()
                        .map(|(k, _)| (edit_distance(k, key), k))
                        .min()
                        .filter(|(dist, _)| *dist <= 3);
                    error(
                        out,
                        &field,
                        nearest.map_or_else(
                            || "Unknown field".into(),
                            |(_, k)| format!("Unknown field. Did you mean {k}?"),
                        ),
                    );
                } else if let Some(rule) = rule.filter(|rule| rule.is_object()) {
                    check(doc, rule, value, &field, out);
                }
            }
        }
    }
    if let Some(items) = v.as_array() {
        range(s, path, out, "Items", items.len() as f64);
        for (i, item) in items.iter().enumerate() {
            if let Some(rule) = s.get("items") {
                check(doc, rule, item, &format!("{path}[{i}]"), out);
            }
            if s.get("uniqueItems").and_then(Value::as_bool) == Some(true)
                && items.get(..i).is_some_and(|before| before.contains(item))
            {
                error(out, path, "Items must be distinct");
                break;
            }
        }
    }
    if let Some(text) = v.as_str() {
        range(s, path, out, "Length", text.chars().count() as f64);
        if let Some(re) = s
            .get("pattern")
            .and_then(Value::as_str)
            .filter(|re| !super::patterns::matches(re, text))
        {
            error(out, path, format!("Expected pattern {re}"));
        }
    }
    if let Some(n) = v.as_f64() {
        range(s, path, out, "", n);
    }
}

fn range(s: &Value, path: &str, out: &mut Vec<Problem>, suffix: &str, n: f64) {
    let (a, b) = if suffix.is_empty() {
        ("minimum".into(), "maximum".into())
    } else {
        (format!("min{suffix}"), format!("max{suffix}"))
    };
    if let Some(min) = s.get(&a).and_then(Value::as_f64).filter(|min| n < *min) {
        error(out, path, format!("Minimum is {min}"));
    }
    if let Some(max) = s.get(&b).and_then(Value::as_f64).filter(|max| n > *max) {
        error(out, path, format!("Maximum is {max}"));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `check` and `patterns::matches` stop the process on an unknown
    /// reference or pattern. Every one in the embedded schemas must resolve.
    #[test]
    fn every_embedded_reference_and_pattern_resolves() {
        fn walk(doc: &Value, value: &Value) {
            match value {
                Value::Object(fields) => {
                    for (key, child) in fields {
                        if key == "pattern"
                            && let Some(re) = child.as_str()
                        {
                            super::super::patterns::matches(re, "");
                        }
                        if key == "patternProperties"
                            && let Some(rules) = child.as_object()
                        {
                            for re in rules.keys() {
                                super::super::patterns::matches(re, "");
                            }
                        }
                        if key == "$ref"
                            && let Some(reference) = child.as_str()
                        {
                            let (file, pointer) = reference.split_once('#').unwrap();
                            let target = if file.is_empty() {
                                doc
                            } else {
                                SCHEMAS.document(file).unwrap()
                            };
                            assert!(target.pointer(pointer).is_some(), "{reference}");
                        }
                        walk(doc, child);
                    }
                }
                Value::Array(rows) => rows.iter().for_each(|row| walk(doc, row)),
                _ => {}
            }
        }
        let Schemas {
            config,
            gateway,
            toggle,
            runtime,
            runtime_package,
            ..
        } = &*SCHEMAS;
        for doc in [config, gateway, toggle, runtime, runtime_package] {
            walk(doc, doc);
        }
        assert!(!distribution_runtime().is_empty());
    }
}
