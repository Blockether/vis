//! The `contract-problems` service: the fault lines of a value against a contract schema,
//! rendered from the message table of `common.json` one line for each message.

use serde::{Deserialize, de::DeserializeOwned};
use serde_json::{Map, Number, Value};
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet},
    sync::LazyLock,
};
use vis_schema::{Params, Problem, Registry};

/// The identity and the definitions of a schema document.
#[derive(Deserialize)]
struct Head {
    #[serde(rename = "$id")]
    id: String,
    #[serde(rename = "$defs", default)]
    defs: Map<String, Value>,
}

struct Document {
    head: Head,
    schema: Value,
}

/// A schema document that the host itself uses.
#[derive(Clone, Copy)]
pub(in crate::host) enum Schema {
    Common,
    Extension,
    SessionServices,
    View,
}

impl Schema {
    const fn name(self) -> &'static str {
        match self {
            Self::Common => "common",
            Self::Extension => "extension",
            Self::SessionServices => "session-services",
            Self::View => "view",
        }
    }
}

/// A definition that the host itself checks.
#[derive(Clone, Copy)]
pub(in crate::host) enum Definition {
    AppOperation,
    CanvasPicture,
    TaskOperation,
    TaskWait,
    #[cfg(test)]
    TaskWaitReply,
    ViewMedia,
}

impl Definition {
    const fn place(self) -> (Schema, &'static str) {
        match self {
            Self::AppOperation => (Schema::SessionServices, "app_operation_request"),
            Self::CanvasPicture => (Schema::View, "canvas_picture_declaration"),
            Self::TaskOperation => (Schema::SessionServices, "task_operation_request"),
            Self::TaskWait => (Schema::SessionServices, "task_wait_request"),
            #[cfg(test)]
            Self::TaskWaitReply => (Schema::SessionServices, "task_wait_reply"),
            Self::ViewMedia => (Schema::SessionServices, "view_media_request"),
        }
    }

    /// The sorted fault lines of `value`.
    pub(in crate::host) fn problems(self, value: &Value) -> Result<Vec<String>, String> {
        let (schema, definition) = self.place();
        problems(schema.name(), definition, value)
    }
}

/// `x-vis-error-messages` of `common.json`.
#[derive(Deserialize)]
struct Messages {
    line: String,
    blank: String,
    blank_pattern: String,
    default: String,
    most_name_chars: usize,
    keywords: BTreeMap<String, String>,
}

#[derive(Deserialize)]
struct Common {
    #[serde(rename = "x-vis-error-messages")]
    messages: Messages,
}

#[expect(
    clippy::expect_used,
    reason = "the build embeds these schemas and the tests read them"
)]
static DOCUMENTS: LazyLock<BTreeMap<String, Document>> = LazyLock::new(|| {
    let body = vis_codec::compression::decompress(
        include_bytes!("contracts.gen.json.zst"),
        8 * 1024 * 1024,
    )
    .expect("valid generated contract schemas");
    let schemas: BTreeMap<String, Value> =
        serde_json::from_slice(&body).expect("valid generated contract schema JSON");
    let documents = schemas.into_iter().map(|(name, schema)| {
        let head = Head::deserialize(&schema).expect("a contract schema has an id");
        (name, Document { head, schema })
    });
    documents.collect()
});

/// Each service call checks its arguments and its answer, so the documents are read once.
#[expect(
    clippy::expect_used,
    reason = "the build embeds these schemas and the tests read them"
)]
static REGISTRY: LazyLock<Registry<'static>> = LazyLock::new(|| {
    let documents = DOCUMENTS.values();
    let named: Vec<_> = documents
        .map(|document| (document.head.id.as_str(), &document.schema))
        .collect();
    Registry::new(&named).expect("contract schemas of a known depth")
});

static MESSAGES: LazyLock<Messages> = LazyLock::new(|| document::<Common>(Schema::Common).messages);

/// The parts of an embedded schema document that `T` reads.
#[expect(
    clippy::expect_used,
    reason = "the build embeds these schemas and the tests read them"
)]
pub(super) fn document<T: DeserializeOwned>(schema: Schema) -> T {
    let document = DOCUMENTS
        .get(schema.name())
        .expect("an embedded contract schema");
    T::deserialize(&document.schema).expect("a contract schema of the known shape")
}

/// The sorted fault lines of `value`, or the refusal text for an unknown schema.
pub(super) fn problems(name: &str, definition: &str, value: &Value) -> Result<Vec<String>, String> {
    let unknown = || "Unknown contract schema.".to_owned();
    let mut chars = name.chars();
    if !chars.next().is_some_and(|c| c.is_ascii_lowercase())
        || !chars.all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == '_' || c == '-')
    {
        return Err(unknown());
    }
    let document = DOCUMENTS.get(name).ok_or_else(unknown)?;
    let id = &document.head.id;
    let uri = if definition == "#" {
        Cow::Borrowed(id)
    } else if document.head.defs.contains_key(definition) {
        Cow::Owned(format!("{id}#/$defs/{definition}"))
    } else {
        return Err(unknown());
    };
    match REGISTRY.validate(&uri, value, true).ok_or_else(unknown)? {
        Ok(()) => Ok(vec![]),
        Err(errors) => Ok(lines(&errors, value)),
    }
}

/// The part of an extension declaration that breaks the contract, without its value.
pub(in crate::host::extensions::package) fn broken_part(declaration: &Value) -> Option<String> {
    let id = &DOCUMENTS.get(Schema::Extension.name())?.head.id;
    let problems = REGISTRY.validate(id, declaration, true)?.err()?;
    let whole = || Some("The declaration".to_owned());
    // A fault of the whole declaration can name a field that the contract does not know.
    let Some(path) = problems
        .iter()
        .find_map(|p| p.instance_path.strip_prefix('/'))
    else {
        let field = problems.iter().find_map(|problem| match &problem.params {
            Params::AdditionalProperty(field) => Some(field),
            _ => None,
        });
        return field.map_or_else(whole, |field| Some(format!("The field {field:?}")));
    };
    let mut parts = path.split('/');
    let field = parts.next().unwrap_or_default();
    let is_list = declaration.get(field).is_some_and(Value::is_array);
    let row = parts.next().filter(|_| is_list);
    Some(match row.and_then(|row| row.parse::<usize>().ok()) {
        Some(index) => format!("Entry {} of {field:?}", index.saturating_add(1)),
        None => format!("The field {:?}", path.replace('/', ".")),
    })
}

/// Fill the `{names}` of a message. A name without a value leaves nothing.
pub(super) fn render(template: &str, values: &[(&str, String)]) -> String {
    let mut out = String::new();
    let mut rest = template;
    while let Some((head, tail)) = rest.split_once('{') {
        out.push_str(head);
        match tail.split_once('}').filter(|(key, _)| {
            !key.is_empty() && key.bytes().all(|b| b.is_ascii_lowercase() || b == b'_')
        }) {
            Some((key, after)) => {
                let value = values.iter().find(|(name, _)| *name == key);
                out.push_str(value.map_or("", |(_, value)| value));
                rest = after;
            }
            None => {
                out.push('{');
                rest = tail;
            }
        }
    }
    out + rest
}

/// A value as the explanation prints it in a line; `none` for an absent value.
pub(super) fn text(value: &Value, none: &str) -> String {
    match value {
        Value::Null => none.to_owned(),
        Value::String(s) => s.clone(),
        Value::Number(n) => number(n),
        other => other.to_string(),
    }
}

/// A number as a message shows it: `2.0` is `2`.
pub(super) fn number(number: &Number) -> String {
    match number.as_f64() {
        Some(f) if !number.is_i64() && !number.is_u64() && f == f.trunc() && f.abs() < 1e15 => {
            format!("{}", f as i64)
        }
        _ => number.to_string(),
    }
}

fn clip(name: &str) -> String {
    name.chars().take(MESSAGES.most_name_chars).collect()
}

fn error_line(value: &Value, error: &Problem) -> String {
    let messages = &*MESSAGES;
    let keyword = error.keyword.as_str();
    let template = messages.keywords.get(keyword).unwrap_or(&messages.default);
    let property = |name| render(template, &[("property", clip(name))]);
    let message = match (keyword, &error.params) {
        ("required", Params::MissingProperty(name))
        | ("additionalProperties", Params::AdditionalProperty(name)) => property(name),
        (_, Params::Pattern(pattern)) if **pattern == *messages.blank_pattern => {
            messages.blank.clone()
        }
        (_, Params::Pattern(_)) => template.clone(),
        _ => {
            let instance = value.pointer(&error.instance_path).unwrap_or(&Value::Null);
            render(template, &shown(error, instance))
        }
    };
    let path = Some(error.instance_path.as_str()).filter(|path| !path.trim().is_empty());
    render(
        &messages.line,
        &[
            ("path", path.unwrap_or("/").into()),
            ("message", message),
            ("rule", keyword.into()),
        ],
    )
}

/// The values that the message of `error` can show.
fn shown(error: &Problem, instance: &Value) -> Vec<(&'static str, String)> {
    let mut values = vec![
        (
            "actual",
            vis_gateway_core::views::json_type(instance).into(),
        ),
        ("rule", error.keyword.clone()),
    ];
    values.extend(match &error.params {
        Params::Type(kind) => Some((
            "expected",
            match &**kind {
                Value::Array(all) => {
                    let names: Vec<_> = all.iter().filter_map(Value::as_str).collect();
                    names.join(" or ")
                }
                name => text(name, ""),
            },
        )),
        Params::Format(format) => Some(("format", format.to_string())),
        Params::Limit(limit) => Some(("limit", text(limit, "null"))),
        Params::AllowedValues(all) => {
            let all: Vec<_> = all.iter().map(|value| text(value, "null")).collect();
            Some(("allowed", all.join(", ")))
        }
        Params::AllowedValue(one) => Some(("allowed", text(one, "null"))),
        Params::None
        | Params::Pattern(_)
        | Params::MissingProperty(_)
        | Params::AdditionalProperty(_) => None,
    });
    match instance {
        Value::String(text) => values.push(("count", text.chars().count().to_string())),
        Value::Array(items) => values.push(("count", items.len().to_string())),
        _ => {}
    }
    values
}

/// The distinct sorted lines. A failed `oneOf` gives the faults of the one branch whose
/// discriminator `const` holds; without one such branch it is one line without them.
#[expect(
    clippy::indexing_slicing,
    reason = "every index comes from 0..errors.len()"
)]
fn lines(errors: &[Problem], value: &Value) -> Vec<String> {
    let mut order: Vec<usize> = (0..errors.len()).collect();
    order.sort_by_key(|&i| errors[i].schema_path.len());
    let mut dropped = BTreeSet::new();
    for &i in &order {
        if errors[i].keyword != "oneOf" || dropped.contains(&i) {
            continue;
        }
        let prefix = format!("{}/", errors[i].schema_path);
        let mut branches = BTreeMap::<&str, Vec<usize>>::new();
        for (j, error) in errors.iter().enumerate() {
            if !dropped.contains(&j)
                && let Some(rest) = error.schema_path.strip_prefix(&prefix)
            {
                branches
                    .entry(rest.split('/').next().unwrap_or_default())
                    .or_default()
                    .push(j);
            }
        }
        let held = |branch: &str, faults: &[usize]| {
            !faults.iter().any(|&j| {
                let error = &errors[j];
                error.keyword == "const"
                    && error
                        .schema_path
                        .strip_prefix(&format!("{prefix}{branch}/properties/"))
                        .and_then(|rest| rest.strip_suffix("/const"))
                        .is_some_and(|name| !name.is_empty() && !name.contains('/'))
            })
        };
        let chosen: Vec<&str> = branches
            .iter()
            .filter(|(branch, faults)| held(branch, faults))
            .map(|(branch, _)| *branch)
            .collect();
        if let [chosen] = chosen.as_slice() {
            dropped.insert(i);
            for (branch, faults) in &branches {
                if branch != chosen {
                    dropped.extend(faults);
                }
            }
        } else {
            dropped.extend(branches.values().flatten());
        }
    }
    let lines: BTreeSet<String> = errors
        .iter()
        .enumerate()
        .filter(|(i, _)| !dropped.contains(i))
        .map(|(_, error)| error_line(value, error))
        .collect();
    lines.into_iter().collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn every_pattern_of_the_contracts_compiles() {
        assert_eq!(REGISTRY.check_patterns(), Ok(()));
    }

    #[test]
    fn an_sdk_shell_request_is_checked_against_the_gateway_contract() {
        let valid = json!({"command": "true", "id": null, "allow_read_write": ["/tmp/x"]});
        assert_eq!(problems("gateway", "sdk_shell_request", &valid), Ok(vec![]));
        let lines = problems("gateway", "sdk_shell_request", &json!({"id": null})).unwrap();
        assert!(
            lines
                .iter()
                .any(|line| line == "/ - missing required property \"command\" (required)"),
            "{lines:?}"
        );
        let bad = json!({"command": 1, "id": null, "allow_read_write": []});
        let lines = problems("gateway", "sdk_shell_request", &bad).unwrap();
        assert!(
            lines
                .iter()
                .any(|line| line.starts_with("/command - expected string, got integer")),
            "{lines:?}"
        );
        for (name, definition) in [
            ("Gateway", "#"),
            ("gateway", "no_such_definition"),
            ("nothing", "#"),
        ] {
            assert_eq!(
                problems(name, definition, &valid),
                Err("Unknown contract schema.".into())
            );
        }
    }
}
