//! Small matchers for the client extension and callback schemas.

use super::{Declared, invalid_manifest, names_overlap, public};
use crate::{
    ApiError,
    views::{matches_view, strict},
};
use serde::{Deserialize, de::IgnoredAny};
use serde_json::{Map, Value};
use std::collections::BTreeSet;

const ROOT: &[&str] = &["extensions"];
const DECL: &[&str] = &[
    "name",
    "description",
    "alias",
    "prompt",
    "prompt_audience",
    "version",
    "kind",
    "symbols",
    "gates",
];
const TOOL: &[&str] = &[
    "name", "tag", "hidden", "doc", "contract", "params", "varargs", "activity",
];
const GATE: &[&str] = &["op", "symbol"];
const FORBIDDEN: &[&str] = &[
    "activation",
    "automations",
    "ctx",
    "detachable",
    "env",
    "global_app",
    "grants",
    "keybindings",
    "network_filters",
    "op_hooks",
    "providers",
    "session_app",
    "settings",
    "slash_commands",
];

fn rules<'a>(v: &'a Value, fields: &[&str], required: &[&str]) -> Option<&'a Map<String, Value>> {
    v.as_object().filter(|m| {
        m.keys().all(|k| fields.contains(&k.as_str()))
            && required.iter().all(|k| m.contains_key(*k))
    })
}

fn length(v: &Value, min: usize, max: usize) -> bool {
    v.as_str()
        .is_some_and(|s| (min..=max).contains(&s.chars().count()))
}
fn enum_(v: &Value, choices: &[&str]) -> bool {
    v.as_str().is_some_and(|s| choices.contains(&s))
}
fn array(v: &Value, min: usize, max: usize, f: impl Fn(&Value) -> bool) -> bool {
    v.as_array()
        .is_some_and(|a| (min..=max).contains(&a.len()) && a.iter().all(f))
}
fn optional(m: &Map<String, Value>, key: &str, f: impl Fn(&Value) -> bool) -> bool {
    m.get(key).is_none_or(f)
}
/// Like `optional`, for a field that must be there.
fn has(m: &Map<String, Value>, key: &str, f: impl Fn(&Value) -> bool) -> bool {
    m.get(key).is_some_and(f)
}
fn tool_name(v: &Value) -> bool {
    length(v, 1, 128)
        && v.as_str().unwrap_or_default().split('.').all(|segment| {
            let mut bytes = segment.bytes();
            bytes.next().is_some_and(|c| c.is_ascii_alphabetic())
                && bytes.all(|c| c.is_ascii_alphanumeric() || c == b'_')
        })
}

fn gate_pattern(v: &Value) -> bool {
    length(v, 1, 256) && {
        let mut b = v.as_str().unwrap_or_default().bytes();
        b.next()
            .is_some_and(|c| c.is_ascii_alphabetic() || c == b'*')
            && b.all(|c| c.is_ascii_alphanumeric() || b"_./*-".contains(&c))
    }
}

fn broad(op: &str) -> bool {
    op.split_once('*').is_some_and(|(prefix, _)| {
        let mut b = prefix.bytes();
        !(b.next().is_some_and(|c| c.is_ascii_alphabetic())
            && b.find(|c| !c.is_ascii_alphanumeric() && !b"_-".contains(c))
                .is_some_and(|c| b"./".contains(&c)))
    })
}

fn cast<'a>(
    v: &'a Value,
    allowed: &[&'static str],
    required: &[&'static str],
    field: &'static str,
) -> Result<&'a Map<String, Value>, ApiError> {
    let m = v
        .as_object()
        .ok_or_else(|| invalid_manifest(Some((field, true))))?;
    for key in m.keys() {
        if !allowed.contains(&key.as_str()) {
            let known = [ROOT, DECL, TOOL, GATE, FORBIDDEN]
                .into_iter()
                .flatten()
                .copied()
                .find(|k| *k == key);
            return Err(invalid_manifest(
                known.map(|k| (k, !FORBIDDEN.contains(&k))),
            ));
        }
    }
    for &key in required {
        if !m.contains_key(key) {
            return Err(invalid_manifest(Some((key, true))));
        }
    }
    Ok(m)
}

fn assert_field(name: &'static str, ok: bool) -> Result<(), ApiError> {
    ok.then_some(())
        .ok_or_else(|| invalid_manifest(Some((name, true))))
}

pub(super) fn manifest(mut v: Value) -> Result<Vec<Value>, ApiError> {
    let list = v.get("extensions").unwrap_or(&Value::Null);
    let specs = list.as_array().into_iter().flatten();
    if specs
        .clone()
        .flat_map(|spec| Declared::read(spec).gates)
        .any(|gate| broad(&gate.op))
    {
        return Err(public(
            400,
            "client_gate_too_broad",
            "A client gate must name an operation or a narrow pattern, such as linear.*",
        ));
    }
    cast(&v, ROOT, ROOT, "extensions")?;
    assert_field("extensions", array(list, 1, 32, |_| true))?;
    for d in specs {
        let m = cast(
            d,
            DECL,
            &["name", "description", "alias", "symbols"],
            "extensions",
        )?;
        for (field, min, max) in [
            ("name", 1, 128),
            ("alias", 1, 128),
            ("description", 1, 8192),
            ("prompt", 0, 32768),
            ("version", 1, 128),
            ("kind", 1, 128),
        ] {
            assert_field(field, optional(m, field, |v| length(v, min, max)))?;
        }
        assert_field(
            "prompt_audience",
            optional(m, "prompt_audience", |v| {
                enum_(v, &["all", "leader", "subagent"])
            }),
        )?;
        assert_field("symbols", has(m, "symbols", |v| array(v, 1, 128, |_| true)))?;
        assert_field("gates", optional(m, "gates", |v| array(v, 0, 32, |_| true)))?;
        for t in m
            .get("symbols")
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
        {
            let t = cast(t, TOOL, TOOL.get(..7).unwrap_or(TOOL), "symbols")?;
            assert_field("name", has(t, "name", tool_name))?;
            let tags = ["observation", "mutation", "verification", "external"];
            assert_field("tag", has(t, "tag", |v| enum_(v, &tags)))?;
            assert_field("doc", has(t, "doc", |v| length(v, 1, 32768)))?;
            assert_field("contract", has(t, "contract", Value::is_object))?;
            let params = |v: &Value| array(v, 0, 128, |v| length(v, 1, 128));
            assert_field("params", has(t, "params", params))?;
            for k in ["hidden", "varargs"] {
                assert_field(k, has(t, k, Value::is_boolean))?;
            }
            assert_field("activity", optional(t, "activity", Value::is_object))?;
        }
        for g in m
            .get("gates")
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
        {
            let g = cast(g, GATE, GATE, "gates")?;
            assert_field("op", has(g, "op", gate_pattern))?;
            assert_field("symbol", has(g, "symbol", tool_name))?;
        }
    }
    let Some(Value::Array(specs)) = v.get_mut("extensions").map(Value::take) else {
        return Err(invalid_manifest(Some(("extensions", true))));
    };
    let declared: Vec<_> = specs.iter().map(Declared::read).collect();
    let tools = declared.iter().flat_map(|spec| &spec.symbols);
    let mut gates = declared.iter().flat_map(|spec| &spec.gates);
    if gates.any(|gate| {
        let mut tools = tools.clone();
        tools.any(|tool| names_overlap(&tool.name, &gate.symbol))
    }) {
        return Err(public(
            400,
            "invalid_client_gate",
            "A gate callable must have its own name, not the name of a tool",
        ));
    }
    Ok(specs)
}

/// One load warning per tool parameter whose name carries a time unit, as
/// `(extension name, text)`. The extension still loads.
pub(super) fn duration_warnings(specs: &[Value]) -> Vec<(String, String)> {
    let mut warnings = Vec::new();
    for spec in specs.iter().map(Declared::read) {
        for tool in &spec.symbols {
            let problems = tool.params.iter();
            let problems =
                problems.filter_map(|name| vis_contract::naming::duration_parameter(name));
            warnings.extend(problems.map(|problem| {
                let text = format!("Tool {}: {problem}", tool.name);
                (spec.name.clone().into_owned(), text)
            }));
        }
    }
    warnings
}

pub(super) fn symbol_metadata(specs: &[Value]) -> Result<(), ApiError> {
    for tool in specs
        .iter()
        .filter_map(|d| d.get("symbols").and_then(Value::as_array))
        .flatten()
    {
        let fields = [
            "version",
            "name",
            "tag",
            "description",
            "signature",
            "parameters",
            "returns",
        ];
        let contract = tool.get("contract");
        let valid = contract
            .and_then(|c| rules(c, &fields, &fields))
            .is_some_and(|c| {
                has(c, "version", |v| v.as_f64() == Some(1.0))
                    && c.get("name") == tool.get("name")
                    && c.get("tag") == tool.get("tag")
                    && has(c, "description", |v| {
                        v.as_str().is_some_and(|s| !s.is_empty())
                    })
                    && has(c, "signature", Value::is_string)
                    && has(c, "parameters", |v| {
                        array(v, 0, usize::MAX, |v| symbol_field(v, true, 0))
                    })
                    && has(c, "returns", |v| symbol_type(v, 0))
            })
            && tool.get("activity").is_none_or(activity_declaration);
        if !valid {
            return Err(invalid_manifest(None));
        }
    }
    Ok(())
}

fn symbol_field(v: &Value, parameter: bool, depth: u8) -> bool {
    let fields = [
        "name",
        "type",
        "required",
        "has_default",
        "default_is_none",
        "default_source",
        "kind",
    ];
    let fields = if parameter { &fields[..] } else { &fields[..5] };
    let Some(m) = rules(v, fields, fields) else {
        return false;
    };
    let kinds = [
        "positional_only",
        "positional_or_keyword",
        "var_positional",
        "keyword_only",
        "var_keyword",
    ];
    has(m, "name", Value::is_string)
        && ["required", "has_default", "default_is_none"]
            .iter()
            .all(|k| has(m, k, Value::is_boolean))
        && (!parameter
            || (has(m, "kind", |v| enum_(v, &kinds))
                && has(m, "default_source", |source| {
                    source.is_null()
                        || (source.is_string() && has(m, "has_default", |v| *v == true))
                })
                && (has(m, "default_is_none", |v| *v == false)
                    || has(m, "default_source", |v| *v == "None"))))
        && has(m, "type", |v| symbol_type(v, depth))
}

fn symbol_type(v: &Value, depth: u8) -> bool {
    let fields = [
        "kind",
        "name",
        "description",
        "sequence_field",
        "variadic",
        "arguments",
        "fields",
        "values",
    ];
    let Some(m) = rules(v, &fields, &fields[..2]) else {
        return false;
    };
    depth < 128
        && has(m, "kind", |v| {
            enum_(
                v,
                &[
                    "any",
                    "null",
                    "scalar",
                    "opaque",
                    "unresolved",
                    "union",
                    "literal",
                    "generic",
                    "record",
                    "reference",
                ],
            )
        })
        && has(m, "name", Value::is_string)
        && optional(m, "description", Value::is_string)
        && optional(m, "sequence_field", |s| {
            has(m, "kind", |v| *v == "record")
                && m.contains_key("fields")
                && s.as_str()
                    .is_some_and(|s| !s.is_empty() && !s.starts_with('_'))
        })
        && optional(m, "variadic", |flag| {
            *flag == true
                && has(m, "kind", |v| *v == "generic")
                && has(m, "name", |v| *v == "tuple")
                && has(m, "arguments", |v| array(v, 1, 1, |_| true))
        })
        && optional(m, "arguments", |a| {
            a.as_array()
                .is_some_and(|a| a.iter().all(|a| symbol_type(a, depth + 1)))
        })
        && optional(m, "fields", |a| {
            a.as_array()
                .is_some_and(|a| a.iter().all(|a| symbol_field(a, false, depth + 1)))
        })
        && optional(m, "values", |a| {
            a.as_array().is_some_and(|a| {
                a.iter().all(|a| {
                    a.is_string()
                        || a.is_boolean()
                        || a.is_null()
                        || a.as_f64().is_some_and(|n| n.fract() == 0.0)
                })
            })
        })
}

fn activity_declaration(v: &Value) -> bool {
    let Some(m) = rules(v, &["presenter", "label", "show_start"], &["presenter"]) else {
        return false;
    };
    has(m, "presenter", |v| {
        enum_(
            v,
            &[
                "generic",
                "shell",
                "tests",
                "patch",
                "observation",
                "lint",
                "repl",
                "format",
                "list",
            ],
        )
    }) && optional(m, "show_start", Value::is_boolean)
        && optional(m, "label", |v| {
            v.as_str().is_some_and(|s| {
                s.chars().count() <= 96 && !s.trim().is_empty() && !s.contains(['\r', '\n'])
            })
        })
}

/// How a client ended a call.
#[derive(Deserialize)]
#[serde(tag = "status", rename_all = "snake_case", deny_unknown_fields)]
enum CallEnd {
    Success {
        #[serde(rename = "result")]
        _result: IgnoredAny,
        #[serde(default)]
        attachments: Vec<String>,
    },
    Failure {
        #[serde(deserialize_with = "strict")]
        error: CallError,
        #[serde(default)]
        attachments: Vec<String>,
    },
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct CallError {
    #[serde(rename = "type")]
    kind: String,
    message: String,
}

/// The attachments of an ended call.
pub(super) fn result(v: &Value) -> Result<Vec<String>, ApiError> {
    let wrong = || invalid_manifest(None);
    let end = v.as_object().ok_or_else(wrong)?;
    let attachments = match CallEnd::deserialize(end).map_err(|_| wrong())? {
        CallEnd::Success { attachments, .. } => attachments,
        CallEnd::Failure { error, attachments } => {
            if !is_within(&error.kind, 1, 128) || !is_within(&error.message, 0, 8192) {
                return Err(wrong());
            }
            attachments
        }
    };
    let distinct: BTreeSet<_> = attachments.iter().collect();
    if attachments.len() > 64
        || distinct.len() != attachments.len()
        || !attachments.iter().all(|id| is_within(id, 1, 128))
    {
        return Err(wrong());
    }
    Ok(attachments)
}

fn plain(v: &Value, min: usize, max: usize, tab: bool) -> bool {
    v.as_str().is_some_and(|text| is_plain(text, min, max, tab))
}

fn is_within(text: &str, min: usize, max: usize) -> bool {
    (min..=max).contains(&text.chars().count())
}

/// One line without control characters.
fn is_plain(text: &str, min: usize, max: usize, tab: bool) -> bool {
    (min..=max).contains(&text.chars().count())
        && !text.chars().any(|c| {
            (!tab || c != '\t')
                && (c <= '\u{1f}' || matches!(c, '\u{7f}' | '\u{2028}' | '\u{2029}'))
        })
}

fn content(item: &Value) -> bool {
    let (keys, req): (&[&str], &[&str]) =
        match item.get("type").and_then(Value::as_str).unwrap_or_default() {
            "heading" | "text" | "markdown" => (&["type", "text"], &["text"]),
            "diff" => (&["type", "text", "language"], &["text"]),
            "code" => (
                &["type", "text", "language", "start_line", "marks"],
                &["text"],
            ),
            "tally" => (&["type", "segments", "total"], &["segments"]),
            "compare" => (&["type", "rows"], &["rows"]),
            "table" => (&["type", "columns", "rows", "paths"], &["columns", "rows"]),
            "steps" => (&["type", "steps"], &["steps"]),
            "badge" => (&["type", "badges"], &["badges"]),
            "image" | "audio" | "file" | "video" => (
                &["type", "attachment_id", "label"],
                &["attachment_id", "label"],
            ),
            "progress" => (&["type", "label", "value", "total"], &["label"]),
            "shell" => (
                &["type", "command", "output", "omitted_lines", "exit"],
                &["command", "output"],
            ),
            _ => return false,
        };
    let Some(m) = rules(item, keys, req) else {
        return false;
    };
    let is_text = |v: &Value| v.is_string();
    let texts = |v: &Value| array(v, 0, usize::MAX, is_text);
    optional(m, "text", is_text)
        && optional(m, "language", |v| length(v, 0, 256))
        && optional(m, "start_line", |v| matches_view("code_start_line", v))
        && optional(m, "marks", |v| matches_view("code_marks", v))
        && optional(m, "segments", |v| matches_view("tally_segments", v))
        && optional(m, "steps", |v| {
            array(v, 1, 200, |v| matches_view("step", v))
        })
        && optional(m, "badges", |v| {
            array(v, 1, 32, |v| matches_view("badge_item", v))
        })
        && optional(m, "columns", |v| array(v, 1, usize::MAX, is_text))
        && optional(m, "paths", texts)
        && optional(m, "rows", |v| {
            if has(m, "type", |v| *v == "compare") {
                matches_view("compare_rows", v)
            } else {
                array(v, 0, usize::MAX, texts)
            }
        })
        && optional(m, "attachment_id", |v| {
            length(v, 1, 256) && !v.as_str().unwrap_or_default().trim().is_empty()
        })
        && optional(m, "label", |v| length(v, 0, 256))
        && (if has(m, "type", |v| *v == "progress") {
            m.contains_key("value") == m.contains_key("total")
                && optional(m, "value", |v| v.as_f64().is_some_and(|n| n >= 0.0))
                && optional(m, "total", |v| v.as_f64().is_some_and(|n| n > 0.0))
        } else {
            optional(m, "total", |v| matches_view("tally_total", v))
        })
        && optional(m, "command", |v| array(v, 1, 32, |v| length(v, 1, 4096)))
        && optional(m, "output", shell_output)
        && optional(m, "omitted_lines", Value::is_u64)
        && optional(m, "exit", |v| v.is_i64() || v.is_u64())
}

/// The parts have at most 400 lines together.
fn shell_output(v: &Value) -> bool {
    let is_part = |part: &Value| {
        rules(part, &["stream", "text"], &["stream", "text"]).is_some_and(|part| {
            has(part, "stream", |v| enum_(v, &["stdout", "stderr"]))
                && has(part, "text", Value::is_string)
        })
    };
    let texts = v.as_array().into_iter().flatten();
    let mut lines = texts
        .filter_map(|part| part.get("text")?.as_str())
        .flat_map(|text| text.split('\n'));
    array(v, 0, 400, is_part)
        && lines
            .by_ref()
            .take(400)
            .all(|line| is_plain(line, 0, 4096, true))
        && lines.next().is_none()
}

fn section(v: &Value, top: bool) -> bool {
    let base = ["headline", "summary", "summary_format", "trail", "content"];
    let mut keys = base.to_vec();
    if top {
        keys.extend(["sections", "outcome", "aside", "handle_id", "verdict"]);
    }
    let Some(m) = rules(v, &keys, &["headline", "summary", "content"]) else {
        return false;
    };
    has(m, "headline", |v| plain(v, 1, 512, false))
        && has(m, "summary", |v| plain(v, 0, 512, false))
        && has(m, "content", |v| array(v, 0, usize::MAX, content))
        && optional(m, "summary_format", |v| enum_(v, &["inline", "markdown"]))
        && optional(m, "trail", |v| array(v, 0, 8, |v| plain(v, 1, 128, false)))
        && optional(m, "outcome", |v| plain(v, 0, 512, false))
        && optional(m, "aside", |v| plain(v, 1, 128, false))
        && optional(m, "handle_id", |v| {
            length(v, 1, 256)
                && v.as_str()
                    .is_some_and(|s| !s.trim().is_empty() && !s.contains(['\r', '\n']))
        })
        && optional(m, "verdict", |v| enum_(v, &["passed", "failed"]))
        && optional(m, "sections", |v| {
            array(v, 0, usize::MAX, |v| section(v, false))
        })
}

pub(super) fn activity(v: &Value) -> bool {
    section(v, true)
}

#[cfg(test)]
mod tests {
    use super::shell_output;
    use serde_json::json;

    // The schema cannot say that the limit of lines is for all parts together.
    #[test]
    fn the_parts_of_a_shell_output_share_one_limit_of_lines() {
        let lines = |count: usize| vec!["x"; count].join("\n");
        let output = |first: usize, second: usize| json!([{"stream":"stdout","text":lines(first)},{"stream":"stderr","text":lines(second)}]);
        assert!(shell_output(&json!([])));
        assert!(shell_output(&output(399, 1)));
        assert!(!shell_output(&output(400, 1)));
        let long = |chars: usize| json!([{"stream":"stdout","text":"x".repeat(chars)}]);
        assert!(shell_output(&long(4096)));
        assert!(!shell_output(&long(4097)));
        assert!(!shell_output(&json!([{"stream":"stdout","text":"a\rb"}])));
    }
}
