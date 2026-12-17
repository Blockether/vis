//! Small matchers for the client extension and callback schemas.

use super::{invalid_manifest, names_overlap, public};
use crate::{ApiError, views::matches_view};
use serde_json::{Map, Value};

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

fn broad(v: &Value) -> bool {
    v.as_str()
        .and_then(|op| op.split_once('*'))
        .is_some_and(|(prefix, _)| {
            let mut b = prefix.bytes();
            !(b.next().is_some_and(|c| c.is_ascii_alphabetic())
                && b.find(|c| !c.is_ascii_alphanumeric() && !b"_-".contains(c))
                    .is_some_and(|c| b"./".contains(&c)))
        })
}

fn cast(
    v: &Value,
    allowed: &[&'static str],
    required: &[&'static str],
    field: &'static str,
) -> Result<(), ApiError> {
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
    Ok(())
}

fn assert_field(name: &'static str, ok: bool) -> Result<(), ApiError> {
    ok.then_some(())
        .ok_or_else(|| invalid_manifest(Some((name, true))))
}

pub(super) fn manifest(mut v: Value) -> Result<Vec<Value>, ApiError> {
    let specs = v["extensions"].as_array().into_iter().flatten();
    if specs
        .clone()
        .flat_map(|d| d["gates"].as_array().into_iter().flatten())
        .any(|gate| broad(&gate["op"]))
    {
        return Err(public(
            400,
            "client_gate_too_broad",
            "A client gate must name an operation or a narrow pattern, such as linear.*",
        ));
    }
    cast(&v, ROOT, ROOT, "extensions")?;
    assert_field("extensions", array(&v["extensions"], 1, 32, |_| true))?;
    for d in specs {
        cast(
            d,
            DECL,
            &["name", "description", "alias", "symbols"],
            "extensions",
        )?;
        let Some(m) = d.as_object() else {
            return Err(invalid_manifest(Some(("extensions", true))));
        };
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
        assert_field("symbols", array(&d["symbols"], 1, 128, |_| true))?;
        assert_field("gates", optional(m, "gates", |v| array(v, 0, 32, |_| true)))?;
        for t in d["symbols"].as_array().into_iter().flatten() {
            cast(t, TOOL, TOOL.get(..7).unwrap_or(TOOL), "symbols")?;
            assert_field("name", tool_name(&t["name"]))?;
            assert_field(
                "tag",
                enum_(
                    &t["tag"],
                    &["observation", "mutation", "verification", "external"],
                ),
            )?;
            assert_field("doc", length(&t["doc"], 1, 32768))?;
            assert_field("contract", t["contract"].is_object())?;
            assert_field("params", array(&t["params"], 0, 128, |v| length(v, 1, 128)))?;
            for k in ["hidden", "varargs"] {
                assert_field(k, t[k].is_boolean())?;
            }
            assert_field("activity", t.get("activity").is_none_or(Value::is_object))?;
        }
        for g in d["gates"].as_array().into_iter().flatten() {
            cast(g, GATE, GATE, "gates")?;
            assert_field("op", gate_pattern(&g["op"]))?;
            assert_field("symbol", tool_name(&g["symbol"]))?;
        }
    }
    let Some(specs) = v["extensions"].as_array_mut() else {
        return Err(invalid_manifest(Some(("extensions", true))));
    };
    let tools: Vec<_> = specs
        .iter()
        .flat_map(|d| d["symbols"].as_array().into_iter().flatten())
        .map(|t| t["name"].as_str().unwrap_or_default())
        .collect();
    if specs
        .iter()
        .flat_map(|d| d["gates"].as_array().into_iter().flatten())
        .any(|gate| {
            tools
                .iter()
                .any(|t| names_overlap(t, gate["symbol"].as_str().unwrap_or_default()))
        })
    {
        return Err(public(
            400,
            "invalid_client_gate",
            "A gate callable must have its own name, not the name of a tool",
        ));
    }
    Ok(std::mem::take(specs))
}

/// One load warning per tool parameter whose name carries a time unit, as
/// `(extension name, text)`. The extension still loads.
pub(super) fn duration_warnings(specs: &[Value]) -> Vec<(String, String)> {
    specs
        .iter()
        .flat_map(|d| {
            let extension = d["name"].as_str().unwrap_or_default();
            d["symbols"]
                .as_array()
                .into_iter()
                .flatten()
                .flat_map(move |t| {
                    let tool = t["name"].as_str().unwrap_or_default();
                    t["params"]
                        .as_array()
                        .into_iter()
                        .flatten()
                        .filter_map(Value::as_str)
                        .filter_map(vis_contract::naming::duration_parameter)
                        .map(move |problem| {
                            (extension.to_owned(), format!("Tool {tool}: {problem}"))
                        })
                })
        })
        .collect()
}

pub(super) fn symbol_metadata(specs: &[Value]) -> Result<(), ApiError> {
    for tool in specs
        .iter()
        .flat_map(|d| d["symbols"].as_array().into_iter().flatten())
    {
        let c = &tool["contract"];
        let fields = [
            "version",
            "name",
            "tag",
            "description",
            "signature",
            "parameters",
            "returns",
        ];
        let valid = rules(c, &fields, &fields).is_some()
            && c["version"].as_f64() == Some(1.0)
            && c["name"] == tool["name"]
            && c["tag"] == tool["tag"]
            && c["description"].as_str().is_some_and(|s| !s.is_empty())
            && c["signature"].is_string()
            && c["parameters"]
                .as_array()
                .is_some_and(|xs| xs.iter().all(|v| symbol_field(v, true, 0)))
            && symbol_type(&c["returns"], 0)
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
    rules(v, fields, fields).is_some()
        && v["name"].is_string()
        && ["required", "has_default", "default_is_none"]
            .iter()
            .all(|k| v[k].is_boolean())
        && (!parameter
            || (enum_(
                &v["kind"],
                &[
                    "positional_only",
                    "positional_or_keyword",
                    "var_positional",
                    "keyword_only",
                    "var_keyword",
                ],
            ) && (v["default_source"].is_null()
                || (v["default_source"].is_string() && v["has_default"] == true))
                && (v["default_is_none"] == false || v["default_source"] == "None")))
        && symbol_type(&v["type"], depth)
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
        && enum_(
            &v["kind"],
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
        && v["name"].is_string()
        && optional(m, "description", Value::is_string)
        && optional(m, "sequence_field", |s| {
            v["kind"] == "record"
                && m.contains_key("fields")
                && s.as_str()
                    .is_some_and(|s| !s.is_empty() && !s.starts_with('_'))
        })
        && optional(m, "variadic", |flag| {
            *flag == true
                && v["kind"] == "generic"
                && v["name"] == "tuple"
                && v["arguments"].as_array().is_some_and(|xs| xs.len() == 1)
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
    enum_(
        &v["presenter"],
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
    ) && optional(m, "show_start", Value::is_boolean)
        && optional(m, "label", |v| {
            v.as_str().is_some_and(|s| {
                s.chars().count() <= 96 && !s.trim().is_empty() && !s.contains(['\r', '\n'])
            })
        })
}

pub(super) fn result(v: &Value) -> Result<Vec<String>, ApiError> {
    let error = || invalid_manifest(None);
    let required = match v["status"].as_str() {
        Some("success") => "result",
        Some("failure") => "error",
        _ => return Err(error()),
    };
    let m = rules(
        v,
        &["status", required, "attachments"],
        &["status", required],
    )
    .ok_or_else(error)?;
    if required == "error"
        && (rules(&v["error"], &["type", "message"], &["type", "message"]).is_none()
            || !length(&v["error"]["type"], 1, 128)
            || !length(&v["error"]["message"], 0, 8192))
    {
        return Err(error());
    }
    let Some(list) = m.get("attachments") else {
        return Ok(vec![]);
    };
    if !array(list, 0, 64, |v| length(v, 1, 128)) {
        return Err(error());
    }
    let Some(list) = list.as_array() else {
        return Err(error());
    };
    if list
        .iter()
        .enumerate()
        .any(|(i, id)| list.iter().take(i).any(|seen| seen == id))
    {
        return Err(error());
    }
    Ok(list
        .iter()
        .map(|id| id.as_str().unwrap_or_default().into())
        .collect())
}

fn plain(v: &Value, min: usize, max: usize, tab: bool) -> bool {
    length(v, min, max)
        && !v.as_str().unwrap_or_default().chars().any(|c| {
            (!tab || c != '\t')
                && (c <= '\u{1f}' || matches!(c, '\u{7f}' | '\u{2028}' | '\u{2029}'))
        })
}

fn content(item: &Value) -> bool {
    let (keys, req): (&[&str], &[&str]) = match item["type"].as_str().unwrap_or_default() {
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
        "terminal" => (
            &["type", "command", "lines", "omitted_lines", "exit"],
            &["command", "lines"],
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
            if item["type"] == "compare" {
                matches_view("compare_rows", v)
            } else {
                array(v, 0, usize::MAX, texts)
            }
        })
        && optional(m, "attachment_id", |v| {
            length(v, 1, 256) && !v.as_str().unwrap_or_default().trim().is_empty()
        })
        && optional(m, "label", |v| length(v, 0, 256))
        && (if item["type"] == "progress" {
            m.contains_key("value") == m.contains_key("total")
                && optional(m, "value", |v| v.as_f64().is_some_and(|n| n >= 0.0))
                && optional(m, "total", |v| v.as_f64().is_some_and(|n| n > 0.0))
        } else {
            optional(m, "total", |v| matches_view("tally_total", v))
        })
        && optional(m, "command", |v| array(v, 1, 32, |v| length(v, 1, 4096)))
        && optional(m, "lines", |v| {
            array(v, 0, 400, |line| {
                rules(line, &["text", "stream"], &["text", "stream"]).is_some()
                    && plain(&line["text"], 0, 4096, true)
                    && enum_(&line["stream"], &["stdout", "stderr"])
            })
        })
        && optional(m, "omitted_lines", Value::is_u64)
        && optional(m, "exit", |v| v.is_i64() || v.is_u64())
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
    plain(&v["headline"], 1, 512, false)
        && plain(&v["summary"], 0, 512, false)
        && array(&v["content"], 0, usize::MAX, content)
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
