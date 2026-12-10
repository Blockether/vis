//! Check the client logic of a view: `state`, `when`, `bind`, `on`, `each` and `tabs`.
//!
//! The gateway compiles every expression once, so a client never meets an unknown
//! operator, an unbounded expression or a path that the view state does not declare.

use serde_json::{Map, Value};
use vis_expr::{Action, Path, Root, Scope, compile, compile_actions, declared, limits};

/// Node fields that `bind` may compute. `value` is bindable only on a progress.
const BINDABLE: [&str; 15] = [
    "label",
    "text",
    "title",
    "description",
    "detail",
    "meta",
    "tone",
    "variant",
    "is_disabled",
    "is_open",
    "is_selected",
    "is_active",
    "done",
    "total",
    "value",
];

/// Check the view state and every expression of `nodes` against it.
pub(super) fn check(state: &Value, nodes: &Value) -> Result<(), String> {
    let empty = Value::Object(Map::new());
    let state = match state {
        Value::Null => &empty,
        Value::Object(_) => {
            let size = serde_json::to_vec(state).map_or(usize::MAX, |b| b.len());
            if size > limits::STATE_BYTES {
                return Err(format!(
                    "the view state has {size} bytes; at most {} fit",
                    limits::STATE_BYTES
                ));
            }
            state
        }
        Value::Bool(_) | Value::Number(_) | Value::String(_) | Value::Array(_) => {
            return Err("the view state must be a map".into());
        }
    };
    walk(nodes, state, Scope { has_item: false }, "/nodes")
}

fn walk(nodes: &Value, state: &Value, scope: Scope, at: &str) -> Result<(), String> {
    for (i, n) in nodes.as_array().into_iter().flatten().enumerate() {
        node(n, state, scope, &format!("{at}/{i}"))?;
    }
    Ok(())
}

fn expr(value: &Value, state: &Value, scope: Scope, at: &str) -> Result<(), String> {
    let compiled = compile(value, scope, at).map_err(|e| e.to_string())?;
    let mut reads = Vec::new();
    compiled.reads(&mut reads);
    reads
        .iter()
        .try_for_each(|path| declared(state, path, at))
        .map_err(|e| e.to_string())
}

fn bindable(kind: &str, key: &str) -> bool {
    BINDABLE.contains(&key)
        && (key != "value" || kind == "progress")
        && super::materialize::contract(|defs| {
            defs.pointer("/component/oneOf")
                .and_then(Value::as_array)
                .is_some_and(|alts| {
                    alts.iter().any(|alt| {
                        alt.pointer("/properties/type/const")
                            .is_some_and(|t| t == kind)
                            && alt.pointer(&format!("/properties/{key}")).is_some()
                    })
                })
        })
}

fn node(n: &Value, state: &Value, scope: Scope, at: &str) -> Result<(), String> {
    let id = n.get("id").and_then(Value::as_str).unwrap_or_default();
    let kind = n.get("type").and_then(Value::as_str).unwrap_or_default();
    let wrap = |e: String| format!("node {id}: {e}");
    if let Some(when) = n.get("when") {
        expr(when, state, scope, &format!("{at}/when")).map_err(wrap)?;
    }
    for (key, value) in n
        .get("bind")
        .and_then(Value::as_object)
        .into_iter()
        .flatten()
    {
        if !bindable(kind, key) {
            return Err(wrap(format!("bind cannot set {key} of a {kind}")));
        }
        expr(value, state, scope, &format!("{at}/bind/{key}")).map_err(wrap)?;
    }
    if let Some(on) = n.get("on") {
        actions(on, state, scope, &format!("{at}/on")).map_err(wrap)?;
    }
    let inner = container(n, kind, state, scope, at).map_err(wrap)?;
    walk(
        n.get("children").unwrap_or(&Value::Null),
        state,
        inner,
        &format!("{at}/children"),
    )
}

fn actions(on: &Value, state: &Value, scope: Scope, at: &str) -> Result<(), String> {
    for action in compile_actions(on, scope, at).map_err(|e| e.to_string())? {
        let mut paths = vec![action.target().clone()];
        if let Action::Set(_, value) = &action {
            value.reads(&mut paths);
        }
        paths
            .iter()
            .try_for_each(|path| declared(state, path, at))
            .map_err(|e| e.to_string())?;
    }
    Ok(())
}

/// Check the fields of an `each` or `tabs` node and give the scope of its children.
fn container(
    n: &Value,
    kind: &str,
    state: &Value,
    scope: Scope,
    at: &str,
) -> Result<Scope, String> {
    let field = |key: &str| n.get(key).unwrap_or(&Value::Null);
    match kind {
        "each" => {
            if scope.has_item {
                return Err("an each cannot sit inside another each".into());
            }
            expr(field("items"), state, scope, &format!("{at}/items"))?;
            let key = field("key").as_str().unwrap_or_default();
            Path::parse(Root::Item, key, &format!("{at}/key")).map_err(|e| e.to_string())?;
            Ok(Scope { has_item: true })
        }
        "tabs" => {
            if let Some(text) = field("state").as_str() {
                let at = format!("{at}/state");
                let path = Path::parse(Root::State, text, &at).map_err(|e| e.to_string())?;
                if path.segments.is_empty() {
                    return Err("tabs cannot store into the whole state".into());
                }
                declared(state, &path, &at).map_err(|e| e.to_string())?;
            }
            if let Some(default) = field("default").as_str()
                && !field("children").as_array().is_some_and(|c| {
                    c.iter()
                        .any(|child| child.get("id").is_some_and(|i| i == default))
                })
            {
                return Err(format!("default {default} names no child"));
            }
            Ok(scope)
        }
        _ => Ok(scope),
    }
}

/// The template node of an `each` copy id `<each id>/<key>/<child id>`.
pub(super) fn copy_template<'a>(nodes: &'a Value, id: &str) -> Option<&'a Value> {
    nodes.as_array()?.iter().find_map(|n| {
        let own = n.get("id").and_then(Value::as_str).unwrap_or_default();
        let children = n.get("children").unwrap_or(&Value::Null);
        if n.get("type").is_some_and(|t| t == "each")
            && let Some(rest) = id.strip_prefix(own).and_then(|r| r.strip_prefix('/'))
        {
            return template(children, rest);
        }
        copy_template(children, id)
    })
}

/// A node in `nodes` whose id ends `rest` after a non-empty key and a slash.
fn template<'a>(nodes: &'a Value, rest: &str) -> Option<&'a Value> {
    nodes.as_array()?.iter().find_map(|n| {
        let child = n.get("id").and_then(Value::as_str).unwrap_or_default();
        let hit = rest
            .strip_suffix(child)
            .and_then(|key| key.strip_suffix('/'))
            .is_some_and(|key| !key.is_empty());
        if hit {
            Some(n)
        } else {
            template(n.get("children").unwrap_or(&Value::Null), rest)
        }
    })
}

#[cfg(test)]
#[path = "logic_tests.rs"]
mod tests;
