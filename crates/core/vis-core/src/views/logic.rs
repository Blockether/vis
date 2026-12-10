//! Check the client logic of a view: `state`, `when`, `bind`, `on`, `each` and `tabs`.
//!
//! The gateway compiles every expression once, so a client never meets an unknown
//! operator, an unbounded expression or a path that the view state does not declare.

use serde_json::{Map, Value};
use vis_expr::{
    Action, Path, Root, Scope, compile, compile_actions, declared, depth, limits, text,
};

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
            if depth(state) > limits::DEPTH {
                return Err(format!(
                    "the view state is deeper than {} levels",
                    limits::DEPTH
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
    if scope.has_item && (NOT_IN_COPY.contains(&kind) || get(n, "is_selectable") == true) {
        return Err(wrap(format!(
            "a {kind} that takes input cannot sit in an each; only buttons and cards act in a copy"
        )));
    }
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
            sort(field("sort"), state, &format!("{at}/sort"))?;
            if get(n, "is_reorderable") == true {
                let Some(ids) = order_ids(n) else {
                    return Err("a reorderable each needs literal items: {\"$lit\": [...]}".into());
                };
                let mut seen = std::collections::HashSet::new();
                if let Some(twice) = ids.iter().find(|id| id.is_empty() || !seen.insert(*id)) {
                    return Err(format!("item key {twice:?} is empty or not unique"));
                }
            }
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

/// Check the `sort` of an `each`: a declared state slot and item paths for its keys.
fn sort(spec: &Value, state: &Value, at: &str) -> Result<(), String> {
    if spec.is_null() {
        return Ok(());
    }
    let slot = get(spec, "state").as_str().unwrap_or_default();
    let path = Path::parse(Root::State, slot, &format!("{at}/state")).map_err(|e| e.to_string())?;
    if path.segments.is_empty() {
        return Err("a sort cannot store into the whole state".into());
    }
    declared(state, &path, at).map_err(|e| e.to_string())?;
    for (name, key) in get(spec, "keys").as_object().into_iter().flatten() {
        let text = get(key, "path").as_str().unwrap_or_default();
        Path::parse(Root::Item, text, &format!("{at}/keys/{name}/path"))
            .map_err(|e| e.to_string())?;
    }
    Ok(())
}

/// The field `key` of `v`, or null.
fn get<'a>(v: &'a Value, key: &str) -> &'a Value {
    v.get(key).unwrap_or(&Value::Null)
}

/// Node types that take input or selection. They cannot sit in an `each` template: a copy
/// has no stable node of its own, so only buttons and cards act in a copy.
const NOT_IN_COPY: [&str; 10] = [
    "checkbox",
    "datetime",
    "multiline",
    "otp",
    "password",
    "plaintext",
    "range",
    "select",
    "toggle",
    "menu",
];

/// The node `template_id` in the subtree of the `each` node `each_id`.
pub(super) fn copy_template<'a>(
    nodes: &'a Value,
    each_id: &str,
    template_id: &str,
) -> Option<&'a Value> {
    let each = super::materialize::node(nodes, each_id).filter(|n| get(n, "type") == "each")?;
    super::materialize::node(get(each, "children"), template_id)
}

/// True when a press on `target` reaches the owner: a button, card or menu that is not local.
pub(super) fn sends_press(target: &Value) -> bool {
    matches!(
        get(target, "type").as_str(),
        Some("button" | "card" | "menu")
    ) && get(target, "is_local") != true
}

/// The `activate` event: the node id, and the `each` copy when the press was in one.
pub(super) fn press_event(id: &str, copy: Option<&Value>) -> Value {
    let mut event = Map::new();
    event.insert("node_id".into(), Value::from(id));
    if let Some(copy) = copy {
        event.insert("copy".into(), copy.clone());
    }
    Value::Object(event)
}

/// The `reorder` event for `body`, or the reason to refuse it.
pub(super) fn reorder(
    target: Option<&Value>,
    node_id: Option<&str>,
    body: &Value,
) -> Result<Value, &'static str> {
    let (Some(target), Some(id)) = (target, node_id) else {
        return Err("unknown_node");
    };
    let ids = order_ids(target).ok_or("not_reorderable")?;
    let known = |v: &Value| v.as_str().is_some_and(|s| ids.iter().any(|i| i == s));
    let item = get(body, "item_id");
    let before = get(body, "before_id");
    if !known(item) || !(before.is_null() || known(before)) || item == before {
        return Err("unknown_item");
    }
    let mut event = Map::new();
    event.insert("node_id".into(), Value::from(id));
    event.insert("item_id".into(), item.clone());
    event.insert("before_id".into(), before.clone());
    Ok(Value::Object(event))
}

/// The item ids of a reorderable table or `each`, in the owner's order.
pub(super) fn order_ids(n: &Value) -> Option<Vec<String>> {
    if get(n, "is_reorderable") != true {
        return None;
    }
    match get(n, "type").as_str()? {
        "table" => Some(
            get(n, "rows")
                .as_array()?
                .iter()
                .filter_map(|row| get(row, "id").as_str().map(str::to_owned))
                .collect(),
        ),
        "each" => {
            let key = Path::parse(Root::Item, get(n, "key").as_str()?, "").ok()?;
            Some(
                get(get(n, "items"), "$lit")
                    .as_array()?
                    .iter()
                    .map(|item| text(key.read(item)))
                    .collect(),
            )
        }
        _ => None,
    }
}

#[cfg(test)]
#[path = "logic_tests.rs"]
mod tests;
