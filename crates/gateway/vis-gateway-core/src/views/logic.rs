//! Check the client logic of a view: `state`, `when`, `bind`, `on`, `each` and `tabs`.
//!
//! The gateway compiles every expression once, so a client never meets an unknown
//! operator, an unbounded expression or a path that the view state does not declare.

use super::node::{Kind, Node, Sort, find};
use serde_json::{Map, Value};
use vis_contract::view::{EachCopy, ViewEvent, ViewEventKind, ViewRefusal};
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
pub(super) fn check(state: Option<&Value>, nodes: &[Value]) -> Result<(), String> {
    let empty = Value::Object(Map::new());
    let state = match state {
        None | Some(Value::Null) => &empty,
        Some(state @ Value::Object(_)) => {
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
        Some(Value::Bool(_) | Value::Number(_) | Value::String(_) | Value::Array(_)) => {
            return Err("the view state must be a map".into());
        }
    };
    walk(nodes, state, Scope { has_item: false }, "/nodes")
}

fn walk(nodes: &[Value], state: &Value, scope: Scope, at: &str) -> Result<(), String> {
    for (i, node) in nodes.iter().enumerate() {
        check_node(Node::new(node), state, scope, &format!("{at}/{i}"))?;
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

fn check_node(node: Node<'_>, state: &Value, scope: Scope, at: &str) -> Result<(), String> {
    let id = node.id().unwrap_or_default();
    let kind = node.type_name();
    let wrap = |e: String| format!("node {id}: {e}");
    if scope.has_item && takes_input(node) {
        return Err(wrap(format!(
            "a {kind} that takes input cannot sit in an each; only buttons and cards act in a copy"
        )));
    }
    if let Some(when) = node.when() {
        expr(when, state, scope, &format!("{at}/when")).map_err(wrap)?;
    }
    for (key, value) in node.bind().into_iter().flatten() {
        if !bindable(kind, key) {
            return Err(wrap(format!("bind cannot set {key} of a {kind}")));
        }
        expr(value, state, scope, &format!("{at}/bind/{key}")).map_err(wrap)?;
    }
    if let Some(on) = node.on() {
        actions(on, state, scope, &format!("{at}/on")).map_err(wrap)?;
    }
    let inner = container(node, state, scope, at).map_err(wrap)?;
    walk(node.children(), state, inner, &format!("{at}/children"))
}

/// A node that takes input or selection cannot sit in an `each` template: a copy has no stable
/// node of its own, so only buttons and cards act in a copy.
fn takes_input(node: Node<'_>) -> bool {
    node.kind().is_field() || node.kind() == Kind::Menu || node.is_selectable()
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
fn container(node: Node<'_>, state: &Value, scope: Scope, at: &str) -> Result<Scope, String> {
    if node.kind() == Kind::Each {
        each(node, state, scope, at)?;
        return Ok(Scope { has_item: true });
    }
    if node.kind() == Kind::Tabs {
        tabs(node, state, at)?;
    }
    Ok(scope)
}

fn each(node: Node<'_>, state: &Value, scope: Scope, at: &str) -> Result<(), String> {
    if scope.has_item {
        return Err("an each cannot sit inside another each".into());
    }
    let items = node.items().unwrap_or(&Value::Null);
    expr(items, state, scope, &format!("{at}/items"))?;
    let key = node.item_key().unwrap_or_default();
    Path::parse(Root::Item, key, &format!("{at}/key")).map_err(|e| e.to_string())?;
    if let Some(sort) = node.sort() {
        check_sort(sort, state, &format!("{at}/sort"))?;
    }
    if node.is_reorderable() {
        let Some(ids) = order_ids(node) else {
            return Err("a reorderable each needs literal items: {\"$lit\": [...]}".into());
        };
        let mut seen = std::collections::HashSet::new();
        if let Some(twice) = ids.iter().find(|id| id.is_empty() || !seen.insert(*id)) {
            return Err(format!("item key {twice:?} is empty or not unique"));
        }
    }
    Ok(())
}

fn tabs(node: Node<'_>, state: &Value, at: &str) -> Result<(), String> {
    if let Some(slot) = node.slot() {
        let at = format!("{at}/state");
        let path = Path::parse(Root::State, slot, &at).map_err(|e| e.to_string())?;
        if path.segments.is_empty() {
            return Err("tabs cannot store into the whole state".into());
        }
        declared(state, &path, &at).map_err(|e| e.to_string())?;
    }
    let mut children = node.children().iter().map(Node::new);
    if let Some(default) = node.default().and_then(Value::as_str)
        && !children.any(|child| child.id() == Some(default))
    {
        return Err(format!("default {default} names no child"));
    }
    Ok(())
}

/// Check the `sort` of an `each`: a declared state slot and item paths for its keys.
fn check_sort(sort: Sort<'_>, state: &Value, at: &str) -> Result<(), String> {
    let slot = sort.slot().unwrap_or_default();
    let path = Path::parse(Root::State, slot, &format!("{at}/state")).map_err(|e| e.to_string())?;
    if path.segments.is_empty() {
        return Err("a sort cannot store into the whole state".into());
    }
    declared(state, &path, at).map_err(|e| e.to_string())?;
    for (name, path) in sort.paths() {
        Path::parse(Root::Item, path, &format!("{at}/keys/{name}/path"))
            .map_err(|e| e.to_string())?;
    }
    Ok(())
}

/// The template that `copy` shows: the node `id` in the subtree of its `each`.
pub(super) fn copy_template<'a>(nodes: &'a [Value], copy: &EachCopy, id: &str) -> Option<Node<'a>> {
    let each = find(nodes, &copy.each_id).filter(|node| node.kind() == Kind::Each)?;
    find(each.children(), id)
}

/// The `reorder` event, or the reason to refuse it. An item without one after it goes to the end.
pub(super) fn reorder(
    target: Option<Node<'_>>,
    node_id: &str,
    item: &str,
    before: Option<&str>,
) -> Result<ViewEvent, ViewRefusal> {
    let target = target.ok_or(ViewRefusal::UnknownNode)?;
    let ids = order_ids(target).ok_or(ViewRefusal::NotReorderable)?;
    let is_known = |id: &str| ids.iter().any(|known| known == id);
    if !is_known(item) || before.is_some_and(|id| id == item || !is_known(id)) {
        return Err(ViewRefusal::UnknownItem);
    }
    let mut event = ViewEvent::of(ViewEventKind::Reorder);
    event.node_id = Some(node_id.to_owned());
    event.item_id = Some(item.to_owned());
    event.before_id = before.map(str::to_owned).into();
    Ok(event)
}

/// The item ids of a reorderable table or `each`, in the owner's order.
fn order_ids(node: Node<'_>) -> Option<Vec<String>> {
    if !node.is_reorderable() {
        return None;
    }
    if node.kind() == Kind::Table {
        let rows = node.table_rows()?.iter().map(Node::new);
        return Some(rows.filter_map(|row| row.id().map(str::to_owned)).collect());
    }
    if node.kind() != Kind::Each {
        return None;
    }
    let key = Path::parse(Root::Item, node.item_key()?, "").ok()?;
    let items = node.literal_items()?.iter();
    Some(items.map(|item| text(key.read(item))).collect())
}

#[cfg(test)]
#[path = "logic_tests.rs"]
mod tests;
