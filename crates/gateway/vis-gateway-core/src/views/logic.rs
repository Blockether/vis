//! Check the client logic of a view: `state`, `when`, `bind`, `on`, `each` and `tabs`.
//!
//! The gateway compiles every expression once, so a client never meets an unknown
//! operator, an unbounded expression or a path that the view state does not declare.

use super::{catalog::component_fields, node::find};
use serde_json::{Map, Value};
use std::fmt::{self, Display, Formatter};
use vis_contract::view::{
    Component, ComponentEach, ComponentTabs, ComponentWord, EachCopy, EachSort, ViewEvent,
    ViewEventKind, ViewRefusal,
};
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
pub(super) fn check(state: Option<&Value>, nodes: &[Component]) -> Result<(), String> {
    let empty = Value::Object(Map::new());
    let state = match state {
        None | Some(Value::Null) => &empty,
        Some(state @ Value::Object(_)) => {
            let size = vis_codec::json::to_vec(state).map_or(usize::MAX, |b| b.len());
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
    walk(nodes, state, Scope { has_item: false }, At::Nodes(None))
}

/// The path of a node. It is written only for an expression.
#[derive(Clone, Copy)]
enum At<'a> {
    /// The list of the view, or the children of a node.
    Nodes(Option<&'a Self>),
    Node(&'a Self, usize),
}

impl Display for At<'_> {
    fn fmt(&self, out: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Self::Nodes(None) => out.write_str("/nodes"),
            Self::Nodes(Some(parent)) => write!(out, "{parent}/children"),
            Self::Node(list, place) => write!(out, "{list}/{place}"),
        }
    }
}

fn walk(nodes: &[Component], state: &Value, scope: Scope, at: At<'_>) -> Result<(), String> {
    for (place, node) in nodes.iter().enumerate() {
        check_node(node, state, scope, At::Node(&at, place))?;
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
        && component_fields(kind).is_some_and(|fields| fields.get(key).is_some())
}

fn check_node(node: &Component, state: &Value, scope: Scope, at: At<'_>) -> Result<(), String> {
    let id = node.id();
    let kind = node.word().wire();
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
    walk(node.children(), state, inner, At::Nodes(Some(&at)))
}

/// A node that takes input or selection cannot sit in an `each` template: a copy has no stable
/// node of its own, so only buttons and cards act in a copy.
fn takes_input(node: &Component) -> bool {
    node.word().is_field() || node.word() == ComponentWord::Menu || node.is_selectable()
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
fn container(node: &Component, state: &Value, scope: Scope, at: At<'_>) -> Result<Scope, String> {
    if let Component::Each(node) = node {
        each(node, state, scope, at)?;
        return Ok(Scope { has_item: true });
    }
    if let Component::Tabs(node) = node {
        tabs(node, state, at)?;
    }
    Ok(scope)
}

fn each(node: &ComponentEach, state: &Value, scope: Scope, at: At<'_>) -> Result<(), String> {
    if scope.has_item {
        return Err("an each cannot sit inside another each".into());
    }
    let items = node.items.as_ref().unwrap_or(&Value::Null);
    expr(items, state, scope, &format!("{at}/items"))?;
    Path::parse(Root::Item, &node.key, &format!("{at}/key")).map_err(|e| e.to_string())?;
    if let Some(sort) = &node.sort {
        check_sort(sort, state, &format!("{at}/sort"))?;
    }
    if node.is_reorderable == Some(true) {
        let Some(ids) = item_ids(node) else {
            return Err("a reorderable each needs literal items: {\"$lit\": [...]}".into());
        };
        let mut seen = std::collections::HashSet::new();
        if let Some(twice) = ids.iter().find(|id| id.is_empty() || !seen.insert(*id)) {
            return Err(format!("item key {twice:?} is empty or not unique"));
        }
    }
    Ok(())
}

fn tabs(node: &ComponentTabs, state: &Value, at: At<'_>) -> Result<(), String> {
    if let Some(slot) = &node.state {
        let at = format!("{at}/state");
        let path = Path::parse(Root::State, slot, &at).map_err(|e| e.to_string())?;
        if path.segments.is_empty() {
            return Err("tabs cannot store into the whole state".into());
        }
        declared(state, &path, &at).map_err(|e| e.to_string())?;
    }
    if let Some(default) = &node.default
        && !node.children.iter().any(|child| child.id() == default)
    {
        return Err(format!("default {default} names no child"));
    }
    Ok(())
}

/// Check the `sort` of an `each`: a declared state slot and item paths for its keys.
fn check_sort(sort: &EachSort, state: &Value, at: &str) -> Result<(), String> {
    let path = Path::parse(Root::State, &sort.state, &format!("{at}/state"));
    let path = path.map_err(|e| e.to_string())?;
    if path.segments.is_empty() {
        return Err("a sort cannot store into the whole state".into());
    }
    declared(state, &path, at).map_err(|e| e.to_string())?;
    for (name, key) in &sort.keys {
        Path::parse(Root::Item, &key.path, &format!("{at}/keys/{name}/path"))
            .map_err(|e| e.to_string())?;
    }
    Ok(())
}

/// The template that `copy` shows: the node `id` in the subtree of its `each`.
pub(super) fn copy_template<'a>(
    nodes: &'a [Component],
    copy: &EachCopy,
    id: &str,
) -> Option<&'a Component> {
    let Component::Each(each) = find(nodes, &copy.each_id)? else {
        return None;
    };
    find(&each.children, id)
}

/// The `reorder` event, or the reason to refuse it. An item without one after it goes to the end.
pub(super) fn reorder(
    target: Option<&Component>,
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
fn order_ids(node: &Component) -> Option<Vec<String>> {
    if !node.is_reorderable() {
        return None;
    }
    if let Component::Table(table) = node {
        return Some(table.rows.iter().map(|row| row.id.clone()).collect());
    }
    let Component::Each(each) = node else {
        return None;
    };
    item_ids(each)
}

/// The ids of the items that an `each` has in its declaration.
fn item_ids(each: &ComponentEach) -> Option<Vec<String>> {
    let key = Path::parse(Root::Item, &each.key, "").ok()?;
    let items = vis_expr::literal(each.items.as_ref()?)?.as_array()?;
    let ids = items.iter().map(|item| text(key.read(item)));
    Some(ids.collect())
}

#[cfg(test)]
#[path = "logic_tests.rs"]
mod tests;
