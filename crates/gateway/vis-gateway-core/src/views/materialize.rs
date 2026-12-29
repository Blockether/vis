//! Normalize the View picture and apply a complete patch before publication.

use super::{
    catalog::{component_fields, patch_targets},
    logic,
    node::{Kind, Node, children_mut, find, locate},
    ops::{LogOp, NodeOp, Op, Verb},
    table,
};
use crate::{
    ApiError,
    rules::{Fields, Fill, Form, Rule, Shape},
};
use serde_json::{Map, Value, json};
use std::collections::HashSet;
use vis_contract::view::{LiveView, LogEntry, LogSource, Submission, Thread};

#[expect(
    clippy::expect_used,
    reason = "the View rules are embedded at build time"
)]
pub(crate) fn log_page_size() -> i64 {
    component_fields("log")
        .and_then(|fields| fields.get("window_lines")?.default()?.as_i64())
        .expect("log page bound")
}

pub(crate) fn invalid(kind: &'static str, text: impl Into<String>) -> ApiError {
    let text = text.into();
    ApiError::new(400, kind, &text).public(text)
}

pub(crate) fn invalid_view(text: impl Into<String>) -> ApiError {
    invalid("vis/view-invalid-live-view", text)
}

pub(crate) fn invalid_patch(text: impl Into<String>) -> ApiError {
    invalid("vis/view-invalid-patch", text)
}

/// `text` without the spaces around it, if there is more.
pub(crate) fn nonblank(text: &str) -> Option<&str> {
    Some(text.trim()).filter(|text| !text.is_empty())
}

/// The id of an item or a thread of a canvas, as the canvas keeps it.
pub(super) fn canvas_id(id: &str) -> &str {
    id.trim_matches(|c| c <= ' ')
}

fn trim_canvas_id(value: &mut Value) {
    if let Some(id) = value.as_str() {
        let canonical = canvas_id(id);
        if canonical != id {
            *value = canonical.into();
        }
    }
}

fn trim_fields(object: &mut Value, fields: &[&str]) {
    for key in fields {
        if let Some(value) = object.get_mut(key) {
            trim_canvas_id(value);
        }
    }
}

/// The ids in a canvas node, or in the fields of an operation on one.
fn trim_canvas_ids(fields: &mut Map<String, Value>) {
    for (key, value) in fields {
        match key.as_str() {
            "focus" => trim_canvas_id(value),
            "selected_ids" | "item_ids" => each(value, trim_canvas_id),
            "cards" => each(value, |card| {
                trim_fields(card, &["id", "parent"]);
                if let Some(edges) = card.get_mut("edges") {
                    each(edges, |edge| trim_fields(edge, &["from"]));
                }
            }),
            "threads" => each(value, |thread| trim_fields(thread, &["id", "item_id"])),
            _ => {}
        }
    }
}

fn each(list: &mut Value, change: impl Fn(&mut Value)) {
    list.as_array_mut().into_iter().flatten().for_each(change);
}

fn canvas_shape(canvas: Node<'_>, id: &str) -> Result<(), String> {
    fn item_id(item: &Value) -> Option<&str> {
        Node::new(item).id().filter(|id| !id.is_empty())
    }
    let mut keys = HashSet::new();
    for card in canvas.cards() {
        let key = item_id(card).ok_or("a canvas card needs an id")?;
        let mut sources = HashSet::new();
        if !Node::new(card)
            .edge_sources()
            .all(|from| sources.insert(from))
        {
            return Err(format!(
                "node {id}: more than one arrow starts at the same item"
            ));
        }
        if let Some(key) = keys.replace(key) {
            return Err(format!("node {id}: repeated canvas card {key}"));
        }
    }
    let is_card = |id: &Value| id.as_str().is_some_and(|id| keys.contains(id));
    if !canvas.selected().iter().all(is_card) {
        return Err(format!(
            "node {id}: a selected id names no card of the canvas"
        ));
    }
    for thread in canvas.threads() {
        if !keys.insert(item_id(thread).ok_or("a canvas thread needs an id")?) {
            return Err(format!(
                "node {id}: a canvas thread id also names a card or thread"
            ));
        }
    }
    Ok(())
}

/// A stored view passes the checks that a new one passes.
pub(super) fn stored_ok(view: &LiveView) -> bool {
    let mut ids = HashSet::new();
    let mut nodes = view.nodes.iter();
    nodes.all(|node| shape(node, &mut ids).is_ok())
}

fn shape<'a>(n: &'a Value, ids: &mut HashSet<&'a str>) -> Result<(), String> {
    shape_in(Node::new(n), ids, false)
}

/// Take the id of `node`. Each node in a view has its own nonblank id.
fn take_id<'a>(node: Node<'a>, ids: &mut HashSet<&'a str>) -> Result<&'a str, String> {
    let id = node.id().and_then(nonblank).ok_or(":id must name a node")?;
    if ids.insert(id) {
        Ok(id)
    } else {
        Err(format!("node ids must be distinct — got {id}"))
    }
}

fn distinct<'a>(nodes: &'a [Value], ids: &mut HashSet<&'a str>) -> Result<(), String> {
    for node in nodes.iter().map(Node::new) {
        take_id(node, ids)?;
        distinct(node.children(), ids)?;
    }
    Ok(())
}

/// Check one node. A node under a matching parent matched with it, so the
/// catalog check runs once per tree, not once per level.
fn shape_in<'a>(
    node: Node<'a>,
    ids: &mut HashSet<&'a str>,
    is_checked: bool,
) -> Result<(), String> {
    let id = take_id(node, ids)?;
    let mut values = [node.value(), node.default()].into_iter().flatten();
    if node.is_secret() && values.any(|value| !value.is_null()) {
        return Err(format!(
            "node {id}: a secret field cannot publish a value or default"
        ));
    }
    let is_ok = is_checked || Shape::Component.fits(node.json());
    if !is_ok {
        let lines = super::faults::node_lines(node.json());
        if !lines.is_empty() {
            return Err(super::faults::node_text(id, &lines));
        }
    }
    for child in node.children() {
        shape_in(Node::new(child), ids, is_ok)?;
    }
    if !is_ok {
        let kind = node.json().get("type").unwrap_or(&Value::Null);
        return Err(format!("node {id}: its fields do not match type {kind}"));
    }
    if node.kind() == Kind::Canvas {
        canvas_shape(node, id)?;
    }
    Ok(())
}

#[cfg(test)]
pub(super) fn live_defaults(n: &mut Value) {
    defaults(n, true);
}

/// Give `fields` the value of a key that is left out.
fn fill(fields: &mut Map<String, Value>, key: &str, value: impl FnOnce() -> Value) {
    if !fields.contains_key(key) {
        fields.insert(key.into(), value());
    }
}

/// Each map item of a list takes the defaults of its
/// item form, and a link whose target has a scheme is a `url` link.
fn fill_items(node: &mut Map<String, Value>, fields: &'static Fields) {
    for (key, rule) in fields.iter() {
        let Some(form) = rule.item_form() else {
            continue;
        };
        let Some(items) = node.get_mut(key).and_then(Value::as_array_mut) else {
            continue;
        };
        for item in items.iter_mut().filter_map(Value::as_object_mut) {
            filled_defaults(item, form);
            let target = item.get("target").filter(|_| key == "links");
            if target.and_then(Value::as_str).is_some_and(url_target) {
                fill(item, "target_kind", || "url".into());
            }
        }
    }
}

fn input_names(m: &mut Map<String, Value>) {
    for (lhs, rhs) in [("id", "name"), ("name", "id"), ("label", "id")] {
        if !m.contains_key(lhs)
            && let Some(other) = m.get(rhs).cloned()
        {
            m.insert(lhs.into(), other);
        }
    }
}

/// True when the target starts with a URL scheme.
fn url_target(target: &str) -> bool {
    target.split_once(':').is_some_and(|(scheme, _)| {
        scheme
            .chars()
            .next()
            .is_some_and(|c| c.is_ascii_alphabetic())
            && scheme
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || "+.-".contains(c))
    })
}

/// The default of each required key that is left
/// out, then each key that `x-vis-fill` fills.
fn filled_defaults(item: &mut Map<String, Value>, form: &Form) {
    for key in form.required() {
        if let Some(default) = form.fields().get(key).and_then(Rule::default) {
            fill(item, key, || default.clone());
        }
    }
    for (key, rule) in form.fields().iter() {
        let value = match rule.form().and_then(|form| form.fill.as_ref()) {
            Some(Fill::Default(true)) => rule.default(),
            Some(Fill::Key(source)) => item.get(source),
            Some(Fill::Default(false)) | None => None,
        };
        if !item.contains_key(key)
            && let Some(value) = value.cloned()
        {
            item.insert(key.to_owned(), value);
        }
    }
}

fn defaults(node: &mut Value, live: bool) {
    for child in children_mut(node).into_iter().flatten() {
        defaults(child, live);
    }
    let reader = Node::new(node);
    let (kind, form) = (reader.kind(), component_fields(reader.type_name()));
    let has_clicks = kind == Kind::Button || kind == Kind::Card && reader.is_selectable();
    let line_count = reader.log().0.len();
    let Some(fields) = node.as_object_mut() else {
        return;
    };
    if kind == Kind::Canvas {
        trim_canvas_ids(fields);
    }
    if kind.is_field() {
        input_names(fields);
    }
    if let Some(form) = form {
        fill_items(fields, form);
        for (key, rule) in form.iter() {
            // The clients use the button default when the wire omits it.
            if kind == Kind::Button && key == "variant" {
                continue;
            }
            let default = if live && key == "is_secret" {
                rule.form().and_then(|form| form.constant.as_deref())
            } else {
                rule.default()
            };
            if let Some(default) = default {
                fill(fields, key, || default.clone());
            }
        }
    }
    if kind.is_input() {
        fill(fields, "is_required", || false.into());
    }
    if kind == Kind::Button {
        fill(fields, "is_disabled", || false.into());
    }
    if has_clicks {
        fill(fields, "clicks", || 0.into());
    }
    if kind == Kind::Log {
        fill(fields, "total_lines", || line_count.into());
    }
    if kind == Kind::Table {
        table::numbers(node);
    }
}

pub(super) fn normalize_nodes(mut nodes: Vec<Value>, live: bool) -> Result<Vec<Value>, ApiError> {
    if nodes.is_empty() {
        return Err(invalid_view(":nodes must not be empty"));
    }
    for node in &mut nodes {
        defaults(node, live);
    }
    let mut ids = HashSet::new();
    for node in &nodes {
        shape(node, &mut ids).map_err(invalid_view)?;
    }
    Ok(nodes)
}

/// Change the list at `key`. A node without one gets a new list.
fn change_list(node: &mut Map<String, Value>, key: &str, change: impl FnOnce(&mut Vec<Value>)) {
    let list = node.entry(key).or_insert(Value::Null);
    let mut rows = match list.take() {
        Value::Array(rows) => rows,
        _ => Vec::new(),
    };
    change(&mut rows);
    *list = Value::Array(rows);
}

/// Put each item in the place of the one with its id, or at the end.
fn put_items(rows: &mut Vec<Value>, items: &[Value], is_merged: bool) {
    for item in items {
        let id = Node::new(item).id();
        let same = |old: &&mut Value| id.is_some() && Node::new(old).id() == id;
        match (rows.iter_mut().find(same), item) {
            (Some(Value::Object(old)), Value::Object(new)) if is_merged => {
                old.extend(new.clone());
            }
            (Some(old), _) => old.clone_from(item),
            (None, _) => rows.push(item.clone()),
        }
    }
}

fn is_one_of(ids: &[Value], id: Option<&Value>) -> bool {
    id.is_some_and(|id| ids.contains(id))
}

pub(super) fn log_window(node: &mut Value) {
    let size = node
        .get("window_lines")
        .and_then(Value::as_u64)
        .and_then(|n| usize::try_from(n).ok())
        .unwrap_or_else(|| usize::try_from(log_page_size()).unwrap_or(usize::MAX));
    for key in ["lines", "line_tones"] {
        if let Some(a) = node.get_mut(key).and_then(Value::as_array_mut) {
            a.drain(..a.len().saturating_sub(size));
        }
    }
}

fn target(op: Verb, kind: &str, key: Option<&str>) -> bool {
    patch_targets(op, kind).is_some_and(|a| key.is_none_or(|key| a.iter().any(|v| v == key)))
}

/// The key of the items that a node of the type `kind` collects.
fn collection(kind: &str) -> Option<&'static str> {
    patch_targets(Verb::Append, kind)?
        .first()
        .map(String::as_str)
}

/// Keep only the selected ids that name an item at `key`.
fn prune(node: &mut Map<String, Value>, key: &str) {
    let selected = node.get_mut("selected_ids").and_then(Value::as_array_mut);
    let Some(mut selected) = selected.map(std::mem::take) else {
        return;
    };
    let items = node.get(key).and_then(Value::as_array);
    let ids = items.into_iter().flatten().map(|item| Node::new(item).id());
    let ids: HashSet<_> = ids.flatten().collect();
    selected.retain(|id| id.as_str().is_some_and(|id| ids.contains(id)));
    node.insert("selected_ids".into(), Value::Array(selected));
}

fn apply_node(node: &mut Value, op: &NodeOp) -> Result<(), String> {
    let reader = Node::new(node);
    let id = reader.id().unwrap_or_default().to_owned();
    let (kind, type_name) = (reader.kind(), reader.type_name().to_owned());
    let (verb, name) = (op.verb, op.verb.wire());
    if !target(verb, &type_name, None) {
        return Err(format!(
            "node {id}: {name} does not apply to a {type_name} node"
        ));
    }
    let is_unknown = |key: &&String| !target(verb, &type_name, Some(key));
    if let Some(key) = op.fields.keys().find(is_unknown) {
        return Err(format!(
            "node {id}: {name} does not take {key} on a {type_name} node"
        ));
    }
    let is_secret = reader.is_secret();
    let Some(fields) = node.as_object_mut() else {
        return Err(format!("node {id}: a {type_name} node is not an object"));
    };
    let items = collection(&type_name);
    match verb {
        Verb::Set => set(fields, kind, op),
        Verb::SetValue if is_secret => {
            return Err("a patch cannot put a secret in the public View".into());
        }
        Verb::SetValue => set_value(fields, op),
        Verb::Append if kind == Kind::Log => append_lines(fields, op)?,
        Verb::Append => {
            for (key, items) in &op.fields {
                let is_merged = matches!(key.as_str(), "groups" | "objects");
                let items = items.as_array().map_or(&[][..], Vec::as_slice);
                change_list(fields, key, |rows| put_items(rows, items, is_merged));
            }
        }
        Verb::Remove => remove(fields, kind, items, op.item_ids()),
        Verb::Clear => clear(fields, kind, items),
        Verb::Replace => {
            let key = items.ok_or("replace needs a collection")?;
            let rows = op.fields.get(key).and_then(Value::as_array);
            let rows = rows.map_or(&[][..], Vec::as_slice);
            change_list(fields, key, |old| {
                old.clear();
                put_items(old, rows, false);
            });
            prune(fields, key);
        }
    }
    if kind == Kind::Log {
        log_window(node);
    }
    check_node(node, kind, &id)
}

/// The node `id` after a change.
pub(super) fn check_node(node: &Value, kind: Kind, id: &str) -> Result<(), String> {
    let reader = Node::new(node);
    if kind == Kind::Canvas {
        canvas_shape(reader, id)?;
    }
    if !Shape::Component.fits(node) {
        let type_name = reader.type_name();
        return Err(format!(
            "node {id}: patch makes an invalid {type_name} node"
        ));
    }
    Ok(())
}

fn set(node: &mut Map<String, Value>, kind: Kind, op: &NodeOp) {
    for (key, value) in &op.fields {
        // Blank text clears the detail of a status.
        if key == "detail" && value.as_str().and_then(nonblank).is_none() {
            node.shift_remove(key);
        } else {
            node.insert(key.clone(), value.clone());
        }
        if kind == Kind::Canvas && key == "is_selectable" && *value == false {
            node.shift_remove("selected_ids");
        }
    }
}

fn set_value(node: &mut Map<String, Value>, op: &NodeOp) {
    for (key, value) in &op.fields {
        if value.is_null() {
            node.shift_remove(key);
        } else {
            node.insert(key.clone(), value.clone());
        }
    }
}

fn append_lines(log: &mut Map<String, Value>, op: &NodeOp) -> Result<(), String> {
    let new = op.lines().ok_or("append needs lines")?;
    let count = |list: Option<&Value>| list.and_then(Value::as_array).map_or(0, Vec::len);
    let shown = count(log.get("lines"));
    let total = log.get("total_lines").and_then(Value::as_u64);
    let total = total.unwrap_or(shown as u64);
    if op.tone().is_some() || log.contains_key("line_tones") {
        change_list(log, "line_tones", |tones| {
            tones.resize(shown, Value::Null);
            let tone = op.tone().cloned().unwrap_or_default();
            tones.extend(std::iter::repeat_n(tone, new.len()));
        });
    }
    change_list(log, "lines", |lines| lines.extend_from_slice(new));
    log.insert(
        "total_lines".into(),
        total.saturating_add(new.len() as u64).into(),
    );
    Ok(())
}

fn remove(node: &mut Map<String, Value>, kind: Kind, items: Option<&str>, ids: &[Value]) {
    let retain = |rows: &mut Vec<Value>| rows.retain(|row| !is_one_of(ids, row.get("id")));
    if let Some(key) = items {
        change_list(node, key, retain);
        prune(node, key);
    }
    if matches!(kind, Kind::Diff | Kind::Canvas) && node.contains_key("threads") {
        change_list(node, "threads", |threads| {
            retain(threads);
            threads.retain(|thread| !is_one_of(ids, thread.get("item_id")));
        });
    }
}

fn clear(node: &mut Map<String, Value>, kind: Kind, items: Option<&str>) {
    if let Some(key) = items {
        node.insert(key.into(), Value::Array(Vec::new()));
        prune(node, key);
    }
    if kind == Kind::Log {
        node.insert("total_lines".into(), 0.into());
        node.shift_remove("line_tones");
    }
    if kind == Kind::Canvas
        && let Some(threads) = node.get_mut("threads")
    {
        *threads = Value::Array(Vec::new());
    }
}

/// Put `thread` into the list of a diff or a canvas, or in place of the one of a thread node.
pub(super) fn put_thread(node: &mut Value, kind: Kind, thread: &Thread) {
    let Some(fields) = node.as_object_mut() else {
        return;
    };
    let row = json!(thread);
    if kind != Kind::Thread {
        change_list(fields, "threads", |rows| put_items(rows, &[row], false));
        return;
    }
    for key in ["anchor", "draft", "is_resolved"] {
        fields.shift_remove(key);
    }
    fields.extend(row.as_object().cloned().unwrap_or_default());
}

/// Apply `ops` to `view`. An operation gets the defaults of its nodes and the numbers of its rows.
pub(super) fn apply(
    mut view: LiveView,
    ops: &mut Vec<Op>,
    seq: u64,
    now: u64,
) -> Result<LiveView, ApiError> {
    // Nodes that an op changed in place. Other nodes passed before; new nodes
    // pass when they are added.
    let mut touched = Vec::new();
    if ops.is_empty() {
        return Err(invalid_patch("ops must not be empty"));
    }
    // Whole-table updates that the gateway adds after the authored ops.
    let mut derived = Vec::new();
    for op in ops.iter_mut() {
        if matches!(op, Op::Submission(_) | Op::AgentNote(_) | Op::Log(_)) && !view.is_app() {
            return Err(invalid_patch("this operation needs an app"));
        }
        match op {
            Op::Node(op) => {
                derived.extend(change_node(&mut view.nodes, op)?);
                touched.push(op.node_id.clone());
            }
            Op::Thread(op) => {
                op.put(node_mut(&mut view.nodes, &op.node_id)?)
                    .map_err(invalid_patch)?;
                touched.push(op.node_id.clone());
            }
            Op::AddNode { node, after } => {
                let after = after.value().map(String::as_str);
                add_node(&mut view.nodes, node, after)?;
            }
            Op::RemoveNode(id) => {
                if let Some((nodes, at)) = locate(&mut view.nodes, id) {
                    nodes.remove(at);
                }
            }
            Op::Submission(row) => put_receipt(view.submissions.get_or_insert_default(), row),
            Op::Shortcuts(rows) => view.shortcuts = Some(rows.clone()),
            Op::AgentNote(text) => view.agent_note = nonblank(text).map(str::to_owned),
            Op::Log(line) => write_log(view.log.get_or_insert_default(), line, now),
        }
    }
    distinct(&view.nodes, &mut HashSet::new()).map_err(invalid_patch)?;
    for node in touched.iter().filter_map(|id| find(&view.nodes, id)) {
        shape_in(node, &mut HashSet::new(), false).map_err(invalid_patch)?;
    }
    check_logic(&mut view).map_err(invalid_patch)?;
    ops.extend(derived.into_iter().map(Op::Node));
    view.seq = seq;
    Ok(view)
}

fn check_logic(view: &mut LiveView) -> Result<(), String> {
    let state = view.state.take().map(Value::Object);
    let checked = logic::check(state.as_ref(), &view.nodes);
    if let Some(Value::Object(state)) = state {
        view.state = Some(state);
    }
    checked
}

/// True when `view` keeps the bounds of the contract. The nodes move out and back.
pub(super) fn is_live_view(view: &mut LiveView) -> bool {
    let nodes = std::mem::take(&mut view.nodes);
    let mut row = json!(view);
    if let Some(row) = row.as_object_mut() {
        row.insert("nodes".into(), nodes.into());
    }
    let is_valid = Shape::LiveView.fits(&row);
    let nodes = row.as_object_mut().and_then(|row| row.remove("nodes"));
    if let Some(Value::Array(nodes)) = nodes {
        view.nodes = nodes;
    }
    is_valid
}

fn node_mut<'a>(nodes: &'a mut Vec<Value>, id: &str) -> Result<&'a mut Value, ApiError> {
    let found = locate(nodes, id).and_then(|(nodes, at)| nodes.get_mut(at));
    found.ok_or_else(|| invalid_patch(format!("node {id} is not in this View")))
}

/// The value is a second operation, when the first one changes more rows of a table than it names.
fn change_node(nodes: &mut Vec<Value>, op: &mut NodeOp) -> Result<Option<NodeOp>, ApiError> {
    let node = node_mut(nodes, &op.node_id)?;
    let kind = Node::new(node).kind();
    if kind == Kind::Canvas {
        trim_canvas_ids(&mut op.fields);
    }
    apply_node(node, op).map_err(invalid_patch)?;
    let is_table = kind == Kind::Table;
    Ok(is_table.then(|| table::derive(node, op)).flatten())
}

fn add_node(nodes: &mut Vec<Value>, node: &mut Value, after: Option<&str>) -> Result<(), ApiError> {
    defaults(node, true);
    shape(node, &mut HashSet::new()).map_err(invalid_patch)?;
    let Some(after) = after else {
        nodes.push(node.clone());
        return Ok(());
    };
    let (nodes, at) = locate(nodes, after)
        .ok_or_else(|| invalid_patch(format!("after node {after} is not in this View")))?;
    nodes.insert(at.saturating_add(1), node.clone());
    Ok(())
}

fn put_receipt(rows: &mut Vec<Submission>, new: &Submission) {
    match rows.iter_mut().find(|row| row.id == new.id) {
        Some(row) => row.clone_from(new),
        None => rows.push(new.clone()),
    }
}

fn write_log(entries: &mut Vec<LogEntry>, line: &LogOp, now: u64) {
    let seq = entries
        .last()
        .map_or(0, |entry| entry.seq)
        .saturating_add(1);
    let message = line.message.clone();
    let mut entry = LogEntry::new(seq, now, line.level, LogSource::App, message);
    entry.detail.clone_from(&line.detail);
    entries.push(entry);
}
