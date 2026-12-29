//! Apply a complete patch to the picture of a view before publication.

use super::{
    catalog::{component_fields, patch_targets},
    declared::{self, distinct, shape},
    items, logic,
    node::{find_mut, locate},
    ops::Op,
    table,
};
use crate::{
    ApiError,
    rules::{Fields, Shape},
};
use serde_json::{Value, json};
use std::{collections::HashSet, iter};
use vis_contract::{
    nullable::Nullable,
    open::fields_of,
    view::{
        ClientOp, Component, ComponentCanvas, LiveOp, LiveOpAddNode, LiveOpAppend, LiveOpLog,
        LiveOpRemove, LiveOpReplace, LiveOpSet, LiveOpSetValue, LiveOpThread, LiveOpWord,
        LiveTable, LiveTableOp, LiveView, LogEntry, LogSource, Row, Submission, Thread,
        ThreadChange,
    },
};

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

pub(super) fn canvas_shape(canvas: &ComponentCanvas, id: &str) -> Result<(), String> {
    let mut keys = HashSet::new();
    for card in &canvas.cards {
        let mut sources = HashSet::new();
        let mut edges = card.edges.iter().flatten();
        if !edges.all(|edge| sources.insert(edge.from.as_str())) {
            return Err(format!(
                "node {id}: more than one arrow starts at the same item"
            ));
        }
        if !keys.insert(card.id.as_str()) {
            return Err(format!("node {id}: repeated canvas card {}", card.id));
        }
    }
    let mut selected = canvas.selected_ids.iter().flatten();
    if !selected.all(|id| keys.contains(id.as_str())) {
        return Err(format!(
            "node {id}: a selected id names no card of the canvas"
        ));
    }
    let mut threads = canvas.threads.iter().flatten();
    if !threads.all(|thread| keys.insert(&thread.id)) {
        return Err(format!(
            "node {id}: a canvas thread id also names a card or thread"
        ));
    }
    Ok(())
}

/// A stored view passes the checks that a new one passes.
pub(super) fn stored_ok(view: &LiveView) -> bool {
    let mut ids = HashSet::new();
    let mut nodes = view.nodes.iter();
    nodes.all(|node| shape(node, &mut ids).is_ok() && Shape::Component.fits(&json!(node)))
}

pub(super) fn normalize_nodes(
    nodes: Vec<Value>,
    is_live: bool,
) -> Result<Vec<Component>, ApiError> {
    if nodes.is_empty() {
        return Err(invalid_view(":nodes must not be empty"));
    }
    declared::nodes(nodes, is_live).map_err(invalid_view)
}

/// One change of the node `id`.
struct NodeChange<'a> {
    node: &'a mut Component,
    id: &'a str,
    verb: LiveOpWord,
}

impl NodeChange<'_> {
    fn kind(&self) -> &'static str {
        self.node.word().wire()
    }

    fn fields(&self) -> Option<&'static Fields> {
        component_fields(self.kind())
    }

    /// The contract names the types of nodes that take the operation, and their keys.
    fn takes(&self, mut given: impl Iterator<Item = &'static str>) -> Result<(), String> {
        let Self { id, .. } = self;
        let (name, kind) = (self.verb.wire(), self.kind());
        let Some(known) = patch_targets(self.verb, kind) else {
            return Err(format!("node {id}: {name} does not apply to a {kind} node"));
        };
        match given.find(|key| !known.iter().any(|known| known == key)) {
            Some(key) => Err(format!(
                "node {id}: {name} does not take {key} on a {kind} node"
            )),
            None => Ok(()),
        }
    }

    /// The changed node still keeps its rules. `is_ok` tells about the changed fields.
    fn done(&self, is_ok: bool) -> Result<(), String> {
        if let Component::Canvas(canvas) = &*self.node {
            canvas_shape(canvas, self.id)?;
        }
        if is_ok {
            return Ok(());
        }
        let Self { id, .. } = self;
        let kind = self.kind();
        Err(format!("node {id}: patch makes an invalid {kind} node"))
    }

    fn set(self, op: &mut LiveOpSet) -> Result<(), String> {
        self.takes(op.given())?;
        if matches!(self.node, Component::Canvas(_)) {
            items::trim_ids(&mut op.focus);
            items::trim_ids(op.selected_ids.iter_mut().flatten());
        }
        self.node.set(op);
        let mut given = fields_of(&*op);
        given.shift_remove("node_id");
        // Blank text clears the detail of a status.
        if op
            .detail
            .as_deref()
            .is_some_and(|text| nonblank(text).is_none())
            && let Component::Status(status) = &mut *self.node
        {
            status.detail = None;
            given.shift_remove("detail");
        }
        let fields = self.fields();
        self.done(fields.is_some_and(|fields| fields.fit(&given)))?;
        // Without selection there is nothing selected. An empty list that comes along stays.
        if op.is_selectable == Some(false)
            && let Component::Canvas(canvas) = self.node
        {
            let is_given = op.selected_ids.is_some();
            let selected = &mut canvas.selected_ids;
            selected.take_if(|ids| !is_given || !ids.is_empty());
        }
        Ok(())
    }

    fn set_value(self, op: &LiveOpSetValue) -> Result<(), String> {
        self.takes(iter::once("value"))?;
        if self.node.is_private() {
            return Err("a patch cannot put a secret in the public View".into());
        }
        self.node.set_value(op.value.clone());
        // The type of the value depends on the other fields.
        self.done(Shape::Component.fits(&json!(self.node)))
    }

    /// Put `thread` into the list of a diff or a canvas, or in place of the one of a thread node.
    fn put_thread(self, thread: &Thread) -> Result<(), String> {
        let fields = self.fields();
        let is_ok = if let Component::Thread(node) = &mut *self.node {
            if thread.id != node.id {
                return Err("a thread patch needs the node id and its messages".into());
            }
            node.anchor.clone_from(&thread.anchor);
            node.messages.clone_from(&thread.messages);
            node.draft.clone_from(&thread.draft);
            node.is_resolved = thread.is_resolved;
            fields.is_some_and(|fields| fields.fit(&fields_of(thread)))
        } else if let Some(threads) = items::threads_of(self.node) {
            let threads = threads.get_or_insert_default();
            items::put_items(threads, std::slice::from_ref(thread));
            let rule = fields.and_then(|fields| fields.get("threads"));
            rule.is_some_and(|rule| rule.holds(threads.len()) && rule.item_fits(&json!(thread)))
        } else {
            return Err(self.no_threads());
        };
        self.done(is_ok)
    }

    fn no_threads(&self) -> String {
        let (id, kind) = (self.id, self.kind());
        format!("node {id}: thread does not apply to a {kind} node")
    }

    fn append(self, op: &mut LiveOpAppend) -> Result<(), String> {
        self.takes(op.given())?;
        if matches!(self.node, Component::Canvas(_)) {
            items::trim_cards(op.cards.as_deref_mut().unwrap_or_default());
        }
        if op.lines.is_none() && matches!(self.node, Component::Log(_)) {
            return Err("append needs lines".into());
        }
        let fields = self.fields();
        let is_ok = items::append(self.node, op, fields);
        self.done(is_ok)
    }

    fn replace(self, op: &LiveOpReplace) -> Result<(), String> {
        self.takes(iter::once("rows"))?;
        let fields = self.fields();
        let is_ok = items::replace(self.node, op, fields);
        self.done(is_ok)
    }

    fn remove(self, op: &mut LiveOpRemove) -> Result<(), String> {
        self.takes(iter::once("item_ids"))?;
        if matches!(self.node, Component::Canvas(_)) {
            items::trim_ids(&mut op.item_ids);
        }
        items::remove(self.node, &op.item_ids);
        self.done(true)
    }

    fn clear(self) -> Result<(), String> {
        self.takes(iter::empty())?;
        items::clear(self.node);
        self.done(true)
    }

    /// The thread that a client gets, after the change `sent` of its owner.
    fn changed_thread(&self, mut sent: ThreadChange) -> Result<Thread, String> {
        let node = &*self.node;
        if !node.word().has_threads() {
            return Err(self.no_threads());
        }
        if matches!(node, Component::Canvas(_)) {
            items::trim_ids([&mut sent.id]);
            items::trim_ids(&mut sent.item_id);
        }
        let threads = node.all_threads();
        let before = threads.iter().find(|thread| thread.id == sent.id);
        let Some(messages) = sent.messages else {
            return Ok(Thread {
                is_resolved: sent.is_resolved,
                ..before.ok_or("no such thread")?.clone()
            });
        };
        let mut thread = Thread {
            anchor: sent.anchor,
            item_id: sent.item_id,
            is_resolved: sent.is_resolved,
            ..Thread::new(sent.id, messages)
        };
        // A stored message keeps its text, and the draft of the person stays: an owner never writes
        // one.
        if let Some(before) = before {
            for message in &mut thread.messages {
                let mut stored = before.messages.iter();
                if let Some(stored) = stored.find(|stored| stored.id == message.id) {
                    message.clone_from(stored);
                }
            }
            thread.anchor = thread.anchor.or_else(|| before.anchor.clone());
            thread.item_id = thread.item_id.or_else(|| before.item_id.clone());
            thread.is_resolved = thread.is_resolved.or(before.is_resolved);
            thread.draft.clone_from(&before.draft);
        }
        Ok(thread)
    }
}

/// What the operations of one patch do to a view.
struct Patched {
    view: LiveView,
    now: u64,
    /// Whole tables that the gateway sends after the operations of the owner.
    tables: Vec<LiveTable>,
}

/// Apply `ops` to `view`. A client gets each operation with the defaults of its nodes and the
/// numbers of its rows.
pub(super) fn apply(
    view: LiveView,
    ops: Vec<Op>,
    seq: u64,
    now: u64,
) -> Result<(LiveView, Vec<ClientOp>), ApiError> {
    if ops.is_empty() {
        return Err(invalid_patch("ops must not be empty"));
    }
    let tables = Vec::new();
    let mut patched = Patched { view, now, tables };
    let mut sent = Vec::with_capacity(ops.len());
    for op in ops {
        let op = patched.apply(op).map_err(invalid_patch)?;
        sent.push(ClientOp::LiveOp(op.into()));
    }
    let Patched {
        mut view, tables, ..
    } = patched;
    distinct(&view.nodes, &mut HashSet::new()).map_err(invalid_patch)?;
    check_logic(&mut view).map_err(invalid_patch)?;
    let tables = tables.into_iter().map(|table| table.into());
    sent.extend(tables.map(ClientOp::LiveTable));
    view.seq = seq;
    Ok((view, sent))
}

impl Patched {
    fn apply(&mut self, op: Op) -> Result<LiveOp, String> {
        match op {
            Op::NewNode { node, after } => self.declare(node, after),
            Op::Thread { node_id, thread } => {
                let node = self.node(&node_id, LiveOpWord::Thread)?;
                node.put_thread(&thread)?;
                let thread = thread.into();
                Ok(LiveOp::Thread(LiveOpThread { node_id, thread }.into()))
            }
            Op::Live(mut op) => {
                self.change(&mut op)?;
                Ok(op)
            }
        }
    }

    fn declare(&mut self, node: Value, after: Nullable<String>) -> Result<LiveOp, String> {
        let mut nodes = declared::nodes(vec![node], true)?;
        let node = nodes.pop().ok_or(declared::NO_ID)?;
        self.insert(node.clone(), after.value())?;
        let op = LiveOpAddNode {
            node_spec: node,
            after,
        };
        Ok(LiveOp::AddNode(op.into()))
    }

    fn insert(&mut self, node: Component, after: Option<&String>) -> Result<(), String> {
        let nodes = &mut self.view.nodes;
        let Some(after) = after else {
            nodes.push(node);
            return Ok(());
        };
        let place = locate(nodes, after);
        let (nodes, at) = place.ok_or_else(|| format!("after node {after} is not in this View"))?;
        nodes.insert(at.saturating_add(1), node);
        Ok(())
    }

    fn node<'a>(&'a mut self, id: &'a str, verb: LiveOpWord) -> Result<NodeChange<'a>, String> {
        let node = find_mut(&mut self.view.nodes, id).ok_or_else(|| no_node(id))?;
        Ok(NodeChange { node, id, verb })
    }

    fn change(&mut self, op: &mut LiveOp) -> Result<(), String> {
        let verb = op.word();
        match op {
            LiveOp::Set(op) => {
                let id = op.node_id.clone();
                self.node(&id, verb)?.set(op)?;
            }
            LiveOp::SetValue(op) => self.node(&op.node_id, verb)?.set_value(op)?,
            LiveOp::Append(op) => {
                let id = op.node_id.clone();
                self.node(&id, verb)?.append(op)?;
                self.count(&id, op.rows.as_deref_mut().unwrap_or_default());
            }
            LiveOp::Replace(op) => {
                self.node(&op.node_id, verb)?.replace(op)?;
                self.count(&op.node_id, &mut op.rows);
            }
            LiveOp::Remove(op) => {
                let id = op.node_id.clone();
                self.node(&id, verb)?.remove(op)?;
                self.count(&id, &mut []);
            }
            LiveOp::Clear(op) => {
                self.node(&op.node_id, verb)?.clear()?;
                self.count(&op.node_id, &mut []);
            }
            LiveOp::Thread(op) => {
                let node = self.node(&op.node_id, verb)?;
                let thread = node.changed_thread(op.thread.clone())?;
                node.put_thread(&thread)?;
                op.thread = thread.into();
            }
            LiveOp::AddNode(op) => self.insert(op.node_spec.clone(), op.after.value())?,
            LiveOp::RemoveNode(op) => {
                if let Some((nodes, at)) = locate(&mut self.view.nodes, &op.node_id) {
                    nodes.remove(at);
                }
            }
            LiveOp::Shortcuts(op) => self.view.shortcuts = Some(op.shortcuts.clone()),
            LiveOp::Submission(op) => {
                let rows = &mut self.app()?.submissions;
                put_receipt(rows.get_or_insert_default(), &op.submission);
            }
            LiveOp::AgentNote(op) => {
                self.app()?.agent_note = nonblank(&op.text).map(str::to_owned);
            }
            LiveOp::Log(op) => {
                let now = self.now;
                write_log(self.app()?.log.get_or_insert_default(), op, now);
            }
        }
        Ok(())
    }

    /// The view of an operation that only an app takes.
    fn app(&mut self) -> Result<&mut LiveView, String> {
        if self.view.is_app() {
            Ok(&mut self.view)
        } else {
            Err("this operation needs an app".into())
        }
    }

    /// Give the table `id` its numbers after a change of its rows, and `rows` of the operation
    /// the same ones. When other columns are numeric now, each row changed: the clients then get
    /// the whole table.
    fn count(&mut self, id: &str, rows: &mut [Row]) {
        let Some(Component::Table(table)) = find_mut(&mut self.view.nodes, id) else {
            return;
        };
        if table::numbers(table) {
            self.tables.push(LiveTable {
                op: LiveTableOp::Set,
                node_id: id.to_owned(),
                columns: table.columns.clone(),
                rows: table.rows.clone(),
            });
        } else {
            table::copy_numbers(table, rows);
        }
    }
}

fn no_node(id: &str) -> String {
    format!("node {id} is not in this View")
}

fn check_logic(view: &mut LiveView) -> Result<(), String> {
    let state = view.state.take().map(Value::Object);
    let checked = logic::check(state.as_ref(), &view.nodes);
    if let Some(Value::Object(state)) = state {
        view.state = Some(state);
    }
    checked
}

/// True when `view` keeps the bounds of the contract. Its nodes passed their check before.
pub(super) fn is_live_view(view: &mut LiveView) -> bool {
    let nodes = std::mem::take(&mut view.nodes);
    let mut head = fields_of(&*view);
    head.shift_remove("nodes");
    view.nodes = nodes;
    let fields = Shape::LiveView.form().map(|form| form.fields());
    fields.is_some_and(|fields| {
        let nodes = fields.get("nodes");
        nodes.is_some_and(|rule| rule.holds(view.nodes.len())) && fields.fit(&head)
    })
}

fn put_receipt(rows: &mut Vec<Submission>, new: &Submission) {
    match rows.iter_mut().find(|row| row.id == new.id) {
        Some(row) => row.clone_from(new),
        None => rows.push(new.clone()),
    }
}

fn write_log(entries: &mut Vec<LogEntry>, line: &LiveOpLog, now: u64) {
    let seq = entries
        .last()
        .map_or(0, |entry| entry.seq)
        .saturating_add(1);
    let message = line.message.clone();
    let mut entry = LogEntry::new(seq, now, line.level, LogSource::App, message);
    entry.detail.clone_from(&line.detail);
    entries.push(entry);
}
