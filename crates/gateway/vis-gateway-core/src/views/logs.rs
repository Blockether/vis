//! The whole text of the log nodes. A picture has only the last lines of each.

use super::{
    Entry, ViewRecord,
    materialize::log_window,
    node::{Kind, Node, children_mut},
    ops::{Op, Verb},
};
use serde_json::Value;
use std::collections::BTreeMap;
use vis_contract::view::{Tone, ViewLog};

pub(super) type Logs = BTreeMap<String, Vec<(String, Option<Tone>)>>;

/// Keep the lines that `ops` added to the view of `row`, and cut its log nodes.
pub(super) fn capture(row: &mut ViewRecord, ops: &[Op]) {
    let ViewRecord { view, logs, .. } = row;
    for op in ops {
        match op {
            Op::RemoveNode(id) => {
                logs.remove(id);
            }
            Op::Node(op) if op.verb == Verb::Clear => {
                if let Some(log) = logs.get_mut(&op.node_id) {
                    log.clear();
                }
            }
            Op::Node(op) if op.verb == Verb::Append => {
                if let Some(lines) = op.lines() {
                    let new = lines.iter().map(|line| (line, op.tone()));
                    logs.entry(op.node_id.clone())
                        .or_default()
                        .extend(rows(new));
                }
            }
            Op::Node(_)
            | Op::Thread(_)
            | Op::AddNode { .. }
            | Op::Submission(_)
            | Op::Shortcuts(_)
            | Op::AgentNote(_)
            | Op::Log(_) => {}
        }
    }
    cut(&mut view.nodes, logs);
}

fn cut(nodes: &mut [Value], logs: &mut Logs) {
    for node in nodes {
        let reader = Node::new(node);
        if reader.kind() == Kind::Log
            && let Some(id) = reader.id()
        {
            if !logs.contains_key(id) {
                let (lines, tones) = reader.log();
                let tones = tones.iter().map(Some).chain(std::iter::repeat(None));
                logs.insert(id.to_owned(), rows(lines.iter().zip(tones)).collect());
            }
            log_window(node);
        }
        if let Some(children) = children_mut(node) {
            cut(children, logs);
        }
    }
}

fn rows<'a>(
    lines: impl Iterator<Item = (&'a Value, Option<&'a Value>)>,
) -> impl Iterator<Item = (String, Option<Tone>)> {
    lines.filter_map(|(line, tone)| {
        let tone = tone.and_then(Value::as_str).and_then(Tone::from_wire);
        Some((line.as_str()?.to_owned(), tone))
    })
}

impl Entry {
    /// The lines of the log `id` with the text `query`: `limit` of them after the first `from`.
    pub(crate) fn log(&self, id: &str, from: u64, limit: u64, query: &str) -> ViewLog {
        let row = self.record.lock();
        let all = row.logs.get(id).map_or(&[][..], Vec::as_slice);
        let mut page = empty_page(id, from, limit, query);
        page.total = all.len() as u64;
        let needle = query.to_lowercase();
        let end = from.saturating_add(limit);
        let mut tones = Vec::new();
        for ((line, tone), number) in all.iter().zip(1..) {
            if !needle.is_empty() && !line.to_lowercase().contains(&needle) {
                continue;
            }
            if (from..end).contains(&page.matched) {
                page.line_numbers.push(number);
                page.lines.push(line.clone());
                tones.push(*tone);
            }
            page.matched = page.matched.saturating_add(1);
        }
        if tones.iter().any(Option::is_some) {
            page.line_tones = Some(tones);
        }
        if let Some([_, next]) = page.page_offsets.as_deref_mut() {
            *next = (end < page.matched).then_some(end);
        }
        page
    }
}

/// A page without lines. Only a search has the offsets of the page before and after it.
pub(crate) fn empty_page(id: &str, from: u64, limit: u64, query: &str) -> ViewLog {
    let mut page = ViewLog::new(id.to_owned(), from, 0, 0, Vec::new(), Vec::new());
    if !query.is_empty() {
        let before = (from != 0).then(|| from.saturating_sub(limit));
        page.page_offsets = Some(vec![before, None]);
    }
    page
}
