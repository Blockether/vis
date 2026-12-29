//! The whole text of the log nodes. A picture has only the last lines of each.

use super::{Entry, ViewRecord, items};
use std::{collections::BTreeMap, sync::Arc};
use vis_contract::view::{ClientOp, Component, LiveOp, Tone, ViewLog};

pub(super) type Logs = BTreeMap<String, Vec<(String, Option<Tone>)>>;

/// Keep the lines that `ops` added to the view of `row`, and cut its log nodes.
pub(super) fn capture(row: &mut ViewRecord, ops: &[ClientOp]) {
    let ViewRecord { view, logs, .. } = row;
    for op in ops {
        let ClientOp::LiveOp(op) = op else {
            continue;
        };
        if let LiveOp::RemoveNode(op) = &**op {
            logs.remove(&op.node_id);
        } else if let LiveOp::Clear(op) = &**op {
            if let Some(log) = logs.get_mut(&op.node_id) {
                log.clear();
            }
        } else if let LiveOp::Append(op) = &**op
            && let Some(lines) = &op.lines
        {
            let new = lines.iter().map(|line| (line.clone(), op.tone));
            logs.entry(op.node_id.clone()).or_default().extend(new);
        }
    }
    cut(&mut Arc::make_mut(view).nodes, logs);
}

fn cut(nodes: &mut [Component], logs: &mut Logs) {
    for node in nodes {
        if let Component::Log(log) = node {
            if !logs.contains_key(&log.id) {
                let tones = log.line_tones.iter().flatten().copied();
                let tones = tones.chain(std::iter::repeat(None));
                let lines = log.lines.iter().cloned().zip(tones);
                logs.insert(log.id.clone(), lines.collect());
            }
            items::cut(log);
        }
        cut(node.children_mut().map_or(&mut [], Vec::as_mut_slice), logs);
    }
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
