//! The local materialization of view data accepted by the gateway.

use serde_json::{Map, Value};
use std::{
    cmp::Ordering,
    collections::{HashMap, HashSet},
};

use super::{expr, schema};

pub fn items(value: &Value) -> &[Value] {
    value.as_array().map(Vec::as_slice).unwrap_or_default()
}

pub fn text(value: &Value) -> &str {
    value.as_str().unwrap_or_default()
}
pub fn flag(value: &Value) -> bool {
    value.as_bool().unwrap_or(false)
}
pub fn count(value: &Value) -> usize {
    value.as_u64().unwrap_or(0) as usize
}

pub fn walk(nodes: &Value) -> impl Iterator<Item = &Value> {
    let mut pending = vec![items(nodes).iter()];
    std::iter::from_fn(move || {
        loop {
            let next = pending.last_mut()?.next();
            if let Some(node) = next {
                let children = items(&node["children"]);
                if !children.is_empty() {
                    pending.push(children.iter());
                }
                return Some(node);
            }
            pending.pop();
        }
    })
}

pub fn node_at<'a>(view: &'a Value, id: &str) -> Option<&'a Value> {
    walk(&view["nodes"]).find(|n| n["id"] == id)
}

fn find_slot<'a>(nodes: &'a mut Value, id: &str) -> Option<(&'a mut Vec<Value>, usize)> {
    let nodes = nodes.as_array_mut()?;
    if let Some(i) = nodes.iter().position(|v| v["id"] == id) {
        return Some((nodes, i));
    }
    for node in nodes.iter_mut() {
        if let Some(found) = node.get_mut("children").and_then(|c| find_slot(c, id)) {
            return Some(found);
        }
    }
    None
}

fn find_node<'a>(root: &'a mut Value, id: &str) -> Option<&'a mut Value> {
    if root["id"] == id {
        return Some(root);
    }
    let (parent, i) = find_slot(root.get_mut("children")?, id)?;
    parent.get_mut(i)
}

pub fn log_total(node: &Value) -> usize {
    node["total_lines"]
        .as_u64()
        .map_or_else(|| items(&node["lines"]).len(), |n| n as usize)
}

fn stamp(node: &mut Value) {
    match text(&node["type"]) {
        "log" if node["total_lines"].is_null() => node["total_lines"] = log_total(node).into(),
        "button" | "card"
            if node["clicks"].is_null()
                && (node["type"] == "button" || flag(&node["is_selectable"])) =>
        {
            node["clicks"] = 0.into()
        }
        _ => {}
    }
    if let Some(children) = node.get_mut("children").and_then(Value::as_array_mut) {
        for child in children {
            stamp(child);
        }
    }
}

pub fn materialize(mut view: Value) -> Value {
    if let Some(nodes) = view.get_mut("nodes").and_then(Value::as_array_mut) {
        for node in nodes {
            stamp(node);
        }
    }
    view
}

pub fn remove_key(object: &mut Value, key: &str) {
    if let Some(map) = object.as_object_mut() {
        map.remove(key);
    }
}

pub fn merge(object: &mut Value, source: &Value, excluded: &[&str]) {
    if let (Some(a), Some(b)) = (object.as_object_mut(), source.as_object()) {
        a.extend(
            b.iter()
                .filter(|(k, _)| !excluded.contains(&k.as_str()))
                .map(|(k, v)| (k.clone(), v.clone())),
        );
    }
}

fn take_array(object: &mut Value, key: &str) -> Vec<Value> {
    object
        .get_mut(key)
        .map(Value::take)
        .and_then(|v| match v {
            Value::Array(a) => Some(a),
            _ => None,
        })
        .unwrap_or_default()
}

fn upsert(existing: &mut Vec<Value>, incoming: &[Value], retains_fields: bool) {
    let mut addresses: HashMap<String, usize> = existing
        .iter()
        .enumerate()
        .map(|(i, v)| (text(&v["id"]).to_owned(), i))
        .collect();
    for item in incoming {
        let id = text(&item["id"]);
        if let Some(&i) = addresses.get(id) {
            if retains_fields {
                merge(&mut existing[i], item, &[]);
            } else {
                existing[i] = item.clone();
            }
        } else {
            addresses.insert(id.to_owned(), existing.len());
            existing.push(item.clone());
        }
    }
}

fn prune_selected(node: &mut Value, key: &str) {
    if node.get("selected_ids").is_some() {
        let mut selected = take_array(node, "selected_ids");
        let held: HashSet<_> = items(&node[key]).iter().map(|v| text(&v["id"])).collect();
        selected.retain(|v| held.contains(text(v)));
        node["selected_ids"] = selected.into();
    }
}

fn remove_threads(node: &mut Value, ids: &HashSet<&str>) {
    if let Some(threads) = node.get_mut("threads").and_then(Value::as_array_mut) {
        threads.retain(|v| !ids.contains(text(&v["id"])));
    }
}

fn apply_thread(node: &mut Value, thread: &Value) {
    let mut next = thread.clone();
    if !next["messages"].is_array() {
        next["messages"] = Value::Array(Vec::new());
    }
    if node["type"] == "thread" {
        for key in ["anchor", "messages", "draft", "is_resolved"] {
            if let Some(value) = next.get(key) {
                node[key] = value.clone();
            } else {
                remove_key(node, key);
            }
        }
    } else {
        let mut threads = take_array(node, "threads");
        upsert(&mut threads, &[next], false);
        node["threads"] = threads.into();
    }
}

fn append(node: &mut Value, op: &Value) {
    if node["type"] == "log" {
        let total = log_total(node);
        let mut lines = take_array(node, "lines");
        let new = items(&op["lines"]);
        if node.get("line_tones").is_some() || op.get("tone").is_some() {
            let mut tones = take_array(node, "line_tones");
            tones.resize(lines.len(), Value::Null);
            tones.resize(lines.len() + new.len(), op["tone"].clone());
            node["line_tones"] = tones.into();
        }
        lines.extend_from_slice(new);
        node["lines"] = lines.into();
        node["total_lines"] = total.saturating_add(new.len()).into();
    } else if let Some(map) = op.as_object() {
        for (k, v) in map.iter().filter(|(_, v)| v.is_array()) {
            let mut existing = take_array(node, k);
            upsert(
                &mut existing,
                items(v),
                matches!(k.as_str(), "groups" | "objects"),
            );
            node[k] = existing.into();
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum PatchError {
    WrongView,
    StaleSequence,
    MissingNode(String),
    MissingAnchor(String),
    InvalidOperation(String),
    InvalidDelta,
}

fn apply_node_op(node: &mut Value, op: &Value) -> Result<(), PatchError> {
    let kind = text(&node["type"]).to_owned();
    let key = schema::item_key(&kind);
    let name = text(&op["op"]);
    match name {
        "set" => {
            merge(node, op, &["op", "node_id"]);
            if op.get("detail").is_some_and(|v| text(v).trim().is_empty()) {
                remove_key(node, "detail");
            }
        }
        "set-value" => {
            let value = &op["value"];
            if value.is_null() {
                remove_key(node, "value");
            } else if kind == "select"
                && flag(&node["is_multiple"])
                && let Some(picked) = value.as_array()
            {
                let ordered: Vec<_> = items(&node["options"])
                    .iter()
                    .map(|option| &option["value"])
                    .filter(|option| picked.contains(option))
                    .cloned()
                    .collect();
                node["value"] = if ordered.len() == picked.len() {
                    ordered.into()
                } else {
                    value.clone()
                };
            } else {
                node["value"] = value.clone();
            }
        }
        "append" => append(node, op),
        "replace" if kind == "table" => {
            let mut rows = Vec::new();
            upsert(&mut rows, items(&op["rows"]), false);
            node["rows"] = rows.into();
            prune_selected(node, "rows");
        }
        "remove" | "clear" => {
            let key = key.ok_or_else(|| PatchError::InvalidOperation(name.to_owned()))?;
            match name {
                "remove" => {
                    let ids: HashSet<_> = items(&op["item_ids"]).iter().map(text).collect();
                    if kind == "diff" {
                        remove_threads(node, &ids);
                    } else {
                        let mut collection = take_array(node, key);
                        collection.retain(|v| !ids.contains(text(&v["id"])));
                        node[key] = collection.into();
                    }
                }
                _ => {
                    node[key] = Value::Array(Vec::new());
                    if kind == "log" {
                        node["total_lines"] = 0.into();
                        remove_key(node, "line_tones");
                    }
                }
            }
            prune_selected(node, key);
        }
        "thread" => apply_thread(node, &op["thread"]),
        _ => return Err(PatchError::InvalidOperation(name.to_owned())),
    }
    Ok(())
}

fn apply_op(view: &mut Value, op: &Value) -> Result<(), PatchError> {
    let nodes = || PatchError::InvalidOperation(text(&op["op"]).to_owned());
    match text(&op["op"]) {
        "add-node" => {
            let mut node = op["node_spec"].clone();
            if !node.is_object() {
                return Err(nodes());
            }
            stamp(&mut node);
            if let Some(after) = op["after"].as_str() {
                let (siblings, i) = find_slot(&mut view["nodes"], after)
                    .ok_or_else(|| PatchError::MissingAnchor(after.to_owned()))?;
                siblings.insert(i + 1, node);
            } else {
                view["nodes"].as_array_mut().ok_or_else(nodes)?.push(node);
            }
        }
        "remove-node" => {
            if let Some((siblings, i)) = find_slot(&mut view["nodes"], text(&op["node_id"])) {
                siblings.remove(i);
            }
        }
        "shortcuts" => {
            if items(&op["shortcuts"]).is_empty() {
                remove_key(view, "shortcuts");
            } else {
                view["shortcuts"] = op["shortcuts"].clone();
            }
        }
        "agent-note" => {
            if text(&op["text"]).trim().is_empty() {
                remove_key(view, "agent_note");
            } else {
                view["agent_note"] = op["text"].clone();
            }
        }
        "submission" => {
            let mut rows = take_array(view, "submissions");
            upsert(&mut rows, std::slice::from_ref(&op["submission"]), false);
            view["submissions"] = rows.into();
        }
        "log" => {
            let mut entries = take_array(view, "log");
            let mut entry = serde_json::json!({"at":0,"source":"app"});
            merge(&mut entry, op, &["op"]);
            entries.push(entry);
            view["log"] = entries.into();
        }
        _ => {
            let id = text(&op["node_id"]);
            let (siblings, i) = find_slot(&mut view["nodes"], id)
                .ok_or_else(|| PatchError::MissingNode(id.to_owned()))?;
            apply_node_op(&mut siblings[i], op)?;
        }
    }
    Ok(())
}

pub fn apply_patch(view: &Value, patch: &Value) -> Result<Value, PatchError> {
    if view["id"] != patch["view_id"] {
        return Err(PatchError::WrongView);
    }
    if count(&patch["seq"]) <= count(&view["seq"]) {
        return Err(PatchError::StaleSequence);
    }
    let mut next = view.clone();
    for op in items(&patch["ops"]) {
        apply_op(&mut next, op)?;
    }
    next["seq"] = patch["seq"].clone();
    Ok(next)
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PatchPosition {
    Held,
    Next,
    Read,
}

pub fn patch_position(view: &Value, first: Option<u64>, last: u64) -> PatchPosition {
    let held = view["seq"].as_u64().unwrap_or(0);
    if last <= held {
        PatchPosition::Held
    } else if first.unwrap_or(last) == held + 1 {
        PatchPosition::Next
    } else {
        PatchPosition::Read
    }
}

fn splice(base: &str, change: &Value) -> Option<String> {
    let base: Vec<_> = base.encode_utf16().collect();
    let hash = base
        .iter()
        .fold(0_i32, |h, &w| h.wrapping_mul(31).wrapping_add(i32::from(w)));
    if change["base_hash"].as_i64()? != i64::from(hash) {
        return None;
    }
    let mut result = Vec::new();
    let mut cursor = 0;
    for edit in items(&change["edits"]) {
        let start = usize::try_from(edit["start"].as_u64()?).ok()?;
        let delete = usize::try_from(edit["delete"].as_u64()?).ok()?;
        result.extend_from_slice(base.get(cursor..start)?);
        result.extend(edit["insert"].as_str()?.encode_utf16());
        cursor = start.checked_add(delete)?;
    }
    result.extend_from_slice(base.get(cursor..)?);
    String::from_utf16(&result).ok()
}

pub fn caught_up(view: &Value, deltas: &[Value]) -> Result<Value, PatchError> {
    let mut next = view.clone();
    for delta in deltas {
        let patch = &delta["patch"];
        let last = patch["seq"].as_u64().ok_or(PatchError::InvalidDelta)?;
        match patch_position(&next, delta["first_seq"].as_u64(), last) {
            PatchPosition::Held => continue,
            PatchPosition::Read => return Err(PatchError::InvalidDelta),
            PatchPosition::Next => {}
        }
        if next["id"] != patch["view_id"] {
            return Err(PatchError::WrongView);
        }
        let base = next.clone();
        for (i, op) in items(&patch["ops"]).iter().enumerate() {
            let mut op = op.clone();
            for change in items(&delta["splices"])
                .iter()
                .filter(|s| s["op_index"].as_u64() == Some(i as u64))
            {
                let key = change["key"].as_str().ok_or(PatchError::InvalidDelta)?;
                let id = change["node_id"]
                    .as_str()
                    .unwrap_or_else(|| text(&op["node_id"]))
                    .to_owned();
                let old = node_at(&next, &id)
                    .or_else(|| node_at(&base, &id))
                    .and_then(|v| v[key].as_str())
                    .ok_or(PatchError::InvalidDelta)?;
                let edited = splice(old, change).ok_or(PatchError::InvalidDelta)?;
                let target = if op["op"] == "add-node" {
                    find_node(&mut op["node_spec"], &id).ok_or(PatchError::InvalidDelta)?
                } else {
                    &mut op
                };
                target[key] = edited.into();
            }
            apply_op(&mut next, &op)?;
        }
        next["seq"] = last.into();
    }
    Ok(next)
}

pub fn fill_log_head(view: &mut Value, id: &str, lines: &[Value], tones: &[Value]) {
    let Some((siblings, i)) = find_slot(&mut view["nodes"], id) else {
        return;
    };
    let node = &mut siblings[i];
    let old_len = items(&node["lines"]).len();
    let extra = log_total(node).saturating_sub(old_len).min(lines.len());
    if node["type"] != "log" || extra == 0 {
        return;
    }
    let from = lines.len() - extra;
    let mut joined = lines[from..].to_vec();
    joined.append(&mut take_array(node, "lines"));
    node["lines"] = joined.into();
    let head: Vec<_> = (from..lines.len())
        .map(|i| tones.get(i).cloned().unwrap_or(Value::Null))
        .collect();
    if node.get("line_tones").is_some() || head.iter().any(|v| !v.is_null()) {
        let mut joined = head;
        let mut tail = take_array(node, "line_tones");
        tail.resize(old_len, Value::Null);
        joined.append(&mut tail);
        node["line_tones"] = joined.into();
    }
}

#[derive(Clone, Copy)]
pub(super) enum SortKey<'a> {
    Number(f64),
    Text(&'a str),
    Missing,
}

impl<'a> SortKey<'a> {
    pub fn typed(value: &'a Value, numeric: bool) -> Self {
        if numeric {
            value.as_f64().map_or(Self::Missing, Self::Number)
        } else {
            value.as_str().map_or(Self::Missing, Self::Text)
        }
    }

    pub fn compare(a: Self, b: Self, descending: bool) -> Ordering {
        let order = match (a, b) {
            (Self::Missing, Self::Missing) => return Ordering::Equal,
            (Self::Missing, _) => return Ordering::Greater,
            (_, Self::Missing) => return Ordering::Less,
            (Self::Number(a), Self::Number(b)) => a.partial_cmp(&b).unwrap_or(Ordering::Equal),
            (Self::Text(a), Self::Text(b)) => expr::utf16_cmp(a, b),
            _ => Ordering::Equal,
        };
        if descending { order.reverse() } else { order }
    }
}

#[derive(Clone, Debug)]
pub(super) struct TableSort {
    pub by: String,
    pub descending: bool,
}

impl TableSort {
    pub fn authored(node: &Value) -> Option<Self> {
        let order = node.get("order")?;
        Some(Self {
            by: order.get("by")?.as_str()?.into(),
            descending: order.get("dir").and_then(Value::as_str) == Some("desc"),
        })
    }

    pub fn column(&self, columns: &[Value]) -> Option<usize> {
        columns
            .iter()
            .position(|col| col.get("id").and_then(Value::as_str) == Some(&self.by))
    }
}

fn table_cell(row: &Value, index: usize) -> &str {
    row.get("cells")
        .and_then(|cells| cells.get(index))
        .and_then(Value::as_str)
        .unwrap_or_default()
}

fn trim_cell(cell: &str) -> &str {
    cell.trim_matches(|c: char| (c.is_whitespace() && c != '\u{85}') || c == '\u{feff}')
}

fn sort_number(cell: &str) -> Option<f64> {
    let mut chars = cell.chars();
    let radix = match (chars.next(), chars.next()) {
        (Some('0'), Some('x' | 'X')) => 16,
        (Some('0'), Some('o' | 'O')) => 8,
        (Some('0'), Some('b' | 'B')) => 2,
        _ => return cell.parse::<f64>().ok().filter(|n| n.is_finite()),
    };
    radix_number(chars.as_str(), radix)
}

/// Round the integer once, with ties to even, like JavaScript's Number().
fn radix_number(digits: &str, radix: u32) -> Option<f64> {
    if digits.is_empty() {
        return None;
    }
    let mut prefix = 0_u64;
    let mut width = 0;
    let mut sticky = false;
    for digit in digits.chars() {
        let digit = digit.to_digit(radix)?;
        for shift in (0..radix.trailing_zeros()).rev() {
            let bit = (digit >> shift) & 1;
            if width == 0 && bit == 0 {
                continue;
            }
            width += 1;
            if width <= f64::MANTISSA_DIGITS + 1 {
                prefix = (prefix << 1) | u64::from(bit);
            } else {
                sticky |= bit != 0;
            }
            if width > f64::MAX_EXP as u32 {
                return None;
            }
        }
    }
    if width <= f64::MANTISSA_DIGITS {
        return Some(prefix as f64);
    }
    let significand = prefix >> 1;
    let round_up = prefix & 1 != 0 && (sticky || significand & 1 != 0);
    let exponent = (width - f64::MANTISSA_DIGITS) as i32;
    let number = (significand + u64::from(round_up)) as f64 * 2_f64.powi(exponent);
    number.is_finite().then_some(number)
}

pub(super) fn ordered_rows<'a>(node: &'a Value, local: Option<&TableSort>) -> Vec<&'a Value> {
    let rows = node.get("rows").map_or(&[] as &[Value], items);
    let authored = TableSort::authored(node);
    let order = local.or(authored.as_ref());
    let columns = node.get("columns").map_or(&[] as &[Value], items);
    let Some((at, order)) = order.and_then(|sort| Some((sort.column(columns)?, sort))) else {
        return if node.get("order").and_then(Value::as_str) == Some("newest-first") {
            rows.iter().rev().collect()
        } else {
            rows.iter().collect()
        };
    };
    let cells = rows.iter().map(|row| table_cell(row, at));
    let numeric = cells
        .clone()
        .map(trim_cell)
        .filter(|cell| !cell.is_empty())
        .all(|cell| sort_number(cell).is_some());
    let mut keyed: Vec<_> = rows
        .iter()
        .zip(cells.map(|cell| {
            let trimmed = trim_cell(cell);
            if trimmed.is_empty() {
                SortKey::Missing
            } else if numeric {
                sort_number(trimmed).map_or(SortKey::Missing, SortKey::Number)
            } else {
                SortKey::Text(cell)
            }
        }))
        .collect();
    keyed.sort_by(|(_, a), (_, b)| SortKey::compare(*a, *b, order.descending));
    keyed.into_iter().map(|(row, _)| row).collect()
}

pub fn input_fields(nodes: &Value) -> Vec<&Value> {
    walk(nodes)
        .filter(|n| schema::is_input(text(&n["type"])))
        .collect()
}

pub type Values = Map<String, Value>;
