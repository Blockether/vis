//! The lists that an operation changes in a node, by the ids of their items.

use super::{materialize::canvas_id, table};
use crate::rules::Fields;
use std::collections::{HashMap, HashSet};
use vis_contract::view::{
    BadgeItem, CanvasCard, ChartSeries, Component, ComponentCanvas, ComponentLog, ComponentScene,
    ComponentTable, Lane, Link, ListItem, LiveOpAppend, LiveOpReplace, Row, SceneMesh, SceneObject,
    SceneObjectChange, Step, TableGroup, Thread,
};

/// One thing in a list of a node.
pub(super) trait Item: Clone {
    fn id(&self) -> &str;
}

macro_rules! items {
    ($($item:ident),*) => {$(
        impl Item for $item {
            fn id(&self) -> &str {
                &self.id
            }
        }
    )*};
}

items!(
    BadgeItem,
    CanvasCard,
    ChartSeries,
    Lane,
    Link,
    ListItem,
    Row,
    SceneMesh,
    SceneObject,
    Step,
    TableGroup,
    Thread
);

/// A list of items, whatever they are.
trait Items {
    fn retain_ids(&mut self, keep: &dyn Fn(&str) -> bool);
}

impl<T: Item> Items for Vec<T> {
    fn retain_ids(&mut self, keep: &dyn Fn(&str) -> bool) {
        self.retain(|item| keep(item.id()));
    }
}

/// The items that an operation adds to `node` and removes from it.
#[expect(
    clippy::wildcard_enum_match_arm,
    reason = "the contract names the nodes that take such an operation"
)]
fn items_of(node: &mut Component) -> Option<&mut dyn Items> {
    Some(match node {
        Component::Steps(node) => &mut node.steps,
        Component::Timeline(node) => &mut node.lanes,
        Component::Badge(node) => &mut node.badges,
        Component::List(node) => &mut node.items,
        Component::Chart(node) => &mut node.series,
        Component::Table(node) => &mut node.rows,
        Component::Link(node) => &mut node.links,
        Component::Scene(node) => &mut node.objects,
        Component::Canvas(node) => &mut node.cards,
        _ => return None,
    })
}

/// Put each of `items` in the place of the one with its id, or at the end.
pub(super) fn put_items<T: Item>(rows: &mut Vec<T>, items: &[T]) {
    // The last one with an id wins, at the place of the first one.
    let mut places = HashMap::with_capacity(items.len());
    let mut new: Vec<Option<&T>> = Vec::with_capacity(items.len());
    for item in items {
        let place = *places.entry(item.id()).or_insert(new.len());
        if let Some(earlier) = new.get_mut(place) {
            *earlier = Some(item);
        } else {
            new.push(Some(item));
        }
    }
    for row in &mut *rows {
        if places.is_empty() {
            break;
        }
        let place = places.remove(row.id());
        if let Some(item) = place.and_then(|place| new.get_mut(place)?.take()) {
            row.clone_from(item);
        }
    }
    rows.extend(new.into_iter().flatten().cloned());
}

/// An operation gives only the changed fields of a group.
fn merge_groups(groups: &mut Vec<TableGroup>, changes: &[TableGroup]) {
    for change in changes {
        match groups.iter_mut().find(|group| group.id == change.id) {
            Some(group) => group.merge(change),
            None => groups.push(change.clone()),
        }
    }
}

/// The same for an object. `None` when a new one lacks a field.
fn merge_objects(objects: &mut Vec<SceneObject>, changes: &[SceneObjectChange]) -> Option<()> {
    for change in changes {
        match objects.iter_mut().find(|object| object.id == change.id) {
            Some(object) => object.merge(change),
            None => objects.push(change.whole()?),
        }
    }
    Some(())
}

/// The bounds of the lists of one type of node.
struct Bounds(Option<&'static Fields>);

impl Bounds {
    /// Put `items` into `rows`. False when the list is then too long.
    fn put<T: Item>(&self, name: &str, rows: &mut Vec<T>, items: Option<&[T]>) -> bool {
        put_items(rows, items.unwrap_or_default());
        self.hold(name, rows.len())
    }

    fn hold(&self, name: &str, count: usize) -> bool {
        let rule = self.0.and_then(|fields| fields.get(name));
        rule.is_none_or(|rule| rule.holds(count))
    }

    fn append_table(&self, node: &mut ComponentTable, op: &LiveOpAppend) -> bool {
        if let Some(changes) = &op.groups {
            let groups = node.groups.get_or_insert_default();
            merge_groups(groups, changes);
            if !self.hold("groups", groups.len()) {
                return false;
            }
        }
        self.put("rows", &mut node.rows, op.rows.as_deref())
    }

    fn append_scene(&self, node: &mut ComponentScene, op: &LiveOpAppend) -> bool {
        let changes = op.objects.as_deref().unwrap_or_default();
        merge_objects(&mut node.objects, changes).is_some()
            && self.hold("objects", node.objects.len())
            && self.put("meshes", &mut node.meshes, op.meshes.as_deref())
    }
}

/// Add the items of `op` to `node`. False when the node then breaks its type.
#[expect(
    clippy::wildcard_enum_match_arm,
    reason = "the contract names the nodes that take the operation"
)]
pub(super) fn append(
    node: &mut Component,
    op: &LiveOpAppend,
    fields: Option<&'static Fields>,
) -> bool {
    let to = Bounds(fields);
    match node {
        Component::Steps(node) => to.put("steps", &mut node.steps, op.steps.as_deref()),
        Component::Timeline(node) => to.put("lanes", &mut node.lanes, op.lanes.as_deref()),
        Component::Badge(node) => to.put("badges", &mut node.badges, op.badges.as_deref()),
        Component::List(node) => to.put("items", &mut node.items, op.items.as_deref()),
        Component::Chart(node) => to.put("series", &mut node.series, op.series.as_deref()),
        Component::Link(node) => to.put("links", &mut node.links, op.links.as_deref()),
        Component::Canvas(node) => to.put("cards", &mut node.cards, op.cards.as_deref()),
        Component::Table(node) => to.append_table(node, op),
        Component::Scene(node) => to.append_scene(node, op),
        Component::Log(node) => {
            append_lines(node, op);
            true
        }
        _ => true,
    }
}

fn append_lines(log: &mut ComponentLog, op: &LiveOpAppend) {
    let new = op.lines.as_deref().unwrap_or_default();
    let shown = log.lines.len();
    let total = log.total_lines.unwrap_or(shown as u64);
    if op.tone.is_some() || log.line_tones.is_some() {
        let tones = log.line_tones.get_or_insert_default();
        tones.resize(shown, None);
        tones.resize(shown.saturating_add(new.len()), op.tone);
    }
    log.lines.extend_from_slice(new);
    log.total_lines = Some(total.saturating_add(new.len() as u64));
    cut(log);
}

/// Keep only the last lines of a log.
pub(super) fn cut(log: &mut ComponentLog) {
    let size = usize::try_from(log.window_lines).unwrap_or(usize::MAX);
    log.lines.drain(..log.lines.len().saturating_sub(size));
    if let Some(tones) = &mut log.line_tones {
        tones.drain(..tones.len().saturating_sub(size));
    }
}

/// The threads that a node holds.
pub(super) fn threads_of(node: &mut Component) -> Option<&mut Option<Vec<Thread>>> {
    if let Component::Diff(diff) = node {
        Some(&mut diff.threads)
    } else if let Component::Canvas(canvas) = node {
        Some(&mut canvas.threads)
    } else {
        None
    }
}

/// Remove the items and the threads `ids`. A removed card takes its threads along.
pub(super) fn remove(node: &mut Component, ids: &[String]) {
    let gone: HashSet<&str> = ids.iter().map(String::as_str).collect();
    let is_kept = |id: &str| !gone.contains(id);
    if let Some(items) = items_of(node) {
        items.retain_ids(&is_kept);
    }
    for threads in threads_of(node).into_iter().flatten() {
        threads
            .retain(|thread| is_kept(&thread.id) && thread.item_id.as_deref().is_none_or(is_kept));
    }
    prune(node);
}

/// Empty the list of `node`.
pub(super) fn clear(node: &mut Component) {
    if let Some(items) = items_of(node) {
        items.retain_ids(&|_| false);
    }
    if let Component::Log(log) = node {
        log.lines.clear();
        log.line_tones = None;
        log.total_lines = Some(0);
    } else if let Component::Canvas(canvas) = node {
        canvas.threads.iter_mut().for_each(Vec::clear);
    }
    prune(node);
}

/// Give a table other rows. False when they are too many.
pub(super) fn replace(
    node: &mut Component,
    op: &LiveOpReplace,
    fields: Option<&'static Fields>,
) -> bool {
    let Component::Table(table) = node else {
        return true;
    };
    table.rows.clear();
    let is_ok = Bounds(fields).put("rows", &mut table.rows, Some(&op.rows));
    prune(node);
    is_ok
}

/// Keep only the selected ids that name an item.
fn prune(node: &mut Component) {
    fn keep(selected: &mut Option<Vec<String>>, items: &[impl Item]) {
        if let Some(selected) = selected.as_mut().filter(|ids| !ids.is_empty()) {
            let ids: HashSet<&str> = items.iter().map(Item::id).collect();
            selected.retain(|id| ids.contains(id.as_str()));
        }
    }
    if let Component::Table(table) = node {
        keep(&mut table.selected_ids, &table.rows);
    } else if let Component::Canvas(canvas) = node {
        keep(&mut canvas.selected_ids, &canvas.cards);
    }
}

fn trim(id: &mut String) {
    let canonical = canvas_id(id);
    if canonical.len() != id.len() {
        *id = canonical.to_owned();
    }
}

pub(super) fn trim_ids<'a>(ids: impl IntoIterator<Item = &'a mut String>) {
    ids.into_iter().for_each(trim);
}

pub(super) fn trim_cards(cards: &mut [CanvasCard]) {
    for card in cards {
        trim(&mut card.id);
        trim_ids(&mut card.parent);
        trim_ids(card.edges.iter_mut().flatten().map(|edge| &mut edge.from));
    }
}

/// The ids of a canvas, as it keeps them.
pub(super) fn trim_canvas(canvas: &mut ComponentCanvas) {
    trim_ids(&mut canvas.focus);
    trim_ids(canvas.selected_ids.iter_mut().flatten());
    trim_cards(&mut canvas.cards);
    for thread in canvas.threads.iter_mut().flatten() {
        trim(&mut thread.id);
        trim_ids(&mut thread.item_id);
    }
}

/// What the gateway adds to a node that its owner declared.
pub(super) fn complete(node: &mut Component) {
    if let Component::Button(button) = node {
        button.clicks.get_or_insert(0);
    } else if let Component::Card(card) = node {
        if card.is_selectable == Some(true) {
            card.clicks.get_or_insert(0);
        }
    } else if let Component::Log(log) = node {
        log.total_lines.get_or_insert(log.lines.len() as u64);
    } else if let Component::Table(table) = node {
        table::numbers(table);
    }
    for child in node.children_mut().into_iter().flatten() {
        complete(child);
    }
}
