use super::{
    Draft,
    iteration::{array, string},
};
use serde_json::{Value, json};
use std::collections::{BTreeMap, BTreeSet, VecDeque};

const RETRACTION_LIMIT: usize = 32;
const DUPLICATE_WINDOW_MS: u64 = 750;
const UNDO_MS: u64 = 8000;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Delivery {
    #[default]
    TurnEnd,
    NextIteration,
}

impl Delivery {
    pub fn from_wire(value: &Value) -> Option<Self> {
        match value.as_str()? {
            "turn_end" => Some(Self::TurnEnd),
            "next_iteration" => Some(Self::NextIteration),
            _ => None,
        }
    }

    pub fn wire(self) -> &'static str {
        match self {
            Self::TurnEnd => "turn_end",
            Self::NextIteration => "next_iteration",
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct QueueRow {
    pub turn_id: Option<String>,
    pub client_id: Option<String>,
    pub draft: Draft,
    pub preview: Option<String>,
    /// File names from the byte-free `attachment_previews` chips.
    pub chips: Vec<String>,
    pub delivery: Delivery,
    pub owned: bool,
    pub awaiting_ack: bool,
    pub created_ms: Option<u64>,
    pub command: bool,
}

impl QueueRow {
    pub fn from_wire(row: &Value) -> Self {
        Self {
            turn_id: string(&row["turn_id"]).or_else(|| string(&row["id"])),
            client_id: string(&row["idempotency_key"]),
            draft: Draft {
                text: row["request"].as_str().unwrap_or_default().into(),
                attachments: array(&row["attachments"]),
                ..Draft::default()
            },
            preview: string(&row["request_preview"]).or_else(|| string(&row["display_request"])),
            chips: array(&row["attachment_previews"])
                .iter()
                .map(|chip| string(&chip["filename"]).unwrap_or_else(|| "image".into()))
                .collect(),
            delivery: Delivery::from_wire(&row["deliver"]).unwrap_or_default(),
            created_ms: row["created_at"].as_u64(),
            command: row["request_kind"] == "slash",
            ..Self::default()
        }
    }

    pub fn key(&self) -> Option<&str> {
        self.turn_id.as_deref().or(self.client_id.as_deref())
    }
    /// The attachment names that the tray shows when the row has no text.
    pub fn attachment_names(&self) -> Vec<String> {
        if !self.chips.is_empty() {
            return self.chips.clone();
        }
        self.draft
            .attachments
            .iter()
            .filter_map(|a| a["filename"].as_str().map(str::to_owned))
            .collect()
    }
    /// True when the row shows images that this client holds no bytes for.
    pub fn needs_bytes(&self) -> bool {
        !self.chips.is_empty()
            && !self
                .draft
                .attachments
                .iter()
                .any(|a| a["base64"].as_str().is_some_and(|b| !b.is_empty()))
    }
    pub fn markable(&self) -> bool {
        let request = self.draft.text.trim_start();
        let slash = request
            .strip_prefix('/')
            .is_some_and(|s| s.starts_with(|c: char| c.is_ascii_alphabetic()));
        let bang = request
            .strip_prefix('!')
            .is_some_and(|s| !s.trim().is_empty());
        self.turn_id.is_some() && !self.awaiting_ack && !self.command && !slash && !bang
    }
    pub fn matches(&self, turn_id: Option<&str>, client_id: Option<&str>) -> bool {
        turn_id.is_some_and(|id| self.turn_id.as_deref() == Some(id))
            || client_id.is_some_and(|id| self.client_id.as_deref() == Some(id))
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum QueueMsg {
    SelectNewest,
    FocusBy(isize),
    FocusIndex(usize),
    ToggleSelection,
    Unfocus,
    Edit(Option<usize>),
    EditSelected,
    DeleteSelected {
        now_ms: u64,
    },
    Undo {
        now_ms: u64,
        client_id: String,
    },
    MoveSelected(isize),
    ToggleDelivery(Option<usize>),
    ToggleDeliveryFor(String),
    DeliverSelected(Delivery),
    SetFocusedDelivery(Delivery),
    SendNow,
    Resume,
    /// Focus the queue at one row, from a click on the row.
    FocusAt(usize),
    /// Edit one row by its key, from the row's mouse control.
    EditRow(String),
    /// Remove one row by its key, from the row's mouse control.
    RemoveRow {
        key: String,
        now_ms: u64,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub enum QueueCommand {
    Delete(String),
    /// Edit a row that another device queued with images: read the bytes from the
    /// gateway first, then delete the row, as Companion does. Without the bytes the
    /// composer gets the text of the message and loses its pictures.
    FetchThenDelete(String),
    Move {
        turn_id: String,
        position: usize,
    },
    Deliver {
        turn_id: String,
        delivery: Delivery,
    },
    SendNow,
    Resume,
    Enqueue(Box<QueueRow>),
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct QueueState {
    pub rows: Vec<QueueRow>,
    pub paused: Option<Value>,
    pub focus: Option<usize>,
    selected: BTreeSet<String>,
    retracted: VecDeque<String>,
    owned: VecDeque<String>,
    undo: Option<(u64, Vec<QueueRow>)>,
    moves: VecDeque<Vec<String>>,
    deleted: BTreeMap<String, u64>,
    changed: BTreeMap<String, u64>,
    pub revision: u64,
}

impl QueueState {
    pub(crate) fn reset_mirror(&mut self) {
        for index in (0..self.rows.len()).rev() {
            if self.rows[index].turn_id.is_some() {
                self.remove_index(index);
            }
        }
        self.paused = None;
        self.moves.clear();
        self.changed.clear();
    }

    pub fn can_undo(&self, now: u64) -> bool {
        self.undo_open(now)
    }

    pub fn selected_keys(&self) -> &BTreeSet<String> {
        &self.selected
    }
    pub fn is_retracted(&self, client_id: Option<&str>) -> bool {
        client_id.is_some_and(|id| self.retracted.iter().any(|r| r == id))
    }
    pub fn owns(&self, client_id: Option<&str>) -> bool {
        client_id.is_some_and(|id| self.owned.iter().any(|r| r == id))
    }
    pub fn remember_owner(&mut self, client_id: &str) {
        remember(&mut self.owned, client_id);
    }
    pub fn retract(&mut self, row: &QueueRow) {
        if let Some(id) = row
            .client_id
            .as_deref()
            .filter(|_| row.owned && row.turn_id.is_none())
        {
            remember(&mut self.retracted, id);
        }
    }

    pub fn duplicate(&self, draft: &Draft, now_ms: u64) -> bool {
        self.rows.last().is_some_and(|row| {
            row.owned
                && row.draft == *draft
                && row
                    .created_ms
                    .and_then(|ts| now_ms.checked_sub(ts))
                    .is_some_and(|age| age < DUPLICATE_WINDOW_MS)
        })
    }

    pub fn enqueue_local(&mut self, row: QueueRow) {
        if let Some(id) = row.client_id.as_deref() {
            self.remember_owner(id);
        }
        if let Some(position) = row.draft.queue_edit_position {
            self.rows.insert(position.min(self.rows.len()), row);
        } else {
            self.rows.push(row);
        }
    }

    pub fn upsert(&mut self, wire: &Value) -> Option<QueueCommand> {
        let mut row = QueueRow::from_wire(wire);
        let id = row.turn_id.clone()?;
        if self.is_retracted(row.client_id.as_deref()) {
            return Some(QueueCommand::Delete(id));
        }
        // A late HTTP acknowledgement cannot restore a row already drained by SSE.
        if self.deleted.contains_key(&id) {
            return None;
        }
        self.revision = self.revision.wrapping_add(1);
        self.changed.insert(id.clone(), self.revision);
        if let Some(old) = self
            .rows
            .iter_mut()
            .find(|r| r.matches(Some(&id), row.client_id.as_deref()))
        {
            let placement = old
                .awaiting_ack
                .then_some(old.draft.queue_edit_position)
                .flatten();
            let previous = old.key().map(str::to_owned);
            old.turn_id = row.turn_id.take();
            old.client_id = row.client_id.take().or_else(|| old.client_id.take());
            old.awaiting_ack = false;
            if wire["request"].is_string() && !(old.owned && !old.draft.pastes.is_empty()) {
                old.draft.text = row.draft.text;
            }
            if !row.draft.attachments.is_empty() && old.draft.attachments.is_empty() {
                old.draft.attachments = row.draft.attachments;
            }
            if let Some(value) = row.preview {
                old.preview = Some(value);
            }
            if !row.chips.is_empty() {
                old.chips = row.chips;
            }
            if wire["deliver"].is_string() {
                old.delivery = row.delivery;
            }
            old.created_ms = old.created_ms.or(row.created_ms);
            old.command |= row.command;
            if let Some(previous) = previous
                && old.key() != Some(&previous)
                && self.selected.remove(&previous)
                && let Some(key) = old.key()
            {
                self.selected.insert(key.into());
            }
            return placement.map(|position| QueueCommand::Move {
                turn_id: id,
                position,
            });
        }
        row.owned = self.owns(row.client_id.as_deref());
        self.rows.push(row);
        None
    }

    pub fn remove(&mut self, turn_id: &str) -> Option<QueueRow> {
        self.revision = self.revision.wrapping_add(1);
        self.deleted.insert(turn_id.into(), self.revision);
        self.changed.remove(turn_id);
        // Keep enough tombstones to cover a late read without keeping turn history here.
        if self.deleted.len() > 1024
            && let Some(id) = self
                .deleted
                .iter()
                .min_by_key(|(_, rev)| *rev)
                .map(|(id, _)| id.clone())
        {
            self.deleted.remove(&id);
        }
        let index = self
            .rows
            .iter()
            .position(|row| row.turn_id.as_deref() == Some(turn_id))?;
        Some(self.remove_index(index))
    }

    fn remove_index(&mut self, index: usize) -> QueueRow {
        let row = self.rows.remove(index);
        if let Some(key) = row.key() {
            self.selected.remove(key);
        }
        if let Some(focus) = self.focus {
            self.focus = Some(if index < focus {
                focus - 1
            } else {
                focus.min(self.rows.len().saturating_sub(1))
            });
        }
        row
    }

    pub fn remove_client(&mut self, client_id: &str) -> Option<QueueRow> {
        let index = self
            .rows
            .iter()
            .position(|row| row.client_id.as_deref() == Some(client_id))?;
        Some(self.remove_index(index))
    }

    pub fn remove_for_start(&mut self, turn_id: &str, client_id: Option<&str>) -> Option<QueueRow> {
        self.remove(turn_id)
            .or_else(|| self.remove_client(client_id?))
    }

    pub fn repair(&mut self, rows: &[Value], baseline: u64) -> Vec<QueueCommand> {
        let mut commands = Vec::new();
        let ids: Vec<_> = rows
            .iter()
            .filter_map(|row| string(&row["turn_id"]).or_else(|| string(&row["id"])))
            .collect();
        let known: BTreeSet<_> = ids.iter().map(String::as_str).collect();
        let stale: Vec<_> = self
            .rows
            .iter()
            .filter_map(|r| r.turn_id.as_deref())
            .filter(|id| {
                !known.contains(id) && self.changed.get(*id).copied().unwrap_or(0) <= baseline
            })
            .map(str::to_owned)
            .collect();
        let reorder = self.revision == baseline;
        for id in stale {
            self.remove(&id);
        }
        for (row, id) in rows.iter().filter_map(|row| {
            let id = row["turn_id"].as_str().or_else(|| row["id"].as_str())?;
            Some((row, id))
        }) {
            if self.changed.get(id).is_some_and(|rev| *rev > baseline)
                || self.deleted.contains_key(id)
            {
                continue;
            }
            if let Some(command) = self.upsert(row) {
                commands.push(command);
            }
        }
        if reorder {
            self.apply_order(&ids);
        }
        commands
    }

    pub fn remote_order(&mut self, order: &[String]) {
        if let Some(echo) = self.moves.front() {
            let seen: Vec<_> = order.iter().filter(|id| echo.contains(id)).collect();
            if seen.into_iter().eq(echo.iter()) {
                self.moves.pop_front();
                return;
            }
        }
        self.moves.clear();
        self.apply_order(order);
    }

    fn apply_order(&mut self, order: &[String]) {
        self.revision = self.revision.wrapping_add(1);
        let focused = self
            .focus
            .and_then(|i| self.rows.get(i)?.key())
            .map(str::to_owned);
        let ranks: BTreeMap<&str, usize> = order
            .iter()
            .enumerate()
            .map(|(i, id)| (id.as_str(), i))
            .collect();
        let rank = |row: &QueueRow| row.turn_id.as_deref().and_then(|id| ranks.get(id).copied());
        let mut sorted: Vec<_> = self
            .rows
            .iter()
            .filter(|row| rank(row).is_some())
            .cloned()
            .collect();
        sorted.sort_by_key(rank);
        let mut sorted = sorted.into_iter();
        for row in &mut self.rows {
            if rank(row).is_some()
                && let Some(next) = sorted.next()
            {
                *row = next;
            }
        }
        if let Some(key) = focused {
            self.focus = self.rows.iter().position(|row| row.key() == Some(&key));
        }
    }

    pub fn refuse_delete(&mut self, turn_id: &str) {
        self.deleted.remove(turn_id);
    }

    pub fn restore_owned(&mut self, draft: &mut Draft) -> Vec<QueueCommand> {
        let indices: Vec<_> = self
            .rows
            .iter()
            .enumerate()
            .filter_map(|(i, row)| row.owned.then_some(i))
            .collect();
        self.take(indices, draft, true)
    }

    fn take(&mut self, indices: Vec<usize>, draft: &mut Draft, restore: bool) -> Vec<QueueCommand> {
        let mut removed = Vec::new();
        for index in indices.into_iter().rev() {
            removed.push(self.remove_index(index));
        }
        let mut commands = Vec::new();
        for row in removed.into_iter().rev() {
            self.retract(&row);
            if let Some(id) = row.turn_id {
                commands.push(QueueCommand::Delete(id));
            }
            if restore {
                draft.append_queued(row.draft);
            }
        }
        commands
    }

    pub(crate) fn focused_count(&self) -> usize {
        self.focused_indices().len()
    }

    fn focused_indices(&self) -> Vec<usize> {
        if self.selected.is_empty() {
            return self
                .focus
                .filter(|&index| index < self.rows.len())
                .into_iter()
                .collect();
        }
        let marked: Vec<_> = self
            .rows
            .iter()
            .enumerate()
            .filter_map(|(i, r)| {
                r.key()
                    .is_some_and(|k| self.selected.contains(k))
                    .then_some(i)
            })
            .collect();
        if marked.is_empty() {
            self.focus
                .filter(|&index| index < self.rows.len())
                .into_iter()
                .collect()
        } else {
            marked
        }
    }

    pub fn undo_open(&self, now: u64) -> bool {
        self.undo
            .as_ref()
            .is_some_and(|(deadline, _)| now < *deadline)
    }

    pub fn update(&mut self, msg: QueueMsg, draft: &mut Draft) -> Vec<QueueCommand> {
        match msg {
            QueueMsg::SelectNewest => {
                self.focus = self.rows.len().checked_sub(1);
                self.selected.clear();
            }
            QueueMsg::FocusAt(index) => {
                if index < self.rows.len() {
                    self.focus = Some(index);
                }
            }
            QueueMsg::FocusIndex(index) => {
                if self.focus.is_some() && index < self.rows.len() {
                    self.focus = Some(index);
                }
            }
            QueueMsg::FocusBy(by) => {
                if let Some(index) = self.focus {
                    self.focus = Some(
                        index
                            .saturating_add_signed(by)
                            .min(self.rows.len().saturating_sub(1)),
                    );
                }
            }
            QueueMsg::ToggleSelection => {
                if let Some(key) = self.focus.and_then(|index| self.rows.get(index)?.key())
                    && !self.selected.remove(key)
                {
                    self.selected.insert(key.into());
                }
            }
            QueueMsg::Unfocus => {
                self.focus = None;
                self.selected.clear();
            }
            QueueMsg::Edit(index) => {
                if let Some(index) = index
                    .or_else(|| self.rows.len().checked_sub(1))
                    .filter(|index| *index < self.rows.len())
                {
                    draft.queue_edit_position =
                        Some(draft.queue_edit_position.unwrap_or(index).min(index));
                    return self.take(vec![index], draft, true);
                }
            }
            QueueMsg::EditRow(key) => {
                if let Some(index) = self.rows.iter().position(|r| r.key() == Some(&key)) {
                    draft.queue_edit_position =
                        Some(draft.queue_edit_position.unwrap_or(index).min(index));
                    return self.take(vec![index], draft, true);
                }
            }
            QueueMsg::RemoveRow { key, now_ms } => {
                if let Some(index) = self.rows.iter().position(|r| r.key() == Some(&key)) {
                    self.undo = Some((
                        now_ms.saturating_add(UNDO_MS),
                        vec![self.rows[index].clone()],
                    ));
                    return self.take(vec![index], draft, false);
                }
            }
            QueueMsg::EditSelected => {
                let selected = self.focused_indices();
                if let Some(first) = selected.first() {
                    draft.queue_edit_position =
                        Some(draft.queue_edit_position.unwrap_or(*first).min(*first));
                }
                let commands = self.take(selected, draft, true);
                self.focus = None;
                self.selected.clear();
                return commands;
            }
            QueueMsg::DeleteSelected { now_ms } => {
                let selected = self.focused_indices();
                if !selected.is_empty() {
                    let rows = selected
                        .iter()
                        .map(|&index| self.rows[index].clone())
                        .collect();
                    self.undo = Some((now_ms.saturating_add(UNDO_MS), rows));
                    return self.take(selected, draft, false);
                }
            }
            QueueMsg::Undo { now_ms, client_id } => {
                if let Some((deadline, rows)) = self.undo.take()
                    && now_ms < deadline
                {
                    let mut commands = Vec::new();
                    for (n, mut row) in rows.into_iter().enumerate() {
                        row.turn_id = None;
                        row.client_id = Some(format!("{client_id}-{n}"));
                        row.owned = true;
                        row.awaiting_ack = true;
                        row.created_ms = Some(now_ms);
                        row.delivery = Delivery::TurnEnd;
                        row.draft.queue_edit_position = None;
                        self.enqueue_local(row.clone());
                        commands.push(QueueCommand::Enqueue(Box::new(row)));
                    }
                    if self.focus.is_some() {
                        self.focus = self.rows.len().checked_sub(1);
                    }
                    return commands;
                }
            }
            QueueMsg::MoveSelected(by) => {
                let mut order: Vec<_> = self
                    .rows
                    .iter()
                    .filter_map(|row| row.turn_id.clone())
                    .collect();
                if let Some(turn_id) = self
                    .focus
                    .and_then(|index| self.rows.get(index)?.turn_id.clone())
                    && let Some(index) = order.iter().position(|id| id == &turn_id)
                    && let Some(target) = index.checked_add_signed(by).filter(|&i| i < order.len())
                    && target != index
                {
                    order.swap(index, target);
                    self.apply_order(&order);
                    self.moves.push_back(order);
                    return vec![QueueCommand::Move {
                        turn_id,
                        position: target,
                    }];
                }
            }
            QueueMsg::ToggleDeliveryFor(turn_id) => {
                if let Some(index) = self
                    .rows
                    .iter()
                    .position(|row| row.turn_id.as_deref() == Some(&turn_id))
                {
                    return self.update(QueueMsg::ToggleDelivery(Some(index)), draft);
                }
            }
            QueueMsg::DeliverSelected(delivery) => {
                let commands: Vec<_> = self
                    .focused_indices()
                    .into_iter()
                    .filter_map(|index| {
                        let row = &mut self.rows[index];
                        if !row.markable() {
                            return None;
                        }
                        row.delivery = delivery;
                        Some(QueueCommand::Deliver {
                            turn_id: row.turn_id.clone()?,
                            delivery,
                        })
                    })
                    .collect();
                if !commands.is_empty() {
                    self.selected.clear();
                }
                return commands;
            }
            QueueMsg::ToggleDelivery(index) => {
                if let Some(row) = index
                    .or(self.focus)
                    .and_then(|i| self.rows.get_mut(i))
                    .filter(|row| row.markable())
                {
                    row.delivery = match row.delivery {
                        Delivery::TurnEnd => Delivery::NextIteration,
                        Delivery::NextIteration => Delivery::TurnEnd,
                    };
                    return vec![QueueCommand::Deliver {
                        turn_id: row.turn_id.clone().unwrap(),
                        delivery: row.delivery,
                    }];
                }
            }
            QueueMsg::SetFocusedDelivery(delivery) => {
                let mut commands = Vec::new();
                for index in self.focused_indices() {
                    let row = &mut self.rows[index];
                    if row.markable() && row.delivery != delivery {
                        row.delivery = delivery;
                        commands.push(QueueCommand::Deliver {
                            turn_id: row.turn_id.clone().unwrap(),
                            delivery,
                        });
                    }
                }
                self.selected.clear();
                return commands;
            }
            QueueMsg::Resume => {
                if self.paused.is_some() {
                    return vec![QueueCommand::Resume];
                }
            }
            QueueMsg::SendNow => {
                if self
                    .rows
                    .iter()
                    .any(|row| row.markable() && row.delivery == Delivery::TurnEnd)
                {
                    for row in &mut self.rows {
                        if row.markable() {
                            row.delivery = Delivery::NextIteration;
                        }
                    }
                    return vec![QueueCommand::SendNow];
                }
            }
        }
        Vec::new()
    }
}

pub fn request_body(row: &QueueRow) -> Value {
    let (request, display) =
        crate::composer::paste::for_submission(&row.draft.text, &row.draft.pastes);
    let mut body = json!({"request": request});
    if display != request {
        body["display_request"] = json!(display);
    }
    if let Some(id) = row.client_id.as_deref() {
        body["idempotency_key"] = json!(id);
    }
    if !row.draft.attachments.is_empty() {
        body["attachments"] = json!(row.draft.attachments);
    }
    body
}

fn remember(items: &mut VecDeque<String>, id: &str) {
    if items.iter().any(|item| item == id) {
        return;
    }
    if items.len() == RETRACTION_LIMIT {
        items.pop_front();
    }
    items.push_back(id.into());
}

#[cfg(test)]
mod tests {
    use super::*;

    // A click on a row of an unfocused queue focuses that row, so its controls show.
    #[test]
    fn a_click_on_a_row_focuses_the_queue_there() {
        let mut state = QueueState {
            rows: vec![QueueRow::default(), QueueRow::default()],
            ..QueueState::default()
        };
        let mut draft = Draft::default();
        state.update(QueueMsg::FocusAt(1), &mut draft);
        assert_eq!(state.focus, Some(1));
        state.update(QueueMsg::FocusAt(5), &mut draft);
        assert_eq!(state.focus, Some(1));
    }

    #[test]
    fn continue_queue_asks_the_gateway_only_for_a_paused_queue() {
        let mut state = QueueState::default();
        let mut draft = Draft::default();
        state.upsert(&json!({"turn_id": "held", "request": "Held"}));
        assert!(state.update(QueueMsg::Resume, &mut draft).is_empty());
        state.paused = Some(json!({"reason": "turn_failed", "held": 1}));
        assert_eq!(
            state.update(QueueMsg::Resume, &mut draft),
            vec![QueueCommand::Resume]
        );
        // The hold stays until the gateway sends `queue.resumed`.
        assert!(state.paused.is_some());
    }

    #[test]
    fn queue_focus_changes_only_accepted_order_and_replays_undo() {
        let mut state = QueueState::default();
        let mut draft = Draft::default();
        for (id, text) in [("one", "First"), ("two", "Second")] {
            state.upsert(&json!({"id": id, "request": text}));
        }
        state.rows.insert(
            1,
            QueueRow {
                client_id: Some("not-accepted".into()),
                awaiting_ack: true,
                ..QueueRow::default()
            },
        );
        state.update(QueueMsg::SelectNewest, &mut draft);
        assert_eq!(state.focus, Some(2));
        assert_eq!(
            state.update(QueueMsg::MoveSelected(-1), &mut draft),
            vec![QueueCommand::Move {
                turn_id: "two".into(),
                position: 0,
            }]
        );
        assert_eq!(state.focus, Some(0));
        assert_eq!(state.rows[1].key(), Some("not-accepted"));
        state.update(QueueMsg::ToggleSelection, &mut draft);
        state.update(QueueMsg::FocusIndex(2), &mut draft);
        state.update(QueueMsg::ToggleSelection, &mut draft);
        assert_eq!(
            state.update(
                QueueMsg::DeliverSelected(Delivery::NextIteration),
                &mut draft
            ),
            vec![
                QueueCommand::Deliver {
                    turn_id: "two".into(),
                    delivery: Delivery::NextIteration
                },
                QueueCommand::Deliver {
                    turn_id: "one".into(),
                    delivery: Delivery::NextIteration
                },
            ]
        );
        assert!(state.selected_keys().is_empty());
        assert_eq!(
            state.update(QueueMsg::DeleteSelected { now_ms: 20 }, &mut draft),
            vec![QueueCommand::Delete("one".into())]
        );
        assert!(state.undo_open(21));
        let res = state.update(
            QueueMsg::Undo {
                now_ms: 21,
                client_id: "undo".into(),
            },
            &mut draft,
        );
        assert!(
            matches!(res.as_slice(), [QueueCommand::Enqueue(row)] if row.turn_id.is_none()
            && row.client_id.as_deref() == Some("undo-0") && row.delivery == Delivery::TurnEnd
            && row.draft.text == "First")
        );
        assert_eq!(state.focus, Some(2));
        assert!(!state.undo_open(21));
    }
}
