use super::iteration::{array, string};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};

#[derive(Clone, Debug, Default, PartialEq)]
pub struct TeamState {
    pub agents: Vec<Value>,
    pub clocks: Vec<Value>,
    pub summary: Option<Value>,
    pub stale: bool,
}

impl TeamState {
    pub fn begin_attach(&mut self, changed_epoch: bool) {
        if changed_epoch {
            *self = Self::default();
        }
    }

    pub fn ready(&mut self, event: &Value) {
        self.agents = array(&event["agents"])
            .into_iter()
            .filter(|row| row["session_id"].is_string())
            .collect();
        self.clocks = array(&event["team_clocks"]);
        self.summary = None;
        self.stale = false;
    }

    pub fn apply(&mut self, event: &Value) {
        if event["team"].is_object() {
            self.summary = Some(event["team"].clone());
        }
        for row in array(&event["agents"]) {
            let Some(id) = row["session_id"].as_str() else {
                continue;
            };
            if let Some(known) = self.agents.iter_mut().find(|r| r["session_id"] == id) {
                *known = row;
            } else {
                self.agents.push(row);
            }
        }
        for change in array(&event["changes"]) {
            let Some(id) = change["session_id"].as_str() else {
                continue;
            };
            let Some(row) = self
                .agents
                .iter_mut()
                .find(|row| row["session_id"] == id)
                .and_then(Value::as_object_mut)
            else {
                continue;
            };
            for (key, value) in change.as_object().into_iter().flatten() {
                if value.is_null() {
                    row.remove(key);
                } else {
                    row.insert(key.clone(), value.clone());
                }
            }
        }
        let removed = array(&event["removed"]);
        self.agents
            .retain(|row| !removed.contains(&row["session_id"]));
        for clock in array(&event["team_clocks"]) {
            if let Some(known) = self
                .clocks
                .iter_mut()
                .find(|r| !r["turn_id"].is_null() && r["turn_id"] == clock["turn_id"])
            {
                *known = clock;
            } else {
                self.clocks.push(clock);
            }
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct TaskState {
    pub rows: Vec<Value>,
    pub seq: Option<i64>,
    pub pending: BTreeSet<String>,
    staged: Option<BTreeMap<String, (i64, bool, Value)>>,
}

impl TaskState {
    pub fn begin_attach(&mut self, changed_epoch: bool) {
        if changed_epoch {
            *self = Self::default();
        }
        self.staged = Some(BTreeMap::new());
    }

    pub fn ready(&mut self, id: &str, event: &Value, rewind: bool) {
        if !event["tasks"].is_array() {
            if rewind {
                self.staged = Some(BTreeMap::new());
            }
            return;
        }
        let seq = event["tasks_seq"].as_i64();
        if !rewind && self.staged.is_none() && seq < self.seq {
            return;
        }
        self.seq = seq;
        self.rows = array(&event["tasks"])
            .into_iter()
            .filter(|r| r["session_id"] == id && r["state"] == "running")
            .collect();
        self.pending.clear();
        let mut staged: Vec<_> = self
            .staged
            .take()
            .into_iter()
            .flat_map(BTreeMap::into_values)
            .collect();
        staged.sort_by_key(|(seq, _, _)| *seq);
        for (seq, ended, task) in staged {
            self.apply(id, seq, ended, task);
        }
    }

    pub fn apply(&mut self, session_id: &str, seq: i64, ended: bool, task: Value) {
        let Some(id) = string(&task["id"]).filter(|_| task["session_id"] == session_id) else {
            return;
        };
        if let Some(staged) = &mut self.staged
            && staged.get(&id).is_none_or(|(last, ..)| seq > *last)
        {
            staged.insert(id.clone(), (seq, ended, task.clone()));
        }
        if self.seq.is_some_and(|last| seq <= last) {
            return;
        }
        self.seq = Some(seq);
        if ended || task["state"] != "running" {
            self.rows.retain(|r| r["id"] != id);
            self.pending.remove(&id);
        } else if let Some(known) = self.rows.iter_mut().find(|r| r["id"] == id) {
            *known = task;
        } else {
            self.rows.push(task);
        }
    }

    pub fn shown(&self, now_ms: u64, show_internal: bool) -> impl Iterator<Item = &Value> {
        self.rows.iter().filter(move |r| {
            r["kind"] != "subagent"
                && (show_internal || !r["origin"]["extension"].is_string())
                && (r["detached"] == true
                    || r["started_at"]
                        .as_u64()
                        .is_some_and(|start| now_ms.saturating_sub(start) >= 3000))
        })
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct ViewRecord {
    pub data: Value,
    pub seq: i64,
    pub patches: Vec<Value>,
    pub behind: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub enum ViewMsg {
    Open {
        kind: String,
        data: Value,
    },
    Patch {
        id: String,
        patch: Value,
        first_seq: Option<i64>,
        last_seq: Option<i64>,
        elided: bool,
    },
    Close {
        id: String,
        result: Value,
    },
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct ViewsState {
    pub live: BTreeMap<String, ViewRecord>,
    pub input: Vec<Value>,
    pub recorded: Vec<Value>,
    changed: BTreeMap<String, u64>,
    pub revision: u64,
}

fn view_id(row: &Value) -> Option<&str> {
    row["view_id"]
        .as_str()
        .or_else(|| row["request_id"].as_str())
        .or_else(|| row["id"].as_str())
}

impl ViewsState {
    pub fn apply(&mut self, msg: ViewMsg) -> Option<(String, i64)> {
        match msg {
            ViewMsg::Open { kind, data } => {
                let id = view_id(&data)?.to_owned();
                self.mark(&id);
                if kind == "input" {
                    if let Some(row) = self.input.iter_mut().find(|r| view_id(r) == Some(&id)) {
                        *row = data;
                    } else {
                        self.input.push(data);
                    }
                } else {
                    let seq = data["seq"]
                        .as_i64()
                        .or_else(|| data["last_seq"].as_i64())
                        .unwrap_or_default();
                    if self.live.get(&id).is_none_or(|r| r.seq <= seq) {
                        self.live.insert(
                            id,
                            ViewRecord {
                                data,
                                seq,
                                patches: Vec::new(),
                                behind: false,
                            },
                        );
                    }
                }
            }
            ViewMsg::Patch {
                id,
                patch,
                first_seq,
                last_seq,
                elided,
            } => {
                let row = self.live.get_mut(&id)?;
                let seq = last_seq
                    .or_else(|| patch["seq"].as_i64())
                    .or(first_seq)
                    .unwrap_or(row.seq.saturating_add(1));
                if seq <= row.seq {
                    return None;
                }
                let behind = elided
                    || row.behind
                    || first_seq.is_some_and(|first| first > row.seq.saturating_add(1));
                if behind {
                    row.behind = true;
                } else {
                    row.seq = seq;
                    row.patches.push(patch);
                }
                let from = row.seq;
                self.mark(&id);
                if behind {
                    return Some((id, from));
                }
            }
            ViewMsg::Close { id, result } => {
                self.mark(&id);
                self.input.retain(|r| view_id(r) != Some(&id));
                if let Some(row) = self.live.remove(&id)
                    && !result.is_null()
                {
                    self.recorded.push(serde_json::json!({"view": row.data, "result": result, "patches": row.patches}));
                }
            }
        }
        None
    }

    fn mark(&mut self, id: &str) {
        self.revision = self.revision.wrapping_add(1);
        self.changed.insert(id.into(), self.revision);
    }

    pub fn repair(&mut self, live: &[Value], input: &[Value], baseline: u64) {
        let newer = |id: &str| self.changed.get(id).is_some_and(|rev| *rev > baseline);
        self.live
            .retain(|id, _| newer(id) || live.iter().any(|r| view_id(r) == Some(id)));
        self.input.retain(|r| {
            view_id(r).is_some_and(|id| newer(id) || input.iter().any(|r| view_id(r) == Some(id)))
        });
        let mut opens = Vec::new();
        for (kind, rows) in [("live", live), ("input", input)] {
            opens.extend(
                rows.iter()
                    .filter(|r| view_id(r).is_some_and(|id| !newer(id)))
                    .map(|data| ViewMsg::Open {
                        kind: kind.into(),
                        data: data.clone(),
                    }),
            );
        }
        for open in opens {
            self.apply(open);
        }
    }
}
