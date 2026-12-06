//! Current Activity windows and the reads that can replace them.

use std::collections::BTreeMap;

use serde_json::Value;

use super::{Bubble, Effect, model::text};

#[derive(Default)]
pub(super) struct ActivityWindows {
    current: BTreeMap<String, Value>,
    pending: BTreeMap<String, Read>,
    walks: BTreeMap<String, Walk>,
    failed: BTreeMap<String, Read>,
}

struct Walk {
    page: Value,
    refresh: bool,
}

#[derive(Clone, PartialEq, Eq)]
struct Read {
    after: u64,
    revision: Option<u64>,
    query: Option<String>,
}

fn form_activity(bubbles: &mut [Bubble]) -> impl Iterator<Item = &mut Value> {
    bubbles.iter_mut().flat_map(|bubble| {
        bubble.iterations.iter_mut().flat_map(|it| {
            it.get_mut("forms")
                .and_then(Value::as_array_mut)
                .into_iter()
                .flatten()
                .filter_map(|form| form.get_mut("activity"))
        })
    })
}

impl ActivityWindows {
    pub fn walk(&mut self, bubbles: &mut [Bubble]) -> Vec<Effect> {
        let mut effects = Vec::new();
        for activity in form_activity(bubbles) {
            let history = &activity["history"];
            let Some(after) = history["next_after"].as_u64() else {
                continue;
            };
            let id = text(history, "id");
            if id.is_empty() || self.pending.contains_key(id) || self.failed.contains_key(id) {
                continue;
            }
            let current = self.current.get(id);
            if current.is_some_and(|page| {
                page["history"]["revision"].as_u64() >= history["revision"].as_u64()
                    && (complete(&page["history"]) || page["query"].is_string())
            }) {
                continue;
            }
            let refresh = current.is_some_and(|page| complete(&page["history"]));
            self.walks.insert(
                id.into(),
                Walk {
                    page: activity.clone(),
                    refresh,
                },
            );
            let read = Read {
                after,
                revision: None,
                query: None,
            };
            self.pending.insert(id.into(), read.clone());
            effects.push(read.effect(id));
        }
        effects
    }

    pub fn continue_walk(&mut self, id: &str, page: &Value) -> Option<Effect> {
        let read = self.pending.get(id)?;
        let walk = self.walks.get_mut(id)?;
        let history = &page["history"];
        let next = history["next_after"].as_u64()?;
        if !valid(read, page, id) || next <= read.after {
            return None;
        }
        merge_page(&mut walk.page, page);
        let next = Read {
            after: next,
            revision: None,
            query: None,
        };
        self.pending.insert(id.into(), next.clone());
        Some(next.effect(id))
    }

    pub fn retry(&mut self, id: &str, after: u64, revision: Option<u64>) -> Option<Effect> {
        let failed = self.failed.get(id)?;
        if !self.walks.contains_key(id) || failed.after != after {
            return None;
        }
        let mut failed = self.failed.remove(id)?;
        failed.revision = revision;
        let effect = failed.clone().effect(id);
        self.pending.insert(id.into(), failed);
        Some(effect)
    }

    pub fn query(&self, id: &str) -> Option<String> {
        self.current.get(id)?["query"].as_str().map(str::to_owned)
    }

    pub fn request(
        &mut self,
        id: &str,
        after: u64,
        revision: Option<u64>,
        query: Option<String>,
    ) -> bool {
        let requested = Read {
            after,
            revision,
            query,
        };
        if id.is_empty() || self.pending.get(id) == Some(&requested) {
            return false;
        }
        self.walks.remove(id);
        self.failed.remove(id);
        self.pending.insert(id.to_owned(), requested);
        true
    }

    pub fn fail(
        &mut self,
        id: &str,
        after: u64,
        revision: Option<u64>,
        query: Option<&str>,
    ) -> bool {
        let Some(read) = self.pending.remove(id) else {
            return false;
        };
        if read.after != after || read.revision != revision || read.query.as_deref() != query {
            self.pending.insert(id.into(), read);
            return false;
        }
        self.failed.insert(id.into(), read);
        true
    }

    pub fn replace(&mut self, page: &Value, query: Option<&str>, bubbles: &mut [Bubble]) -> bool {
        let history = &page["history"];
        let id = text(history, "id");
        let Some(requested) = self.pending.get(id) else {
            return false;
        };
        if requested.query.as_deref() != query || !valid(requested, page, id) {
            return false;
        }
        self.pending.remove(id);
        self.failed.remove(id);
        let page_revision = history["revision"].as_u64();
        let mut page = if let Some(mut walk) = self.walks.remove(id) {
            merge_page(&mut walk.page, page);
            walk.page
        } else {
            page.clone()
        };
        if let Some(query) = query {
            page["query"] = Value::String(query.to_owned());
        }
        let mut applied = false;
        for activity in form_activity(bubbles) {
            let history = &activity["history"];
            if history["id"] == id && history["revision"].as_u64() <= page_revision {
                activity.clone_from(&page);
                applied = true;
            }
        }
        if applied {
            self.current.insert(id.to_owned(), page);
        }
        applied
    }

    pub fn overlay(&mut self, bubbles: &mut [Bubble]) {
        for activity in form_activity(bubbles) {
            let history = &activity["history"];
            let id = text(history, "id");
            if let Some(page) = self.current.get(id) {
                if page["history"]["revision"].as_u64() >= history["revision"].as_u64()
                    || (complete(&page["history"])
                        && !page["query"].is_string()
                        && !complete(history))
                {
                    activity.clone_from(page);
                } else {
                    self.current.remove(id);
                }
            }
        }
        self.mark(bubbles);
    }

    pub fn mark(&self, bubbles: &mut [Bubble]) {
        for activity in form_activity(bubbles) {
            let id = text(&activity["history"], "id");
            if let Some(read) = self.failed.get(id) {
                activity["read_failure"] = read.after.into();
            } else if let Some(object) = activity.as_object_mut() {
                object.remove("read_failure");
            }
            let id = text(&activity["history"], "id");
            if let Some(read) = self.pending.get(id)
                && !self.walks.get(id).is_some_and(|walk| walk.refresh)
            {
                activity["read_status"] = if read.query.is_some() {
                    "search"
                } else {
                    "loading"
                }
                .into();
            } else if let Some(object) = activity.as_object_mut() {
                object.remove("read_status");
            }
        }
    }
}

impl Read {
    fn effect(self, id: &str) -> Effect {
        Effect::ReadActivity {
            id: id.into(),
            after: self.after,
            revision: self.revision,
            query: self.query,
        }
    }
}

fn complete(history: &Value) -> bool {
    history["next_after"].is_null() && history["after"].as_u64().unwrap_or_default() == 0
}

fn valid(read: &Read, page: &Value, id: &str) -> bool {
    let history = &page["history"];
    history["id"] == id
        && history["after"].as_u64() == Some(read.after)
        && history["revision"]
            .as_u64()
            .is_some_and(|revision| read.revision.is_none_or(|r| r == revision))
        && history["total"].is_u64()
        && page["rows"].is_array()
        && (history["next_after"].is_null()
            || history["next_after"]
                .as_u64()
                .is_some_and(|after| after > read.after))
}

fn merge_page(first: &mut Value, next: &Value) {
    if let Some(previous) = first["rows"].as_array_mut()
        && let Some(rows) = next["rows"].as_array()
    {
        merge_rows(previous, rows);
    }
    first["history"]["total"] = next["history"]["total"].clone();
    first["history"]["next_after"] = next["history"]["next_after"].clone();
}

fn merge_rows(first: &mut Vec<Value>, next: &[Value]) {
    for incoming in next {
        let id = text(incoming, "id");
        let Some(row) = first
            .iter_mut()
            .find(|row| !id.is_empty() && row["id"] == id)
        else {
            first.push(incoming.clone());
            continue;
        };
        if let Some(children) = row["children"].as_array_mut()
            && let Some(incoming_children) = incoming["children"].as_array()
        {
            merge_rows(children, incoming_children);
            let state = ["failed", "running", "cancelled", "succeeded"]
                .into_iter()
                .find(|state| children.iter().any(|child| child["state"] == *state));
            let duration = row["duration_ms"]
                .as_u64()
                .unwrap_or_default()
                .saturating_add(incoming["duration_ms"].as_u64().unwrap_or_default());
            row["state"] = state.into();
            row["duration_ms"] = duration.into();
            if let Some(resources) = incoming["resources"].as_array() {
                if !row["resources"].is_array() {
                    row["resources"] = Value::Array(Vec::new());
                }
                if let Some(previous) = row["resources"].as_array_mut() {
                    for resource in resources {
                        if !previous.contains(resource) {
                            previous.push(resource.clone());
                        }
                    }
                }
            }
        } else {
            row.clone_from(incoming);
        }
    }
}
