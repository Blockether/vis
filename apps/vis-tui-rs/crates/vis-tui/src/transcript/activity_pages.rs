//! Current Activity windows and the reads that can replace them.

use std::collections::BTreeMap;

use serde_json::Value;

use super::{Bubble, model::text};

#[derive(Default)]
pub(super) struct ActivityWindows {
    current: BTreeMap<String, Value>,
    pending: BTreeMap<String, (u64, Option<u64>)>,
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
    pub fn request(&mut self, id: &str, after: u64, revision: Option<u64>) -> bool {
        if id.is_empty() || self.pending.get(id) == Some(&(after, revision)) {
            return false;
        }
        self.pending.insert(id.to_owned(), (after, revision));
        true
    }

    pub fn fail(&mut self, id: &str, after: u64, revision: Option<u64>) {
        if self.pending.get(id) == Some(&(after, revision)) {
            self.pending.remove(id);
        }
    }

    pub fn replace(&mut self, page: &Value, bubbles: &mut [Bubble]) -> bool {
        let history = &page["history"];
        let id = text(history, "id");
        let (Some(after), Some(revision)) =
            (history["after"].as_u64(), history["revision"].as_u64())
        else {
            return false;
        };
        let Some((requested, expected)) = self.pending.get(id).copied() else {
            return false;
        };
        if requested != after || expected.is_some_and(|expected| expected != revision) {
            return false;
        }
        self.pending.remove(id);
        if !page["rows"].is_array()
            || !history["total"].is_u64()
            || history.get("next_after").is_none_or(|next| {
                !next.is_null() && next.as_u64().is_none_or(|next| next <= after)
            })
        {
            return false;
        }
        let mut applied = false;
        for activity in form_activity(bubbles) {
            let history = &activity["history"];
            if history["id"] == id
                && history["revision"]
                    .as_u64()
                    .is_some_and(|old| old <= revision)
            {
                activity.clone_from(page);
                applied = true;
            }
        }
        if applied {
            self.current.insert(id.to_owned(), page.clone());
        }
        applied
    }

    pub fn overlay(&mut self, bubbles: &mut [Bubble]) {
        for activity in form_activity(bubbles) {
            let history = &activity["history"];
            let id = text(history, "id");
            if let Some(page) = self.current.get(id) {
                if page["history"]["revision"].as_u64() >= history["revision"].as_u64() {
                    activity.clone_from(page);
                } else {
                    self.current.remove(id);
                }
            }
        }
    }
}
