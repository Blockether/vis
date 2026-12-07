//! Global apps are held outside all session tabs.

use super::model::{SCHEMA, Status};
use crate::live_views::model::{PatchPosition, apply_patch, patch_position};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};

#[derive(Debug, Default)]
pub struct FleetApps(BTreeMap<String, Held>, BTreeMap<String, Option<u64>>);

#[derive(Debug, PartialEq)]
struct Held {
    view: Value,
    // A summary or missing frame requires a read, not a replay of partial state.
    behind: Option<u64>,
}

fn seq(value: &Value) -> u64 {
    value["seq"].as_u64().unwrap_or_default()
}

impl FleetApps {
    pub fn views(&self) -> impl Iterator<Item = &Value> {
        self.0.values().map(|held| &held.view)
    }

    pub fn marker(&self, session_count: usize) -> Option<String> {
        let count = session_count
            + self
                .views()
                .filter(|view| matches!(Status::from_wire(view), Status::Live | Status::Away))
                .count();
        match count {
            0 => None,
            1 => Some("1 app C-x b o".into()),
            _ => Some(format!("{count} apps C-x b o")),
        }
    }

    pub fn view(&self, id: &str) -> Option<&Value> {
        self.0.get(id).map(|h| &h.view)
    }

    pub fn needs_read(&self, id: &str) -> bool {
        self.0.get(id).is_some_and(|held| held.behind.is_some())
    }

    pub fn begin_read(&mut self, id: &str, now: u64) -> bool {
        if self
            .1
            .get(id)
            .is_some_and(|last| last.is_none_or(|last| now.saturating_sub(last) < 2000))
        {
            return false;
        }
        self.1.insert(id.into(), None);
        true
    }

    pub fn finish_read(&mut self, id: &str, view: Option<Value>, now: u64) -> bool {
        if let Some(view) = view.filter(|view| view["id"] == id) {
            self.1.remove(id);
            self.mount(view)
        } else {
            self.1.insert(id.into(), Some(now));
            false
        }
    }

    pub fn loaded(&mut self, data: Value) {
        let Value::Array(views) = data else { return };
        let ids: BTreeSet<_> = views
            .iter()
            .filter_map(|view| view["id"].as_str())
            .collect();
        self.0.retain(|id, _| ids.contains(id.as_str()));
        for view in views {
            self.mount(view);
        }
    }

    pub fn mount(&mut self, mut view: Value) -> bool {
        let Some(id) = view["id"]
            .as_str()
            .filter(|id| !id.trim().is_empty())
            .map(str::to_owned)
        else {
            return false;
        };
        let fresh = seq(&view);
        let summary = view["is_summary"] == true;
        let Some(held) = self.0.get_mut(&id) else {
            self.0.insert(
                id,
                Held {
                    view,
                    behind: summary.then_some(fresh),
                },
            );
            return true;
        };
        let previous = seq(&held.view);
        let behind = held.behind.unwrap_or_default();
        if previous > fresh {
            let object = held.view.as_object_mut().expect("held view is an object");
            for key in ["is_stale", "is_reconnectable"] {
                object.remove(key);
                if view[key] == true {
                    object.insert(key.into(), Value::Bool(true));
                }
            }
        } else if !summary {
            *held = Held {
                view,
                behind: (fresh < behind).then_some(behind),
            };
        } else if held.view["is_summary"] == true {
            *held = Held {
                view,
                behind: Some(behind.max(fresh)),
            };
        } else {
            let object = view.as_object_mut().expect("summary is an object");
            object.remove("is_summary");
            if let Some(properties) = SCHEMA["$defs"]["live_view_summary"]["properties"].as_object()
            {
                for (key, rule) in properties {
                    if rule == &Value::Bool(false)
                        && let Some(value) = held.view.get(key)
                    {
                        object.insert(key.clone(), value.clone());
                    }
                }
            }
            if previous < fresh {
                object.insert("seq".into(), held.view["seq"].clone());
                held.behind = Some(behind.max(fresh));
            }
            held.view = view;
        }
        true
    }

    /// Only global, live frames belong here. Mark a gap even if the body was elided.
    pub fn frame(&mut self, event: Value) -> bool {
        if event["kind"] != "live"
            || event["session_id"]
                .as_str()
                .is_some_and(|s| !s.trim().is_empty())
        {
            return false;
        }
        match event["type"].as_str() {
            Some("view.open") => self.mount(event["view"].clone()),
            Some("view.close") => {
                let Some(held) = event["view_id"].as_str().and_then(|id| self.0.get_mut(id)) else {
                    return false;
                };
                held.view["is_closed"] = Value::Bool(true);
                true
            }
            Some("view.patch") => {
                let patch = &event["patch"];
                let elided = event["is_elided"] == true;
                let id = (if elided {
                    &event["view_id"]
                } else {
                    &patch["view_id"]
                })
                .as_str();
                let Some(held) = id.and_then(|id| self.0.get_mut(id)) else {
                    return false;
                };
                let last = if elided {
                    event["last_seq"].as_u64().unwrap_or_default()
                } else {
                    seq(patch)
                };
                let position = patch_position(&held.view, event["first_seq"].as_u64(), last);
                if position == PatchPosition::Held {
                    return false;
                }
                if !elided
                    && position == PatchPosition::Next
                    && held.behind.is_none()
                    && let Ok(next) = apply_patch(&held.view, patch)
                {
                    held.view = next;
                } else {
                    held.behind = Some(held.behind.unwrap_or_default().max(last));
                }
                true
            }
            _ => false,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::sync::LazyLock;

    static VIEW: LazyLock<Value> = LazyLock::new(|| {
        // The fixture is stored in ordered parts of at most 1 MB.
        let text = [
            include_str!("../../../../../../contract/fixtures/sdk-exchanges.json.parts/0000.part"),
            include_str!("../../../../../../contract/fixtures/sdk-exchanges.json.parts/0001.part"),
            include_str!("../../../../../../contract/fixtures/sdk-exchanges.json.parts/0002.part"),
            include_str!("../../../../../../contract/fixtures/sdk-exchanges.json.parts/0003.part"),
        ]
        .concat();
        let sdk: Value = serde_json::from_str(&text).unwrap();
        sdk["exchanges"]["GET /v1/apps/:view-id"][0]["response"]["body"]["json"]["view"].clone()
    });

    #[test]
    fn open_patch_gap_and_close_apply_only_to_the_fleet_store() {
        let mut apps = FleetApps::default();
        let id = VIEW["id"].as_str().unwrap();
        let event = |kind, sid: Value| json!({"type":"view.open", "kind":kind, "session_id":sid, "view": *VIEW});
        assert!(!apps.frame(event("live", json!("child"))));
        assert!(!apps.frame(event("input", Value::Null)));
        assert!(apps.frame(event("live", Value::Null)));
        assert_eq!(apps.marker(0).as_deref(), Some("1 app C-x b o"));
        assert_eq!(apps.marker(1).as_deref(), Some("2 apps C-x b o"));
        assert!(apps.frame(
            json!({"type":"view.patch", "kind":"live", "patch":{"view_id":id,"seq":2,"ops":[]}})
        ));
        assert_eq!(apps.view(id).unwrap()["seq"], 2);
        assert!(!apps.frame(
            json!({"type":"view.patch", "kind":"live", "patch":{"view_id":id,"seq":2,"ops":[]}})
        ));
        assert!(apps.frame(
            json!({"type":"view.patch", "kind":"live", "view_id":id,"is_elided":true,"last_seq":4})
        ));
        assert!(apps.needs_read(id));
        assert_eq!(apps.view(id).unwrap()["seq"], 2);
        assert!(apps.frame(json!({"type":"view.close", "kind":"live", "view_id":id})));
        assert_eq!(apps.marker(0), None);
        assert_eq!(apps.view(id).unwrap()["is_closed"], true);
    }

    #[test]
    fn list_refresh_holds_the_body_and_slow_open_keeps_newer_progress() {
        let mut apps = FleetApps::default();
        let id = VIEW["id"].as_str().unwrap();
        apps.mount(VIEW.clone());
        apps.loaded(json!([{"id":id,"seq":3,"title":"Updated title","is_summary":true}]));
        assert_eq!(apps.view(id).unwrap()["nodes"], VIEW["nodes"]);
        assert_eq!(apps.view(id).unwrap()["seq"], 1);
        assert_eq!(apps.view(id).unwrap()["title"], "Updated title");
        assert!(apps.needs_read(id));
        let mut full = VIEW.clone();
        full["seq"] = json!(2);
        apps.mount(full.clone());
        assert!(apps.needs_read(id));
        full["seq"] = json!(3);
        apps.mount(full);
        assert!(!apps.needs_read(id));
        let mut restarted = VIEW.clone();
        restarted["is_stale"] = json!(true);
        restarted["is_reconnectable"] = json!(true);
        apps.mount(restarted);
        assert_eq!(apps.view(id).unwrap()["seq"], 3);
        assert_eq!(apps.view(id).unwrap()["is_reconnectable"], true);
        apps.loaded(json!([]));
        assert!(apps.view(id).is_none());
    }
}
