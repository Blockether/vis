//! Council Task handles issued to this guest.

use serde::Deserialize;
use serde_json::Value;
use std::collections::BTreeMap;
use vis_codec::lock::Lock;
use vis_contract::ids::SessionId;
use vis_gateway_core::{ApiError, Gateway};

const MAX_HANDLES: usize = 1024;

/// A handle as the guest holds it: a subagent task `a2` or a watch `w1`.
#[derive(Deserialize)]
struct Handle {
    id: String,
    token: String,
}

/// The issued handles by id.
#[derive(Default)]
pub(in crate::host) struct Handles(Lock<BTreeMap<String, Issued>>);

struct Issued {
    token: String,
    /// The session of a subagent task. A watch has none.
    child: Option<SessionId>,
}

impl Handles {
    /// Register a task with this guest and return the token of its handle.
    pub(super) fn issue(
        &self,
        gw: &Gateway,
        id: &str,
        child: Option<SessionId>,
    ) -> Result<String, ApiError> {
        let token = gw.ports().random.uuid().ok_or_else(|| {
            ApiError::new(
                500,
                "internal-error",
                "Cannot allocate a Council Task token.",
            )
        })?;
        let mut handles = self.0.lock();
        let old = handles.get(id);
        if handles.len() >= MAX_HANDLES && old.is_none() {
            return Err(ApiError::new(
                409,
                "task-limit",
                "Too many active Council Task handles.",
            ));
        }
        // A follow-up run of a child keeps its id, so the handle the guest holds stays valid.
        let token = old
            .filter(|old| old.child == child)
            .map_or(token, |old| old.token.clone());
        let issued = Issued {
            token: token.clone(),
            child,
        };
        handles.insert(id.to_owned(), issued);
        Ok(token)
    }

    /// The id of the task, when this guest owns `handle`.
    pub(super) fn resolve(&self, handle: &Value) -> Option<String> {
        let handle = Handle::deserialize(handle).ok()?;
        let handles = self.0.lock();
        (handles.get(&handle.id)?.token == handle.token).then_some(handle.id)
    }

    fn child(&self, handle: &Value) -> Option<SessionId> {
        let id = self.resolve(handle)?;
        self.0.lock().get(&id)?.child.clone()
    }

    pub(super) fn resolve_children(&self, row: &mut Value, field: &str) -> Result<(), ApiError> {
        let Some(values) = row.get_mut(field).and_then(Value::as_array_mut) else {
            return Ok(());
        };
        for value in values {
            if let Some(fault) = old_handle(value) {
                return Err(fault);
            }
            if value.is_object() {
                let child = self.child(value).ok_or_else(missing)?;
                *value = child.to_string().into();
            } else if self.0.lock().values().any(|issued| *value == issued.token) {
                return Err(super::refused(format!(
                    "{field} received a task token. Pass the whole handle from council.run, not its token"
                )));
            }
        }
        Ok(())
    }

    pub(super) fn resolve_specs(&self, args: &mut Value) -> Result<(), ApiError> {
        let spec = |row: &mut Value| self.resolve_children(row, "after");
        let tasks = &mut args["tasks"];
        if let Some(rows) = tasks.as_array_mut() {
            for row in rows {
                spec(row)?;
            }
        } else {
            spec(tasks)?;
        }
        Ok(())
    }
}

/// A handle saved before tasks had ids like `a2`, such as `{"id": "council:t2"}`.
pub(super) fn old_handle(handle: &Value) -> Option<ApiError> {
    let id = handle.get("id")?.as_str()?;
    super::task(&Value::from(id)).is_none().then(|| {
        ApiError::new(
            404,
            "task-not-found",
            format!(
                "Handle id {id} has an old form. Subagent tasks now have ids like a2 and \
                 watches ids like w1. Use the handle that council.run or council.changed \
                 returns now."
            ),
        )
    })
}

fn missing() -> ApiError {
    ApiError::new(
        404,
        "task-not-found",
        "This Council Task does not belong to this session.",
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn issued<const N: usize>(rows: [(&str, &str, Option<&str>); N]) -> Handles {
        let rows = rows.map(|(id, token, child)| {
            let issued = Issued {
                token: token.into(),
                child: child.map(Into::into),
            };
            (id.to_owned(), issued)
        });
        Handles(Lock::new(BTreeMap::from(rows)))
    }

    #[test]
    fn council_ping_resolves_owned_children_only() {
        let handles = issued([("a1", "owned", Some("child")), ("w1", "watch", None)]);
        let mut args = json!({"ping":[{"id":"a1", "token":"owned"}, "peer"]});
        handles.resolve_children(&mut args, "ping").unwrap();
        assert_eq!(args["ping"], json!(["child", "peer"]));
        for handle in [
            json!("owned"),
            json!({"id":"a1", "token":"foreign"}),
            json!({"id":"w1", "token":"watch"}),
        ] {
            assert!(
                handles
                    .resolve_children(&mut json!({"ping":[handle]}), "ping")
                    .is_err()
            );
        }
    }

    #[test]
    fn a_saved_council_prefixed_handle_names_the_new_id_form() {
        let handles = Handles::default();
        let mut args = json!({"ping":[{"id":"council:t2", "token":"saved"}]});
        let error = handles.resolve_children(&mut args, "ping").unwrap_err();
        let text = error.envelope()["error"]["message"].to_string();
        assert!(text.contains("council:t2") && text.contains("a2"), "{text}");
        assert!(old_handle(&json!({"id":"a2", "token":"t"})).is_none());
        assert!(old_handle(&json!({"id":"w1", "token":"t"})).is_none());
    }

    #[test]
    fn council_task_references_require_the_bound_handle() {
        let handles = issued([("a1", "owned-token", Some("owned-child"))]);
        let mut foreign = json!({"tasks":[{"after":[{"id":"a1", "token":"other-token"}]}]});
        assert!(handles.resolve_specs(&mut foreign).is_err());
        let mut owned = foreign;
        owned["tasks"][0]["after"][0]["token"] = "owned-token".into();
        handles.resolve_specs(&mut owned).unwrap();
        assert_eq!(owned["tasks"][0]["after"][0], "owned-child");
    }
}
