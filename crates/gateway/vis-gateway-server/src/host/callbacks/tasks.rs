//! Council Task handles issued to this guest.

use serde_json::Value;
use std::{cell::RefCell, collections::BTreeMap};
use vis_gateway_core::{ApiError, Gateway};

const MAX_HANDLES: usize = 1024;

#[derive(Default)]
pub(in crate::host) struct Handles(RefCell<BTreeMap<String, Value>>);

impl Handles {
    pub(super) fn issue(&self, gw: &Gateway, mut row: Value) -> Result<Value, ApiError> {
        let token = gw.ports().random.uuid().ok_or_else(|| {
            ApiError::new(
                500,
                "internal-error",
                "Cannot allocate a Council Task token.",
            )
        })?;
        let id = row["id"].as_str().ok_or_else(invalid)?.to_owned();
        let mut handles = self.0.borrow_mut();
        if handles.len() >= MAX_HANDLES && !handles.contains_key(&id) {
            return Err(ApiError::new(
                409,
                "task-limit",
                "Too many active Council Task handles.",
            ));
        }
        // A follow-up run of a child keeps its id, so the handle the guest holds stays valid.
        let kept = handles
            .get(&id)
            .filter(|old| old["child_session_id"] == row["child_session_id"])
            .map(|old| old["restore_key"].clone());
        row["restore_key"] = kept.unwrap_or_else(|| token.into());
        handles.insert(id, row.clone());
        Ok(row)
    }

    pub(super) fn resolve(&self, handle: &Value) -> Option<Value> {
        let handles = self.0.borrow();
        let row = handles.get(handle["id"].as_str()?)?;
        (handle["token"].is_string() && row["restore_key"] == handle["token"]).then(|| row.clone())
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
                let child = self.resolve(value).ok_or_else(missing)?;
                *value = child
                    .get("child_session_id")
                    .filter(|id| id.is_string())
                    .cloned()
                    .ok_or_else(missing)?;
            } else if value.is_string()
                && self
                    .0
                    .borrow()
                    .values()
                    .any(|row| row["restore_key"] == *value)
            {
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

fn invalid() -> ApiError {
    ApiError::new(400, "invalid-request", "Invalid Council Task operation.")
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

    #[test]
    fn council_ping_resolves_owned_children_only() {
        let handles = Handles(RefCell::new(BTreeMap::from([
            (
                "a1".into(),
                json!({"restore_key":"owned", "child_session_id":"child"}),
            ),
            ("w1".into(), json!({"restore_key":"watch"})),
        ])));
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
        let handles = Handles(RefCell::new(BTreeMap::from([(
            "a1".into(),
            json!({
                "restore_key":"owned-token", "child_session_id":"owned-child"
            }),
        )])));
        let mut foreign = json!({"tasks":[{"after":[{"id":"a1", "token":"other-token"}]}]});
        assert!(handles.resolve_specs(&mut foreign).is_err());
        let mut owned = foreign;
        owned["tasks"][0]["after"][0]["token"] = "owned-token".into();
        handles.resolve_specs(&mut owned).unwrap();
        assert_eq!(owned["tasks"][0]["after"][0], "owned-child");
    }
}
