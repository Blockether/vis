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
        row["restore_key"] = token.into();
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
                "council:t1".into(),
                json!({"restore_key":"owned", "child_session_id":"child"}),
            ),
            ("council:w1".into(), json!({"restore_key":"watch"})),
        ])));
        let mut args = json!({"ping":[{"id":"council:t1", "token":"owned"}, "peer"]});
        handles.resolve_children(&mut args, "ping").unwrap();
        assert_eq!(args["ping"], json!(["child", "peer"]));
        for handle in [
            json!("owned"),
            json!({"id":"council:t1", "token":"foreign"}),
            json!({"id":"council:w1", "token":"watch"}),
        ] {
            assert!(
                handles
                    .resolve_children(&mut json!({"ping":[handle]}), "ping")
                    .is_err()
            );
        }
    }

    #[test]
    fn council_task_references_require_the_bound_handle() {
        let handles = Handles(RefCell::new(BTreeMap::from([(
            "council:t1".into(),
            json!({
                "restore_key":"owned-token", "child_session_id":"owned-child"
            }),
        )])));
        let mut foreign = json!({"tasks":[{"after":[{"id":"council:t1", "token":"other-token"}]}]});
        assert!(handles.resolve_specs(&mut foreign).is_err());
        let mut owned = foreign;
        owned["tasks"][0]["after"][0]["token"] = "owned-token".into();
        handles.resolve_specs(&mut owned).unwrap();
        assert_eq!(owned["tasks"][0]["after"][0], "owned-child");
    }
}
