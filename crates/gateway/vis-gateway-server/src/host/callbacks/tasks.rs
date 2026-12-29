//! Council Task handles issued to this guest.

use serde::Deserialize;
use serde_json::Value;
use std::{borrow::Cow, collections::BTreeMap};
use vis_codec::lock::Lock;
use vis_contract::{foreign, ids::SessionId};
use vis_gateway_core::{ApiError, Gateway};
use vis_guest::runtime::Object;

const MAX_HANDLES: usize = 1024;

/// A handle as the guest holds it: a subagent task `a2` or a watch `w1`. A word that it does not
/// have is empty.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub(super) struct Handle<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    pub id: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    pub token: Cow<'a, str>,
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

    /// Whether this guest got `handle`.
    pub(super) fn owns(&self, handle: &Handle<'_>) -> bool {
        let handles = self.0.lock();
        let issued = handles.get(handle.id.as_ref());
        issued.is_some_and(|issued| issued.token == handle.token)
    }

    fn child(&self, handle: &Handle<'_>) -> Option<SessionId> {
        let handles = self.0.lock();
        let issued = handles.get(handle.id.as_ref())?;
        issued
            .child
            .clone()
            .filter(|_| issued.token == handle.token)
    }

    pub(super) fn resolve_children(&self, row: &mut Object, field: &str) -> Result<(), ApiError> {
        let Some(Value::Array(values)) = row.get_mut(field) else {
            return Ok(());
        };
        for value in values {
            if value.is_object() {
                let handle: Handle<'_> = foreign::view(&*value);
                if let Some(fault) = old_handle(&handle.id) {
                    return Err(fault);
                }
                let child = self.child(&handle).ok_or_else(missing)?;
                *value = child.to_string().into();
            } else if self.0.lock().values().any(|issued| *value == issued.token) {
                return Err(super::refused(format!(
                    "{field} received a task token. Pass the whole handle from council.run, not its token"
                )));
            }
        }
        Ok(())
    }

    pub(super) fn resolve_specs(&self, args: &mut Object) -> Result<(), ApiError> {
        let spec = |row: &mut Value| {
            let row = row.as_object_mut();
            row.map_or(Ok(()), |row| self.resolve_children(row, "after"))
        };
        match args.get_mut("tasks") {
            Some(Value::Array(rows)) => rows.iter_mut().try_for_each(spec),
            Some(task) => spec(task),
            None => Ok(()),
        }
    }
}

/// A handle saved before tasks had ids like `a2`, such as `{"id": "council:t2"}`.
pub(super) fn old_handle(id: &str) -> Option<ApiError> {
    let is_old = !id.is_empty() && super::task(id).is_none();
    is_old.then(|| {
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

    fn object(value: Value) -> Object {
        foreign::view(value)
    }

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
        let mut args = object(json!({"ping":[{"id":"a1", "token":"owned"}, "peer"]}));
        handles.resolve_children(&mut args, "ping").unwrap();
        assert_eq!(args["ping"], json!(["child", "peer"]));
        for handle in [
            json!("owned"),
            json!({"id":"a1", "token":"foreign"}),
            json!({"id":"w1", "token":"watch"}),
        ] {
            assert!(
                handles
                    .resolve_children(&mut object(json!({"ping":[handle]})), "ping")
                    .is_err()
            );
        }
    }

    #[test]
    fn a_saved_council_prefixed_handle_names_the_new_id_form() {
        let handles = Handles::default();
        let mut args = object(json!({"ping":[{"id":"council:t2", "token":"saved"}]}));
        let error = handles.resolve_children(&mut args, "ping").unwrap_err();
        let text = error.envelope()["error"]["message"].to_string();
        assert!(text.contains("council:t2") && text.contains("a2"), "{text}");
        assert!(old_handle("a2").is_none());
        assert!(old_handle("w1").is_none());
    }

    #[test]
    fn council_task_references_require_the_bound_handle() {
        let handles = issued([("a1", "owned-token", Some("owned-child"))]);
        let mut other = object(json!({"tasks":[{"after":[{"id":"a1", "token":"other-token"}]}]}));
        assert!(handles.resolve_specs(&mut other).is_err());
        let mut owned = other;
        owned["tasks"][0]["after"][0]["token"] = "owned-token".into();
        handles.resolve_specs(&mut owned).unwrap();
        assert_eq!(owned["tasks"][0]["after"][0], "owned-child");
    }
}
