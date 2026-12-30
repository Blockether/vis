//! Council Task handles issued to this guest.

use serde::Deserialize;
use serde_json::Value;
use std::{borrow::Cow, collections::BTreeMap};
use vis_codec::lock::Lock;
use vis_contract::{foreign, ids::SessionId, open::Object, shell::TaskHandle};
use vis_gateway_core::{ApiError, Gateway};

const MAX_HANDLES: usize = 1024;

/// A handle as the code of a model wrote it, before the contract checks it: a subagent task `a2` or
/// a watch `w1`. A word that it does not have is empty.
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
    pub(super) fn owns(&self, handle: &TaskHandle) -> bool {
        let handles = self.0.lock();
        let issued = handles.get(&handle.id);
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

    /// Puts the session of each handle in the list `field`. The code of a model writes the
    /// arguments; their shape is checked after this, when each handle is an ID.
    pub(super) fn resolve_children(&self, row: &mut Object, field: &str) -> Result<(), ApiError> {
        let Some(Value::Array(values)) = row.get_mut(field) else {
            return Ok(());
        };
        for value in values {
            if value.is_object() {
                let handle: Handle<'_> = foreign::view(&*value);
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
        // The model wrote the arguments. They get their type after this.
        // ast-grep-ignore: json-read-by-name
        match args.get_mut("tasks") {
            Some(Value::Array(rows)) => rows.iter_mut().try_for_each(spec),
            Some(task) => spec(task),
            None => Ok(()),
        }
    }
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
