//! Start an installed extension callback without a model turn.

use super::{Automation, Owner, Run};
use crate::{services::ApiFuture, store::SessionFacts};
use serde_json::{Value, json};

const TIMEOUT_MS: u64 = 10_800_000;

pub struct AutomationActivation<'a> {
    pub owner: &'a Owner,
    pub request: String,
    pub idempotency_key: String,
    pub timeout_ms: u64,
    pub payload: Value,
}

impl std::fmt::Debug for AutomationActivation<'_> {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("AutomationActivation")
            .finish_non_exhaustive()
    }
}

impl<'a> AutomationActivation<'a> {
    pub(super) fn new(owner: &'a Owner, row: &Automation, run: &Run, session: &str) -> Self {
        Self {
            owner,
            request: format!(
                "Automation \"{}\" ran the callback \"{}\" of the extension \"{}\" (trigger: {}, run {}).",
                row.name, owner.key, owner.extension, run.trigger_kind, run.id,
            ),
            idempotency_key: format!("automation-{}", run.id),
            timeout_ms: TIMEOUT_MS,
            payload: json!({
                "automation": {"id": row.id, "name": row.name, "key": owner.key},
                "run": {"id": run.id, "trigger_kind": run.trigger_kind, "request": run.request},
                "session_id": session,
            }),
        }
    }
}

/// Start a confined, model-free turn for the exact installed owner and key.
/// The host must bind the owner in this session, enforce the deadline and refuse
/// input prompts. Return the durable turn ID once the turn starts. The scheduler
/// reads its terminal result through the same store as other automation turns.
pub trait AutomationRunner: Send + Sync {
    /// A new session must select the runtime that owns the callback.
    fn runtime<'a>(&'a self, _owner: &'a Owner) -> ApiFuture<'a, Option<String>> {
        Box::pin(async { Ok(None) })
    }

    fn start<'a>(
        &'a self,
        session: &'a SessionFacts,
        activation: AutomationActivation<'a>,
    ) -> ApiFuture<'a, String>;
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn passes_only_the_owned_callback_payload_and_contract_deadline() {
        let owner = Owner {
            extension: "fixture".into(),
            key: "report".into(),
            root: "/project".into(),
        };
        let row = Automation {
            id: "automation".into(),
            name: "Fixture".into(),
            ..Default::default()
        };
        let run = Run {
            id: "run".into(),
            trigger_kind: "webhook".into(),
            request: Some("payload".into()),
            ..Default::default()
        };
        let activation = AutomationActivation::new(&owner, &row, &run, "session");
        assert_eq!(activation.owner, &owner);
        assert_eq!(activation.idempotency_key, "automation-run");
        assert!(activation.request.contains("callback \"report\""));
        assert_eq!(
            activation.payload,
            json!({"automation":{"id":"automation","name":"Fixture","key":"report"},"run":{"id":"run","trigger_kind":"webhook","request":"payload"},"session_id":"session"})
        );
        let schema: Value = serde_json::from_str(include_str!(
            "../../../../../contract/schema/automations.json"
        ))
        .unwrap();
        assert_eq!(
            schema["x-vis-limits"]["extension_run_timeout_ms"],
            activation.timeout_ms
        );
    }
}
