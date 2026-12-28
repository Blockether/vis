//! Start an installed extension callback without a model turn.

use crate::{services::ApiFuture, store::SessionFacts};
use serde::Serialize;
use serde_json::{Value, json};
use vis_contract::automations::{AutomationOwner, AutomationRecord, RunRecord, RunTriggerKind};

const TIMEOUT_MS: u64 = 10_800_000;

pub struct AutomationActivation<'a> {
    pub owner: &'a AutomationOwner,
    pub request: String,
    pub idempotency_key: String,
    pub timeout_ms: u64,
    pub payload: Value,
}

/// What the callback of the extension gets.
#[derive(Serialize)]
struct Payload<'a> {
    automation: Automation<'a>,
    run: Triggered<'a>,
    session_id: &'a str,
}

#[derive(Serialize)]
struct Automation<'a> {
    id: &'a str,
    name: &'a str,
    key: &'a str,
}

#[derive(Serialize)]
struct Triggered<'a> {
    id: &'a str,
    trigger_kind: RunTriggerKind,
    request: Option<&'a str>,
}

impl std::fmt::Debug for AutomationActivation<'_> {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("AutomationActivation")
            .finish_non_exhaustive()
    }
}

impl<'a> AutomationActivation<'a> {
    pub(super) fn new(
        owner: &'a AutomationOwner,
        row: &AutomationRecord,
        record: &RunRecord,
        session: &str,
    ) -> Self {
        let (name, run) = (&row.definition.name, &record.run);
        let trigger = run.trigger.wire();
        Self {
            owner,
            request: format!(
                "Automation \"{name}\" ran the callback \"{}\" of the extension \"{}\" (trigger: {trigger}, run {}).",
                owner.key, owner.extension, run.id,
            ),
            idempotency_key: format!("automation-{}", run.id),
            timeout_ms: TIMEOUT_MS,
            payload: json!(Payload {
                automation: Automation {
                    id: &row.id,
                    name,
                    key: &owner.key,
                },
                run: Triggered {
                    id: &run.id,
                    trigger_kind: run.trigger,
                    request: record.request.as_deref(),
                },
                session_id: session,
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
    fn runtime<'a>(&'a self, _owner: &'a AutomationOwner) -> ApiFuture<'a, Option<String>> {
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
    use vis_contract::automations::{Definition, Run, RunTriggerKind, Target};

    #[test]
    fn passes_only_the_owned_callback_payload_and_contract_deadline() {
        let owner = AutomationOwner {
            extension: "fixture".into(),
            key: "report".into(),
            root: "/project".into(),
        };
        let definition = Definition::new(
            "Fixture".into(),
            Vec::new(),
            String::new(),
            Target::default(),
        );
        let row = AutomationRecord::new("automation".into(), definition, 0);
        let run = RunRecord {
            run: Run::queued(
                "run".into(),
                "automation".into(),
                "Fixture".into(),
                RunTriggerKind::Webhook,
                0,
            ),
            key: "webhook:1".into(),
            request: Some("payload".into()),
            owner: None,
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
