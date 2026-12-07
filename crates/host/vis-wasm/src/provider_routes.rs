use crate::ports::BrowserClock;
use serde_json::{Value, json};
use vis_core::{
    ApiError,
    ports::Clock,
    services::{ApiFuture, ProviderOp, ProviderRoutes},
};
use vis_providers::{limits::empty_report, presets};

pub(crate) struct Registry;

impl ProviderRoutes for Registry {
    fn provider(
        &self,
        op: ProviderOp,
        id: Option<String>,
        _: Option<String>,
        _: Value,
    ) -> ApiFuture<'_, Value> {
        Box::pin(async move { unconfigured(op, &id.unwrap_or_default()) })
    }
}

/// The local provider directory has no live account or sign-in flow for this ID.
pub(crate) fn unconfigured(op: ProviderOp, id: &str) -> Result<Value, ApiError> {
    match op {
        ProviderOp::Presets => Ok(presets::picker(&[], &[])),
        ProviderOp::Catalog => Ok(json!({"providers":presets::registered_ids().into_iter()
            .map(|id|json!({"id":id,"doc":null})).collect::<Vec<_>>(),"models":[]})),
        ProviderOp::Limits => {
            let mut report = empty_report(id, "unknown-provider", BrowserClock.wall_ms() as i64);
            report["dynamic"]["note"] = json!("Provider is not registered.");
            Ok(json!({"report":report}))
        }
        ProviderOp::ResetCredits if !presets::registered_ids().contains(&id) => Err(ApiError::new(
            404,
            "unknown-provider",
            "Provider is not registered.",
        )),
        ProviderOp::Models => Ok(json!({"models":[],"hidden_count":0})),
        ProviderOp::Status => {
            Ok(json!({"status":{"auth_state":"unverified","is_authenticated":false}}))
        }
        ProviderOp::AuthStart => Err(ApiError::new(
            404,
            "unknown-provider",
            format!("no registered provider :{id}"),
        )),
        ProviderOp::AuthComplete | ProviderOp::AuthPoll => Err(ApiError::new(
            404,
            "unknown-flow",
            "Unknown or completed authorization flow.",
        )),
        ProviderOp::AuthCancel => Ok(json!({"status":"cancelled"})),
        ProviderOp::Logout => Ok(json!({"status":"not-authenticated"})),
        _ => Err(ApiError::new(
            503,
            "provider-unavailable",
            "No provider host is available.",
        )),
    }
}
