//! Project provider classifications onto the turn and trace wire.

use crate::reducer::bounded;
use serde::Serialize;
use vis_contract::{
    content::{Block, BlockError},
    open::{Object, fields_of},
};
use vis_llm_providers::{
    canonical::{ModelFallback, Route, StreamFailure, Usage},
    error::{self, Category, Classification, Evidence, FilterEvidence},
};

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Recovery {
    pub served: Option<Route>,
    pub fallback: Option<ModelFallback>,
    pub usage: Option<Usage>,
    pub reported_input: Option<u64>,
    pub reported_limit: Option<u64>,
}

/// What the error of a step says of the failure. An unknown fact is left out. The field order is
/// the order in the database.
#[derive(Serialize)]
struct Details<'a> {
    message: String,
    category: Category,
    retryable: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    status: Option<u16>,
    #[serde(skip_serializing_if = "Option::is_none")]
    request_id: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    reached_model: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    retry_after_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    resets_at: Option<i64>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Failure {
    pub stream: StreamFailure,
    pub classification: Classification,
    pub recovery: Recovery,
}

impl Failure {
    pub fn from_stream(stream: StreamFailure, now: u64) -> Self {
        let classification =
            error::classify(&Evidence::from(&stream), now.min(i64::MAX as u64) as i64);
        Self {
            stream,
            classification,
            recovery: Recovery::default(),
        }
    }

    pub fn details(&self) -> Object {
        let c = &self.classification;
        fields_of(Details {
            message: bounded(&self.stream.message),
            category: c.category,
            retryable: c.retryable,
            status: c.status,
            request_id: c.request_id.as_deref(),
            reached_model: c.reached_model,
            retry_after_ms: c.retry_after_ms,
            resets_at: c.resets_at,
        })
    }

    pub fn card(&self, id: &str, route: Option<&Route>, message: &str) -> Block {
        use Category::*;
        let c = &self.classification;
        let filter = c.filter.as_ref();
        let code = self.stream.code.as_deref();
        let (kind, title, next_step) = match c.category {
            Auth if code == Some("reauthentication_required") => (
                "auth",
                "Sign-in required",
                "Open Providers, select Connect, and sign in before you retry.",
            ),
            Auth => (
                "auth",
                "Provider authentication failed",
                "Check the provider credentials, then retry.",
            ),
            QuotaExhausted => (
                "quota-exhausted",
                "Provider quota exhausted",
                "Check the provider plan, usage limits, and available credits, then retry.",
            ),
            RateLimited => (
                "rate-limit",
                "Provider rate-limited",
                "Wait and retry, or switch provider/model.",
            ),
            TransportDrop if self.stream.reached_output => (
                "stream-interrupted",
                "Provider stream interrupted",
                "Review the last output, then Continue. If it repeats, switch provider/model.",
            ),
            TransportDrop => (
                "transport",
                "Could not reach provider",
                "Check network/proxy reachability, then retry.",
            ),
            ConnectTimeout => (
                "upstream-timeout",
                "Could not connect to provider",
                "Retry — the request never reached the model. If it keeps failing, check network/proxy reachability or switch provider/model.",
            ),
            UpstreamTimeout => (
                "upstream-timeout",
                "Provider request timed out",
                "Retry once; if it repeats, raise the provider request timeout or switch provider/model.",
            ),
            GatewayUnavailable => (
                "gateway-unavailable",
                "Provider gateway unavailable",
                "Retry; if it persists, switch provider/model.",
            ),
            ModelUnavailable => (
                "model-unavailable",
                "Provider model unavailable",
                "Choose another model, or check access to this model.",
            ),
            ResourceMismatch => (
                "resource-mismatch",
                "Conversation pinned to another provider resource",
                "Don't retry as-is — point Vis back at the resource/deployment that created this conversation, or start a fresh session (or switch provider/model).",
            ),
            ToolSchemaUnsupported => (
                "tool-schema",
                "Tool schema rejected",
                "Update Vis or disable the offending extension, then retry.",
            ),
            ContextLengthExceeded => (
                "context-overflow",
                "Context window exceeded",
                "Fold older settled history, choose a larger-context model, or start a fresh session.",
            ),
            ContentFiltered if filter.is_some_and(|f| f.reason == "refusal") => (
                "refusal",
                "Model declined this request",
                "Change the request or select a different model. The same request on the same model gets the same refusal.",
            ),
            ContentFiltered => (
                "content-filter",
                if c.reached_model == Some(false) {
                    "Provider content filter rejected the request"
                } else {
                    "Provider content filter stopped the response"
                },
                "Rephrase or remove the flagged content. An unchanged retry is usually filtered again; if this is a false positive, switch provider/model.",
            ),
            StreamInterrupted if error::watchdog_reason(code).is_some() => (
                "stream-timeout",
                "Stream went quiet — Vis timed out",
                if code == Some("stream_semantic_timeout") {
                    "Retry explicitly. If long reasoning turns keep tripping the watchdog, raise `semantic-timeout-ms` or set it to `nil`."
                } else {
                    "Retry explicitly. If the transport is expected to stay silent this long, raise `idle-timeout-ms`."
                },
            ),
            StreamInterrupted => (
                "stream-interrupted",
                if code == Some("stream_truncated") {
                    "Provider connection ended early"
                } else {
                    "Provider stream interrupted"
                },
                "Review the last output, then Continue. If it repeats, switch provider/model.",
            ),
            InvalidRequest if code == Some("schema_enforcement_failed") => (
                "invalid-request",
                "Claude could not match the requested schema",
                "Retry the same request. If it fails again, simplify the schema.",
            ),
            InvalidRequest => (
                "invalid-request",
                "Provider rejected the request",
                "Correct the request and retry.",
            ),
            Unknown => (
                "generic",
                "Provider unavailable",
                "Retry; if it persists, switch provider/model.",
            ),
        };
        let explanation = explain(message, filter);
        let message = format!("{title}\n\nWHAT HAPPENED: {explanation}\n\nNEXT STEP: {next_step}");
        let code = format!("provider_{}", kind.replace('-', "_"));
        let mut block = BlockError::new(id.to_owned(), code, bounded(&message));
        block.retryable = Some(c.retryable && kind != "refusal");
        block.kind = Some(kind.to_owned());
        block.title = Some(title.to_owned());
        block.explanation = Some(explanation);
        block.next_step = Some(next_step.to_owned());
        block.status = c.status.map(i64::from);
        block.request_id.clone_from(&c.request_id);
        block.provider = route.map(|route| route.provider.clone());
        block.into()
    }
}

/// The message of the provider with what its content filter says.
fn explain(message: &str, filter: Option<&FilterEvidence>) -> String {
    let mut explanation = bounded(message);
    if let Some(f) = filter {
        if !f.categories.is_empty() {
            explanation.push_str(&format!(" Categories: {}.", f.categories.join(", ")));
        }
        if let Some(text) = &f.explanation {
            explanation.push(' ');
            explanation.push_str(text);
        }
    }
    bounded(&explanation)
}
