//! Project provider classifications onto the turn and trace wire.

use crate::reducer::bounded;
use serde_json::{Value, json};
use vis_llm_providers::{
    canonical::{ModelFallback, Route, StreamFailure, Usage},
    error::{self, Category, Classification, Evidence},
};

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Recovery {
    pub served: Option<Route>,
    pub fallback: Option<ModelFallback>,
    pub usage: Option<Usage>,
    pub sent_output_budget: Option<u64>,
    pub next_output_budget: Option<u64>,
    pub output_resends: u64,
    pub reported_input: Option<u64>,
    pub reported_limit: Option<u64>,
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

    pub fn details(&self) -> Value {
        let c = &self.classification;
        let mut v = json!({"message":bounded(&self.stream.message),"category":c.category,"retryable":c.retryable});
        for (key, value) in [
            ("status", json!(c.status)),
            ("request_id", json!(c.request_id)),
            ("reached_model", json!(c.reached_model)),
            ("retry_after_ms", json!(c.retry_after_ms)),
            ("resets_at", json!(c.resets_at)),
        ] {
            if !value.is_null()
                && let Some(map) = v.as_object_mut()
            {
                map.insert(key.into(), value);
            }
        }
        v
    }

    pub(crate) fn reauthentication_event(&self, message: &str) -> Option<Value> {
        if self.stream.code.as_deref() != Some("reauthentication_required") {
            return None;
        }
        Some(json!({"error":message,"thinking":null,
            "error_data":{"type":"provider/reauthentication-required","message":message},
            "provider_error_data":{
                "kind":"auth","title":"Sign-in required",
                "explanation":"WHAT HAPPENED: the provider rejected your credentials.",
                "next_step":"NEXT STEP: open Providers, select Connect for this provider, then retry after signing in.",
                "facts":[["Wrapper",message]],"status":null,"request_id":null,"log_id":null,
                "provider_message":null,"wrapper_message":message,"provider_id":null,
                "is_retryable":false,"attempts":null,"body":null,
            }
        }))
    }

    pub fn output_feedback(&self, next_iteration: u64, original: &str) -> String {
        let r = &self.recovery;
        let token = |pick: fn(&Usage) -> u64| {
            r.usage
                .as_ref()
                .map(pick)
                .map_or_else(|| "?".into(), |n| n.to_string())
        };
        let mut message = format!(
            "Provider stopped the response at its output budget ({} output tokens, {} of them hidden reasoning).",
            token(|u| u.output),
            token(|u| u.reasoning)
        );
        if r.output_resends > 0 {
            message.push_str(" Vis already re-sent the request once with a larger budget.");
        }
        let mut data = json!({"phase":"llm-provider/generate","type":"llm-provider/output-budget-exhausted","iteration":next_iteration,"output-tokens":r.usage.as_ref().map(|u|u.output),"reasoning-tokens":r.usage.as_ref().map(|u|u.reasoning),"hint":"Do not continue the broad strategy. Use a compact path now: one small probe if essential, otherwise stop, report the exact impediment, and ask for confirmation before more changes. Avoid dumping large maps, file contents, diffs, or repeated diagnostics."});
        if let Some(budget) = r.next_output_budget {
            message.push_str(&format!(
                " The next request asks for {budget} output tokens."
            ));
            data["next-output-budget"] = json!(budget);
        }
        data["message"] = json!(message);
        format!(
            "[Iteration {next_iteration}]\n;; llm-provider-error =\n{data}\nOriginal request: {original}"
        )
    }

    pub fn card(&self, id: &str, route: Option<&Route>, message: &str) -> Value {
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
            OutputBudgetExhausted => (
                "output-budget-too-small",
                "Output token budget too small",
                "Raise the output token budget or drop the override, then retry.",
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
            InvalidRequest if code == Some("model_metadata_unavailable") => (
                "model-metadata",
                "Model limits unavailable",
                "Refresh the provider's model list and retry, configure verified model limits, or choose another model.",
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
        let explanation = bounded(&explanation);
        let content = json!({"id":id,"type":"error","code":format!("provider_{}",kind.replace('-',"_")),"kind":kind,"title":title,"explanation":explanation,"next_step":next_step,
            "retryable":c.retryable && kind!="refusal","message":bounded(&format!("{title}\n\nWHAT HAPPENED: {explanation}\n\nNEXT STEP: {next_step}"))});
        let mut content = content;
        if let Some(n) = c.status {
            content["status"] = json!(n);
        }
        if let Some(request) = &c.request_id {
            content["request_id"] = json!(request);
        }
        if let Some(route) = route {
            content["provider"] = json!(route.provider);
        }
        content
    }
}
