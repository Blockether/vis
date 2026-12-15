//! Match the namespace only after the account, route and request style are resolved.

mod pinned;

use serde_json::json;
use std::borrow::Cow;
use vis_engine::{
    cache::{self, Checkpoint, Completion, Namespace, Pending},
    driver::CallRequest,
};
use vis_llm_providers::{
    canonical::{CanonicalRequest, FinalResponse, FinishReason, Message, Role, Route},
    codec::ProviderFacts,
    presets::ApiStyle,
};

pub(super) struct Prepared<'a> {
    pub request: Cow<'a, CanonicalRequest>,
    pending: &'a Pending,
    route: Route,
    context: Namespace,
    at_ms: u64,
}

pub(super) fn prepare<'a>(
    call: &'a CallRequest,
    request: &'a CanonicalRequest,
    facts: &ProviderFacts,
    style: ApiStyle,
    at: i64,
    pinned_api_key: Option<&str>,
) -> Option<Prepared<'a>> {
    let pending = call.cache.as_deref()?;
    if !matches!(
        facts.provider.as_str(),
        "anthropic"
            | "anthropic-coding-plan"
            | "openai"
            | "openai-codex"
            | "github-copilot"
            | "zai"
            | "zai-coding-plan"
            | "alibaba-coding-plan"
            | "alibaba-token-plan"
            | "openrouter"
            | "antigravity"
            | "mistral"
            | "opencode-go"
    ) {
        return None;
    }
    let verified = pending.verify(&request.messages)?;
    let at_ms = u64::try_from(at).ok()?;
    let route = Route {
        provider: facts.provider.clone(),
        model: request.model.clone(),
    };
    let context = namespace(request, facts, style);
    let source_context = pending
        .prior
        .as_ref()
        .filter(|prior| prior.prompt_cache_context.id.starts_with("pcctx-v1-"))
        .and(pinned_api_key)
        .and_then(|key| pinned::namespace(request, facts, style, key));
    let carried = verified.carry(
        &route,
        source_context.as_ref().unwrap_or(&context),
        at_ms,
        cache::ttl_ms(&route.provider),
    );
    let request = match carried {
        Some(mut messages) => {
            let old = pending.prior.as_ref()?;
            let used = old
                .messages
                .iter()
                .flat_map(|m| &m.parts)
                .filter(|p| p.cache.is_some())
                .count();
            // Old anchors keep their positions. The suffix uses only free slots.
            let mut free = 4usize.saturating_sub(used);
            for part in messages
                .get_mut(old.messages.len()..)
                .unwrap_or_default()
                .iter_mut()
                .rev()
                .flat_map(|m| m.parts.iter_mut().rev())
            {
                if part.cache.is_some() {
                    if free == 0 {
                        part.cache = None;
                    } else {
                        free -= 1;
                    }
                }
            }
            let mut resumed = request.clone();
            resumed.messages = messages;
            Cow::Owned(resumed)
        }
        None => Cow::Borrowed(request),
    };
    Some(Prepared {
        request,
        pending,
        route,
        context,
        at_ms,
    })
}

fn namespace(request: &CanonicalRequest, facts: &ProviderFacts, style: ApiStyle) -> Namespace {
    let fixed = json!([request.tools, request.tool_choice, facts.anthropic_identity]).to_string();
    let headers: Vec<_> = facts
        .headers
        .iter()
        .filter(|(k, _)| {
            let name = k.to_ascii_lowercase();
            name.contains("account")
                || name.contains("organization")
                || name.contains("project")
                || (request.cache_account.is_none()
                    && matches!(
                        name.as_str(),
                        "authorization" | "x-api-key" | "x-goog-api-key"
                    ))
        })
        .collect();
    let material = json!([
        facts.provider,
        request.model,
        style as u8,
        facts.base_url,
        facts.responses_path,
        request.cache_account,
        request.cache_key,
        headers,
        fixed,
        facts.extra_body,
        facts.disable_explicit_cache,
        facts.stateless_items,
        facts.strip_additional_properties,
    ])
    .to_string();
    // Do not write credential or header material to the store.
    Namespace::from_material(&material, &fixed)
}

impl Prepared<'_> {
    pub fn confirm(self, reply: &FinalResponse) -> Option<Checkpoint> {
        if reply.finish != Some(FinishReason::Stop)
            || reply.continuation.model_fallback.is_some()
            || reply.route.as_ref() != Some(&self.route)
        {
            return None;
        }
        let input_tokens = reply.usage.as_ref()?.input;
        if input_tokens == 0
            || reply.parts.is_empty()
            || self.request.messages.len() > cache::MESSAGE_LIMIT
        {
            return None;
        }
        let messages = self.request.into_owned().messages;
        let weights = messages
            .iter()
            .map(|message| cache::fingerprint(message).weight)
            .collect();
        Some(Checkpoint {
            messages,
            weights,
            input_tokens,
            at_ms: self.at_ms,
            route: self.route.clone(),
            prompt_cache_context: self.context,
            completed_turn: Completion {
                turn_position: self.pending.turn_position,
                stable_message_count: self.pending.stable_count,
                summaries: vec![],
                canonical_tail: vec![Message {
                    role: Role::Assistant,
                    parts: reply.parts.clone().into(),
                    origin: Some(self.route),
                    finish: reply.finish.clone(),
                }],
            },
            standing_ctx: self.pending.standing.clone(),
        })
    }
}
