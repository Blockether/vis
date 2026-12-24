//! Match the namespace only after the account, route and request style are resolved.

mod pinned;

use serde_json::json;
use std::borrow::Cow;
use vis_engine::{
    cache::{self, Checkpoint, Completion, Namespace, Pending},
    driver::CallRequest,
};
use vis_llm_providers::{
    canonical::{CanonicalRequest, FinalResponse, FinishReason, Message, MessageKind, Role, Route},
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
            let split = pending.prior.as_ref()?.messages.len();
            keep_marks(&mut messages, pending.stable_count, split);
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

/// The marks that one request can carry.
const MARKS: usize = 4;

/// Keep the marks of the shared rules and of the new turn. The old turns get the places
/// that stay free, the newest first. A mark is not part of the cached text, so the
/// provider still finds the old prefix. Without a mark in the new turn, each of its
/// steps would send all steps before it again as new input.
fn keep_marks(messages: &mut [Message], stable: usize, split: usize) {
    let marks = |messages: &[Message]| {
        let parts = messages.iter().flat_map(|m| &m.parts);
        parts.filter(|p| p.cache.is_some()).count()
    };
    let (old, new) = messages.split_at_mut(split.min(messages.len()));
    let (rules, old) = old.split_at_mut(stable.min(old.len()));
    let mut free = MARKS.saturating_sub(marks(rules).saturating_add(marks(new)));
    for (_, mark) in old
        .iter_mut()
        .rev()
        .filter(|m| m.parts.iter().any(|p| p.cache.is_some()))
        .flat_map(|m| m.parts.cache_marks().rev())
        .filter(|(_, mark)| mark.is_some())
    {
        if free == 0 {
            *mark = None;
        } else {
            free = free.saturating_sub(1);
        }
    }
}

pub(super) fn namespace(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    style: ApiStyle,
) -> Namespace {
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
    /// The request continues the saved messages of the last turn.
    pub(super) fn is_resumed(&self) -> bool {
        matches!(self.request, Cow::Owned(_))
    }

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
                summaries: self.pending.summaries.clone(),
                canonical_tail: vec![
                    Message {
                        role: Role::Assistant,
                        parts: reply.parts.clone().into(),
                        origin: Some(self.route),
                        finish: reply.finish.clone(),
                    }
                    .with_kind(MessageKind::AssistantResponse),
                ],
            },
            standing_ctx: self.pending.standing.clone(),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_engine::{cache::Standing, fold::Intent, transcript::text_message};
    use vis_llm_providers::canonical::Usage;

    #[test]
    fn confirmed_checkpoint_keeps_the_projection_ledger() {
        let base = CanonicalRequest {
            messages: vec![
                text_message(Role::System, "runtime"),
                text_message(Role::User, "gist"),
            ],
            ..Default::default()
        };
        let pending = Pending {
            prior: None,
            turn_position: 2,
            stable_count: 1,
            history_end: 2,
            base: base.clone().into(),
            summaries: vec![Intent {
                compaction: None,
                issued_turn: 2,
                issued_iteration: Some(1),
                gist: Some("gist".into()),
                scopes: Default::default(),
                turns: [1].into(),
            }],
            standing: Standing {
                block: String::new(),
                baseline: Default::default(),
            },
        };
        let route = Route {
            provider: "anthropic".into(),
            model: "selected".into(),
        };
        let prepared = Prepared {
            request: Cow::Borrowed(&base),
            pending: &pending,
            route: route.clone(),
            context: Namespace::from_material("route", "tools"),
            at_ms: 1000,
        };
        let reply = FinalResponse {
            parts: text_message(Role::Assistant, "accepted").parts.to_vec(),
            usage: Some(Usage {
                input: 20,
                ..Default::default()
            }),
            finish: Some(FinishReason::Stop),
            route: Some(route),
            ..Default::default()
        };
        let checkpoint = prepared.confirm(&reply).unwrap();
        let stored = Checkpoint::from_stored(&checkpoint.to_stored().unwrap()).unwrap();
        assert_eq!(stored.completed_turn.summaries, pending.summaries);
        assert_eq!(
            stored.completed_turn.canonical_tail[0].parts.kind(),
            Some(MessageKind::AssistantResponse)
        );
    }
}
