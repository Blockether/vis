//! Continue the requests that the provider still has in its cache.

use serde_json::json;
use std::borrow::Cow;
use vis_engine::{
    cache::{Checkpoint, Namespace, Target},
    driver::CallRequest,
};
use vis_llm_providers::{
    canonical::{
        CanonicalRequest, Content, FinalResponse, FinishReason, Message, MessageKind, Role, Route,
    },
    codec::ProviderFacts,
    presets::ApiStyle,
};

pub(super) struct Prepared<'a> {
    pub request: Cow<'a, CanonicalRequest>,
    route: Route,
    context: Namespace,
    at_ms: u64,
}

pub(super) fn prepare<'a>(
    call: &CallRequest,
    request: &'a CanonicalRequest,
    facts: &ProviderFacts,
    style: ApiStyle,
    at: i64,
) -> Option<Prepared<'a>> {
    let prefix = call.cache.as_ref()?;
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
    let at_ms = u64::try_from(at).ok()?;
    let route = Route {
        provider: facts.provider.clone(),
        model: request.model.clone(),
    };
    let context = namespace(request, facts, style);
    let target = Target {
        route: &route,
        context: &context,
        now_ms: at_ms,
    };
    let mut request = Cow::Borrowed(request);
    let mut shared = 0;
    let prior = prefix.prior.as_deref();
    if let Some(Ok(resumed)) = prior.map(|prior| prior.resume(target, &request.messages)) {
        shared = resumed.kept;
        let mut next = request.into_owned();
        next.messages = resumed.messages;
        request = Cow::Owned(next);
    }
    if let Some(last) = &prefix.last {
        shared = last.shared(&request.messages);
    }
    if needs_mark(&request.messages, shared) {
        mark_shared(&mut request.to_mut().messages, shared);
    }
    Some(Prepared {
        request,
        route,
        context,
        at_ms,
    })
}

/// The marks that one request can carry.
const MARKS: usize = 4;

/// The provider looks only a few blocks back from a mark. So the end of the messages that
/// it already read needs its own mark: a fold can be far before the end of the request.
fn needs_mark(messages: &[Message], shared: usize) -> bool {
    let last = shared.checked_sub(1).and_then(|at| messages.get(at));
    last.is_some_and(|m| m.role != Role::System && !is_marked(m)) && messages.iter().any(is_marked)
}

fn is_marked(message: &Message) -> bool {
    message.parts.iter().any(|part| part.cache.is_some())
}

/// Mark the last shared message. When there are too many marks, the oldest one after the
/// rules goes: the marks at the end start the next request.
fn mark_shared(messages: &mut [Message], shared: usize) {
    let marks = || {
        messages
            .iter()
            .flat_map(|m| &m.parts)
            .filter_map(|p| p.cache)
    };
    let Some(ttl) = marks().next() else {
        return;
    };
    let mut extra = marks().count().saturating_add(1).saturating_sub(MARKS);
    let turns = messages.iter_mut().filter(|m| m.role != Role::System);
    for message in turns.filter(|m| is_marked(m)) {
        for (_, mark) in message.parts.cache_marks().filter(|(_, m)| m.is_some()) {
            if extra > 0 {
                *mark = None;
                extra = extra.saturating_sub(1);
            }
        }
    }
    let last = shared.checked_sub(1).and_then(|at| messages.get_mut(at));
    if let Some((_, mark)) = last.and_then(|message| {
        let mut parts = message.parts.cache_marks();
        parts.rfind(|(content, _)| !matches!(content, Content::Thinking { .. }))
    }) {
        *mark = Some(ttl);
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
    /// The messages that the provider has when it starts to answer.
    pub(super) fn sent(&self) -> Checkpoint {
        let mut messages = self.request.messages.clone();
        for message in messages.iter_mut().filter(|m| is_marked(m)) {
            for (_, mark) in message.parts.cache_marks() {
                *mark = None;
            }
        }
        Checkpoint {
            route: self.route.clone(),
            context: self.context.clone(),
            at_ms: self.at_ms,
            messages,
        }
    }

    /// The same with the answer, when the answer ends the turn.
    pub(super) fn answered(&self, reply: &FinalResponse) -> Option<Checkpoint> {
        let has_calls = reply
            .parts
            .iter()
            .any(|p| matches!(p.content, Content::ToolCall(_)));
        if reply.finish != Some(FinishReason::Stop)
            || has_calls
            || reply.parts.is_empty()
            || reply.continuation.model_fallback.is_some()
            || reply.route.as_ref() != Some(&self.route)
        {
            return None;
        }
        let mut sent = self.sent();
        sent.messages.push(
            Message {
                role: Role::Assistant,
                parts: reply.parts.clone().into(),
                origin: Some(self.route.clone()),
                finish: reply.finish.clone(),
            }
            .with_kind(MessageKind::AssistantResponse),
        );
        Some(sent)
    }
}
