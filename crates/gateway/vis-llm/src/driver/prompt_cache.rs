//! Continue the requests that the provider still has in its cache.

use std::borrow::Cow;
use vis_engine::{
    cache::{Checkpoint, Namespace, Target},
    driver::CallRequest,
    request_health::size,
};
use vis_llm_providers::ports::Header;
use vis_llm_providers::{
    canonical::{
        CacheTtl, CanonicalRequest, Content, FinalResponse, FinishReason, Message, MessageKind,
        Role, Route,
    },
    codec::ProviderFacts,
    presets::ApiStyle,
};

pub(super) struct Prepared<'a> {
    pub request: Cow<'a, CanonicalRequest>,
    route: Route,
    context: Namespace,
    at_ms: u64,
    starts: Vec<usize>,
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
    let mut starts = Vec::new();
    let prior = prefix.prior.as_deref();
    if let Some((prior, Ok(resumed))) = prior.map(|p| (p, p.resume(target, &request.messages))) {
        starts.extend(prior.ends.iter().filter(|end| **end <= resumed.kept));
        request = Cow::Owned(request.with_messages(resumed.messages));
    }
    if let Some(last) = &prefix.last {
        starts = last.saved_starts(target, &request.messages);
    }
    if request.messages.iter().any(is_marked) {
        starts = place(&mut request.to_mut().messages, starts);
    }
    Some(Prepared {
        request,
        route,
        context,
        at_ms,
        starts,
    })
}

/// The marks that one request can carry.
const MARKS: usize = 4;

fn is_marked(message: &Message) -> bool {
    message.parts.iter().any(|part| part.cache.is_some())
}

/// A line that goes away with the step after it. A saved start with that line is then lost.
fn is_note(message: &Message) -> bool {
    let kind = message.parts.kind();
    matches!(
        kind,
        Some(MessageKind::PressureHint | MessageKind::ContextUpdate)
    )
}

/// A thought takes no mark, and the wire has no blank text.
fn can_end(message: &Message) -> bool {
    let mut parts = message.parts.iter().map(|part| &part.content);
    let last = parts.rfind(|part| !matches!(part, Content::Thinking { .. }));
    message.role != Role::System
        && last
            .is_some_and(|part| !matches!(part, Content::Text { text } if text.trim().is_empty()))
}

/// Mark the end of the first `count` messages. Return whether that is a new mark.
fn mark(messages: &mut [Message], count: usize, ttl: CacheTtl) -> bool {
    let last = count.checked_sub(1).and_then(|at| messages.get_mut(at));
    let part = last.filter(|m| can_end(m)).and_then(|message| {
        let mut parts = message.parts.cache_marks();
        parts.rfind(|(content, _)| !matches!(content, Content::Thinking { .. }))
    });
    part.is_some_and(|(_, mark)| mark.replace(ttl).is_none())
}

/// Place the marks after the rules. Return each start that the provider has after this
/// request, as its count of messages.
///
/// A mark saves the start of the request up to it. A later request finds a saved start only
/// from a mark at most 20 blocks after it. So the longest of `starts` gets a mark, and the
/// last step of this request. A free mark halves the longest part without a saved start: a fold
/// there then pays only for what follows that mark.
fn place(messages: &mut [Message], mut starts: Vec<usize>) -> Vec<usize> {
    let mut parts = messages.iter().flat_map(|m| m.parts.iter());
    let ttl = parts.find_map(|part| part.cache);
    let Some((ttl, marked)) = ttl.zip(messages.iter().rposition(is_marked)) else {
        return starts;
    };
    let mut free = MARKS;
    for message in messages.iter_mut().filter(|m| is_marked(m)) {
        let is_rule = message.role == Role::System;
        for (_, mark) in message.parts.cache_marks().filter(|(_, m)| m.is_some()) {
            if is_rule {
                free = free.saturating_sub(1);
            } else {
                *mark = None;
            }
        }
    }
    let mut sent = messages.iter().take(marked.saturating_add(1));
    let last = sent.rposition(|message| !is_note(message));
    let end = last.map_or(0, |at| at.saturating_add(1));
    let messages = messages.get_mut(..end).unwrap_or_default();
    let read = starts.iter().max().copied();
    let mut places = read.into_iter().chain([end]);
    while free > 0
        && let Some(count) = places.next().or_else(|| middle(messages, &starts))
    {
        if mark(messages, count, ttl) {
            free = free.saturating_sub(1);
            starts.push(count);
        }
    }
    starts.sort_unstable();
    starts.dedup();
    starts
}

/// The end of a message that is farthest from each saved start, in tokens. A long turn has a
/// saved start for each of its steps, so one pass reads both lists.
fn middle(messages: &[Message], starts: &[usize]) -> Option<usize> {
    let mut starts = starts.to_vec();
    starts.sort_unstable();
    let mut starts = starts.into_iter().peekable();
    let (mut total, mut saved) = (0_u64, 0_u64);
    // The ends after the last saved start. The next one can be nearer.
    let mut open = Vec::new();
    let mut far = None;
    for (count, message) in (1..).zip(messages).filter(|(_, m)| m.role != Role::System) {
        total = total.saturating_add(size(message).tokens);
        while starts.next_if(|start| *start < count).is_some() {}
        if starts.peek() == Some(&count) {
            let near = |(end, count): (u64, usize)| {
                let gap = end.saturating_sub(saved).min(total.saturating_sub(end));
                (gap, count)
            };
            far = far.max(open.drain(..).map(near).max());
            saved = total;
        } else if can_end(message) {
            open.push((total, count));
        }
    }
    let last = open
        .into_iter()
        .map(|(end, count)| (end.saturating_sub(saved), count));
    far.max(last.max())
        .filter(|(gap, _)| *gap > 0)
        .map(|(_, count)| count)
}

pub(super) fn namespace(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    style: ApiStyle,
) -> Namespace {
    let fixed = vis_codec::json::to_string(&(
        &request.tools,
        &request.tool_choice,
        &facts.anthropic_identity,
    ));
    // A request has only string map keys, so it always has a text.
    let fixed = fixed.unwrap_or_default();
    let headers: Vec<_> = facts
        .headers
        .iter()
        .filter(|(name, _)| {
            ["account", "organization", "project"]
                .iter()
                .any(|part| name.contains(part))
                || (request.cache_account.is_none()
                    && Header::named(name).is_some_and(Header::is_auth))
        })
        .collect();
    // The material holds credentials and headers. Only its digest leaves this function.
    let material = (
        &facts.provider,
        &request.model,
        style as u8,
        &facts.base_url,
        &facts.responses_path,
        &request.cache_account,
        &request.cache_key,
        headers,
        &fixed,
        &facts.extra_body,
        facts.disable_explicit_cache,
        facts.stateless_items,
        facts.strip_additional_properties,
    );
    Namespace::from_material(&material, &fixed)
}

impl Prepared<'_> {
    /// The messages that the provider has when it starts to answer.
    pub(super) fn sent(&self) -> Checkpoint {
        // The answer can follow.
        let mut messages = Vec::with_capacity(self.request.messages.len().saturating_add(1));
        messages.extend_from_slice(&self.request.messages);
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
            ends: self.starts.clone(),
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
                parts: reply.parts.clone(),
                origin: Some(self.route.clone().into()),
                finish: reply.finish.clone(),
            }
            .with_kind(MessageKind::AssistantResponse),
        );
        Some(sent)
    }
}
