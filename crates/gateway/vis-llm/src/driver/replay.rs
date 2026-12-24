use super::*;
use vis_llm_providers::canonical::{Message, Role, ToolCall};

/// The calls of the last assistant message whose ids changed, as (saved, incoming).
/// Each of them needs its result in the same order.
#[derive(Default)]
struct Renamed<'a> {
    calls: Vec<(&'a str, &'a str)>,
    results: usize,
}

impl<'a> Renamed<'a> {
    /// `scope` is the turn and step of the results that follow the call.
    fn call(&mut self, scope: Option<(u64, u64)>, old: &'a ToolCall, new: &'a ToolCall) -> bool {
        let is_same = old.name == new.name
            && old.input == new.input
            && scope.is_some_and(|(turn, step)| {
                new.id == format!("vis_t{turn}_i{step}_{}", self.calls.len())
            });
        self.calls.push((&old.id, &new.id));
        is_same
    }

    fn result(&mut self, old: &str, new: &str) -> bool {
        let is_same = self.calls.get(self.results) == Some(&(old, new));
        self.results = self.results.saturating_add(1);
        is_same
    }

    /// Forget the calls. False when one of them has no result.
    fn close(&mut self) -> bool {
        let is_answered = self.results == self.calls.len();
        self.calls.clear();
        is_answered
    }
}

/// The incoming message names another route or finish than the saved one.
fn contradicts(old: &Message, new: &Message) -> bool {
    new.origin.is_some() && new.origin != old.origin
        || new.finish.is_some() && new.finish != old.finish
}

// The store projects completed turns to public text and deterministic call IDs.
// Check that projection against the driver's own completed reply. Never accept
// edited text, pixels, arguments or unmatched call/result pairs.
pub(super) fn settled(history: &[Message], incoming: &[Message]) -> bool {
    let mut pending = Renamed::default();
    for (index, (old, new)) in history.iter().zip(incoming).enumerate() {
        if old.role != new.role {
            return false;
        }
        if pending.calls.is_empty() && old == new {
            continue;
        }
        if old.role == Role::Assistant && contradicts(old, new) {
            return false;
        }
        let mut previous = old.parts.iter().filter(|p| {
            !(old.role == Role::Assistant
                && new.origin.is_none()
                && matches!(p.content, Content::Thinking { .. }))
        });
        pending.results = 0;
        for part in &new.parts {
            let Some(saved) = previous.next() else {
                return false;
            };
            let is_same = match (&saved.content, &part.content) {
                (Content::ToolCall(a), Content::ToolCall(b)) if a.id != b.id => {
                    let next = history.get(index.saturating_add(1));
                    let scope = next.and_then(|m| m.parts.result_scope());
                    old.role == Role::Assistant && pending.call(scope, a, b)
                }
                (
                    Content::ToolResult {
                        id: a,
                        text: x,
                        is_error: failed,
                    },
                    Content::ToolResult {
                        id: b,
                        text: y,
                        is_error: fails,
                    },
                ) if a != b => {
                    old.role == Role::User
                        && old.parts.result_scope() == new.parts.result_scope()
                        && x == y
                        && failed == fails
                        && pending.result(a, b)
                }
                (a, b) => a == b,
            };
            if !is_same {
                return false;
            }
        }
        if previous.next().is_some() {
            return false;
        }
        if old.role != Role::Assistant && !pending.close() {
            return false;
        }
    }
    pending.calls.is_empty() && incoming.len() == history.len()
}

use vis_engine::cache::{MESSAGE_LIMIT, Namespace, ttl_ms};
use vis_llm_providers::canonical::MessageKind;

const LIMIT: usize = 64;
const MAX_PAYLOAD: usize = 12 * 1024 * 1024;
/// The bytes of all kept histories.
const MAX_TOTAL: usize = 64 * 1024 * 1024;

#[derive(Default)]
pub(super) struct Pool(BTreeMap<String, Saved>);

struct Saved {
    turn: String,
    namespace: Namespace,
    at: u64,
    bytes: usize,
    history: Vec<Message>,
}

pub(super) fn namespace(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    style: ApiStyle,
) -> Option<Namespace> {
    (style == ApiStyle::Messages
        && matches!(
            facts.provider.as_str(),
            "anthropic" | "anthropic-coding-plan"
        )
        && !request.background
        && request.evicted_image.is_none()
        && request
            .messages
            .iter()
            .flat_map(|m| &m.parts)
            .any(|p| matches!(p.content, Content::Image { .. })))
    .then(|| prompt_cache::namespace(request, facts, style))
}

impl Pool {
    pub(super) fn clear(&mut self) {
        self.0.clear();
    }
    pub(super) fn resume(
        &self,
        thread: &str,
        turn: &str,
        namespace: &Namespace,
        request: &CanonicalRequest,
        now: u64,
    ) -> Option<CanonicalRequest> {
        let prior = self.0.get(thread)?;
        if prior.turn == turn
            || &prior.namespace != namespace
            || now.checked_sub(prior.at)? > ttl_ms("anthropic")
        {
            return None;
        }
        let suffix = request.messages.get(prior.history.len()..)?;
        let (next, rest) = suffix.split_first()?;
        if next.parts.kind() != Some(MessageKind::UserRequest)
            || rest
                .iter()
                .any(|m| m.parts.kind() == Some(MessageKind::UserRequest))
        {
            return None;
        }
        restore(&prior.history, request)
    }
    pub(super) fn save(
        &mut self,
        thread: &str,
        turn: &str,
        namespace: Namespace,
        request: &CanonicalRequest,
        reply: &FinalResponse,
        now: u64,
    ) {
        if reply.finish != Some(FinishReason::Stop)
            || reply.parts.is_empty()
            || reply.continuation.model_fallback.is_some()
        {
            return;
        }
        self.0.remove(thread);
        if request.messages.len() >= MESSAGE_LIMIT {
            return;
        }
        let mut history = request.messages.clone();
        history.push(Message {
            role: Role::Assistant,
            origin: reply.route.clone(),
            finish: reply.finish.clone(),
            parts: reply.parts.clone().into(),
        });
        let mut remaining = MAX_PAYLOAD;
        for part in history.iter().flat_map(|m| &m.parts) {
            let bytes = match &part.content {
                Content::Image { url, .. } => url.len(),
                Content::Text { text } | Content::ToolResult { text, .. } => text.len(),
                Content::Thinking {
                    text, signature, ..
                } => text
                    .len()
                    .saturating_add(signature.as_ref().map_or(0, String::len)),
                Content::ToolCall(call) => call.input.to_string().len(),
                Content::Audio { .. } | Content::Video { .. } | Content::Document { .. } => return,
            };
            let Some(left) = remaining.checked_sub(bytes.saturating_add(size_of_val(part))) else {
                return;
            };
            remaining = left;
        }
        let bytes = MAX_PAYLOAD.saturating_sub(remaining);
        self.make_room(bytes, now);
        self.0.insert(
            thread.to_owned(),
            Saved {
                turn: turn.into(),
                at: now,
                bytes,
                namespace,
                history,
            },
        );
    }

    /// Drop the histories that the provider forgot, then the oldest ones, until `bytes`
    /// more have a place.
    fn make_room(&mut self, bytes: usize, now: u64) {
        self.0
            .retain(|_, saved| now.saturating_sub(saved.at) <= ttl_ms("anthropic"));
        let mut total = self
            .0
            .values()
            .fold(bytes, |sum, saved| sum.saturating_add(saved.bytes));
        while self.0.len() >= LIMIT || total > MAX_TOTAL {
            let oldest = self.0.iter().min_by_key(|(_, saved)| saved.at);
            let Some(key) = oldest.map(|(key, _)| key.clone()) else {
                return;
            };
            if let Some(saved) = self.0.remove(&key) {
                total = total.saturating_sub(saved.bytes);
            }
        }
    }
}

// Restore only the provider-owned parts. Keep the new request's breakpoints,
// including the rolling anchor after the latest tool result.
fn restore(old: &[Message], request: &CanonicalRequest) -> Option<CanonicalRequest> {
    if !settled(old, request.messages.get(..old.len())?) {
        return None;
    }
    let mut resumed = request.clone();
    for (saved, new) in old.iter().zip(&mut resumed.messages) {
        if saved.role != Role::Assistant && saved.parts.result_scope().is_none() {
            continue;
        }
        if saved == new {
            continue;
        }
        let mut parts = saved.parts.clone();
        let mut marks = new.parts.iter();
        for (content, mark) in parts.cache_marks() {
            *mark = if new.origin.is_none() && matches!(content, Content::Thinking { .. }) {
                None
            } else {
                marks.next()?.cache
            };
        }
        new.parts = parts;
        new.origin.clone_from(&saved.origin);
        new.finish.clone_from(&saved.finish);
    }
    Some(resumed)
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_engine::transcript::text_message;
    #[test]
    fn only_a_fresh_adjacent_image_turn_in_the_same_namespace_can_resume() {
        let mut pool = Pool::default();
        let mut request = CanonicalRequest {
            model: "model".into(),
            cache_account: Some("one".into()),
            ..Default::default()
        };
        let mut user = text_message(Role::User, "image").with_kind(MessageKind::UserRequest);
        user.parts.push(
            Content::Image {
                url: "png".into(),
                detail: None,
            }
            .into(),
        );
        request.messages.push(user);
        let facts = ProviderFacts {
            provider: "anthropic".into(),
            ..Default::default()
        };
        let ns = namespace(&request, &facts, ApiStyle::Messages).unwrap();
        let answer = text_message(Role::Assistant, "answer");
        let reply = FinalResponse {
            parts: answer.parts.to_vec(),
            finish: Some(FinishReason::Stop),
            ..Default::default()
        };
        pool.save("thread", "one", ns.clone(), &request, &reply, 10);
        request.messages.push(answer);
        let next = text_message(Role::User, "next").with_kind(MessageKind::UserRequest);
        request.messages.push(next.clone());
        assert!(pool.resume("thread", "two", &ns, &request, 11).is_some());
        assert!(pool.resume("other", "two", &ns, &request, 11).is_none());
        assert!(pool.resume("thread", "one", &ns, &request, 11).is_none());
        assert!(
            pool.resume("thread", "two", &ns, &request, 11 + ttl_ms("anthropic"))
                .is_none()
        );
        request.cache_account = Some("two".into());
        let other = namespace(&request, &facts, ApiStyle::Messages).unwrap();
        assert!(pool.resume("thread", "two", &other, &request, 11).is_none());
        request.messages.push(next);
        assert!(pool.resume("thread", "three", &ns, &request, 11).is_none());
    }
    #[test]
    fn replay_restores_provider_thinking_without_moving_cache_marks() {
        let mut old = text_message(Role::Assistant, "answer");
        old.parts.insert(
            0,
            Content::Thinking {
                text: "".into(),
                signature: Some("signed".into()),
                redacted: false,
            }
            .into(),
        );
        let mut answer = text_message(Role::Assistant, "answer");
        answer.parts[0].cache = Some(CacheTtl::OneHour);
        let mut request = CanonicalRequest {
            messages: vec![answer, text_message(Role::User, "next")],
            ..Default::default()
        };
        let history = [old];
        let resumed = restore(&history, &request).unwrap();
        assert_eq!(resumed.messages[0].parts[0], history[0].parts[0]);
        assert_eq!(resumed.messages[0].parts[1].cache, Some(CacheTtl::OneHour));
        request.messages[0] = text_message(Role::Assistant, "edited");
        assert!(restore(&history, &request).is_none());
    }
}
