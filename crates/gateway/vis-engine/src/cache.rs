//! Cache continuity uses a route, an opaque provider namespace, and exact prefix facts.

use crate::{
    context::Fields,
    fold::{Intent, Scope},
    queue::blank,
};
mod stored;

use serde::{Deserialize, Serialize};
use std::{rc::Rc, sync::Arc};
use vis_codec::etag::sha256_hex;
pub use vis_llm_providers::canonical::Fingerprint;
use vis_llm_providers::canonical::{CanonicalRequest, Content, Message, Route};

pub const ROUTE_LIMIT: usize = 8;
pub const MESSAGE_LIMIT: usize = 4096;

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Namespace {
    pub id: String,
    pub fixed_prefix_weight: u64,
}

impl Namespace {
    pub fn from_material(material: &str, fixed: &str) -> Self {
        Self {
            id: format!("pcctx-rust-v1-{}", sha256_hex(material.as_bytes())),
            fixed_prefix_weight: fixed.encode_utf16().count() as u64,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Standing {
    pub block: String,
    pub baseline: Fields,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Completion {
    pub turn_position: u64,
    pub stable_message_count: usize,
    pub summaries: Vec<Intent>,
    /// A valid explicit empty tail is distinct from a missing tail.
    pub canonical_tail: Vec<Message>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Checkpoint {
    pub route: Route,
    pub prompt_cache_context: Namespace,
    pub messages: Vec<Message>,
    pub weights: Vec<u64>,
    pub input_tokens: u64,
    pub at_ms: u64,
    pub completed_turn: Completion,
    pub standing_ctx: Standing,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Resume<'a> {
    pub route: &'a Route,
    pub context: &'a Namespace,
    pub now_ms: u64,
    pub ttl_ms: u64,
    pub turn_position: u64,
    pub summaries: &'a [Intent],
    pub stable: &'a [Message],
    pub turn_input: &'a [Message],
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Miss {
    Invalid,
    Route,
    Context,
    Expired,
    Turn,
    Folds,
    Stable,
}

impl Checkpoint {
    /// `self` is best effort. A miss always uses the canonical conversation.
    pub fn resume(&self, resume: Resume<'_>) -> Result<Vec<Message>, Miss> {
        if self.messages.is_empty()
            || self.messages.len() != self.weights.len()
            || blank(&self.prompt_cache_context.id)
        {
            return Err(Miss::Invalid);
        }
        if self.route != *resume.route {
            return Err(Miss::Route);
        }
        if self.prompt_cache_context != *resume.context {
            return Err(Miss::Context);
        }
        if !fresh(self.at_ms, resume.now_ms, resume.ttl_ms) {
            return Err(Miss::Expired);
        }
        if self.completed_turn.turn_position.checked_add(1) != Some(resume.turn_position) {
            return Err(Miss::Turn);
        }
        // The driver already folded this turn's input. Only the earlier
        // turns come from the checkpoint, so their folds must still match.
        let added = resume
            .summaries
            .strip_prefix(self.completed_turn.summaries.as_slice())
            .ok_or(Miss::Folds)?;
        if !added.iter().all(|intent| {
            intent.issued_turn == resume.turn_position
                && intent.turns.is_empty()
                && !intent.scopes.is_empty()
                && intent.scopes.iter().all(|key| {
                    Scope::parse(key).is_some_and(|scope| scope.turn == resume.turn_position)
                })
        }) {
            return Err(Miss::Folds);
        }
        let rest = match self.messages.strip_prefix(resume.stable) {
            Some(rest)
                if !resume.stable.is_empty()
                    && resume.stable.len() == self.completed_turn.stable_message_count =>
            {
                rest
            }
            _ => return Err(Miss::Stable),
        };
        Ok(resume
            .stable
            .iter()
            .chain(rest)
            .chain(&self.completed_turn.canonical_tail)
            .chain(resume.turn_input)
            .cloned()
            .collect())
    }
}

/// The two Anthropic presets use the one-hour policy. Other presets use five minutes.
pub fn ttl_ms(provider: &str) -> u64 {
    if matches!(provider, "anthropic" | "anthropic-coding-plan") {
        3_600_000
    } else {
        300_000
    }
}

fn fresh(then: u64, now: u64, ttl: u64) -> bool {
    now.checked_sub(then).is_some_and(|age| age <= ttl)
}

/// The canonical history is still present until a resolved provider proves a hit.
#[derive(Clone, Debug, PartialEq)]
pub struct Pending {
    pub prior: Option<Rc<Checkpoint>>,
    pub turn_position: u64,
    pub stable_count: usize,
    pub history_end: usize,
    pub summaries: Vec<Intent>,
    pub base: Arc<CanonicalRequest>,
    pub standing: Standing,
}

#[derive(Debug)]
pub struct Verified<'a> {
    pending: &'a Pending,
    stable: &'a [Message],
    input: &'a [Message],
}

impl Pending {
    pub fn verify<'a>(&'a self, messages: &'a [Message]) -> Option<Verified<'a>> {
        let history = messages.get(..self.history_end)?;
        let base = self.base.messages.get(..self.history_end)?;
        if !history.iter().zip(base).all(|(a, b)| same_content(a, b)) {
            return None;
        }
        Some(Verified {
            pending: self,
            stable: history.get(..self.stable_count)?,
            input: messages.get(self.history_end..)?,
        })
    }
}

impl Verified<'_> {
    pub fn carry(
        &self,
        route: &Route,
        context: &Namespace,
        now_ms: u64,
        ttl_ms: u64,
    ) -> Option<Vec<Message>> {
        let prior = self.pending.prior.as_ref()?;
        let stable = prior.messages.get(..self.stable.len())?;
        // Placement belongs to the provider. Compare the stable content, then
        // pass the verified old marks through to the exact-prefix check.
        if self.pending.standing != prior.standing_ctx
            || !stable
                .iter()
                .zip(self.stable)
                .all(|(a, b)| same_content(a, b))
        {
            return None;
        }
        prior
            .resume(Resume {
                route,
                context,
                now_ms,
                ttl_ms,
                turn_position: self.pending.turn_position,
                summaries: &self.pending.summaries,
                stable,
                turn_input: self.input,
            })
            .ok()
    }
}

fn same_content(a: &Message, b: &Message) -> bool {
    a.role == b.role
        && a.origin == b.origin
        && a.finish == b.finish
        && a.parts.replay_marks() == b.parts.replay_marks()
        && a.parts.len() == b.parts.len()
        && a.parts
            .iter()
            .zip(&b.parts)
            .all(|(a, b)| match (&a.content, &b.content) {
                (Content::ToolCall(a), Content::ToolCall(b)) => {
                    a.id == b.id && a.name == b.name && same_json(&a.input, &b.input)
                }
                (a, b) => a == b,
            })
}

fn same_json(a: &serde_json::Value, b: &serde_json::Value) -> bool {
    use serde_json::Value;
    match (a, b) {
        (Value::Object(a), Value::Object(b)) => {
            a.len() == b.len()
                && a.iter()
                    .all(|(key, value)| b.get(key).is_some_and(|other| same_json(value, other)))
        }
        (Value::Array(a), Value::Array(b)) => {
            a.len() == b.len() && a.iter().zip(b).all(|(a, b)| same_json(a, b))
        }
        // Number equality alone treats -0.0 as 0.0, unlike canonical JSON.
        (Value::Number(a), Value::Number(b)) => a.to_string() == b.to_string(),
        _ => a == b,
    }
}

pub fn fingerprint(message: &Message) -> Fingerprint {
    message.fingerprint(make_fingerprint)
}

fn make_fingerprint(message: &Message) -> Fingerprint {
    fn order(value: &mut serde_json::Value) {
        match value {
            serde_json::Value::Object(map) => {
                map.sort_keys();
                map.values_mut().for_each(order);
            }
            serde_json::Value::Array(items) => items.iter_mut().for_each(order),
            _ => {}
        }
    }
    let mut m = message.clone();
    if m.parts.iter().any(|p| p.cache.is_some()) {
        for (_, mark) in m.parts.cache_marks() {
            *mark = None;
        }
    }
    #[expect(
        clippy::expect_used,
        reason = "a Message has only string map keys, so it always serializes"
    )]
    let mut value = serde_json::to_value(m).expect("message is JSON");
    order(&mut value);
    let rendered = value.to_string();
    Fingerprint {
        hash: vis_codec::etag::sha256(rendered.as_bytes()),
        weight: rendered.encode_utf16().count() as u64,
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Sample {
    pub route: Route,
    pub context: Namespace,
    pub at_ms: u64,
    pub input_tokens: u64,
    fingerprints: Vec<Fingerprint>,
    breakpoints: Vec<usize>,
}

/// Reuse fingerprints only for the unchanged settled messages in a request.
#[derive(Clone, Debug, PartialEq)]
pub struct FingerprintSpan {
    start: usize,
    marks: Arc<Vec<Fingerprint>>,
}

/// Reuse the settled prefix without retaining prompt contents.
pub fn fingerprints(messages: &[Message], history: Option<&FingerprintSpan>) -> Vec<Fingerprint> {
    if messages.len() > MESSAGE_LIMIT {
        return Vec::new();
    }
    history
        .and_then(|span| span.collect(messages))
        .unwrap_or_else(|| messages.iter().map(fingerprint).collect())
}

impl FingerprintSpan {
    pub fn new(start: usize, marks: Arc<Vec<Fingerprint>>) -> Self {
        Self { start, marks }
    }

    fn collect(&self, messages: &[Message]) -> Option<Vec<Fingerprint>> {
        let head = messages.get(..self.start)?;
        let tail = messages.get(self.start.checked_add(self.marks.len())?..)?;
        Some(
            head.iter()
                .map(fingerprint)
                .chain(self.marks.iter().copied())
                .chain(tail.iter().map(fingerprint))
                .collect(),
        )
    }
}

impl Sample {
    pub fn new(
        route: Route,
        context: Namespace,
        at_ms: u64,
        input_tokens: u64,
        messages: &[Message],
        breakpoints: Vec<usize>,
    ) -> Self {
        Self::with_history(
            route,
            context,
            at_ms,
            input_tokens,
            messages,
            breakpoints,
            None,
        )
    }

    pub(crate) fn with_history(
        route: Route,
        context: Namespace,
        at_ms: u64,
        input_tokens: u64,
        messages: &[Message],
        breakpoints: Vec<usize>,
        history: Option<&FingerprintSpan>,
    ) -> Self {
        let fingerprints = fingerprints(messages, history);
        Self {
            route,
            context,
            at_ms,
            input_tokens,
            fingerprints,
            breakpoints,
        }
    }

    /// Estimate reuse, not billing. Charge actual cache read/write from the provider's usage.
    pub fn estimate(
        &self,
        context: &Namespace,
        messages: &[Message],
        now: u64,
        ttl: u64,
    ) -> Option<Reuse> {
        self.estimate_marks(context, messages.iter().map(fingerprint), now, ttl)
    }

    pub(crate) fn estimate_next(
        &self,
        next: &Self,
        messages: &[Message],
        ttl: u64,
    ) -> Option<Reuse> {
        if next.fingerprints.is_empty() {
            return self.estimate(&next.context, messages, next.at_ms, ttl);
        }
        self.estimate_marks(&next.context, next.fingerprints.iter(), next.at_ms, ttl)
    }

    fn estimate_marks(
        &self,
        context: &Namespace,
        fingerprints: impl Iterator<Item = impl std::borrow::Borrow<Fingerprint>>,
        now: u64,
        ttl: u64,
    ) -> Option<Reuse> {
        if &self.context != context
            || blank(&context.id)
            || !fresh(self.at_ms, now, ttl)
            || self.fingerprints.is_empty()
        {
            return None;
        }
        let shared = self
            .fingerprints
            .iter()
            .zip(fingerprints)
            .take_while(|(a, b)| *a == b.borrow())
            .count();
        if shared == self.fingerprints.len() {
            return Some(Reuse::Exact(self.input_tokens));
        }
        let through = self
            .breakpoints
            .iter()
            .copied()
            .filter(|i| *i < shared)
            .max()?
            + 1;
        let fixed = context.fixed_prefix_weight as u128;
        let weight =
            |prefix: &[Fingerprint]| prefix.iter().map(|f| f.weight as u128).sum::<u128>() + fixed;
        let total = weight(&self.fingerprints);
        if total == 0 {
            return None;
        }
        Some(Reuse::Estimated(
            (self.input_tokens as f64 * weight(self.fingerprints.get(..through)?) as f64
                / total as f64)
                .round() as u64,
        ))
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Reuse {
    Exact(u64),
    Estimated(u64),
}

#[derive(Clone, Debug, Default)]
pub struct Samples(Vec<Sample>);
impl Samples {
    pub fn update(&mut self, sample: Sample) {
        self.0.retain(|s| s.route != sample.route);
        self.0.push(sample);
        self.0.sort_by_key(|s| s.at_ms);
        if self.0.len() > ROUTE_LIMIT {
            self.0.remove(0);
        }
    }
    pub fn get(&self, route: &Route) -> Option<&Sample> {
        self.0.iter().find(|s| &s.route == route)
    }
}

/// The provider count prices the whole message set and the appended tail in the same units.
pub fn anchored_input(measured: u64, tail: u64, priming: u64) -> u64 {
    measured.saturating_add(tail.saturating_sub(priming))
}

/// Share a warm key across a session root. Never send the raw session root path.
pub fn root_key(root: Option<&str>, leader_id: Option<&str>) -> Option<String> {
    root.filter(|path| !path.is_empty())
        .map(|path| {
            let mut hash = sha256_hex(path.as_bytes());
            hash.truncate(32);
            format!("vis-ws-{hash}")
        })
        .or_else(|| leader_id.map(str::to_owned))
}

#[cfg(test)]
mod fingerprint_tests {
    use super::*;
    use crate::{request_health::estimate_message, transcript::text_message};
    use vis_llm_providers::canonical::{CacheTtl, FinishReason, Part, Role};

    /// Messages with every kind of content.
    fn samples() -> Vec<Message> {
        let contents = serde_json::json!([
            {"type":"text","text":"Zażółć \"gęślą\" 🦀\n\u{1}"},
            {"type":"image","url":"data:image/png;base64,iVBORw0KGgo=","detail":"low"},
            {"type":"image","url":"https://example.com/a.png","detail":null},
            {"type":"audio","media_type":"audio/wav","data":"AAAA"},
            {"type":"video","media_type":"video/mp4","data":"AAAA"},
            {"type":"document","name":"żółw.pdf","media_type":"application/pdf","data":"AAAA"},
            {"type":"thinking","text":"plan ♥","signature":"sig","redacted":false},
            {"type":"tool_call","id":"c1","name":"do",
                "input":{"z":[1,-0.0,1.5e300,{"b":null,"a":true}],"cache":"kept","code":"print(\"🦀\")\n"}},
            {"type":"tool_result","id":"c1","text":"a\tb\\ 漢字","is_error":true},
        ]);
        let contents: Vec<Content> = serde_json::from_value(contents).unwrap();
        let mut messages: Vec<_> = contents
            .iter()
            .map(|content| Message::new(Role::User, vec![content.clone().into()]))
            .collect();
        let mut whole = Message::new(
            Role::Assistant,
            contents.into_iter().map(Part::from).collect(),
        );
        whole.origin = Some(Route {
            provider: "p".into(),
            model: "m".into(),
        });
        whole.finish = Some(FinishReason::Other("late".into()));
        messages.push(whole);
        messages
    }

    /// The JSON text with sorted keys and without cache marks.
    fn canonical(value: serde_json::Value, depth: usize) -> String {
        match value {
            serde_json::Value::Object(map) => {
                let sorted: std::collections::BTreeMap<_, _> = map
                    .into_iter()
                    .filter(|(key, _)| depth != 2 || key != "cache")
                    .collect();
                let rows: Vec<_> = sorted
                    .into_iter()
                    .map(|(key, value)| {
                        format!("{}:{}", serde_json::json!(key), canonical(value, depth + 1))
                    })
                    .collect();
                format!("{{{}}}", rows.join(","))
            }
            serde_json::Value::Array(items) => {
                let rows: Vec<_> = items
                    .into_iter()
                    .map(|item| canonical(item, depth + 1))
                    .collect();
                format!("[{}]", rows.join(","))
            }
            value => value.to_string(),
        }
    }

    #[test]
    fn a_shared_measure_equals_a_measure_of_the_whole_text() {
        for mut message in samples() {
            for pass in 0..3 {
                let text = canonical(serde_json::to_value(&message).unwrap(), 0);
                assert_eq!(
                    fingerprint(&message),
                    Fingerprint {
                        hash: vis_codec::etag::sha256(text.as_bytes()),
                        weight: text.encode_utf16().count() as u64,
                    },
                    "{text}"
                );
                let tokens: u64 = message
                    .parts
                    .iter()
                    .map(|part| match &part.content {
                        Content::Text { text } | Content::Thinking { text, .. } => {
                            text.len().div_ceil(4) as u64
                        }
                        Content::Image { .. } => crate::image_tokens::part(part),
                        value => serde_json::to_string(value).unwrap().len().div_ceil(4) as u64,
                    })
                    .sum();
                assert_eq!(estimate_message(&message), tokens + 4, "{text}");
                // A mark keeps the measure. A write to the content must not.
                if pass == 0 {
                    for (_, mark) in message.parts.cache_marks() {
                        *mark = Some(CacheTtl::OneHour);
                    }
                } else {
                    let copy = message.parts[0].clone();
                    message.parts.push(copy);
                }
            }
        }
    }

    #[test]
    fn settled_fingerprints_are_exact_and_ignore_cache_marks() {
        let history = ["First", "Second", "Third"].map(|text| text_message(Role::User, text));
        let marks = history.iter().map(fingerprint).collect();
        let span = FingerprintSpan::new(1, Arc::new(marks));
        let mut messages = vec![text_message(Role::System, "Rules")];
        messages.extend(history);
        messages[2].parts[0].cache = Some(CacheTtl::FiveMinutes);
        messages.push(text_message(Role::User, "First live question"));
        let model = Route {
            provider: "local".into(),
            model: "local".into(),
        };
        let namespace = Namespace::from_material("test", "fixed");
        let make = |messages: &[Message], span: Option<&FingerprintSpan>| {
            Sample::with_history(
                model.clone(),
                namespace.clone(),
                42,
                100,
                messages,
                vec![0],
                span,
            )
        };
        let first = make(&messages, Some(&span));
        assert_eq!(first, make(&messages, None));
        messages.push(text_message(Role::Assistant, "Answer"));
        let appended = make(&messages, Some(&span));
        assert_eq!(
            first.estimate_next(&appended, &messages, 99),
            Some(Reuse::Exact(100))
        );
        messages[0] = text_message(Role::System, "Edited rules");
        let edited = make(&messages, Some(&span));
        assert_eq!(edited, make(&messages, None));
        assert_eq!(first.estimate_next(&edited, &messages, 99), None);
        messages.truncate(1);
        assert_eq!(make(&messages, Some(&span)), make(&messages, None));
    }
}
