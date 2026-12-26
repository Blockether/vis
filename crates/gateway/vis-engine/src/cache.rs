//! Cache continuity uses a route, an opaque provider namespace, and exact prefix facts.

use crate::queue::blank;
pub mod replay;
mod rules;
mod stored;

use serde::{Deserialize, Serialize};
use std::sync::Arc;
use vis_codec::etag::sha256_hex;
pub use vis_llm_providers::canonical::Fingerprint;
use vis_llm_providers::canonical::{Message, MessageKind, Role, Route, Usage};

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

/// The last request that the provider accepted in a session, as it was sent. The answer
/// follows it when the answer ended the turn.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Checkpoint {
    pub route: Route,
    pub context: Namespace,
    pub at_ms: u64,
    #[serde(with = "stored")]
    pub messages: Vec<Message>,
    /// Each count of messages that the provider saved as a start. Only a mark saves one.
    #[serde(default)]
    pub ends: Vec<usize>,
}

/// The requests that the cache of the provider can hold for the next one.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Prefix {
    /// The last request before this turn. The settled history is sent as it was in there.
    pub prior: Option<Arc<Checkpoint>>,
    /// The last request of this turn.
    pub last: Option<Arc<Checkpoint>>,
}

/// The cache key of a request that is ready to go.
#[derive(Clone, Copy, Debug)]
pub struct Target<'a> {
    pub route: &'a Route,
    pub context: &'a Namespace,
    pub now_ms: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Miss {
    Route,
    Context,
    Expired,
    Rules,
}

/// Why a request came from the cache only in part. It holds no content, so a log can show it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Loss {
    Route,
    Expired,
    Rules,
    /// The message at this place is not the one that was sent.
    Changed {
        at: usize,
        kind: Option<MessageKind>,
    },
    /// The request starts with the last one, but the provider did not find it.
    Provider,
}

impl std::fmt::Display for Loss {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Route => f.write_str("the model changed"),
            Self::Expired => f.write_str("the pause was too long"),
            Self::Rules => f.write_str("the rules changed"),
            Self::Changed { at, kind: None } => write!(f, "message {at} changed"),
            Self::Changed {
                at,
                kind: Some(kind),
            } => write!(f, "message {at} changed ({kind:?})"),
            Self::Provider => f.write_str("the provider did not find the last request"),
        }
    }
}

/// A request that starts with messages that the provider already read.
#[derive(Clone, Debug, PartialEq)]
pub struct Resumed {
    pub messages: Vec<Message>,
    /// The messages at the start that are as they were sent.
    pub kept: usize,
}

impl Checkpoint {
    /// Send the old messages again as they were, up to the first one that `messages` does
    /// not say too. The rest comes from `messages`. So a fold, a masked secret, a retry or
    /// a removed picture changes the request from its own place on, and nothing that the
    /// history lost can come back. Changed rules follow the old messages as news.
    pub fn resume(&self, target: Target<'_>, messages: &[Message]) -> Result<Resumed, Miss> {
        self.serves(target)?;
        let (rules, history) = split_rules(messages);
        let (sent_rules, sent) = split_rules(&self.messages);
        if rules.is_empty() || sent_rules.is_empty() {
            return Err(Miss::Rules);
        }
        let (mut old, used) = replay::keep(sent, history);
        let news = rules::news(sent_rules, rules, &old).map_err(|_| Miss::Rules)?;
        let mut messages = if same_messages(sent_rules, rules) {
            rules.to_vec()
        } else {
            rules::marked(sent_rules, rules)
        };
        messages.append(&mut old);
        let kept = messages.len();
        messages.extend(news);
        messages.extend(history.iter().skip(used).cloned());
        Ok(Resumed { messages, kept })
    }

    /// Whether the provider can still have this request for `target`.
    fn serves(&self, target: Target<'_>) -> Result<(), Miss> {
        if self.route != *target.route {
            Err(Miss::Route)
        } else if blank(&self.context.id) || self.context != *target.context {
            Err(Miss::Context)
        } else if !fresh(self.at_ms, target.now_ms, ttl_ms(&target.route.provider)) {
            Err(Miss::Expired)
        } else {
            Ok(())
        }
    }

    /// The saved starts that `messages` begin with.
    pub fn saved_starts(&self, target: Target<'_>, messages: &[Message]) -> Vec<usize> {
        if self.ends.is_empty() || self.serves(target).is_err() {
            return Vec::new();
        }
        let shared = self.shared(messages);
        let ends = self.ends.iter().copied();
        ends.filter(|end| *end <= shared).collect()
    }

    /// The first moment when the provider can have forgotten the request.
    pub fn expires_at(&self) -> i64 {
        let kept = self.at_ms.saturating_add(ttl_ms(&self.route.provider));
        i64::try_from(kept.saturating_add(1)).unwrap_or(i64::MAX)
    }

    /// Why the provider read little of the next request from its cache.
    pub fn loss(&self, route: &Route, now_ms: u64, messages: &[Message]) -> Loss {
        let (rules, history) = split_rules(messages);
        let (sent_rules, sent) = split_rules(&self.messages);
        if self.route != *route {
            Loss::Route
        } else if !fresh(self.at_ms, now_ms, ttl_ms(&route.provider)) {
            Loss::Expired
        } else {
            let (kept, used) = replay::keep(sent, history);
            if sent_rules.is_empty() != rules.is_empty()
                || rules::news(sent_rules, rules, &kept).is_err()
            {
                return Loss::Rules;
            }
            if kept.len() == sent.len() {
                return Loss::Provider;
            }
            Loss::Changed {
                at: rules.len().saturating_add(used),
                kind: history.get(used).and_then(|m| m.parts.kind()),
            }
        }
    }

    /// Count the messages at the start of `messages` that are as they were sent.
    pub fn shared(&self, messages: &[Message]) -> usize {
        first_difference(&self.messages, messages).unwrap_or(messages.len())
    }
}

/// The system messages at the start, and the conversation after them.
fn split_rules(messages: &[Message]) -> (&[Message], &[Message]) {
    let rules = messages.iter().take_while(|m| m.role == Role::System);
    messages
        .split_at_checked(rules.count())
        .unwrap_or((messages, &[]))
}

fn first_difference(sent: &[Message], messages: &[Message]) -> Option<usize> {
    let same = sent.iter().zip(messages).take_while(|(a, b)| same(a, b));
    Some(same.count()).filter(|same| *same < messages.len())
}

fn same_messages(sent: &[Message], messages: &[Message]) -> bool {
    sent.len() == messages.len() && sent.iter().zip(messages).all(|(a, b)| same(a, b))
}

/// The provider gets the same bytes for both, apart from the cache marks.
fn same(sent: &Message, message: &Message) -> bool {
    sent.role == message.role
        && (std::ptr::eq(sent.parts.as_slice(), message.parts.as_slice())
            || (sent.parts.len() == message.parts.len()
                && sent
                    .parts
                    .iter()
                    .zip(&message.parts)
                    .all(|(a, b)| replay::same_content(&a.content, &b.content))))
}

const SHORT_MARKS_MS: u64 = 300_000;

/// Whether a pause of `age_ms` was too long for marks of 5 minutes. The call says itself
/// which marks it wrote: the same provider can get short and long ones.
pub fn outlived_short_marks(usage: &Usage, age_ms: u64) -> bool {
    usage.cache_write_5m > 0 && usage.cache_write_1h == 0 && age_ms > SHORT_MARKS_MS
}

/// How long Vis sends the same bytes again. For the plan of Anthropic and for OpenAI this is
/// also how long the provider keeps the prefix. OpenAI promises less, but it read more than
/// 90 % again after pauses of 5 to 60 minutes. An Anthropic API key can lose the prefix
/// sooner, but the next request must stay the same: the saved history has no thinking, so
/// its input is smaller, and a fold would come at another step.
pub fn ttl_ms(provider: &str) -> u64 {
    if matches!(
        provider,
        "anthropic" | "anthropic-coding-plan" | "openai" | "openai-codex"
    ) {
        3_600_000
    } else {
        300_000
    }
}

fn fresh(then: u64, now: u64, ttl: u64) -> bool {
    now.checked_sub(then).is_some_and(|age| age <= ttl)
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
    use vis_llm_providers::canonical::{CacheTtl, Content, FinishReason, Part, Role};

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
                        // Three bytes of sound, not the text of their base64.
                        Content::Audio { .. } => 1,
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
