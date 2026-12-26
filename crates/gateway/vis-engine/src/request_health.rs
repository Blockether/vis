//! Keep estimates separate from provider-reported input and output.

use crate::{
    cache::{Namespace, Reuse, Sample, Samples, outlived_short_marks},
    context::Budget,
    driver::CallRequest,
    image_tokens,
};
use serde::Serialize;
use serde_json::{Map, Value, json};
use std::collections::VecDeque;
use vis_contract::gateway::TurnUtilization;
use vis_llm_providers::{
    canonical::{
        CacheTtl, CanonicalRequest, Content, ExactInputCount, Message, MessageKind, Role, Route,
        Size, Usage,
    },
    presets::prompt_cache_ttl,
};

const CACHE_WINDOW: usize = 8;
const CACHE_FRESH_MS: u64 = 300_000;

#[derive(Debug, Default)]
pub struct CacheMeter(VecDeque<(Route, VecDeque<Reading>)>);

#[derive(Debug)]
struct Reading {
    start: u64,
    input: u64,
    read: u64,
}

/// What the provider read from its prompt cache for the last requests of a route.
#[derive(Serialize)]
struct PromptCache<'a> {
    kind: &'static str,
    provider_id: &'a str,
    model: &'a str,
    is_fresh: bool,
    latest_age_ms: u64,
    fresh_for_ms: u64,
    window_size: usize,
    sample_count: u64,
    #[serde(flatten)]
    hits: Option<CacheHits>,
}

#[derive(Serialize)]
struct CacheHits {
    hit_requests: u64,
    input_tokens: u64,
    cache_read_tokens: u64,
    token_read_percent: u64,
    request_hit_percent: u64,
}

impl CacheMeter {
    /// A snapshot of measured usage, not an estimate of what the next request can reuse.
    pub fn record(&mut self, route: &Route, usage: &Usage, start: u64, now: u64) -> Value {
        let fresh = |at| now.saturating_sub(at) <= CACHE_FRESH_MS;
        self.0
            .retain(|(_, samples)| samples.back().is_some_and(|s| fresh(s.start)));
        let mut samples = self
            .0
            .iter()
            .position(|(key, _)| key == route)
            .and_then(|i| self.0.remove(i))
            .map(|(_, samples)| samples)
            .unwrap_or_default();
        samples.retain(|s| fresh(s.start));
        let input = usage.input.min(1_000_000_000_000);
        samples.push_back(Reading {
            start,
            input,
            read: usage.cache_read.min(input),
        });
        if samples.len() > CACHE_WINDOW {
            samples.pop_front();
        }
        let (count, hits, input, read) = samples.iter().filter(|s| fresh(s.start)).fold(
            (0, 0, 0, 0),
            |(count, hits, input, read), s| {
                (
                    count + 1,
                    hits + u64::from(s.read != 0),
                    input + s.input,
                    read + s.read,
                )
            },
        );
        let age = now.saturating_sub(start);
        let percent =
            |part: u64, total: u64| (100.0 * part as f64 / total.max(1) as f64).round() as u64;
        let result = json!(PromptCache {
            kind: "provider-prompt-cache",
            provider_id: &route.provider,
            model: &route.model,
            is_fresh: fresh(start),
            latest_age_ms: age,
            fresh_for_ms: CACHE_FRESH_MS,
            window_size: CACHE_WINDOW,
            sample_count: count,
            hits: (count > 0).then(|| CacheHits {
                hit_requests: hits,
                input_tokens: input,
                cache_read_tokens: read,
                token_read_percent: percent(read, input),
                request_hit_percent: percent(hits, count),
            }),
        });
        self.0.push_back((route.clone(), samples));
        if self.0.len() > crate::cache::ROUTE_LIMIT {
            self.0.pop_front();
        }
        result
    }
}

fn cache_window_ms(route: &Route, messages: &[Message]) -> u64 {
    let extension = messages
        .iter()
        .flat_map(|m| &m.parts)
        .filter_map(|p| p.cache);
    if extension.clone().any(|ttl| ttl == CacheTtl::OneHour)
        || (extension.count() == 0 && prompt_cache_ttl(&route.provider) == Some(CacheTtl::OneHour))
    {
        3_600_000
    } else {
        300_000
    }
}

/// The sample tracks the logical request, not the provider's billable cache.
/// Keep the key and tool declarations out of both the sample and inspection output.
pub fn observe_cache(
    samples: &mut Samples,
    call: &CallRequest,
    route: &Route,
    usage: &Usage,
    now: u64,
) -> (i64, &'static str) {
    let request = &call.request;
    let namespace = json!([
        request.cache_account,
        request.cache_key,
        request.tools,
        request.tool_choice
    ])
    .to_string();
    let context = Namespace {
        id: vis_codec::etag::sha256_hex(namespace.as_bytes()),
        fixed_prefix_weight: namespace.encode_utf16().count() as u64,
    };
    let breakpoints = request
        .messages
        .iter()
        .enumerate()
        .filter_map(|(i, m)| m.parts.iter().any(|p| p.cache.is_some()).then_some(i))
        .collect();
    let next = Sample::with_history(
        route.clone(),
        context,
        now,
        usage.input,
        &request.messages,
        breakpoints,
        call.history
            .as_ref()
            .and_then(|history| history.fingerprints.as_ref()),
    );
    let (reusable, continuity) = match samples.get(route) {
        None => (0, "initial"),
        Some(prior) if prior.context != next.context => (usage.cache_read, "cache-context-changed"),
        Some(prior) => match prior.estimate_next(&next, &request.messages, u64::MAX) {
            Some(Reuse::Exact(tokens)) => {
                // A zero read on an otherwise exact, over-age prefix is an
                // expiry. Keep its reusable weight separate from billing.
                let age = now.saturating_sub(prior.at_ms);
                let expired = tokens > 0
                    && usage.cache_read == 0
                    && (age > cache_window_ms(route, &request.messages)
                        || outlived_short_marks(usage, age));
                (tokens, if expired { "expired" } else { "append-only" })
            }
            Some(Reuse::Estimated(tokens)) => (tokens.max(usage.cache_read), "rewrite"),
            None => (usage.cache_read, "rewrite"),
        },
    };
    samples.update(next);
    (
        reusable.min(usage.input).min(i64::MAX as u64) as i64,
        continuity,
    )
}

/// Counts the bytes of a JSON text without keeping it.
#[derive(Default)]
struct Length(usize);

impl std::io::Write for Length {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        self.0 = self.0.saturating_add(bytes.len());
        Ok(bytes.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

fn json_tokens(value: &impl Serialize) -> u64 {
    let mut length = Length::default();
    // The maps of a request have only string keys, so this always serializes.
    serde_json::to_writer(&mut length, value).map_or(0, |()| estimate(length.0))
}

/// Providers price a recording by its length: Gemini 32 tokens a second, OpenAI 10. Speech
/// has 4 KB a second or more, so 128 bytes give at most one token.
fn sound_tokens(base64: usize) -> u64 {
    (base64 / 4 * 3).div_ceil(128) as u64
}

/// The local estimate of one message without its framing.
pub(crate) fn size(message: &Message) -> Size {
    message.size(measure)
}

#[inline(never)]
fn measure(message: &Message) -> Size {
    let mut size = Size {
        tokens: 0,
        images: 0,
    };
    for part in message.parts.iter() {
        let tokens = match &part.content {
            // Opaque reasoning signatures are replay state, not prompt text.
            Content::Text { text } | Content::Thinking { text, .. } => estimate(text.len()),
            // Base64 is not text: price the pixels, never the characters.
            Content::Image { .. } => {
                let pixels = image_tokens::part(part);
                size.images = size.images.saturating_add(pixels);
                pixels
            }
            Content::Audio { data, .. } => sound_tokens(data.len()),
            value => json_tokens(value),
        };
        size.tokens = size.tokens.saturating_add(tokens);
    }
    size
}

/// The byte estimate of a settled history segment. Extend it only with new messages.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct HistoryEstimate {
    messages: usize,
    tokens: u64,
    groups: Vec<(&'static str, u64)>,
    has_system: bool,
}

impl HistoryEstimate {
    pub fn extend(&mut self, messages: &[Message]) {
        for message in messages {
            let Size {
                tokens: total,
                images,
            } = size(message);
            self.tokens = self.tokens.saturating_add(total).saturating_add(4);
            self.has_system |= message.role == Role::System;
            if images != 0 {
                self.add_group(IMAGE_LABEL, images);
            }
            if total > images {
                self.add_group(message_label(message), total.saturating_sub(images));
            }
        }
        self.messages = self.messages.saturating_add(messages.len());
    }

    fn add_group(&mut self, label: &'static str, tokens: u64) {
        if let Some(group) = self.groups.iter_mut().find(|group| group.0 == label) {
            group.1 = group.1.saturating_add(tokens);
        } else {
            self.groups.push((label, tokens));
        }
    }

    /// The local estimate for this history, including images.
    pub fn estimated_tokens(&self) -> Option<u64> {
        Some(self.tokens)
    }

    pub fn at(&self, start: usize) -> EstimateSpan {
        EstimateSpan {
            start,
            history: self.clone(),
        }
    }
}

/// The exact unchanged range of settled messages in a shaped request.
#[derive(Clone, Debug, PartialEq)]
pub struct EstimateSpan {
    start: usize,
    history: HistoryEstimate,
}

impl EstimateSpan {
    fn rest<'a>(&self, messages: &'a [Message]) -> Option<(&'a [Message], &'a [Message])> {
        Some((
            messages.get(..self.start)?,
            messages.get(self.start.checked_add(self.history.messages)?..)?,
        ))
    }
}

fn estimate_messages(messages: &[Message]) -> u64 {
    messages.iter().fold(0, |sum, message| {
        sum.saturating_add(size(message).tokens).saturating_add(4)
    })
}

/// Estimate the logical request before provider preparation.
pub fn estimate_input(request: &CanonicalRequest) -> u64 {
    estimate_input_with_history(request, None)
}

pub fn estimate_input_with_history(
    request: &CanonicalRequest,
    history: Option<&EstimateSpan>,
) -> u64 {
    let tokens = if let Some((span, (head, tail))) =
        history.and_then(|span| Some((span, span.rest(&request.messages)?)))
    {
        span.history
            .tokens
            .saturating_add(estimate_messages(head))
            .saturating_add(estimate_messages(tail))
    } else {
        estimate_messages(&request.messages)
    };
    if request.tools.is_empty() {
        return tokens;
    }
    tokens.saturating_add(json_tokens(&request.tools))
}

/// Text and image parts the host appends in a single replay message.
pub fn replay_tokens(part: &vis_llm_providers::canonical::Part) -> u64 {
    if let Content::Text { text } = &part.content {
        estimate(text.len())
    } else {
        image_tokens::part(part)
    }
}

/// One message in the units of `estimate_input`.
pub fn estimate_message(message: &Message) -> u64 {
    estimate_messages(std::slice::from_ref(message))
}

fn estimate(bytes: usize) -> u64 {
    bytes.div_ceil(4) as u64
}

/// Tokens per byte-estimate unit, in thousandths, before a route has usage:
/// 2.5 bytes per token. Newer Claude models measure about 2.45, GPT about 4.
const PRIOR_PERMILLE: u64 = 1600;

/// Learn the tokens of each byte-estimate unit from the input usage of each
/// provider and model. Each sample moves the factor 30% toward it.
#[derive(Clone, Debug, Default)]
pub struct Calibration(std::collections::BTreeMap<String, u64>);

impl Calibration {
    /// The provider's input tokens for this byte estimate on `route`.
    pub fn tokens(&self, route: &str, estimate: u64) -> u64 {
        let permille = self.0.get(route).copied().unwrap_or(PRIOR_PERMILLE);
        let tokens = u128::from(estimate)
            .saturating_mul(u128::from(permille))
            .div_ceil(1000);
        u64::try_from(tokens).unwrap_or(u64::MAX)
    }

    /// Take a sample from a reply. Short requests and images give poor ratios.
    /// True when the factor of `route` changed.
    pub fn observe(
        &mut self,
        route: &str,
        request: &CanonicalRequest,
        estimate: u64,
        input: u64,
    ) -> bool {
        if estimate < 256 || input == 0 || has_images(request) {
            return false;
        }
        let ratio = u128::from(input)
            .saturating_mul(1000)
            .checked_div(u128::from(estimate))
            .unwrap_or_default();
        let sample = u64::try_from(ratio).unwrap_or(u64::MAX).clamp(500, 4000);
        let next = self.0.get(route).map_or(sample, |old| {
            old.saturating_mul(7)
                .saturating_add(sample.saturating_mul(3))
                .checked_div(10)
                .unwrap_or(sample)
        });
        self.0.insert(route.into(), next) != Some(next)
    }

    /// The factors as a JSON object of route to thousandths.
    pub fn to_json(&self) -> Value {
        Value::Object(
            self.0
                .iter()
                .map(|(k, v)| (k.clone(), Value::from(*v)))
                .collect(),
        )
    }

    /// Read saved factors. Drop entries outside the sample bounds.
    pub fn from_json(value: &Value) -> Self {
        let rows = value.as_object().into_iter().flatten();
        Self(
            rows.filter_map(|(route, v)| Some((route.clone(), v.as_u64()?)))
                .filter(|(_, v)| (500..=4000).contains(v))
                .collect(),
        )
    }
}

fn has_images(request: &CanonicalRequest) -> bool {
    request
        .messages
        .iter()
        .flat_map(|message| &message.parts)
        .any(|part| matches!(part.content, Content::Image { .. }))
}

/// The byte estimate of one text that is not sent, such as root guidance on disk.
pub fn estimate_text(text: &str) -> u64 {
    estimate(text.len())
}

/// Keep the prediction made before usage arrived, separate from the byte breakdown.
pub fn add_diagnostics(health: &mut Value, roots: &[Value], estimate: Option<u64>) {
    if let Some(map) = health.as_object_mut() {
        if let Some(tokens) = estimate {
            map.insert("estimated_input_tokens".into(), tokens.into());
        }
        map.insert("roots".into(), Value::Array(roots.to_vec()));
    }
}

#[derive(Default)]
struct Breakdown<'a>(Vec<(&'a str, Option<&'a str>, u64)>);

impl<'a> Breakdown<'a> {
    fn add(&mut self, label: &'a str, path: Option<&'a str>, tokens: u64) {
        if let Some(row) = self
            .0
            .iter_mut()
            .find(|row| row.0 == label && row.1 == path)
        {
            row.2 += tokens;
        } else {
            self.0.push((label, path, tokens));
        }
    }
}

/// The breakdown row of the images in a request, priced apart from its text.
const IMAGE_LABEL: &str = "Attached images";

fn message_label(message: &Message) -> &'static str {
    if let Some(kind) = message.parts.kind() {
        return match kind {
            MessageKind::SystemInstruction => "System instructions",
            MessageKind::UserRequest => "User requests",
            MessageKind::AssistantResponse => "Assistant responses",
            MessageKind::ToolCall => "Tool calls",
            MessageKind::ToolResult => "Tool results",
            MessageKind::ToolReplay => "Tool replay",
            MessageKind::FoldSummary => "Manual fold summaries",
            MessageKind::ProactiveSummary => "Proactive summaries",
            MessageKind::EmergencySummary => "Emergency summaries",
            MessageKind::EmergencyExcerpt => "Emergency excerpts",
            MessageKind::PressureHint => "Context warnings",
            MessageKind::ContextUpdate => "Context updates",
            MessageKind::DelegatedContext => "Delegated context",
            MessageKind::CouncilMessage => "Council messages",
            MessageKind::RuntimeNotice => "Runtime notices",
            MessageKind::RulesUpdate => "Changed instructions",
        };
    }
    // Older rows have only wire roles and structured parts, not trusted text markers.
    match message.role {
        Role::System | Role::Developer => "System instructions",
        Role::Assistant
            if message
                .parts
                .iter()
                .any(|p| matches!(p.content, Content::ToolCall(_))) =>
        {
            "Tool calls"
        }
        Role::Assistant => "Assistant responses",
        Role::User
            if message
                .parts
                .iter()
                .any(|p| matches!(p.content, Content::ToolResult { .. })) =>
        {
            "Tool results"
        }
        Role::User => "User requests",
    }
}

fn named_messages<'a>(
    messages: &[Message],
    sections: &mut Vec<&'a crate::prompt::Section>,
    groups: &mut Breakdown<'a>,
) {
    for message in messages {
        let Size { mut tokens, images } = size(message);
        if message.role == Role::System
            && let [part] = message.parts.as_slice()
            && let Content::Text { text } = &part.content
            && let Some(index) = sections.iter().position(|section| section.content == *text)
        {
            for part in &sections.remove(index).parts {
                let counted = estimate(part.content.len()).min(tokens);
                groups.add(&part.label, part.path.as_deref(), counted);
                tokens -= counted;
            }
        }
        let images = images.min(tokens);
        if images != 0 {
            groups.add(IMAGE_LABEL, None, images);
        }
        tokens = tokens.saturating_sub(images);
        if tokens != 0 {
            groups.add(message_label(message), None, tokens);
        }
    }
}

/// Logical input by source before scaling to provider usage. Rows sum to the estimate.
pub fn named_estimate(
    request: &CanonicalRequest,
    history: Option<&EstimateSpan>,
    sections: &[crate::prompt::Section],
    projected_system: Option<&crate::prompt::Section>,
) -> (u64, Vec<Value>) {
    let mut groups = Breakdown::default();
    let mut sections: Vec<_> = projected_system.into_iter().chain(sections).collect();
    if let Some((span, (head, tail))) = history
        .filter(|span| !span.history.has_system)
        .and_then(|span| Some((span, span.rest(&request.messages)?)))
    {
        named_messages(head, &mut sections, &mut groups);
        for &(name, count) in &span.history.groups {
            groups.add(name, None, count);
        }
        named_messages(tail, &mut sections, &mut groups);
    } else {
        named_messages(&request.messages, &mut sections, &mut groups);
    }
    if !request.messages.is_empty() {
        groups.add("Message framing", None, 4 * request.messages.len() as u64);
    }
    if !request.tools.is_empty() {
        groups.add(
            "Tool declarations",
            None,
            serde_json::to_string(&request.tools).map_or(0, |json| estimate(json.len())),
        );
    }
    let estimated = groups.0.iter().map(|row| row.2).sum::<u64>();
    let breakdown: Vec<_> = groups
        .0
        .into_iter()
        .map(|(label, path, tokens)| breakdown_row(label, path, tokens))
        .collect();
    (estimated, breakdown)
}

fn breakdown_row(label: &str, path: Option<&str>, tokens: u64) -> Value {
    let mut row = Map::new();
    row.insert("label".into(), Value::from(label));
    row.insert("tokens".into(), Value::from(tokens));
    if let Some(path) = path {
        row.insert("path".into(), Value::from(path));
    }
    Value::Object(row)
}

/// Attribute only the sections that survived shaping into this logical request.
/// Keep their original names and paths without retaining prompt text in health.
pub fn health(
    call: &CallRequest,
    sections: &[crate::prompt::Section],
    projected_system: Option<&crate::prompt::Section>,
    budget: Budget,
    measured: u64,
    exact: Option<&ExactInputCount>,
) -> Value {
    let breakdown = if let Some(count) = exact {
        vec![breakdown_row("Prepared request", None, count.tokens)]
    } else {
        named_estimate(
            &call.request,
            call.history.as_ref().map(|history| &history.estimate),
            sections,
            projected_system,
        )
        .1
    };
    let cap = budget.auto_compress_above;
    let reminder = cap - cap / 4;
    let mut health = json!({
        "breakdown":Value::Array(breakdown),
        "counted_projection":if exact.is_some() { "prepared-request" } else { "logical-request" },
        "token_count_source":if exact.is_some() { "anthropic-count-tokens" } else { "byte-estimate" },
        "token_count_model":exact.map_or_else(
            || call.route.as_ref().map_or(call.request.model.as_str(), |r| r.model.as_str()),
            |count| count.model.as_str(),
        ),
        "budget_tokens":cap,"reminder_tokens":reminder,"model_input_limit":budget.model_input_limit,
    });
    vis_gateway_core::store::context::budget_metrics(&mut health, measured);
    health
}

/// The context use that a stored request health and its measured input tell. `None` without a
/// measurement or a known limit.
pub fn utilization(health: &Value, input: u64, total: u64) -> Option<TurnUtilization> {
    let number = |key: &str| health.get(key).and_then(Value::as_u64);
    let limit = number("model_input_limit").filter(|limit| *limit > 0 && input > 0)?;
    let saturation = (100.0 * input as f64 / limit as f64).round() as u64;
    let headroom = limit.saturating_sub(input);
    Some(TurnUtilization {
        auto_compress_above: number("budget_tokens"),
        prompt_cache: health
            .get("prompt_cache")
            .and_then(Value::as_object)
            .cloned(),
        ..TurnUtilization::new(input, total, limit, saturation, headroom)
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{prompt::Section, transcript::text_message};

    #[test]
    fn calibration_learns_each_route_from_its_input_usage() {
        let request = CanonicalRequest::default();
        let mut calibration = Calibration::default();
        // Before usage: 2.5 bytes per token, so 1000 units of 4 bytes are 1600.
        assert_eq!(calibration.tokens("anthropic/opus", 1000), 1600);
        calibration.observe("anthropic/opus", &request, 1000, 1640);
        assert_eq!(calibration.tokens("anthropic/opus", 1000), 1640);
        calibration.observe("anthropic/opus", &request, 1000, 1740);
        assert_eq!(calibration.tokens("anthropic/opus", 1000), 1670);
        assert_eq!(calibration.tokens("openai/gpt", 1000), 1600);
        calibration.observe("openai/gpt", &request, 1000, 1010);
        assert_eq!(calibration.tokens("openai/gpt", 1000), 1010);
        // Short requests, no usage and absurd ratios teach little or nothing.
        calibration.observe("openai/gpt", &request, 100, 900);
        calibration.observe("openai/gpt", &request, 1000, 0);
        assert_eq!(calibration.tokens("openai/gpt", 1000), 1010);
        calibration.observe("x/y", &request, 1000, 90_000);
        assert_eq!(calibration.tokens("x/y", 1000), 4000);
    }

    #[test]
    fn calibration_round_trips_through_json() {
        let mut calibration = Calibration::default();
        let request = CanonicalRequest::default();
        assert!(calibration.observe("a/b", &request, 1000, 2450));
        assert!(!calibration.observe("a/b", &request, 1000, 2450));
        let mut saved = calibration.to_json();
        saved["bad/range"] = json!(9000);
        saved["bad/type"] = json!("x");
        let loaded = Calibration::from_json(&saved);
        assert_eq!(loaded.tokens("a/b", 1000), 2450);
        assert_eq!(loaded.tokens("bad/range", 1000), 1600);
        assert_eq!(loaded.to_json(), json!({"a/b": 2450}));
    }

    #[test]
    fn many_gists_reconcile_with_and_without_cached_history() {
        let mut history = HistoryEstimate::default();
        let mut request = CanonicalRequest::default();
        let kinds = [
            MessageKind::FoldSummary,
            MessageKind::ProactiveSummary,
            MessageKind::EmergencySummary,
        ];
        for i in 0..600 {
            let message = text_message(Role::User, "gist".repeat(128)).with_kind(kinds[i % 3]);
            history.extend(std::slice::from_ref(&message));
            request.messages.push(message);
        }
        request
            .messages
            .push(text_message(Role::User, "gist").with_kind(MessageKind::UserRequest));
        let direct = named_estimate(&request, None, &[], None);
        assert_eq!(
            direct,
            named_estimate(&request, Some(&history.at(0)), &[], None)
        );
        assert_eq!(direct.0, estimate_input(&request));
        assert_eq!(
            direct.1,
            vec![
                json!({"label":"Manual fold summaries","tokens":25600}),
                json!({"label":"Proactive summaries","tokens":25600}),
                json!({"label":"Emergency summaries","tokens":25600}),
                json!({"label":"User requests","tokens":1}),
                json!({"label":"Message framing","tokens":2404}),
            ]
        );
    }

    #[test]
    fn user_quoting_a_memory_header_is_still_a_request() {
        let quote = text_message(Role::User, "[Working memory: t1/i1]\nUse the old plan.");
        let request = quote.clone().with_kind(MessageKind::UserRequest);
        assert_eq!(message_label(&request), "User requests");
        for (kind, label) in [
            (MessageKind::FoldSummary, "Manual fold summaries"),
            (MessageKind::ProactiveSummary, "Proactive summaries"),
            (MessageKind::EmergencySummary, "Emergency summaries"),
        ] {
            assert_eq!(message_label(&quote.clone().with_kind(kind)), label);
        }
    }

    #[test]
    fn opaque_reasoning_is_not_prompt_text() {
        let mut message = text_message(Role::Assistant, "summary");
        let mut request = CanonicalRequest {
            messages: vec![message.clone()],
            ..Default::default()
        };
        let expected = estimate_input(&request);
        message.parts[0].content = Content::Thinking {
            text: "summary".into(),
            signature: Some(
                json!({"type":"reasoning", "encrypted_content":"a".repeat(800_000)}).to_string(),
            ),
            redacted: false,
        };
        request.messages = vec![message];
        let mut history = HistoryEstimate::default();
        history.extend(&request.messages);
        assert_eq!(estimate_input(&request), expected);
        assert_eq!(history.estimated_tokens(), Some(expected));
        assert_eq!(named_estimate(&request, None, &[], None).0, expected);
        assert_eq!(
            named_estimate(&request, Some(&history.at(0)), &[], None).0,
            expected
        );
    }

    fn screenshot(url: &str) -> Message {
        let mut message = text_message(Role::User, "see the screenshot");
        message.parts.push(
            Content::Image {
                url: url.into(),
                detail: None,
            }
            .into(),
        );
        message
    }

    #[test]
    fn the_breakdown_names_attached_images() {
        let request = CanonicalRequest {
            messages: vec![screenshot("https://example.com/shot.png")],
            ..Default::default()
        };
        let (estimated, rows) = named_estimate(&request, None, &[], None);
        assert_eq!(estimated, estimate_input(&request));
        assert!(
            rows.iter().any(|row| row["label"] == "Attached images"
                && row["tokens"].as_u64().unwrap_or_default() > 0),
            "{rows:?}"
        );
    }

    #[test]
    fn a_settled_image_keeps_its_price_through_a_history_span() {
        let messages = vec![
            text_message(Role::System, "rules"),
            screenshot("data:image/png;base64,iVBORw0KGgo="),
            text_message(Role::User, "and now?"),
        ];
        let mut history = HistoryEstimate::default();
        history.extend(&messages[..2]);
        let request = CanonicalRequest {
            messages,
            ..Default::default()
        };
        let expected = estimate_input(&request);
        assert!(
            expected
                > estimate_input(&CanonicalRequest {
                    messages: vec![text_message(Role::User, "and now?")],
                    ..Default::default()
                })
        );
        assert_eq!(
            estimate_input_with_history(&request, Some(&history.at(1))),
            expected
        );
        assert!(history.estimated_tokens().unwrap_or_default() > 0);
    }

    #[test]
    fn calibration_skips_requests_with_images() {
        let mut request = CanonicalRequest::default();
        let mut message = text_message(Role::User, "see");
        let mut image = message.parts[0].clone();
        image.content = Content::Image {
            url: "data:image/png;base64,".into(),
            detail: None,
        };
        message.parts.push(image);
        request.messages.push(message);
        let mut calibration = Calibration::default();
        calibration.observe("r/m", &request, 1000, 3000);
        assert_eq!(calibration.tokens("r/m", 1000), 1600);
    }

    #[test]
    fn settled_history_keeps_named_breakdown_order() {
        let prompt = Section {
            tag: "system-prompt",
            content: "Shared rules ♥".into(),
            parts: vec![crate::prompt::PromptPart {
                owner: "fixture".into(),
                label: "Shared rule".into(),
                audience: None,
                content: "Shared rules ♥".into(),
                path: Some("/rule".into()),
            }],
        };
        let mut messages = vec![text_message(Role::System, &prompt.content)];
        let mut history = HistoryEstimate::default();
        for i in 0..3 {
            let start = messages.len();
            messages.push(text_message(Role::User, format!("Run {i}")));
            messages.push(Message::new(
                Role::User,
                vec![
                    Content::ToolResult {
                        id: format!("run-{i}"),
                        text: "Quoted: \"text\"\nNext line.".into(),
                        is_error: false,
                    }
                    .into(),
                ],
            ));
            messages.push(text_message(Role::Assistant, "Finished"));
            history.extend(&messages[start..]);
        }
        messages.push(text_message(Role::User, "Continue."));
        let request = CanonicalRequest {
            messages,
            ..Default::default()
        };
        let span = history.at(1);
        assert_eq!(
            estimate_input_with_history(&request, Some(&span)),
            estimate_input(&request)
        );
        let sections = [prompt];
        assert_eq!(
            named_estimate(&request, Some(&span), &sections, None),
            named_estimate(&request, None, &sections, None)
        );
    }
}
