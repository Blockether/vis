//! Classify evidence, without transport, replay, or rendering side effects.
use crate::{canonical::StreamFailure, ports::Headers};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{borrow::Cow, time::Duration};
use vis_contract::foreign::{flag, given, number, object, rows, text, view, word};

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum Category {
    Auth,
    QuotaExhausted,
    RateLimited,
    TransportDrop,
    ConnectTimeout,
    UpstreamTimeout,
    GatewayUnavailable,
    ModelUnavailable,
    ResourceMismatch,
    ToolSchemaUnsupported,
    ContextLengthExceeded,
    ContentFiltered,
    StreamInterrupted,
    InvalidRequest,
    Unknown,
}

/// The host or protocol adapter supplies typed evidence before text heuristics run.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum FailureKind {
    SchemaEnforcementFailed,
    MetadataUnavailable,
    ContextOverflow,
    ReauthenticationRequired,
    Refusal,
    ContentFilter,
    Truncated,
    Incomplete,
    Watchdog,
    TotalTimeout,
    Connect,
    TransportDrop,
    Cancelled,
}

/// Retry reason of a stream watchdog, distinct from a transport drop.
pub fn watchdog_reason(code: Option<&str>) -> Option<&'static str> {
    match code? {
        "stream_first_byte_timeout" | "stream_idle_timeout" => Some("stream-idle"),
        "stream_semantic_timeout" => Some("stream-stalled"),
        "stream_ttft_timeout" => Some("no-response"),
        _ => None,
    }
}

#[derive(Debug, Default)]
pub struct Evidence<'a> {
    pub kind: Option<FailureKind>,
    pub status: Option<u16>,
    pub body: &'a str,
    pub message: &'a str,
    pub error_type: Option<&'a str>,
    pub headers: Option<&'a Headers>,
    pub request_id: Option<&'a str>,
    pub stop_details: Option<&'a Value>,
    /// Visible answer or complete tool output, not merely reasoning or a ping.
    pub reached_output: bool,
    pub attempts: &'a [Classification],
}

impl<'a> From<&'a StreamFailure> for Evidence<'a> {
    fn from(error: &'a StreamFailure) -> Self {
        let code = error.code.as_deref();
        Self {
            kind: match code {
                Some("context_length_exceeded") => Some(FailureKind::ContextOverflow),
                Some("stream_truncated") => Some(FailureKind::Truncated),
                Some("stream_incomplete") => Some(FailureKind::Incomplete),
                Some(
                    "stream_first_byte_timeout" | "stream_idle_timeout" | "stream_semantic_timeout",
                ) => Some(FailureKind::Watchdog),
                Some("stream_ttft_timeout" | "connect_timeout") => Some(FailureKind::Connect),
                Some("request_timeout") => Some(FailureKind::TotalTimeout),
                Some("transport_drop") => Some(FailureKind::TransportDrop),
                Some("refusal") => Some(FailureKind::Refusal),
                Some("content_filter" | "content_filtered") => Some(FailureKind::ContentFilter),
                _ => None,
            },
            status: error.status,
            error_type: code,
            message: &error.message,
            reached_output: error.reached_output,
            ..Self::default()
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct Classification {
    pub category: Category,
    pub retryable: bool,
    pub reached_model: Option<bool>,
    pub status: Option<u16>,
    pub request_id: Option<String>,
    pub error_type: Option<String>,
    pub retry_after_ms: Option<u64>,
    pub resets_at: Option<i64>,
    pub attempt_categories: Vec<Category>,
    pub filter: Option<FilterEvidence>,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct FilterEvidence {
    pub reason: String,
    pub categories: Vec<String>,
    pub explanation: Option<String>,
}

const QUOTA: &[&str] = &[
    "gousagelimiterror",
    "freeusagelimiterror",
    "monthly usage limit reached",
    "available balance",
    "insufficient_quota",
    "out of budget",
    "quota exceeded",
    "billing",
    "credit balance is too low",
    "balance is too low",
    "balance too low",
    "insufficient credits",
    "insufficient_credits",
    "insufficient balance",
    "insufficient_balance",
    "insufficient funds",
    "not enough credits",
    "no credits",
    "add credits",
    "credit limit",
    "exceeded your current quota",
    "usage limit reached",
    "over quota",
    "quota_exhausted",
    "quota_exceeded",
    "budget has been exceeded",
    "budget exceeded",
    "exceeded budget",
    "exceeded your budget",
    "budget limit",
    "exceededbudget",
    "crossed spend",
    "spend limit",
    "spending limit",
    "max budget",
    "plan limit reached",
    "subscription expired",
    "account_deactivated",
    "third-party apps now draw",
    "draw from your extra usage",
    "draw from extra usage",
    "payment required",
    "payment_required",
    "usage_limit_reached",
    "usage_not_included",
];
const AUTH: &[&str] = &[
    "authentication",
    "authorization",
    "unauthorized",
    "forbidden",
    "api key",
    "api-key",
    "access token",
    "oauth",
    "credential",
    "revoked",
    "token expired",
    "expired token",
    "token_expired",
    "jwt expired",
    "invalid_api_key",
];
const RESOURCE: &[&str] = &[
    "created under a different azure openai resource",
    "use the same resource that created the item",
    "previous_response_not_found",
    "previous response not found",
    "not found for this resource",
    "conversation not found",
    "item not found",
];
const SCHEMA: &[&str] = &[
    "extra inputs are not permitted",
    "additionalproperties",
    "unrecognized request argument",
    "unknown field",
    "unexpected keyword argument",
    "is not permitted",
];
/// Words for an input that is too long, from the overflow list of Pi. A bare "max_tokens" is
/// not one: it names the output limit.
const CONTEXT: &[&str] = &[
    "prompt is too long",
    "prompt too long",
    "prompt exceeds max length",
    "request_too_large",
    "input is too long",
    "exceeds the context window",
    "context window exceeded",
    "context window exceeds limit",
    // Anthropic: "input length and `max_tokens` exceed context limit".
    "exceed context limit",
    "reduce the length of the messages",
    "maximum allowed input length of",
    "longer than the model's context length",
    "longer than the model context length",
    "exceeds the available context size",
    "greater than the context length",
    "exceeded model token limit",
    "but the configured context size is",
    "model_context_window_exceeded",
    "range of input length should be",
    "context length exceeded",
    "context_length_exceeded",
    "too many tokens",
    "token limit exceeded",
];
/// The same, but only with a number after the words.
const CONTEXT_LIMIT: &[&str] = &[
    "maximum context length is ",
    "maximum context length of ",
    "maximum context length (",
    "maximum prompt length is ",
    "exceeds the limit of ",
    "too large for model with ",
    "decoded body exceeds ",
];
/// A rate limit can also count tokens.
const NOT_CONTEXT: &[&str] = &["rate limit", "rate_limit", "too many requests", "throttl"];
const MODEL: &[&str] = &[
    "model_not_supported",
    "model not supported",
    "unsupported model",
    "model_not_found",
    "model not found",
    "no such model",
    "unknown model",
    "invalid model",
    "not a valid model",
    "model does not exist",
    "does not exist or you do not have access",
    "not a valid model id",
    "invalid model name passed in",
    "llm provider not provided",
    "you passed in model=",
    "the model `",
];
const DROP: &[&str] = &[
    "header parser received no bytes",
    "received no bytes",
    "empty reply from server",
    "server disconnected",
    "remote end closed connection",
    "connection reset",
    "connection aborted",
    "socket hang up",
    "premature close",
    "peer closed connection",
    "eof occurred",
    "stream closed before response",
    "unexpected end of stream",
    "goaway",
    "connection closed before",
    "remote host terminated the handshake",
    "remote host closed connection during handshake",
    "received fatal alert: protocol_version",
];
const GATEWAY: &[&str] = &[
    "overloaded",
    "too many requests",
    "fetch failed",
    "you can retry your request",
    "try your request again",
    "please retry your request",
    "litellm.apiconnectionerror",
    "litellm.apierror",
    "litellm.internalservererror",
    "litellm.serviceunavailableerror",
    "litellm.ratelimiterror",
    "litellm.middlewareerror",
    "apiconnectionerror",
    "timed out",
    "no deployments available",
    "no healthy deployment",
    "deployments are cooling down",
    "no fallback model group found",
    "bad gateway",
    "temporarily unavailable",
    "try again later",
    "please try again",
    "capacity",
    "throttlingexception",
    "modelnotreadyexception",
    "serviceunavailableexception",
    "internalserverexception",
];
const VARYING_SEPARATOR: &[(&str, &str)] = &[
    ("rate", "limit"),
    ("service", "unavailable"),
    ("server", "error"),
    ("internal", "error"),
    ("network", "error"),
    ("upstream", "connect"),
    ("resource", "exhausted"),
];

/// The provider says that the input does not fit its context window.
fn is_overflow(status: Option<u16>, text: &str) -> bool {
    let limit = |words: &&str| {
        text.match_indices(*words).any(|(at, _)| {
            text.get(at..)
                .and_then(|rest| rest.strip_prefix(*words))
                .is_some_and(|tail| tail.starts_with(|c: char| c.is_ascii_digit()))
        })
    };
    status == Some(413)
        || status != Some(429)
            && !any(text, NOT_CONTEXT)
            && (any(text, CONTEXT)
                || CONTEXT_LIMIT.iter().any(limit)
                || text
                    .split_once("input token count")
                    .is_some_and(|(_, tail)| tail.contains("exceeds the maximum")))
}

fn any(text: &str, patterns: &[&str]) -> bool {
    patterns.iter().any(|pattern| text.contains(pattern))
}
fn transient_words(text: &str) -> bool {
    any(text, GATEWAY)
        || VARYING_SEPARATOR.iter().any(|(a, b)| {
            text.match_indices(a).any(|(i, _)| {
                let tail = text.get(i + a.len()..).unwrap_or_default();
                tail.starts_with(b)
                    || tail
                        .char_indices()
                        .nth(1)
                        .is_some_and(|(i, _)| tail.get(i..).is_some_and(|t| t.starts_with(b)))
            })
        })
}
fn definitive(status: Option<u16>) -> bool {
    matches!(status, Some(400..=499)) && !matches!(status, Some(408 | 425 | 429))
}
fn hay(e: &Evidence<'_>) -> String {
    format!(
        "{} {} {}",
        e.body,
        e.message,
        e.error_type.unwrap_or_default()
    )
    .to_ascii_lowercase()
}
fn header<'a>(e: &Evidence<'a>, name: &str) -> Option<&'a str> {
    let headers = e.headers?;
    headers
        .get(name)
        .map(String::as_str)
        .or_else(|| crate::ports::header(headers, name))
}

fn uuid(text: &str) -> Option<&str> {
    text.as_bytes()
        .windows(36)
        .position(|bytes| {
            bytes.iter().enumerate().all(|(i, b)| {
                if matches!(i, 8 | 13 | 18 | 23) {
                    *b == b'-'
                } else {
                    b.is_ascii_hexdigit()
                }
            })
        })
        .and_then(|i| text.get(i..i + 36))
}

/// The parts of an error body that classify the error. Each provider writes its own form.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Body<'a> {
    #[serde(borrow, deserialize_with = "object")]
    error: Fault<'a>,
    #[serde(borrow, deserialize_with = "word")]
    code: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "given")]
    stop_reason: Option<Value>,
    #[serde(deserialize_with = "object")]
    incomplete_details: Incomplete,
    #[serde(borrow, deserialize_with = "object")]
    stop_details: Stop<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Fault<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "word")]
    kind: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    code: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "text")]
    message: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    reason: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "object")]
    inner_error: InnerFault<'a>,
    #[serde(borrow, deserialize_with = "object")]
    innererror: InnerFault<'a>,
    #[serde(borrow, deserialize_with = "rows")]
    details: Vec<Detail<'a>>,
    #[serde(deserialize_with = "number")]
    resets_in_seconds: Option<f64>,
    #[serde(deserialize_with = "number")]
    resets_at: Option<f64>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct InnerFault<'a> {
    #[serde(borrow, deserialize_with = "word")]
    code: Option<Cow<'a, str>>,
}

/// A row of `google.rpc.Status`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Detail<'a> {
    #[serde(rename = "@type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    reason: Cow<'a, str>,
    #[serde(rename = "retryDelay", borrow, deserialize_with = "text")]
    retry_delay: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "object")]
    metadata: DetailData<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct DetailData<'a> {
    #[serde(rename = "quotaResetDelay", borrow, deserialize_with = "text")]
    quota_reset_delay: Cow<'a, str>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Incomplete {
    #[serde(deserialize_with = "given")]
    reason: Option<Value>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Stop<'a> {
    #[serde(borrow, deserialize_with = "word")]
    category: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "text")]
    explanation: Cow<'a, str>,
}

/// The verdict of a content filter for one category.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Verdict<'a> {
    #[serde(deserialize_with = "flag")]
    filtered: Option<bool>,
    #[serde(deserialize_with = "flag")]
    detected: Option<bool>,
    #[serde(borrow, deserialize_with = "word")]
    severity: Option<Cow<'a, str>>,
}

fn google_throttle(error: &Fault<'_>) -> bool {
    let is_throttle = |reason: &str| reason.eq_ignore_ascii_case("rate_limit_exceeded");
    is_throttle(&error.reason) || error.details.iter().any(|d| is_throttle(&d.reason))
}

fn flagged(json: &Value, depth: u8, out: &mut Vec<String>) {
    if depth > 8 {
        return;
    }
    match json {
        Value::Array(values) => values.iter().for_each(|v| flagged(v, depth + 1, out)),
        Value::Object(fields) => {
            for (key, value) in fields {
                if matches!(
                    key.as_str(),
                    "content_filter_results"
                        | "content_filter_result"
                        | "prompt_filter_results"
                        | "content_filters"
                ) && let Some(entries) = value.as_object()
                {
                    for (category, verdict) in entries {
                        let verdict: Verdict<'_> = view(verdict);
                        if verdict.filtered == Some(true) || verdict.detected == Some(true) {
                            let label = verdict
                                .severity
                                .filter(|s| s != "safe")
                                .map_or_else(|| category.clone(), |s| format!("{category} ({s})"));
                            if !out.contains(&label) {
                                out.push(label);
                            }
                        }
                    }
                }
                flagged(value, depth + 1, out);
            }
        }
        _ => {}
    }
}

fn content_filter(
    json: &Value,
    body: &Body<'_>,
    text: &str,
    e: &Evidence<'_>,
) -> Option<FilterEvidence> {
    let details = body
        .incomplete_details
        .reason
        .as_ref()
        .or(body.stop_reason.as_ref())
        .and_then(Value::as_str);
    let known = |s: &str| {
        matches!(
            s,
            "content_filter"
                | "content_policy_violation"
                | "ResponsibleAIPolicyViolation"
                | "refusal"
        )
    };
    let reason = match e.kind {
        Some(FailureKind::Refusal) => "refusal",
        Some(FailureKind::ContentFilter) => "content_filter",
        _ => [details, e.error_type, body.code.as_deref(), body.error.code.as_deref(),
              body.error.inner_error.code.as_deref(), body.error.innererror.code.as_deref()]
            .into_iter().flatten().find(|code| known(code)).or_else(|| {
                (definitive(e.status) && any(text, &["content_policy_violation", "responsibleaipolicyviolation", "content_filter_policy",
                    "the response was filtered due to the prompt triggering azure openai's content management",
                    "your task failed as a result of our safety system", "request was rejected as a result of the safety system", "content filtering policy"]))
                .then_some("content_policy_violation")
            })?,
    };
    let given: Stop<'_>;
    let stop = if let Some(details) = e.stop_details {
        given = view(details);
        &given
    } else {
        &body.stop_details
    };
    let mut categories: Vec<_> = stop.category.iter().map(|s| s.to_string()).collect();
    flagged(json, 0, &mut categories);
    let explanation = Some(&stop.explanation).filter(|s| !s.is_empty());
    let explanation = explanation.map(|s| s.to_string());
    Some(FilterEvidence {
        reason: reason.into(),
        categories,
        explanation,
    })
}

fn category(
    e: &Evidence<'_>,
    error: &Fault<'_>,
    filter: Option<&FilterEvidence>,
) -> (Category, bool, Option<bool>) {
    use Category::*;
    let (yes, no) = (Some(true), Some(false));
    let text = hay(e);
    let text = text.as_str();
    let status = e.status;
    match e.kind {
        Some(FailureKind::Cancelled) => return (Unknown, false, None),
        Some(FailureKind::MetadataUnavailable) => return (InvalidRequest, false, no),
        _ => {}
    }
    if status == Some(402) || (any(text, QUOTA) && !google_throttle(error)) {
        (QuotaExhausted, false, yes)
    } else if matches!(e.kind, Some(FailureKind::ReauthenticationRequired))
        || matches!(status, Some(401 | 403))
        || (!matches!(status, Some(500..=599)) && any(text, AUTH))
    {
        (Auth, false, no)
    } else if e.kind == Some(FailureKind::SchemaEnforcementFailed) {
        (InvalidRequest, false, yes)
    } else if let Some(filter) = filter {
        (
            ContentFiltered,
            filter.reason != "refusal" && !definitive(status),
            Some(!definitive(status)),
        )
    } else if any(text, RESOURCE) {
        (ResourceMismatch, false, yes)
    } else if any(text, SCHEMA) && text.contains("tool") {
        (ToolSchemaUnsupported, false, yes)
    } else if e.kind == Some(FailureKind::ContextOverflow) || is_overflow(status, text) {
        (ContextLengthExceeded, false, yes)
    } else if (any(text, MODEL) && !text.contains("no deployments available"))
        || (status == Some(404)
            && error.kind.as_deref() == Some("not_found_error")
            && error.message.starts_with("model: claude-"))
    {
        (ModelUnavailable, false, no)
    } else if matches!(
        e.kind,
        Some(FailureKind::Truncated | FailureKind::Incomplete | FailureKind::Watchdog)
    ) {
        (
            StreamInterrupted,
            true,
            (e.reached_output || e.kind == Some(FailureKind::Incomplete)).then_some(true),
        )
    } else if e.kind == Some(FailureKind::Connect)
        || any(text, &["connection timed out", "connect timed out"])
    {
        (ConnectTimeout, true, no)
    } else if e.kind == Some(FailureKind::TransportDrop) || any(text, DROP) {
        (TransportDrop, true, no)
    } else if status == Some(429) {
        (RateLimited, true, no)
    } else if e.kind == Some(FailureKind::TotalTimeout)
        || matches!(status, Some(408 | 425 | 504 | 522 | 524 | 598 | 599))
        || text.contains("timeout")
    {
        (UpstreamTimeout, true, None)
    } else if matches!(
        status,
        Some(500 | 502 | 503 | 520 | 521 | 523 | 525 | 527 | 529)
    ) || !definitive(status) && transient_words(text)
    {
        (GatewayUnavailable, true, None)
    } else if definitive(status) {
        (InvalidRequest, false, yes)
    } else if let Some(last) = e.attempts.last().filter(|last| {
        last.category != Unknown && e.attempts.iter().all(|a| a.category == last.category)
    }) {
        (last.category, last.retryable, last.reached_model)
    } else {
        (Unknown, false, None)
    }
}

pub fn classify(e: &Evidence<'_>, now_ms: i64) -> Classification {
    let json: Value = serde_json::from_str(e.body).unwrap_or_default();
    let body: Body<'_> = view(&json);
    let filter = content_filter(&json, &body, &hay(e), e);
    let (category, retryable, reached_model) = category(e, &body.error, filter.as_ref());
    let retry_after_ms = cooldown(e, &body.error, now_ms);
    let attempt_categories: Vec<_> = e.attempts.iter().map(|a| a.category).collect();
    let status = e.status.or_else(|| {
        e.attempts
            .last()
            .filter(|_| attempt_categories.iter().all(|c| *c == category))
            .and_then(|a| a.status)
    });
    let request_id = e
        .request_id
        .or_else(|| {
            ["x-request-id", "x-litellm-call-id", "request-id"]
                .iter()
                .find_map(|k| header(e, k))
        })
        .or_else(|| uuid(e.body))
        .or_else(|| uuid(e.message))
        .map(str::to_owned);
    Classification {
        category,
        // A filter that stopped a visible answer stops it again.
        retryable: retryable && !(e.reached_output && category == Category::ContentFiltered),
        reached_model,
        status,
        request_id,
        error_type: e.error_type.map(str::to_owned),
        retry_after_ms,
        resets_at: retry_after_ms.and_then(|ms| now_ms.checked_add(i64::try_from(ms).ok()?)),
        attempt_categories,
        filter: filter.filter(|_| category == Category::ContentFiltered),
    }
}

/// Only retry with a changed request, and only before output has been committed.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Repair {
    StatelessItems,
    DisableExplicitCache,
    StripAdditionalProperties,
}

pub fn request_repair(e: &Evidence<'_>) -> Option<Repair> {
    if e.reached_output || e.kind == Some(FailureKind::Cancelled) {
        return None;
    }
    let text = hay(e);
    if any(&text, RESOURCE) {
        Some(Repair::StatelessItems)
    } else if text.contains("prompt_cache_breakpoint") {
        Some(Repair::DisableExplicitCache)
    } else if definitive(e.status)
        && text.contains("tool")
        && text.contains("additionalproperties")
        && any(&text, SCHEMA)
    {
        Some(Repair::StripAdditionalProperties)
    } else {
        None
    }
}

/// Whole milliseconds of a number, also a fraction, in a unit of `seconds`.
fn positive(raw: &str, seconds: f64) -> Option<u64> {
    let delay = raw.trim().parse::<f64>().ok()? * seconds;
    let delay = Duration::try_from_secs_f64(delay).ok()?;
    u64::try_from(delay.as_millis()).ok()
}

/// Retry-After with seconds, also fractions, or an IMF-fixdate and the caller's wall clock.
pub fn parse_retry_after(raw: &str, now_ms: i64) -> Option<u64> {
    positive(raw, 1.0).or_else(|| Some(remaining(http_date_ms(raw.trim())?, now_ms).unwrap_or(0)))
}

fn remaining(deadline_ms: i64, now_ms: i64) -> Option<u64> {
    u64::try_from(deadline_ms.checked_sub(now_ms)?)
        .ok()
        .filter(|n| *n != 0)
}

pub(crate) fn date_ms(y: i64, m: i64, day: i64, hour: i64, min: i64, sec: i64) -> Option<i64> {
    if !(0..=9999).contains(&y)
        || !(0..=23).contains(&hour)
        || !(0..=59).contains(&min)
        || !(0..=59).contains(&sec)
    {
        return None;
    }
    let leap = y % 4 == 0 && (y % 100 != 0 || y % 400 == 0);
    let max = match m {
        2 if leap => 29,
        2 => 28,
        4 | 6 | 9 | 11 => 30,
        1 | 3 | 5 | 7 | 8 | 10 | 12 => 31,
        _ => return None,
    };
    if !(1..=max).contains(&day) {
        return None;
    }
    // Convert Gregorian civil days to days since the Unix epoch.
    let y = if m <= 2 { y - 1 } else { y };
    let era = y.div_euclid(400);
    let year = y.rem_euclid(400);
    let month = if m > 2 { m - 3 } else { m + 9 };
    let days = era * 146097 + year * 365 + year / 4 - year / 100 + (153 * month + 2) / 5 + day
        - 1
        - 719468;
    Some((days * 86400 + hour * 3600 + min * 60 + sec) * 1000)
}

fn time_fields(time: &str) -> Option<(i64, i64, i64)> {
    let mut parts = time.split(':');
    let answer = (
        parts.next()?.parse().ok()?,
        parts.next()?.parse().ok()?,
        parts.next()?.parse().ok()?,
    );
    parts.next().is_none().then_some(answer)
}

fn http_date_ms(raw: &str) -> Option<i64> {
    let mut parts = raw.split_ascii_whitespace();
    if !matches!(
        parts.next()?,
        "Sun," | "Mon," | "Tue," | "Wed," | "Thu," | "Fri," | "Sat,"
    ) {
        return None;
    }
    let day = parts.next()?.parse().ok()?;
    let m = [
        "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec",
    ]
    .iter()
    .position(|m| Some(*m) == parts.clone().next())?;
    parts.next();
    let year = parts.next()?.parse().ok()?;
    let (hour, min, sec) = time_fields(parts.next()?)?;
    if parts.next()? != "GMT" || parts.next().is_some() {
        return None;
    }
    date_ms(year, m as i64 + 1, day, hour, min, sec)
}

pub(crate) fn iso_ms(raw: &str) -> Option<i64> {
    let (date, time) = raw.strip_suffix('Z')?.split_once('T')?;
    let mut date = date.split('-');
    let (year, month, day) = (
        date.next()?.parse().ok()?,
        date.next()?.parse().ok()?,
        date.next()?.parse().ok()?,
    );
    if date.next().is_some() {
        return None;
    }
    let (time, fraction) = time.split_once('.').unwrap_or((time, "0"));
    if fraction.is_empty() || !fraction.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    let ms = fraction
        .bytes()
        .chain(core::iter::repeat(b'0'))
        .take(3)
        .fold(0_i64, |n, b| n * 10 + i64::from(b - b'0'));
    let (hour, min, sec) = time_fields(time)?;
    Some(date_ms(year, month, day, hour, min, sec)? + ms)
}

pub(crate) fn duration_ms(mut raw: &str) -> Option<u64> {
    let mut total = 0.0;
    while !raw.is_empty() {
        let i = raw.find(|c: char| !c.is_ascii_digit() && c != '.')?;
        let (n, rest) = raw.split_at_checked(i)?;
        let n = n.parse::<f64>().ok()?;
        let (factor, len) = if rest.starts_with("ms") {
            (1.0, 2)
        } else {
            (
                match rest.as_bytes().first()? {
                    b's' => 1000.0,
                    b'm' => 60000.0,
                    b'h' => 3600000.0,
                    b'd' => 86400000.0,
                    _ => return None,
                },
                1,
            )
        };
        total += n * factor;
        raw = rest.get(len..)?;
    }
    (total >= 1.0 && total < u64::MAX as f64).then_some(total as u64)
}

pub(crate) fn epoch_or_iso_ms(raw: &str) -> Option<i64> {
    match raw.parse::<i64>() {
        Ok(ms) if ms >= 1_000_000_000_000 => Some(ms),
        Ok(seconds) => seconds.checked_mul(1000),
        Err(_) => iso_ms(raw),
    }
}

fn cooldown(e: &Evidence<'_>, error: &Fault<'_>, now_ms: i64) -> Option<u64> {
    let delay = header(e, "retry-after-ms")
        .and_then(|raw| positive(raw, 0.001))
        .or_else(|| parse_retry_after(header(e, "retry-after")?, now_ms));
    if delay.is_some() {
        return delay;
    }
    let detail = |kind: &str| error.details.iter().find(|d| d.kind.ends_with(kind));
    let retry = detail("google.rpc.RetryInfo").map(|d| &d.retry_delay);
    let reset = detail("google.rpc.ErrorInfo").map(|d| &d.metadata.quota_reset_delay);
    if let Some(delay) = [retry, reset]
        .into_iter()
        .flatten()
        .find_map(|delay| duration_ms(delay))
    {
        return Some(delay);
    }
    if let Some(seconds) = error.resets_in_seconds {
        if seconds > 0.0 && seconds * 1000.0 < u64::MAX as f64 {
            return Some((seconds * 1000.0) as u64);
        }
    } else if let Some(seconds) = error.resets_at
        && let Some(delay) = remaining((seconds * 1000.0) as i64, now_ms)
    {
        return Some(delay);
    }
    if e.status == Some(429)
        && header(e, "anthropic-ratelimit-unified-status")
            .is_some_and(|s| s.trim().eq_ignore_ascii_case("rejected"))
    {
        let raw = header(e, "anthropic-ratelimit-unified-reset")?;
        return remaining(epoch_or_iso_ms(raw)?, now_ms);
    }
    None
}

pub fn retry_after_ms(e: &Evidence<'_>, now_ms: i64) -> Option<u64> {
    let json: Value = serde_json::from_str(e.body).unwrap_or_default();
    cooldown(e, &view::<Body<'_>>(&json).error, now_ms)
}
