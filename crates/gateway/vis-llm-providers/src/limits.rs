//! Provider quota adapters and the shared presentation boundary.
use crate::{
    alibaba_console,
    catalog::cloud_model_enabled,
    codec::{ProviderFacts, json_bytes},
    error::{date_ms, duration_ms, epoch_or_iso_ms, iso_ms},
    ports::{Header, Headers, HttpRequest, Method},
};
use serde::{Deserialize, Deserializer, Serialize};
use serde_json::{Map, Value};
use std::{borrow::Cow, collections::BTreeMap};
use vis_contract::{
    foreign::{
        count, fields, flag, integer, number, object, present, read, rows, text, trimmed, view,
        word,
    },
    provider::{
        LimitFooterCell, LimitKind, LimitPrecision, LimitPresentation, LimitRow, LimitScope,
        LimitSource, LimitWindow, LimitsReport, Quota, RateLimits, ReportError, ReportErrorData,
        ReportStatus, ResetCredits, ResetCreditsStatus, WindowKind, WindowUnit,
    },
};

/// The gateway sweep and client reads share one quota report per account.
pub const REFRESH_MS: u64 = 3 * 60_000;
pub const RETRY_MS: u64 = 15_000;
pub const FLEET_LIMITS_BUDGET_MS: u64 = 4000;

/// Provider statuses that mean "ask later", not "this is your quota".
const THROTTLED_STATUSES: [u16; 8] = [408, 409, 425, 429, 500, 502, 503, 504];

/// One provider's usage report in the limits cache.
#[derive(Clone, Debug, PartialEq)]
pub struct CachedReport {
    /// The report that readers get until `expires_at_ms`.
    pub report: LimitsReport,
    pub expires_at_ms: u64,
    /// The last report with status `ok`. It stands in for a throttled answer.
    pub last_good: Option<LimitsReport>,
}

impl CachedReport {
    pub fn is_fresh(&self, now_ms: u64) -> bool {
        now_ms < self.expires_at_ms
    }
}

/// The HTTP status of the provider in a report of a failure.
fn error_status(report: &LimitsReport) -> Option<u64> {
    report.error.as_ref()?.data.as_ref()?.status
}

/// The HTTP status of a report when the usage endpoint asked us to ask later.
fn throttled_status(report: &LimitsReport) -> Option<u64> {
    let status = error_status(report)?;
    let is_throttled = THROTTLED_STATUSES.map(u64::from).contains(&status);
    (report.status == ReportStatus::Error && is_throttled).then_some(status)
}

/// Alibaba can return HTTP 200 with only some quota windows. Never mix readings.
pub fn incomplete_console_read(report: &LimitsReport, previous: Option<&LimitsReport>) -> bool {
    match report.status {
        ReportStatus::Error => {
            return matches!(
                error_status(report),
                None | Some(200..=299 | 408 | 500 | 502..=504)
            );
        }
        ReportStatus::Ok => {}
        ReportStatus::Unauthenticated
        | ReportStatus::UnknownProvider
        | ReportStatus::Unsupported => return false,
    }
    let rows = &report.dynamic.limits;
    let has_reset = |row: &LimitRow| resets_at(row).is_some();
    rows.is_empty()
        || previous.is_some_and(|old| {
            old.dynamic.limits.iter().any(|prior| {
                !rows
                    .iter()
                    .any(|row| row.id == prior.id && (!has_reset(prior) || has_reset(row)))
            })
        })
}

/// What one fetched `report` becomes in the cache.
///
/// A refusal keeps the last good report until the next sweep. Incomplete
/// console reads and sign-in failures allow an earlier manual retry.
pub fn settle(
    report: LimitsReport,
    started_ms: u64,
    last_good: Option<LimitsReport>,
) -> CachedReport {
    let with_note = |good: &LimitsReport, note: String| {
        let mut served = good.clone();
        served.dynamic.note = Some(note);
        served
    };
    let throttled = throttled_status(&report);
    if throttled.is_none()
        && matches!(
            report.provider_id.as_str(),
            "alibaba-token-plan" | "alibaba-coding-plan"
        )
        && incomplete_console_read(&report, last_good.as_ref())
    {
        let note = "Showing the last known usage; the Alibaba quota read failed or was incomplete.";
        let served = last_good.as_ref().map(|good| with_note(good, note.into()));
        return CachedReport {
            report: served.unwrap_or(report),
            expires_at_ms: started_ms.saturating_add(RETRY_MS),
            last_good,
        };
    }
    let ok = report.status == ReportStatus::Ok;
    let ttl = if ok || throttled.is_some() {
        REFRESH_MS
    } else {
        RETRY_MS
    };
    let last_good = if ok { Some(report.clone()) } else { last_good };
    let report = match (throttled, &last_good) {
        (Some(status), Some(good)) => with_note(
            good,
            format!(
                "Showing the last known usage; the provider's usage endpoint returned HTTP {status}, so Vis is backing off."
            ),
        ),
        _ => report,
    };
    CachedReport {
        report,
        expires_at_ms: started_ms.saturating_add(ttl),
        last_good,
    }
}

/// Copilot takes the GitHub OAuth credential; its short lease is only for inference.
pub fn usage_request(
    facts: &ProviderFacts,
    copilot_oauth: Option<&str>,
    project: Option<&str>,
) -> Option<(HttpRequest, u64)> {
    let (url, timeout) = match facts.provider.as_str() {
        "anthropic-coding-plan" => ("https://api.anthropic.com/api/oauth/usage", 10_000),
        "openai-codex" => ("https://chatgpt.com/backend-api/wham/usage", 30_000),
        "github-copilot" => ("https://api.github.com/copilot_internal/user", 30_000),
        "zai-coding-plan" => ("https://api.z.ai/api/monitor/usage/quota/limit", 30_000),
        "openrouter" => ("https://openrouter.ai/api/v1/key", 30_000),
        "alibaba-token-plan" => (
            "https://token-plan.ap-southeast-1.maas.aliyuncs.com/compatible-mode/v1/models",
            30_000,
        ),
        "opencode-go" => ("https://opencode.ai/zen/go/v1/usage", 30_000),
        "antigravity" => {
            return Some((
                crate::codec::cloud_code::fetch_models(facts, project?),
                30_000,
            ));
        }
        _ => return None,
    };
    let authorization = if facts.provider == "github-copilot" {
        format!("Bearer {}", copilot_oauth?)
    } else if let Some(value) = facts.headers.get(Header::Authorization) {
        value.to_owned()
    } else {
        format!("Bearer {}", facts.headers.get(Header::ApiKey)?)
    };
    let mut headers = Headers::from([
        (Header::Authorization, authorization.into()),
        (Header::Accept, "application/json".into()),
    ]);
    match facts.provider.as_str() {
        "anthropic-coding-plan" => {
            headers.insert(Header::AnthropicBeta, "oauth-2025-04-20");
            headers.insert(Header::ContentType, "application/json");
        }
        "openai-codex" => {
            headers.insert(
                Header::ChatgptAccountId,
                facts.headers.get(Header::ChatgptAccountId)?.to_owned(),
            );
            headers.insert(Header::Accept, "*/*");
        }
        "github-copilot" => {
            if let Some(p) = crate::presets::preset("github-copilot") {
                headers.extend(p.headers.iter().copied());
            }
            headers.insert(Header::GithubApiVersion, "2025-04-01");
        }
        _ => {}
    }
    Some((
        HttpRequest {
            method: Method::Get,
            url: url.into(),
            headers,
            body: Vec::new(),
        },
        timeout,
    ))
}

pub fn empty_report(provider: &str, status: ReportStatus, now: i64) -> LimitsReport {
    let limits = if provider == "github-copilot" {
        RateLimits {
            rpm: Some(500),
            tpm: Some(2_000_000),
        }
    } else {
        RateLimits::default()
    };
    LimitsReport::new(provider.into(), status, now, limits, Quota::new(Vec::new()))
}

/// The report of a refusal or a failure, with the HTTP status of the provider.
fn failed_report(
    provider: &str,
    verdict: ReportStatus,
    message: String,
    status: u16,
    now: i64,
) -> LimitsReport {
    LimitsReport {
        error: Some(ReportError {
            data: Some(ReportErrorData {
                status: Some(status.into()),
            }),
            ..ReportError::new("provider/limits-request-failed".into(), message)
        }),
        ..empty_report(provider, verdict, now)
    }
}

/// A row that the provider reports.
pub(crate) fn row(
    id: impl Into<String>,
    label: impl Into<String>,
    scope: LimitScope,
    kind: LimitKind,
    precision: LimitPrecision,
) -> LimitRow {
    let source = LimitSource::ProviderApi;
    LimitRow::new(
        id.into(),
        label.into(),
        scope,
        kind,
        precision,
        source,
        false,
    )
}

pub(crate) fn window(
    kind: WindowKind,
    unit: Option<WindowUnit>,
    size: Option<u64>,
    resets_at: Option<i64>,
) -> LimitWindow {
    LimitWindow {
        unit,
        size,
        resets_at,
        ..LimitWindow::new(kind)
    }
}

/// The time when the window of a row starts again.
pub fn resets_at(row: &LimitRow) -> Option<i64> {
    row.window.as_ref()?.resets_at
}

fn percent(row: &mut LimitRow, used: f64) {
    let used = used.clamp(0.0, 100.0);
    row.limit = Some(100.0);
    row.used = Some(used);
    row.remaining = Some(100.0 - used);
}

/// Unix milliseconds of `YYYY-MM-DD`.
fn date(text: &str) -> Option<i64> {
    let mut d = text.split('-');
    date_ms(
        d.next()?.parse().ok()?,
        d.next()?.parse().ok()?,
        d.next()?.parse().ok()?,
        0,
        0,
        0,
    )
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ClaudeUsage<'a> {
    #[serde(borrow, deserialize_with = "object")]
    five_hour: ClaudeWindow<'a>,
    #[serde(borrow, deserialize_with = "object")]
    seven_day: ClaudeWindow<'a>,
    #[serde(borrow, deserialize_with = "object")]
    seven_day_sonnet: ClaudeWindow<'a>,
    #[serde(borrow, deserialize_with = "object")]
    seven_day_opus: ClaudeWindow<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ClaudeWindow<'a> {
    #[serde(deserialize_with = "number")]
    utilization: Option<f64>,
    #[serde(borrow, deserialize_with = "text")]
    resets_at: Cow<'a, str>,
}

fn claude(usage: &ClaudeUsage<'_>) -> Vec<LimitRow> {
    use WindowUnit::{Day, Hour};
    let sonnet = &usage.seven_day_sonnet;
    [
        (&usage.five_hour, "claude-5h", "Claude 5h", Hour, 5),
        (&usage.seven_day, "claude-7d", "Claude 7d", Day, 7),
        (sonnet, "claude-sonnet-7d", "Claude Sonnet 7d", Day, 7),
        (
            &usage.seven_day_opus,
            "claude-opus-7d",
            "Claude Opus 7d",
            Day,
            7,
        ),
    ]
    .into_iter()
    .filter_map(|(data, id, label, unit, size)| {
        let mut r = row(
            id,
            label,
            LimitScope::Plan,
            LimitKind::Rate,
            LimitPrecision::Estimate,
        );
        percent(&mut r, data.utilization?);
        let reset = iso_ms(&data.resets_at);
        r.window = Some(window(WindowKind::Rolling, Some(unit), Some(size), reset));
        Some(r)
    })
    .collect()
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct OpenCodeUsage<'a> {
    #[serde(borrow, deserialize_with = "object")]
    usage: OpenCodeWindows<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct OpenCodeWindows<'a> {
    #[serde(borrow, deserialize_with = "present")]
    rolling: Option<OpenCodeWindow<'a>>,
    #[serde(borrow, deserialize_with = "present")]
    weekly: Option<OpenCodeWindow<'a>>,
    #[serde(borrow, deserialize_with = "present")]
    monthly: Option<OpenCodeWindow<'a>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct OpenCodeWindow<'a> {
    #[serde(deserialize_with = "number")]
    percent: Option<f64>,
    #[serde(borrow, deserialize_with = "text")]
    status: Cow<'a, str>,
    #[serde(rename = "resetsAt", borrow, deserialize_with = "text")]
    resets_at: Cow<'a, str>,
}

fn open_code(usage: OpenCodeWindows<'_>) -> Vec<LimitRow> {
    use WindowKind::{Calendar, Rolling};
    [
        (usage.rolling, "5h", Rolling, WindowUnit::Hour, 5),
        (usage.weekly, "7d", Calendar, WindowUnit::Week, 1),
        (usage.monthly, "30d", Calendar, WindowUnit::Month, 1),
    ]
    .into_iter()
    .filter_map(|(data, tag, kind, unit, size)| {
        let data = data?;
        let mut r = row(
            format!("opencode-go-{tag}"),
            format!("OpenCode Go {tag} quota (%)"),
            LimitScope::Account,
            LimitKind::Rate,
            LimitPrecision::Unknown,
        );
        if let Some(used) = data.percent {
            r.precision = LimitPrecision::Exact;
            percent(&mut r, used);
        }
        let reset = iso_ms(&data.resets_at);
        r.window = Some(window(kind, Some(unit), Some(size), reset));
        if data.status.trim().eq_ignore_ascii_case("rate-limited") {
            r.note = Some("This OpenCode Go window is exhausted; requests fall back to the Zen balance or are refused.".into());
        }
        Some(r)
    })
    .collect()
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CloudUsage {
    #[serde(deserialize_with = "fields")]
    models: Option<Map<String, Value>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CloudModel<'a> {
    #[serde(deserialize_with = "flag")]
    disabled: Option<bool>,
    #[serde(rename = "quotaInfo", borrow, deserialize_with = "object")]
    quota: CloudQuota<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct CloudQuota<'a> {
    #[serde(deserialize_with = "number")]
    remaining_fraction: Option<f64>,
    #[serde(borrow, deserialize_with = "text")]
    reset_time: Cow<'a, str>,
}

fn cloud(models: &Map<String, Value>) -> Vec<LimitRow> {
    let mut rows = BTreeMap::new();
    for (id, model) in models {
        let CloudModel { disabled, quota } = view(model);
        let left = quota.remaining_fraction;
        let Some(left) = left.filter(|n| (0.0..=1.0).contains(n)) else {
            continue;
        };
        if !cloud_model_enabled(id, disabled) {
            continue;
        }
        let reset = iso_ms(&quota.reset_time);
        let (pool, label) = if id.starts_with("gemini-") {
            ("gemini", "Gemini")
        } else if id.starts_with("claude-") {
            ("claude", "Claude")
        } else if id.starts_with("gpt-oss-") {
            ("gpt-oss", "GPT-OSS")
        } else {
            (id.as_str(), id.as_str())
        };
        let entry = rows.entry(pool).or_insert((left, reset, label));
        if (left, reset.unwrap_or(i64::MAX)) < (entry.0, entry.1.unwrap_or(i64::MAX)) {
            *entry = (left, reset, label);
        }
    }
    rows.into_iter()
        .map(|(id, (left, reset, label))| LimitRow {
            used: Some(100.0 - 100.0 * left),
            remaining: Some(100.0 * left),
            limit: Some(100.0),
            window: reset.map(|_| window(WindowKind::Rolling, None, None, reset)),
            note: (left == 0.0).then(|| format!("{label} quota is exhausted.")),
            ..row(
                format!("antigravity-{id}"),
                format!("{label} quota (%)"),
                LimitScope::Account,
                LimitKind::Rate,
                LimitPrecision::Exact,
            )
        })
        .collect()
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ZaiUsage<'a> {
    #[serde(deserialize_with = "count")]
    code: Option<u64>,
    #[serde(deserialize_with = "flag")]
    success: Option<bool>,
    #[serde(borrow, deserialize_with = "present")]
    data: Option<ZaiPlan<'a>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ZaiPlan<'a> {
    #[serde(borrow, deserialize_with = "rows")]
    limits: Vec<ZaiLimit<'a>>,
    #[serde(deserialize_with = "shown")]
    level: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct ZaiLimit<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(deserialize_with = "count")]
    unit: Option<u64>,
    #[serde(deserialize_with = "count")]
    number: Option<u64>,
    #[serde(deserialize_with = "number")]
    percentage: Option<f64>,
    #[serde(deserialize_with = "number")]
    current_value: Option<f64>,
    #[serde(deserialize_with = "number")]
    usage: Option<f64>,
    #[serde(deserialize_with = "number")]
    remaining: Option<f64>,
    #[serde(deserialize_with = "integer")]
    next_reset_time: Option<i64>,
}

impl ZaiUsage<'_> {
    /// Z.ai can answer HTTP 200 with an error in the body.
    fn error(&self) -> Option<u16> {
        let code = self.code.and_then(|code| u16::try_from(code).ok());
        let code = code.filter(|code| (400..600).contains(code));
        code.or_else(|| (self.success == Some(false)).then_some(502))
    }
}

fn zai_row((i, d): (usize, &ZaiLimit<'_>)) -> LimitRow {
    let kind = if d.kind.eq_ignore_ascii_case("TOKENS_LIMIT") {
        LimitKind::Tokens
    } else if d.kind.eq_ignore_ascii_case("TIME_LIMIT") {
        LimitKind::Requests
    } else {
        LimitKind::Rate
    };
    let size = d.number.filter(|n| *n > 0);
    let bucket = match (kind, d.unit, size) {
        (LimitKind::Tokens, Some(3), Some(5)) => Some("5h"),
        (LimitKind::Tokens, Some(6), Some(7)) => Some("7d"),
        _ => None,
    };
    let id = bucket.map_or_else(
        || format!("zai-coding-limit-{i}"),
        |b| format!("zai-coding-plan-{b}"),
    );
    let label = match (kind, bucket) {
        (LimitKind::Tokens, Some(b)) => format!("Z.ai coding plan {b} token quota"),
        (LimitKind::Tokens, _) => "Z.ai coding plan token quota".into(),
        (LimitKind::Requests, _) => "Z.ai coding plan request quota".into(),
        _ => "Z.ai coding plan quota".into(),
    };
    let mut r = row(id, label, LimitScope::Plan, kind, LimitPrecision::Exact);
    let is_percent = kind == LimitKind::Tokens || d.current_value.is_none();
    if let Some(used) = d.percentage.filter(|_| is_percent) {
        r.limit = Some(100.0);
        r.used = Some(used);
        r.remaining = Some((100.0 - used).max(0.0));
    } else {
        r.used = d.current_value;
        r.limit = d.usage;
        r.remaining = d.remaining;
    }
    let (kind, unit) = match d.unit {
        Some(3) => (WindowKind::Rolling, WindowUnit::Hour),
        Some(5) => (WindowKind::Calendar, WindowUnit::Month),
        Some(6) => (WindowKind::Rolling, WindowUnit::Day),
        _ => return r,
    };
    let size = Some(size.unwrap_or(1));
    r.window = Some(window(kind, Some(unit), size, d.next_reset_time));
    r
}

/// A value for a person: a text as it is, other JSON as JSON. `None` for null.
pub(crate) fn shown<'de, D: Deserializer<'de>>(from: D) -> Result<Option<String>, D::Error> {
    Ok(match Value::deserialize(from)? {
        Value::Null => None,
        Value::String(text) => Some(text),
        value @ (Value::Bool(_) | Value::Number(_) | Value::Array(_) | Value::Object(_)) => {
            Some(value.to_string())
        }
    })
}

fn zai(plan: ZaiPlan<'_>) -> Quota {
    let rows: Vec<_> = plan.limits.iter().enumerate().map(zai_row).collect();
    let note = if rows.is_empty() {
        Some("Z.ai coding plan quota endpoint did not return quota windows.".into())
    } else {
        plan.level
            .map(|level| format!("Z.ai coding plan level: {level}."))
    };
    Quota {
        note,
        ..Quota::new(rows)
    }
}

/// The keys in snake case. The backend also writes `rateLimit` for `rate_limit`.
///
/// A `serde` alias cannot do it: one reply can have both spellings, and a struct refuses that.
fn snake_case(value: Value) -> Value {
    match value {
        Value::Array(rows) => rows.into_iter().map(snake_case).collect(),
        Value::Object(fields) => {
            let mut out = Map::new();
            for (key, value) in fields {
                let mut name = String::new();
                for c in key.chars() {
                    if c.is_ascii_uppercase() {
                        name.push('_');
                    }
                    name.push(c.to_ascii_lowercase());
                }
                let value = snake_case(value);
                if name == key {
                    out.insert(name, value);
                } else {
                    out.entry(name).or_insert(value);
                }
            }
            Value::Object(out)
        }
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => value,
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CodexUsage {
    #[serde(deserialize_with = "object")]
    rate_limit: CodexBucket,
    #[serde(deserialize_with = "each_model")]
    additional_rate_limits: Vec<CodexExtra>,
    #[serde(deserialize_with = "object")]
    rate_limit_reset_credits: CodexCredits,
}

/// A list, or an object with a row for each model.
fn each_model<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<CodexExtra>, D::Error> {
    Ok(match Value::deserialize(from)? {
        Value::Array(rows) => rows.iter().map(view).collect(),
        Value::Object(rows) => rows.values().map(view).collect(),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => Vec::new(),
    })
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CodexExtra {
    #[serde(deserialize_with = "trimmed")]
    limit_name: Option<String>,
    #[serde(deserialize_with = "object")]
    rate_limit: CodexBucket,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CodexBucket {
    #[serde(deserialize_with = "flag")]
    allowed: Option<bool>,
    #[serde(deserialize_with = "flag")]
    limit_reached: Option<bool>,
    #[serde(deserialize_with = "object")]
    primary_window: CodexWindow,
    #[serde(deserialize_with = "object")]
    secondary_window: CodexWindow,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CodexWindow {
    #[serde(deserialize_with = "number")]
    used_percent: Option<f64>,
    #[serde(deserialize_with = "count")]
    limit_window_seconds: Option<u64>,
    #[serde(deserialize_with = "number")]
    reset_at: Option<f64>,
    #[serde(deserialize_with = "number")]
    reset_after_seconds: Option<f64>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CodexCredits {
    #[serde(deserialize_with = "count")]
    available_count: Option<u64>,
}

fn codex_reply<T: serde::de::DeserializeOwned + Default>(body: &str) -> T {
    let body = serde_json::from_str(body).unwrap_or_default();
    view(snake_case(body))
}

impl CodexUsage {
    /// The limits of `model`: one model has its own.
    fn bucket(self, model: Option<&str>) -> CodexBucket {
        if !model.is_some_and(|name| name.eq_ignore_ascii_case("gpt-5.3-codex-spark")) {
            return self.rate_limit;
        }
        self.additional_rate_limits
            .into_iter()
            .find(|extra| extra.limit_name.as_deref() == Some("GPT-5.3-Codex-Spark"))
            .map(|extra| extra.rate_limit)
            .unwrap_or_default()
    }
}

fn codex_row(d: &CodexWindow, fallback: u64, now: i64) -> Option<(u64, LimitRow)> {
    let used = d.used_percent?;
    let seconds = d
        .limit_window_seconds
        .filter(|n| *n > 0)
        .unwrap_or(fallback);
    let (unit, size, suffix) = if seconds.is_multiple_of(86400) {
        (Some(WindowUnit::Day), seconds / 86400, "d")
    } else if seconds.is_multiple_of(3600) {
        (Some(WindowUnit::Hour), seconds / 3600, "h")
    } else if seconds.is_multiple_of(60) {
        (Some(WindowUnit::Minute), seconds / 60, "m")
    } else {
        (None, seconds, "s")
    };
    let reset = d
        .reset_at
        .map(|n| {
            if n > 100_000_000_000.0 {
                n as i64
            } else {
                (n * 1000.0) as i64
            }
        })
        .or_else(|| {
            d.reset_after_seconds
                .map(|n| now.saturating_add((n * 1000.0) as i64))
        });
    let mut r = row(
        format!("codex-{size}{suffix}"),
        format!("Codex {size}{suffix} quota (%)"),
        LimitScope::Account,
        LimitKind::Rate,
        LimitPrecision::Exact,
    );
    percent(&mut r, used);
    r.window = Some(LimitWindow {
        duration_ms: unit.is_none().then(|| seconds.saturating_mul(1000)),
        ..window(WindowKind::Rolling, unit, unit.map(|_| size), reset)
    });
    Some((seconds, r))
}

fn codex(usage: CodexUsage, model: Option<&str>, account: Option<&str>, now: i64) -> Quota {
    let credits = usage.rate_limit_reset_credits.available_count;
    let reset_credits = account
        .zip(credits)
        .map(|(id, count)| available_credits(id, count));
    let bucket = usage.bucket(model);
    let mut rows: Vec<_> = [
        (&bucket.primary_window, 18_000),
        (&bucket.secondary_window, 604_800),
    ]
    .into_iter()
    .filter_map(|(window, fallback)| codex_row(window, fallback, now))
    .collect();
    rows.sort_by_key(|(seconds, _)| *seconds);
    let is_limited = bucket.limit_reached == Some(true) || bucket.allowed == Some(false);
    Quota {
        note: is_limited.then(|| "OpenAI Codex reports that the quota is exhausted.".into()),
        reset_credits,
        ..Quota::new(rows.into_iter().map(|(_, row)| row).collect())
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CopilotUsage<'a> {
    #[serde(borrow, deserialize_with = "word")]
    copilot_plan: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    access_type_sku: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "text")]
    quota_reset_date: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    limited_user_reset_date: Cow<'a, str>,
    #[serde(deserialize_with = "fields")]
    quota_snapshots: Option<Map<String, Value>>,
    /// The limits of the free plan and what is left of them.
    #[serde(deserialize_with = "fields")]
    monthly_quotas: Option<Map<String, Value>>,
    #[serde(deserialize_with = "fields")]
    limited_user_quotas: Option<Map<String, Value>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CopilotQuota {
    #[serde(deserialize_with = "flag")]
    unlimited: Option<bool>,
    #[serde(deserialize_with = "flag")]
    has_quota: Option<bool>,
    #[serde(deserialize_with = "number")]
    remaining: Option<f64>,
    #[serde(deserialize_with = "number")]
    entitlement: Option<f64>,
    #[serde(deserialize_with = "number")]
    limit: Option<f64>,
    #[serde(deserialize_with = "number")]
    percent_remaining: Option<f64>,
}

fn copilot(usage: &CopilotUsage<'_>) -> Quota {
    let day = |text: &str| iso_ms(text).or_else(|| date(text));
    let reset = day(&usage.quota_reset_date).or_else(|| day(&usage.limited_user_reset_date));
    let snapshots = usage
        .quota_snapshots
        .as_ref()
        .filter(|rows| !rows.is_empty());
    let rows = if let Some(snapshots) = snapshots {
        let rows = snapshots.iter();
        rows.map(|(name, quota)| copilot_row(name, &view(quota), reset))
            .collect()
    } else if let Some(monthly) = &usage.monthly_quotas {
        let left = usage.limited_user_quotas.iter().flatten();
        left.map(|(name, left)| {
            let quota = CopilotQuota {
                remaining: left.as_f64(),
                entitlement: monthly.get(name).and_then(Value::as_f64),
                ..CopilotQuota::default()
            };
            copilot_row(name, &quota, reset)
        })
        .collect()
    } else {
        Vec::new()
    };
    let plan = usage
        .copilot_plan
        .as_ref()
        .or(usage.access_type_sku.as_ref());
    let plan = plan.map_or("unknown", |plan| plan);
    Quota {
        note: Some(format!("Copilot plan: {plan}")),
        ..Quota::new(rows)
    }
}

fn copilot_row(name: &str, quota: &CopilotQuota, reset: Option<i64>) -> LimitRow {
    let mut label = name.replace(['_', '-'], " ").to_lowercase();
    if let Some(first) = label.get_mut(..1) {
        first.make_ascii_uppercase();
    }
    let mut r = row(
        name,
        label,
        LimitScope::Account,
        LimitKind::Requests,
        LimitPrecision::Exact,
    );
    if quota.unlimited == Some(true) {
        r.is_unlimited = true;
        r.note = Some("unlimited (token-based billing)".into());
    } else {
        let left = quota.remaining;
        r.remaining = left.map(|n| n.max(0.0));
        r.limit = quota.entitlement.or(quota.limit);
        r.used = r.limit.zip(left).map(|(limit, left)| limit - left);
        r.note = if left.is_some_and(|n| n <= 0.0) || quota.has_quota == Some(false) {
            Some("quota exhausted; requests are rejected until it resets".into())
        } else {
            quota
                .percent_remaining
                .map(|percent| format!("{percent:.1}% remaining"))
        };
    }
    r.window = reset.map(|_| {
        let unit = Some(WindowUnit::Month);
        window(WindowKind::Calendar, unit, None, reset)
    });
    r
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct OpenRouterUsage {
    #[serde(deserialize_with = "present")]
    data: Option<OpenRouterKey>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct OpenRouterKey {
    #[serde(deserialize_with = "number")]
    limit: Option<f64>,
    #[serde(deserialize_with = "number")]
    usage: Option<f64>,
    #[serde(deserialize_with = "flag")]
    is_free_tier: Option<bool>,
}

fn openrouter(key: &OpenRouterKey) -> Quota {
    let mut r = row(
        "openrouter-credits",
        "OpenRouter credits",
        LimitScope::Account,
        LimitKind::Credits,
        LimitPrecision::Exact,
    );
    r.limit = key.limit;
    r.used = key.usage;
    r.remaining = key
        .limit
        .map(|limit| (limit - key.usage.unwrap_or(0.0)).max(0.0));
    r.is_unlimited = key.limit.is_none();
    let note = if key.is_free_tier == Some(true) {
        Some("OpenRouter key is on the free tier.")
    } else if r.is_unlimited {
        Some("OpenRouter key has no spend cap; usage is billed against account credits.")
    } else {
        None
    };
    Quota {
        note: note.map(str::to_owned),
        ..Quota::new(vec![r])
    }
}

fn available_credits(account_id: &str, available_count: u64) -> ResetCredits {
    ResetCredits {
        account_id: Some(account_id.into()),
        available_count: Some(available_count),
        ..ResetCredits::new(ResetCreditsStatus::Ok)
    }
}

pub fn reset_credit_detail(status: u16, body: &str, account_id: &str) -> ResetCredits {
    if status == 404 {
        return ResetCredits::new(ResetCreditsStatus::Unsupported);
    }
    let credits: CodexCredits = codex_reply(body);
    match credits.available_count {
        Some(count) if status == 200 => available_credits(account_id, count),
        _ => ResetCredits {
            message: Some("Could not verify available reset credits.".into()),
            ..ResetCredits::new(ResetCreditsStatus::Error)
        },
    }
}

#[derive(Serialize)]
struct Redeem<'a> {
    redeem_request_id: &'a str,
}

pub fn reset_credit_request(
    facts: &ProviderFacts,
    account_id: &str,
    consume: Option<&str>,
) -> Option<(HttpRequest, u64)> {
    if facts.provider != "openai-codex"
        || account_id.trim().is_empty()
        || facts.headers.get(Header::ChatgptAccountId)? != account_id
    {
        return None;
    }
    let url = "https://chatgpt.com/backend-api/wham/rate-limit-reset-credits";
    let mut headers = Headers::from([
        (Header::Accept, "application/json".into()),
        (Header::ChatgptAccountId, account_id.to_owned().into()),
        (
            Header::Authorization,
            facts.headers.get(Header::Authorization)?.to_owned().into(),
        ),
    ]);
    let (url, method, body, timeout) = if let Some(key) = consume {
        if key.trim().is_empty() {
            return None;
        }
        headers.insert(Header::ContentType, "application/json");
        (
            format!("{url}/consume"),
            Method::Post,
            json_bytes(&Redeem {
                redeem_request_id: key,
            }),
            10_000,
        )
    } else {
        (url.into(), Method::Get, Vec::new(), 5000)
    };
    Some((
        HttpRequest {
            method,
            url,
            headers,
            body,
        },
        timeout,
    ))
}

/// Builds the provider facts. Call `present_report` before sending to a client.
/// Alibaba has no usage endpoint. Only Token Plan can check a key with `/models`.
/// Pass `None` for a failed connection, not for a provider that has no key.
pub fn key_plan_report(
    provider: &str,
    has_key: bool,
    status: Option<u16>,
    now: i64,
) -> Option<LimitsReport> {
    const CONSOLE: &str = " Alibaba exposes no quota endpoint; check the remaining allowance in the Model Studio console.";
    let label = crate::presets::preset(provider)?.label;
    let (verdict, note) = match (provider, has_key, status) {
        ("alibaba-coding-plan" | "alibaba-token-plan" | "zai" | "zai-coding-plan", false, _) => (
            ReportStatus::Unauthenticated,
            format!("{label} is not authenticated."),
        ),
        ("alibaba-coding-plan", true, _) => (
            ReportStatus::Unsupported,
            format!("{label} has no key check.{CONSOLE}"),
        ),
        ("zai", true, _) => (
            ReportStatus::Unsupported,
            format!("{label} does not expose a dynamic quota endpoint yet."),
        ),
        ("alibaba-token-plan", true, Some(200..=299)) => (
            ReportStatus::Ok,
            format!("{label} accepted the API key.{CONSOLE}"),
        ),
        ("alibaba-token-plan", true, Some(401 | 403)) => (
            ReportStatus::Unauthenticated,
            format!("{label} rejected the current API key."),
        ),
        ("alibaba-token-plan", true, Some(status)) => (
            ReportStatus::Error,
            format!("{label} key check failed: HTTP {status}."),
        ),
        ("alibaba-token-plan", true, None) => {
            (ReportStatus::Error, format!("{label} key check failed."))
        }
        _ => return None,
    };
    let mut report = empty_report(provider, verdict, now);
    report.dynamic.note = Some(note);
    Some(report)
}

/// The report of one Alibaba console read. The rows come from
/// [`alibaba_console::parse_usage`]; a refusal keeps its HTTP status, so
/// [`settle`] backs off from a throttled console.
pub fn console_report(provider: &str, answer: alibaba_console::Answer, now: i64) -> LimitsReport {
    use alibaba_console::Answer;
    let label = crate::presets::preset(provider).map_or(provider, |p| p.label);
    let (verdict, note, status) = match answer {
        Answer::Rows(rows, note) => {
            let mut report = empty_report(provider, ReportStatus::Ok, now);
            report.dynamic.limits = rows;
            report.dynamic.note = note.map(str::to_owned);
            return report;
        }
        Answer::Silent(status) => return empty_report(provider, status, now),
        Answer::SignedOut => (
            ReportStatus::Unauthenticated,
            format!("The Alibaba console signed out the {label} AccessKey token."),
            401,
        ),
        Answer::Unlinked => (
            ReportStatus::Unauthenticated,
            format!("Connect the Alibaba Cloud account again to read the {label} quota."),
            401,
        ),
        Answer::Rejected(status @ (200..=299 | 400 | 401 | 403 | 404)) => (
            ReportStatus::Unauthenticated,
            format!("Alibaba rejected the {label} AccessKey pair."),
            status,
        ),
        Answer::Rejected(status) => (
            ReportStatus::Error,
            format!("{label} AccessKey sign-in failed: HTTP {status}."),
            status,
        ),
        Answer::Failed(status, code) => (
            ReportStatus::Error,
            code.map_or_else(
                || format!("The Alibaba console quota read failed: HTTP {status}."),
                |code| format!("The Alibaba console refused the {label} quota read: {code}."),
            ),
            status,
        ),
    };
    let mut report = failed_report(provider, verdict, note.clone(), status, now);
    report.dynamic.note = Some(note);
    report
}

/// Read the answer of a usage endpoint. A `body` that is not JSON has no keys.
pub fn parse_usage(
    provider: &str,
    status: u16,
    body: &str,
    model: Option<&str>,
    account: Option<&str>,
    now: i64,
) -> LimitsReport {
    if let Some(report) = key_plan_report(provider, true, Some(status), now) {
        return report;
    }
    let zai_usage: ZaiUsage<'_> = if provider == "zai-coding-plan" {
        read(body).unwrap_or_default()
    } else {
        ZaiUsage::default()
    };
    let refused = zai_usage
        .error()
        .or_else(|| (!(200..300).contains(&status)).then_some(status));
    if let Some(status) = refused {
        let verdict = if matches!(status, 401 | 403) {
            ReportStatus::Unauthenticated
        } else {
            ReportStatus::Error
        };
        let message = format!("Provider limits request failed: HTTP {status}.");
        return failed_report(provider, verdict, message, status, now);
    }
    let dynamic = match provider {
        "anthropic-coding-plan" => Quota::new(claude(&read(body).unwrap_or_default())),
        "opencode-go" => {
            let usage: OpenCodeUsage<'_> = read(body).unwrap_or_default();
            Quota::new(open_code(usage.usage))
        }
        "antigravity" => {
            let usage: CloudUsage = read(body).unwrap_or_default();
            Quota::new(cloud(&usage.models.unwrap_or_default()))
        }
        "zai-coding-plan" => {
            let plan = zai_usage.data.or_else(|| read(body).ok());
            zai(plan.unwrap_or_default())
        }
        "openai-codex" => codex(codex_reply(body), model, account, now),
        "github-copilot" => copilot(&read(body).unwrap_or_default()),
        "openrouter" => {
            let usage: OpenRouterUsage = read(body).unwrap_or_default();
            let key = usage.data.or_else(|| read(body).ok());
            openrouter(&key.unwrap_or_default())
        }
        _ => return empty_report(provider, ReportStatus::Unsupported, now),
    };
    LimitsReport {
        dynamic,
        ..empty_report(provider, ReportStatus::Ok, now)
    }
}

fn generic_label(row: &LimitRow) -> &str {
    match row.id.as_str() {
        "premium_interactions" | "premium-interactions" => "Premium interactions",
        "codex-5h" => "Codex 5h",
        "codex-7d" => "Codex 7d",
        "zai-coding-plan-5h" => "Z.ai coding plan 5h",
        "zai-coding-plan-7d" => "Z.ai coding plan 7d",
        _ => {
            let raw = row.label.as_str();
            let lower = raw.to_ascii_lowercase();
            [" quota (%)", " quota"]
                .iter()
                .find(|suffix| lower.ends_with(**suffix))
                .map_or(raw, |suffix| {
                    raw.get(..raw.len() - suffix.len()).unwrap_or(raw)
                })
        }
    }
}

fn plan_window(row: &LimitRow) -> bool {
    matches!(
        row.id.as_str(),
        "codex-5h" | "codex-7d" | "zai-coding-plan-5h" | "zai-coding-plan-7d"
    )
}

/// Whether 100 is the limit of the row, so that its amounts are percents.
fn is_percent_rate(row: &LimitRow) -> bool {
    row.kind == LimitKind::Rate && row.limit == Some(100.0)
}

fn percentage_row(row: &LimitRow) -> bool {
    row.remaining.is_some() && (plan_window(row) || is_percent_rate(row))
}

fn round_half_up(n: f64) -> i64 {
    (n + 0.5).floor() as i64
}

fn quota_presentation(label: &str, row: &LimitRow) -> Option<(LimitPresentation, u8, f64)> {
    let long = generic_label(row);
    let short = long
        .split_once(' ')
        .filter(|(head, _)| {
            label
                .split_whitespace()
                .any(|w| w.eq_ignore_ascii_case(head))
        })
        .map_or(long, |(_, tail)| tail);
    let limit = row.limit.filter(|n| *n > 0.0);
    let (used, rem, unlimited) = (row.used, row.remaining, row.is_unlimited);
    let pct = percentage_row(row);
    let percent = if unlimited {
        None
    } else if pct {
        rem
    } else {
        let part = limit.zip(rem).map(|(l, r)| 100.0 * r / l);
        part.or_else(|| used.filter(|_| is_percent_rate(row)).map(|u| 100.0 - u))
    };
    let left = percent.map(|n| round_half_up(n.clamp(0.0, 100.0)) as u8);
    let left_text = left.map(|n| format!("{n}% left"));
    let used_text = limit
        .zip(used)
        .map(|(l, u)| format!("{}% used", round_half_up(100.0 * u / l)));
    let note = row
        .note
        .as_deref()
        .map(str::trim)
        .filter(|s| !s.is_empty() && s.encode_utf16().count() <= 24);
    let value = if unlimited {
        Some("unlimited")
    } else {
        left_text.as_deref().or(used_text.as_deref()).or(note)
    }?;
    let exhausted = !unlimited
        && (rem.is_some_and(|n| n <= 0.0) && (limit.is_some() || used.is_some_and(|n| n > 0.0))
            || rem.is_none() && percent.is_some_and(|n| n <= 0.0));
    let usage = if !unlimited && !pct {
        used_text.as_deref().unwrap_or(value)
    } else {
        value
    };
    let summary = format!("{long} {usage}");
    let presentation = LimitPresentation {
        percent_left: left.map(u64::from),
        ..LimitPresentation::new(0, short.into(), value.into(), summary, exhausted)
    };
    let (category, pressure) = if exhausted {
        (0, 0.0)
    } else if unlimited {
        (2, 0.0)
    } else if let Some((l, r)) = limit.zip(rem) {
        (1, r / l)
    } else if let Some(n) = left {
        (1, f64::from(n) / 100.0)
    } else if limit.zip(used).is_some() || note.is_some() {
        (1, 1.0)
    } else {
        (3, 0.0)
    };
    Some((presentation, category, pressure))
}

/// The length of the window of a row, for the order in the footer.
fn footer_ms(row: &LimitRow) -> u64 {
    if let Some(LimitWindow {
        unit: Some(unit),
        size: Some(size),
        ..
    }) = &row.window
    {
        let unit = match unit {
            WindowUnit::Minute => 60_000_u64,
            WindowUnit::Hour => 3_600_000,
            WindowUnit::Day => 86_400_000,
            WindowUnit::Week => 604_800_000,
            WindowUnit::Month => 2_592_000_000,
            WindowUnit::Year => 31_536_000_000,
        };
        return unit.saturating_mul(*size);
    }
    let Some((_, suffix)) = row.id.rsplit_once('-') else {
        return u64::MAX;
    };
    let base = match suffix.as_bytes().last() {
        Some(b'h') => 3_600_000_u64,
        Some(b'd') => 86_400_000,
        Some(b'w') => 604_800_000,
        Some(b'm') => 60_000,
        _ => return u64::MAX,
    };
    suffix
        .get(..suffix.len().saturating_sub(1))
        .unwrap_or_default()
        .parse::<u64>()
        .map_or(u64::MAX, |n| n.saturating_mul(base))
}

fn signal(row: &LimitRow) -> bool {
    let amount = row.limit.or(row.remaining).or(row.used);
    row.is_unlimited || resets_at(row).is_some() || amount.is_some_and(|n| n > 0.0)
}

fn compact_usage(row: &LimitRow) -> Option<String> {
    if row.is_unlimited {
        return Some("unlimited".into());
    }
    let format = |n: f64| {
        if n == n.floor() {
            format!("{n:.0}")
        } else {
            format!("{n:.1}")
        }
    };
    if percentage_row(row) {
        return Some(format!("{}%", round_half_up(row.remaining?)));
    }
    match (row.used, row.limit, row.remaining) {
        (Some(u), Some(l), Some(r)) => Some(format!("{}/{} ({})", format(u), format(l), format(r))),
        (Some(u), Some(l), _) => Some(format!("{}/{}", format(u), format(l))),
        (_, Some(l), Some(r)) => Some(format!("{}/{}", format(r), format(l))),
        (_, _, Some(r)) => Some(format(r)),
        (Some(u), _, _) => Some(format(u)),
        _ => None,
    }
}

fn footer(rank: u64, row: &LimitRow) -> LimitFooterCell {
    let label = generic_label(row);
    let label = if label.eq_ignore_ascii_case("Premium interactions") {
        "Premium".into()
    } else if label.to_ascii_lowercase().starts_with("z.ai coding plan ") {
        format!("Z.ai {}", label.get(17..).unwrap_or_default())
    } else {
        label.into()
    };
    let suffix = compact_usage(row).map_or_else(String::new, |s| format!(" {s}"));
    let mut cell = LimitFooterCell::new(rank, format!("{label}{suffix}"));
    if let Some((prefix, window)) = label.rsplit_once(' ')
        && let Some((unit, digits)) = window.as_bytes().split_last()
        && matches!(unit, b'h' | b'd' | b'w' | b'm')
        && !digits.is_empty()
        && digits.iter().all(u8::is_ascii_digit)
    {
        cell.group_label = Some(prefix.into());
        cell.grouped_text = Some(format!("{window}{suffix}"));
    }
    cell
}

/// A row with its display values, and what puts it before other rows.
struct Shown {
    category: u8,
    pressure: f64,
    presentation: LimitPresentation,
    row: LimitRow,
}

impl Shown {
    /// The order in the footer.
    fn footer_order(&self, other: &Self) -> std::cmp::Ordering {
        let key = |shown: &Self| {
            let row = &shown.row;
            let is_premium = matches!(
                row.id.as_str(),
                "premium_interactions" | "premium-interactions"
            );
            (!is_premium, footer_ms(row), !signal(row), shown.category)
        };
        key(self)
            .cmp(&key(other))
            .then_with(|| self.pressure.total_cmp(&other.pressure))
            .then_with(|| self.row.label.cmp(&other.row.label))
    }
}

/// Omit rows whose value would be absent on the wire (Vis c69a32edc).
pub fn present_report(label: &str, mut report: LimitsReport) -> LimitsReport {
    let rows = std::mem::take(&mut report.dynamic.limits).into_iter();
    let mut rows: Vec<_> = rows
        .filter_map(|row| {
            let (presentation, category, pressure) = quota_presentation(label, &row)?;
            Some(Shown {
                category,
                pressure,
                presentation,
                row,
            })
        })
        .collect();
    let is_known = |shown: &Shown| signal(&shown.row) || plan_window(&shown.row);
    let has_known = rows.iter().any(is_known);
    let mut order: Vec<_> = rows
        .iter_mut()
        .filter(|shown| !has_known || is_known(shown))
        .collect();
    order.sort_by(|a, b| a.footer_order(b));
    for (rank, shown) in (0..).zip(order) {
        shown.presentation.footer = Some(footer(rank, &shown.row));
    }
    rows.sort_by(|a, b| {
        let category = a.category.cmp(&b.category);
        category.then_with(|| a.pressure.total_cmp(&b.pressure))
    });
    let lowest = rows.iter().filter_map(|row| row.presentation.percent_left);
    let quota_mark = lowest.min().map(|lowest| format!("{lowest}%"));
    report.dynamic.quota_mark = quota_mark.or(report.dynamic.quota_mark);
    let limits = (0..).zip(rows).map(|(rank, shown)| LimitRow {
        presentation: Some(LimitPresentation {
            rank,
            ..shown.presentation
        }),
        ..shown.row
    });
    report.dynamic.limits = limits.collect();
    report
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct RateWindow {
    pub limit: Option<u64>,
    pub remaining: Option<u64>,
    pub resets_at: Option<i64>,
    pub status: Option<String>,
}

/// The names of the headers that tell one kind of limit.
macro_rules! limit_headers {
    ($kind:literal) => {
        (
            $kind,
            [
                concat!("anthropic-ratelimit-", $kind, "-limit"),
                concat!("x-ratelimit-limit-", $kind),
            ],
            [
                concat!("anthropic-ratelimit-", $kind, "-remaining"),
                concat!("x-ratelimit-remaining-", $kind),
            ],
            [
                concat!("anthropic-ratelimit-", $kind, "-reset"),
                concat!("x-ratelimit-reset-", $kind),
            ],
            concat!("anthropic-ratelimit-", $kind, "-status"),
        )
    };
}

type LimitHeaders = (
    &'static str,
    [&'static str; 2],
    [&'static str; 2],
    [&'static str; 2],
    &'static str,
);

const LIMIT_HEADERS: [LimitHeaders; 3] = [
    limit_headers!("requests"),
    limit_headers!("tokens"),
    limit_headers!("unified"),
];

pub fn rate_windows(headers: &Headers, now: i64) -> BTreeMap<&'static str, RateWindow> {
    let header = |name: &str| headers.get_named(name).map(str::trim);
    let mut out = BTreeMap::new();
    for (kind, limit, remaining, reset, status) in LIMIT_HEADERS {
        let first = |names: [&str; 2]| names.into_iter().find_map(header);
        let limit = first(limit).and_then(|n| n.parse().ok());
        let remaining = first(remaining).and_then(|n| n.parse().ok());
        let [iso, wait] = reset;
        let resets_at = header(iso).and_then(epoch_or_iso_ms).or_else(|| {
            header(wait)
                .and_then(duration_ms)
                .and_then(|ms| i64::try_from(ms).ok())
                .map(|ms| now.saturating_add(ms))
        });
        let status = header(status).map(str::to_owned);
        let window = RateWindow {
            limit,
            remaining,
            resets_at,
            status,
        };
        if window != RateWindow::default() {
            out.insert(kind, window);
        }
    }
    out
}
