//! Provider quota adapters and the shared presentation boundary.
use crate::{
    alibaba_console,
    catalog::cloud_model_enabled,
    codec::ProviderFacts,
    error::{date_ms, duration_ms, epoch_or_iso_ms, iso_ms},
    ports::{Headers, HttpRequest, Method},
};
use serde_json::{Value, json};
use std::collections::BTreeMap;

pub const LIMITS_FRESH_MS: u64 = 15_000;
pub const CLAUDE_LIMITS_FRESH_MS: u64 = 300_000;
pub const THROTTLED_FRESH_MS: u64 = 600_000;
pub const FLEET_LIMITS_BUDGET_MS: u64 = 4000;

/// Provider statuses that mean "ask later", not "this is your quota".
const THROTTLED_STATUSES: [u16; 8] = [408, 409, 425, 429, 500, 502, 503, 504];

/// One provider's usage report in the limits cache.
#[derive(Clone, Debug, PartialEq)]
pub struct CachedReport {
    /// The report that readers get until `expires_at_ms`.
    pub report: Value,
    pub expires_at_ms: u64,
    /// The last report with status `ok`. It stands in for a throttled answer.
    pub last_good: Option<Value>,
}

impl CachedReport {
    pub fn is_fresh(&self, now_ms: u64) -> bool {
        now_ms < self.expires_at_ms
    }
}

/// The HTTP status of a report when the usage endpoint asked us to ask later.
fn throttled_status(report: &Value) -> Option<u64> {
    let status = report["error"]["data"]["status"].as_u64()?;
    (report["status"] == "error"
        && THROTTLED_STATUSES
            .iter()
            .any(|&code| u64::from(code) == status))
    .then_some(status)
}

/// Alibaba can return HTTP 200 with only some quota windows. Never mix readings.
pub fn incomplete_console_read(report: &Value, previous: Option<&Value>) -> bool {
    fn windows(value: &Value) -> Option<&[Value]> {
        value
            .pointer("/dynamic/limits")
            .and_then(Value::as_array)
            .map(Vec::as_slice)
    }
    match report.get("status").and_then(Value::as_str) {
        Some("error") => {
            let code = report.pointer("/error/data/status").and_then(Value::as_u64);
            return matches!(code, None | Some(200..=299 | 408 | 500 | 502..=504));
        }
        Some("ok") => {}
        _ => return false,
    }
    let rows = windows(report).unwrap_or_default();
    let has_reset = |row: &Value| {
        row.pointer("/window/resets_at_ms")
            .is_some_and(|v| !v.is_null())
    };
    rows.is_empty()
        || previous.and_then(windows).is_some_and(|old| {
            old.iter().any(|prior| {
                !rows.iter().any(|row| {
                    row.get("id") == prior.get("id") && (!has_reset(prior) || has_reset(row))
                })
            })
        })
}

/// What one fetched `report` becomes in the cache.
///
/// A good report lives for the provider budget `ok_ttl_ms`. A refusal backs off for
/// [`THROTTLED_FRESH_MS`] and serves the last good report with a note. Incomplete
/// Alibaba reads keep the previous snapshot for the short retry interval. Any other
/// failure, such as a rejected credential or a bad request, is served as it is
/// and asked again after [`LIMITS_FRESH_MS`], so a sign-in can clear it.
pub fn settle(
    report: Value,
    ok_ttl_ms: u64,
    now_ms: u64,
    last_good: Option<Value>,
) -> CachedReport {
    let throttled = throttled_status(&report);
    if throttled.is_none()
        && matches!(
            report.get("provider_id").and_then(Value::as_str),
            Some("alibaba-token-plan" | "alibaba-coding-plan")
        )
        && incomplete_console_read(&report, last_good.as_ref())
    {
        let mut served = last_good.clone().unwrap_or(report);
        if last_good.is_some()
            && let Some(dynamic) = served.get_mut("dynamic").and_then(Value::as_object_mut)
        {
            dynamic.insert(
                "note".into(),
                json!(
                    "Showing the last known usage; the Alibaba quota read failed or was incomplete."
                ),
            );
        }
        return CachedReport {
            report: served,
            expires_at_ms: now_ms.saturating_add(LIMITS_FRESH_MS),
            last_good,
        };
    }
    let ok = report["status"] == "ok";
    let ttl = match (throttled, ok) {
        (Some(_), _) => THROTTLED_FRESH_MS,
        (None, true) => ok_ttl_ms,
        (None, false) => LIMITS_FRESH_MS,
    };
    let last_good = if ok { Some(report.clone()) } else { last_good };
    let report = match (throttled, &last_good) {
        (Some(status), Some(good)) => {
            let mut served = good.clone();
            served["dynamic"]["note"] = json!(format!(
                "Showing the last known usage; the provider's usage endpoint returned HTTP {status}, so Vis is backing off."
            ));
            served
        }
        _ => report,
    };
    CachedReport {
        report,
        expires_at_ms: now_ms.saturating_add(ttl),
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
    } else if let Some(value) = facts.headers.get("authorization") {
        value.clone()
    } else {
        format!("Bearer {}", facts.headers.get("x-api-key")?)
    };
    let mut headers = Headers::from([
        ("authorization".into(), authorization),
        ("accept".into(), "application/json".into()),
    ]);
    match facts.provider.as_str() {
        "anthropic-coding-plan" => {
            headers.insert("anthropic-beta".into(), "oauth-2025-04-20".into());
            headers.insert("content-type".into(), "application/json".into());
        }
        "openai-codex" => {
            headers.insert(
                "chatgpt-account-id".into(),
                facts.headers.get("chatgpt-account-id")?.clone(),
            );
            headers.insert("accept".into(), "*/*".into());
        }
        "github-copilot" => {
            if let Some(p) = crate::presets::preset("github-copilot") {
                headers.extend(p.headers.iter().map(|(k, v)| ((*k).into(), (*v).into())));
            }
            headers.insert("x-github-api-version".into(), "2025-04-01".into());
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

pub fn empty_report(provider: &str, status: &str, now: i64) -> Value {
    let limits = if provider == "github-copilot" {
        json!({"rpm":500,"tpm":2000000})
    } else {
        json!({})
    };
    json!({"provider_id":provider,"status":status,"fetched_at_ms":now,"static":limits,"dynamic":{"limits":[]}})
}

fn row(id: &str, label: &str, scope: &str, kind: &str, precision: &str) -> Value {
    json!({"id":id,"label":label,"scope":scope,"kind":kind,"precision":precision,"source":"provider-api","is_unlimited":false})
}

fn assign(v: &mut Value, k: &str, n: Option<impl Into<Value>>) {
    if let Some(n) = n {
        v[k] = n.into();
    }
}

fn number(v: &Value) -> Option<f64> {
    v.as_f64().filter(|n| n.is_finite())
}
fn window(kind: &str, unit: Option<&str>, size: Option<u64>, reset: Option<i64>) -> Value {
    let mut v = json!({"kind":kind});
    assign(&mut v, "unit", unit);
    assign(&mut v, "size", size);
    assign(&mut v, "resets_at_ms", reset);
    v
}
fn percent(v: &mut Value, used: f64) {
    let used = used.clamp(0.0, 100.0);
    v["limit"] = json!(100.0);
    v["used"] = json!(used);
    v["remaining"] = json!(100.0 - used);
}
fn iso(v: &Value) -> Option<i64> {
    iso_ms(v.as_str()?)
}
fn date(v: &Value) -> Option<i64> {
    let mut d = v.as_str()?.split('-');
    date_ms(
        d.next()?.parse().ok()?,
        d.next()?.parse().ok()?,
        d.next()?.parse().ok()?,
        0,
        0,
        0,
    )
}

fn claude(v: &Value) -> Vec<Value> {
    [
        ("five_hour", "claude-5h", "Claude 5h", "hour", 5),
        ("seven_day", "claude-7d", "Claude 7d", "day", 7),
        (
            "seven_day_sonnet",
            "claude-sonnet-7d",
            "Claude Sonnet 7d",
            "day",
            7,
        ),
        (
            "seven_day_opus",
            "claude-opus-7d",
            "Claude Opus 7d",
            "day",
            7,
        ),
    ]
    .into_iter()
    .filter_map(|(key, id, label, unit, size)| {
        let data = &v[key];
        let mut r = row(id, label, "plan", "rate", "estimate");
        percent(&mut r, number(&data["utilization"])?);
        r["window"] = window("rolling", Some(unit), Some(size), iso(&data["resets_at"]));
        Some(r)
    })
    .collect()
}

fn open_code(v: &Value) -> Vec<Value> {
    [("rolling","5h","rolling","hour",5),("weekly","7d","calendar","week",1),("monthly","30d","calendar","month",1)].into_iter().filter_map(|(key,tag,kind,unit,size)| {
        let data=v["usage"].get(key)?;
        let mut r=row(&format!("opencode-go-{tag}"),&format!("OpenCode Go {tag} quota (%)"),"account","rate",if data["percent"].is_number(){"exact"}else{"unknown"});
        if let Some(used)=number(&data["percent"]) { percent(&mut r,used); }
        r["window"]=window(kind,Some(unit),Some(size),iso(&data["resetsAt"]));
        if data["status"].as_str().is_some_and(|s|s.trim().eq_ignore_ascii_case("rate-limited")) { r["note"]=json!("This OpenCode Go window is exhausted; requests fall back to the Zen balance or are refused."); }
        Some(r)
    }).collect()
}

fn cloud(v: &Value) -> Vec<Value> {
    let mut rows = BTreeMap::new();
    for (id, m) in v["models"].as_object().into_iter().flatten() {
        if !cloud_model_enabled(id, m) {
            continue;
        }
        let sample = &m["quotaInfo"];
        let Some(left) = number(&sample["remainingFraction"]).filter(|n| (0.0..=1.0).contains(n))
        else {
            continue;
        };
        let reset = iso(&sample["resetTime"]);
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
        .map(|(id, (left, reset, label))| {
            let mut r = row(
                &format!("antigravity-{id}"),
                &format!("{label} quota (%)"),
                "account",
                "rate",
                "exact",
            );
            r["used"] = json!(100.0 - 100.0 * left);
            r["remaining"] = json!(100.0 * left);
            r["limit"] = json!(100.0);
            if reset.is_some() {
                r["window"] = window("rolling", None, None, reset);
            }
            if left == 0.0 {
                r["note"] = json!(format!("{label} quota is exhausted."));
            }
            r
        })
        .collect()
}

fn zai(v: &Value) -> Vec<Value> {
    v.get("data").unwrap_or(v)["limits"]
        .as_array()
        .into_iter()
        .flatten()
        .enumerate()
        .map(|(i, d)| {
            let kind = match d["type"]
                .as_str()
                .unwrap_or_default()
                .to_ascii_uppercase()
                .as_str()
            {
                "TOKENS_LIMIT" => "tokens",
                "TIME_LIMIT" => "requests",
                _ => "rate",
            };
            let unit = d["unit"].as_u64();
            let size = d["number"].as_u64().filter(|n| *n > 0);
            let bucket = match (kind, unit, size) {
                ("tokens", Some(3), Some(5)) => Some("5h"),
                ("tokens", Some(6), Some(7)) => Some("7d"),
                _ => None,
            };
            let id = bucket.map_or_else(
                || format!("zai-coding-limit-{i}"),
                |b| format!("zai-coding-plan-{b}"),
            );
            let label = match (kind, bucket) {
                ("tokens", Some(b)) => format!("Z.ai coding plan {b} token quota"),
                ("tokens", _) => "Z.ai coding plan token quota".into(),
                ("requests", _) => "Z.ai coding plan request quota".into(),
                _ => "Z.ai coding plan quota".into(),
            };
            let mut r = row(&id, &label, "plan", kind, "exact");
            let current = number(&d["currentValue"]);
            if let Some(used) =
                number(&d["percentage"]).filter(|_| kind == "tokens" || current.is_none())
            {
                r["limit"] = json!(100.0);
                r["used"] = json!(used);
                r["remaining"] = json!((100.0 - used).max(0.0));
            } else {
                assign(&mut r, "used", current);
                assign(&mut r, "limit", number(&d["usage"]));
                assign(&mut r, "remaining", number(&d["remaining"]));
            }
            let w = match unit {
                Some(3) => Some(("rolling", "hour")),
                Some(5) => Some(("calendar", "month")),
                Some(6) => Some(("rolling", "day")),
                _ => None,
            };
            if let Some((kind, unit)) = w {
                r["window"] = window(
                    kind,
                    Some(unit),
                    Some(size.unwrap_or(1)),
                    d["nextResetTime"].as_i64(),
                );
            }
            r
        })
        .collect()
}

fn codex_field<'a>(v: &'a Value, snake: &str, camel: &str) -> &'a Value {
    v.get(snake)
        .or_else(|| v.get(camel))
        .unwrap_or(&Value::Null)
}
fn codex(v: &Value, model: Option<&str>, now: i64) -> (Vec<Value>, bool) {
    let bucket = if model.is_some_and(|s| s.eq_ignore_ascii_case("gpt-5.3-codex-spark")) {
        let extra = codex_field(v, "additional_rate_limits", "additionalRateLimits");
        extra
            .as_array()
            .into_iter()
            .flatten()
            .chain(extra.as_object().into_iter().flat_map(|m| m.values()))
            .find(|e| {
                codex_field(e, "limit_name", "limitName")
                    .as_str()
                    .map(str::trim)
                    == Some("GPT-5.3-Codex-Spark")
            })
            .map(|e| codex_field(e, "rate_limit", "rateLimit"))
            .unwrap_or(&Value::Null)
    } else {
        codex_field(v, "rate_limit", "rateLimit")
    };
    let mut rows = Vec::new();
    for (snake, camel, fallback) in [
        ("primary_window", "primaryWindow", 18000),
        ("secondary_window", "secondaryWindow", 604800),
    ] {
        let d = codex_field(bucket, snake, camel);
        let Some(used) = number(codex_field(d, "used_percent", "usedPercent")) else {
            continue;
        };
        let seconds = codex_field(d, "limit_window_seconds", "limitWindowSeconds")
            .as_u64()
            .filter(|n| *n > 0)
            .unwrap_or(fallback);
        let (unit, size, suffix) = if seconds.is_multiple_of(86400) {
            (Some("day"), seconds / 86400, "d")
        } else if seconds.is_multiple_of(3600) {
            (Some("hour"), seconds / 3600, "h")
        } else if seconds.is_multiple_of(60) {
            (Some("minute"), seconds / 60, "m")
        } else {
            (None, seconds, "s")
        };
        let reset = number(codex_field(d, "reset_at", "resetAt"))
            .map(|n| {
                if n > 100_000_000_000.0 {
                    n as i64
                } else {
                    (n * 1000.0) as i64
                }
            })
            .or_else(|| {
                number(codex_field(d, "reset_after_seconds", "resetAfterSeconds"))
                    .map(|n| now.saturating_add((n * 1000.0) as i64))
            });
        let mut r = row(
            &format!("codex-{size}{suffix}"),
            &format!("Codex {size}{suffix} quota (%)"),
            "account",
            "rate",
            "exact",
        );
        r["window"] = window("rolling", unit, unit.map(|_| size), reset);
        percent(&mut r, used);
        if unit.is_none() {
            r["window"]["duration_seconds"] = json!(seconds);
        }
        rows.push((seconds, r));
    }
    rows.sort_by_key(|r| r.0);
    (
        rows.into_iter().map(|r| r.1).collect(),
        codex_field(bucket, "limit_reached", "limitReached") == true || bucket["allowed"] == false,
    )
}

fn copilot(v: &Value) -> Vec<Value> {
    let reset = iso(&v["quota_reset_date"])
        .or_else(|| date(&v["quota_reset_date"]))
        .or_else(|| iso(&v["limited_user_reset_date"]))
        .or_else(|| date(&v["limited_user_reset_date"]));
    if let Some(quotas) = v["quota_snapshots"].as_object().filter(|m| !m.is_empty()) {
        return quotas
            .iter()
            .map(|(name, data)| copilot_row(name, data, reset))
            .collect();
    }
    let Some(monthly) = v["monthly_quotas"].as_object() else {
        return Vec::new();
    };
    v["limited_user_quotas"]
        .as_object()
        .into_iter()
        .flatten()
        .map(|(name, rem)| {
            copilot_row(
                name,
                &json!({"remaining":rem,"entitlement":monthly.get(name)}),
                reset,
            )
        })
        .collect()
}

fn copilot_row(name: &str, d: &Value, reset: Option<i64>) -> Value {
    let mut label = name.replace(['_', '-'], " ").to_lowercase();
    if let Some(first) = label.get_mut(..1) {
        first.make_ascii_uppercase();
    }
    let mut r = row(name, &label, "account", "requests", "exact");
    if d["unlimited"] == true {
        r["is_unlimited"] = json!(true);
        r["note"] = json!("unlimited (token-based billing)");
    } else {
        let rem = number(&d["remaining"]);
        let limit = number(&d["entitlement"]).or_else(|| number(&d["limit"]));
        assign(&mut r, "remaining", rem.map(|n| n.max(0.0)));
        assign(&mut r, "limit", limit);
        assign(&mut r, "used", limit.zip(rem).map(|(l, r)| l - r));
        if rem.is_some_and(|n| n <= 0.0) || d["has_quota"] == false {
            r["note"] = json!("quota exhausted; requests are rejected until it resets");
        } else if let Some(pct) = number(&d["percent_remaining"]) {
            r["note"] = json!(format!("{pct:.1}% remaining"));
        }
    }
    if reset.is_some() {
        r["window"] = window("calendar", Some("month"), None, reset);
    }
    r
}

pub fn reset_credit_summary(v: &Value, account_id: &str) -> Option<Value> {
    let reset = codex_field(v, "rate_limit_reset_credits", "rateLimitResetCredits");
    let count = codex_field(reset, "available_count", "availableCount").as_u64()?;
    Some(json!({"status":"ok","account_id":account_id,"available_count":count}))
}

pub fn reset_credit_detail(status: u16, v: &Value, account_id: &str) -> Value {
    if status == 404 {
        return json!({"status":"unsupported"});
    }
    if status == 200
        && let Some(n) = codex_field(v, "available_count", "availableCount").as_u64()
    {
        return json!({"status":"ok","account_id":account_id,"available_count":n});
    }
    json!({"status":"error","message":"Could not verify available reset credits."})
}

pub fn reset_credit_request(
    facts: &ProviderFacts,
    account_id: &str,
    consume: Option<&str>,
) -> Option<(HttpRequest, u64)> {
    if facts.provider != "openai-codex"
        || account_id.trim().is_empty()
        || facts.headers.get("chatgpt-account-id")?.as_str() != account_id
    {
        return None;
    }
    let url = "https://chatgpt.com/backend-api/wham/rate-limit-reset-credits";
    let mut headers = Headers::from([
        ("accept".into(), "application/json".into()),
        ("chatgpt-account-id".into(), account_id.into()),
        (
            "authorization".into(),
            facts.headers.get("authorization")?.clone(),
        ),
    ]);
    let (url, method, body, timeout) = if let Some(key) = consume {
        if key.trim().is_empty() {
            return None;
        }
        headers.insert("content-type".into(), "application/json".into());
        (
            format!("{url}/consume"),
            Method::Post,
            json!({"redeem_request_id":key}).to_string().into_bytes(),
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
) -> Option<Value> {
    const CONSOLE: &str = " Alibaba exposes no quota endpoint; check the remaining allowance in the Model Studio console.";
    let label = crate::presets::preset(provider)?.label;
    let (verdict, note) = match (provider, has_key, status) {
        ("alibaba-coding-plan" | "alibaba-token-plan" | "zai" | "zai-coding-plan", false, _) => {
            ("unauthenticated", format!("{label} is not authenticated."))
        }
        ("alibaba-coding-plan", true, _) => {
            ("unsupported", format!("{label} has no key check.{CONSOLE}"))
        }
        ("zai", true, _) => (
            "unsupported",
            format!("{label} does not expose a dynamic quota endpoint yet."),
        ),
        ("alibaba-token-plan", true, Some(200..=299)) => {
            ("ok", format!("{label} accepted the API key.{CONSOLE}"))
        }
        ("alibaba-token-plan", true, Some(401 | 403)) => (
            "unauthenticated",
            format!("{label} rejected the current API key."),
        ),
        ("alibaba-token-plan", true, status) => (
            "error",
            match status {
                Some(n) => format!("{label} key check failed: HTTP {n}."),
                None => format!("{label} key check failed."),
            },
        ),
        _ => return None,
    };
    let mut report = empty_report(provider, verdict, now);
    report["dynamic"]["note"] = json!(note);
    Some(report)
}

/// The report of one Alibaba console read. The rows come from
/// [`alibaba_console::parse_usage`]; a refusal keeps its HTTP status, so
/// [`settle`] backs off from a throttled console.
pub fn console_report(provider: &str, answer: alibaba_console::Answer, now: i64) -> Value {
    use alibaba_console::Answer;
    let label = crate::presets::preset(provider).map_or(provider, |p| p.label);
    let (verdict, note, status) = match answer {
        Answer::Rows(rows, note) => {
            let dynamic = note.map_or_else(
                || json!({"limits":rows}),
                |note| json!({"limits":rows,"note":note}),
            );
            return json!({"provider_id":provider,"status":"ok","fetched_at_ms":now,"static":{},"dynamic":dynamic});
        }
        Answer::SignedOut => (
            "unauthenticated",
            format!("The Alibaba console signed out the {label} AccessKey token."),
            401,
        ),
        Answer::Unlinked => (
            "unauthenticated",
            format!("Connect the Alibaba Cloud account again to read the {label} quota."),
            401,
        ),
        Answer::Rejected(status @ (200..=299 | 400 | 401 | 403 | 404)) => (
            "unauthenticated",
            format!("Alibaba rejected the {label} AccessKey pair."),
            status,
        ),
        Answer::Rejected(status) => (
            "error",
            format!("{label} AccessKey sign-in failed: HTTP {status}."),
            status,
        ),
        Answer::Failed(status, code) => (
            "error",
            code.map_or_else(
                || format!("The Alibaba console quota read failed: HTTP {status}."),
                |code| format!("The Alibaba console refused the {label} quota read: {code}."),
            ),
            status,
        ),
    };
    json!({
        "provider_id": provider,
        "status": verdict,
        "fetched_at_ms": now,
        "static": {},
        "dynamic": {"limits": [], "note": note},
        "error": {"type": "provider/limits-request-failed", "message": note, "data": {"status": status}},
    })
}

pub fn parse_usage(
    provider: &str,
    status: u16,
    v: &Value,
    model: Option<&str>,
    account: Option<&str>,
    now: i64,
) -> Value {
    if let Some(report) = key_plan_report(provider, true, Some(status), now) {
        return report;
    }
    let code = v["code"].as_u64().and_then(|code| u16::try_from(code).ok());
    let application_error = provider == "zai-coding-plan"
        && (v["success"] == false || code.is_some_and(|c| (400..600).contains(&c)));
    if !(200..300).contains(&status) || application_error {
        let status = if application_error {
            code.filter(|code| (400..600).contains(code)).unwrap_or(502)
        } else {
            status
        };
        let mut report = empty_report(
            provider,
            if matches!(status, 401 | 403) {
                "unauthenticated"
            } else {
                "error"
            },
            now,
        );
        report["error"] = json!({"type":"provider/limits-request-failed","message":format!("Provider limits request failed: HTTP {status}."),"data":{"status":status}});
        return report;
    }
    let mut report = empty_report(provider, "ok", now);
    let dynamic = &mut report["dynamic"];
    let rows = match provider {
        "anthropic-coding-plan" => claude(v),
        "opencode-go" => open_code(v),
        "antigravity" => cloud(v),
        "zai-coding-plan" => {
            let rows = zai(v);
            let data = v.get("data").unwrap_or(v);
            if rows.is_empty() {
                dynamic["note"] =
                    json!("Z.ai coding plan quota endpoint did not return quota windows.");
            } else if !data["level"].is_null() {
                dynamic["note"] = json!(format!(
                    "Z.ai coding plan level: {}.",
                    data["level"]
                        .as_str()
                        .map_or_else(|| data["level"].to_string(), str::to_owned)
                ));
            }
            rows
        }
        "openai-codex" => {
            let (rows, limited) = codex(v, model, now);
            if limited {
                dynamic["note"] = json!("OpenAI Codex reports that the quota is exhausted.");
            }
            if let Some(summary) = account.and_then(|id| reset_credit_summary(v, id)) {
                dynamic["reset_credits"] = summary;
            }
            rows
        }
        "github-copilot" => {
            dynamic["note"] = json!(format!(
                "Copilot plan: {}",
                v["copilot_plan"]
                    .as_str()
                    .or_else(|| v["access_type_sku"].as_str())
                    .unwrap_or("unknown")
            ));
            copilot(v)
        }
        "openrouter" => {
            let d = v.get("data").unwrap_or(v);
            let mut r = row(
                "openrouter-credits",
                "OpenRouter credits",
                "account",
                "credits",
                "exact",
            );
            let limit = number(&d["limit"]);
            let used = number(&d["usage"]);
            if let Some(limit) = limit {
                r["limit"] = json!(limit);
                r["remaining"] = json!((limit - used.unwrap_or(0.0)).max(0.0));
            } else {
                r["is_unlimited"] = json!(true);
                dynamic["note"] = json!(
                    "OpenRouter key has no spend cap; usage is billed against account credits."
                );
            }
            if d["is_free_tier"] == true {
                dynamic["note"] = json!("OpenRouter key is on the free tier.");
            }
            assign(&mut r, "used", used);
            vec![r]
        }
        _ => {
            report["status"] = json!("unsupported");
            return report;
        }
    };
    dynamic["limits"] = json!(rows);
    report
}

fn generic_label(row: &Value) -> &str {
    match row["id"].as_str().unwrap_or_default() {
        "premium_interactions" | "premium-interactions" => "Premium interactions",
        "codex-5h" => "Codex 5h",
        "codex-7d" => "Codex 7d",
        "zai-coding-plan-5h" => "Z.ai coding plan 5h",
        "zai-coding-plan-7d" => "Z.ai coding plan 7d",
        _ => {
            let raw = row["label"].as_str().unwrap_or("Limit");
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

fn plan_window(row: &Value) -> bool {
    matches!(
        row["id"].as_str(),
        Some("codex-5h" | "codex-7d" | "zai-coding-plan-5h" | "zai-coding-plan-7d")
    )
}

fn percentage_row(row: &Value) -> bool {
    row["remaining"].is_number()
        && (plan_window(row) || row["kind"] == "rate" && number(&row["limit"]) == Some(100.0))
}

fn round_half_up(n: f64) -> i64 {
    (n + 0.5).floor() as i64
}

fn quota_presentation(label: &str, row: &Value) -> Option<(Value, u8, f64)> {
    let long = generic_label(row);
    let short = long
        .split_once(' ')
        .filter(|(head, _)| {
            label
                .split_whitespace()
                .any(|w| w.eq_ignore_ascii_case(head))
        })
        .map_or(long, |(_, tail)| tail);
    let limit = number(&row["limit"]).filter(|n| *n > 0.0);
    let used = number(&row["used"]);
    let rem = number(&row["remaining"]);
    let unlimited = row["is_unlimited"] == true;
    let pct = percentage_row(row);
    let percent = if unlimited {
        None
    } else if pct {
        rem
    } else {
        limit.zip(rem).map(|(l, r)| 100.0 * r / l).or_else(|| {
            (row["kind"] == "rate" && limit == Some(100.0))
                .then_some(used)
                .flatten()
                .map(|u| 100.0 - u)
        })
    };
    let left = percent.map(|n| round_half_up(n.clamp(0.0, 100.0)) as u8);
    let left_text = left.map(|n| format!("{n}% left"));
    let used_text = limit
        .zip(used)
        .map(|(l, u)| format!("{}% used", round_half_up(100.0 * u / l)));
    let note = row["note"]
        .as_str()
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
    let mut presentation = json!({"label":short,"value":value,"summary_text":format!("{long} {usage}"),"is_exhausted":exhausted});
    assign(&mut presentation, "percent_left", left);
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

fn footer_ms(row: &Value) -> u64 {
    let w = &row["window"];
    let unit = match w["unit"].as_str().unwrap_or_default() {
        "second" => 1000_u64,
        "minute" => 60_000,
        "hour" => 3_600_000,
        "day" => 86_400_000,
        "week" => 604_800_000,
        "month" => 2_592_000_000,
        _ => 0,
    };
    if unit > 0
        && let Some(n) = w["size"].as_u64()
    {
        return unit.saturating_mul(n);
    }
    let Some((_, suffix)) = row["id"].as_str().and_then(|id| id.rsplit_once('-')) else {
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

fn signal(row: &Value) -> bool {
    row["is_unlimited"] == true
        || !row["window"]["resets_at_ms"].is_null()
        || ["limit", "remaining", "used"]
            .iter()
            .find_map(|k| number(&row[k]))
            .unwrap_or(0.0)
            > 0.0
}

fn compact_usage(row: &Value) -> Option<String> {
    if row["is_unlimited"] == true {
        return Some("unlimited".into());
    }
    let format = |n: f64| {
        if n == n.floor() {
            format!("{n:.0}")
        } else {
            format!("{n:.1}")
        }
    };
    let limit = number(&row["limit"]);
    let used = number(&row["used"]);
    let rem = number(&row["remaining"]);
    if percentage_row(row) {
        return Some(format!("{}%", round_half_up(rem?)));
    }
    match (used, limit, rem) {
        (Some(u), Some(l), Some(r)) => Some(format!("{}/{} ({})", format(u), format(l), format(r))),
        (Some(u), Some(l), _) => Some(format!("{}/{}", format(u), format(l))),
        (_, Some(l), Some(r)) => Some(format!("{}/{}", format(r), format(l))),
        (_, _, Some(r)) => Some(format(r)),
        (Some(u), _, _) => Some(format(u)),
        _ => None,
    }
}

fn footer(rank: usize, row: &Value) -> Value {
    let label = generic_label(row);
    let label = if label.eq_ignore_ascii_case("Premium interactions") {
        "Premium".into()
    } else if label.to_ascii_lowercase().starts_with("z.ai coding plan ") {
        format!("Z.ai {}", label.get(17..).unwrap_or_default())
    } else {
        label.into()
    };
    let suffix = compact_usage(row).map_or_else(String::new, |s| format!(" {s}"));
    let mut value = json!({"rank":rank,"text":format!("{label}{suffix}")});
    if let Some((prefix, window)) = label.rsplit_once(' ')
        && let Some((unit, digits)) = window.as_bytes().split_last()
        && matches!(unit, b'h' | b'd' | b'w' | b'm')
        && !digits.is_empty()
        && digits.iter().all(u8::is_ascii_digit)
    {
        value["group_label"] = json!(prefix);
        value["grouped_text"] = json!(format!("{window}{suffix}"));
    }
    value
}

/// Omit rows whose value would be absent on the wire (Vis c69a32edc).
pub fn present_report(label: &str, mut report: Value) -> Value {
    let Some(dynamic) = report.get_mut("dynamic").and_then(Value::as_object_mut) else {
        return report;
    };
    let mut rows = Vec::new();
    let Some(Value::Array(raw)) = dynamic.remove("limits") else {
        dynamic.insert("limits".into(), json!([]));
        return report;
    };
    for mut row in raw {
        let Some((presentation, category, pressure)) = quota_presentation(label, &row) else {
            continue;
        };
        row["presentation"] = presentation;
        rows.push((category, pressure, row));
    }
    let mut order: Vec<_> = (0..rows.len())
        .filter(|i| {
            rows.get(*i)
                .is_some_and(|(_, _, row)| signal(row) || plan_window(row))
        })
        .collect();
    if order.is_empty() {
        order.extend(0..rows.len());
    }
    order.sort_by(|a, b| {
        let (Some((ac, ap, a)), Some((bc, bp, b))) = (rows.get(*a), rows.get(*b)) else {
            return a.cmp(b);
        };
        let premium = |row: &Value| {
            !matches!(
                row["id"].as_str(),
                Some("premium_interactions" | "premium-interactions")
            )
        };
        (premium(a), footer_ms(a), !signal(a), ac)
            .cmp(&(premium(b), footer_ms(b), !signal(b), bc))
            .then_with(|| ap.total_cmp(bp))
            .then_with(|| a["label"].as_str().cmp(&b["label"].as_str()))
    });
    for (rank, i) in order.into_iter().enumerate() {
        if let Some((_, _, row)) = rows.get_mut(i) {
            row["presentation"]["footer"] = footer(rank, row);
        }
    }
    rows.sort_by(|(a, ap, _), (b, bp, _)| a.cmp(b).then_with(|| ap.total_cmp(bp)));
    for (rank, (_, _, row)) in rows.iter_mut().enumerate() {
        row["presentation"]["rank"] = json!(rank);
    }
    if let Some(lowest) = rows
        .iter()
        .filter_map(|(_, _, row)| row["presentation"]["percent_left"].as_u64())
        .min()
    {
        dynamic.insert("quota_mark".into(), json!(format!("{lowest}%")));
    }
    dynamic.insert(
        "limits".into(),
        Value::Array(rows.into_iter().map(|(_, _, r)| r).collect()),
    );
    report
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct RateWindow {
    pub limit: Option<u64>,
    pub remaining: Option<u64>,
    pub resets_at_ms: Option<i64>,
    pub status: Option<String>,
}

pub fn rate_windows(headers: &Headers, now: i64) -> BTreeMap<&'static str, RateWindow> {
    let header = |name: &str| crate::ports::header(headers, name).map(str::trim);
    let mut out = BTreeMap::new();
    for kind in ["requests", "tokens", "unified"] {
        let a = |k| header(&format!("anthropic-ratelimit-{kind}-{k}"));
        let o = |k| header(&format!("x-ratelimit-{k}-{kind}"));
        let limit = a("limit")
            .or_else(|| o("limit"))
            .and_then(|n| n.parse().ok());
        let remaining = a("remaining")
            .or_else(|| o("remaining"))
            .and_then(|n| n.parse().ok());
        let resets_at_ms = a("reset").and_then(epoch_or_iso_ms).or_else(|| {
            o("reset")
                .and_then(duration_ms)
                .and_then(|ms| i64::try_from(ms).ok())
                .map(|ms| now.saturating_add(ms))
        });
        let status = a("status").map(str::to_owned);
        let window = RateWindow {
            limit,
            remaining,
            resets_at_ms,
            status,
        };
        if window != RateWindow::default() {
            out.insert(kind, window);
        }
    }
    out
}
