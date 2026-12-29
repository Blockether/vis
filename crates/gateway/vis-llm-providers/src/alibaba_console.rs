//! Alibaba Model Studio console quota, as the official `bailian-cli` reads it.
//!
//! An API key cannot read the plan quota. An AccessKey pair can: it mints a CLI
//! token with `GenerateCLIAccessToken`, and the console gateway answers the
//! quota for that token. Nothing here does I/O; the host sends the requests.
use crate::{
    auth::{encoded, form},
    limits::{row, shown, window},
    ports::{Header, Headers, HttpRequest, Method},
};
use base64::Engine as _;
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::{borrow::Cow, fmt::Write as _};
use vis_codec::etag::Sha256;
use vis_contract::{
    foreign::{flag, integer, maybe, number, object, read, rows, text},
    provider::{
        LimitKind, LimitPrecision, LimitRow, LimitScope, ReportStatus, WindowKind, WindowUnit,
    },
};

pub mod oauth;

/// How long a minted token is used when it carries no expiry of its own.
pub const TOKEN_TTL_MS: i64 = 30 * 60 * 1000;
pub const TIMEOUT_MS: u64 = 15_000;
const TOKEN_ACTION: &str = "GenerateCLIAccessToken";
const TOKEN_VERSION: &str = "2026-02-10";
const TOKEN_PATH: &str = "/modelstudio/cli/generateAccessToken";
const CODING_API: &str = "zeldaEasy.broadscope-bailian.codingPlan.queryCodingPlanInstanceInfoV2";
const TOKEN_PLAN_API: &str = "zeldaHttp.apikeyMgr./tokenplan/personal/api/v2/usage";

/// The console region and site that one inference base URL belongs to.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Site {
    pub region: &'static str,
    pub international: bool,
}

impl Site {
    fn model_studio_host(self) -> String {
        format!("modelstudio.{}.aliyuncs.com", self.region)
    }
    fn console_gateway(self) -> &'static str {
        if self.international {
            "bailian-singapore-cs.alibabacloud.com"
        } else {
            "bailian-cs.console.aliyun.com"
        }
    }
    fn action(self) -> &'static str {
        if self.international {
            "IntlBroadScopeAspnGateway"
        } else {
            "BroadScopeAspnGateway"
        }
    }
}

/// The site of an Alibaba base URL. Another host gets `None`, so an AccessKey
/// never goes to a host that an override names.
pub fn site(base_url: &str) -> Option<Site> {
    let rest = base_url.strip_prefix("https://")?;
    let host = rest.split(['/', '?', '#']).next()?.to_ascii_lowercase();
    let intl = Site {
        region: "ap-southeast-1",
        international: true,
    };
    let china = Site {
        region: "cn-beijing",
        international: false,
    };
    match host.as_str() {
        "coding-intl.dashscope.aliyuncs.com" | "dashscope-intl.aliyuncs.com" => Some(intl),
        "coding.dashscope.aliyuncs.com" | "dashscope.aliyuncs.com" => Some(china),
        _ => match host
            .strip_suffix(".maas.aliyuncs.com")?
            .split_once('.')
            .map(|(_, region)| region)?
        {
            "ap-southeast-1" => Some(intl),
            "cn-beijing" => Some(china),
            _ => None,
        },
    }
}

fn hex(bytes: &[u8]) -> String {
    bytes.iter().fold(String::new(), |mut out, b| {
        let _ = write!(out, "{b:02x}");
        out
    })
}

fn hmac_sha256(key: &[u8], message: &[u8]) -> [u8; 32] {
    let digest = Sha256::digest(key);
    let key = if key.len() > 64 {
        digest.as_slice()
    } else {
        key
    };
    let mut block = [0_u8; 64];
    for (slot, byte) in block.iter_mut().zip(key) {
        *slot = *byte;
    }
    let pad = |byte: u8| block.map(|b| b ^ byte);
    let inner = Sha256::new()
        .chain_update(pad(0x36))
        .chain_update(message)
        .finalize();
    Sha256::new()
        .chain_update(pad(0x5c))
        .chain_update(inner)
        .finalize()
}

/// `YYYY-MM-DDTHH:MM:SSZ` for a Unix time in milliseconds.
fn acs_date(ms: i64) -> String {
    let secs = ms.div_euclid(1000);
    let (days, day_secs) = (secs.div_euclid(86_400), secs.rem_euclid(86_400));
    // Days since the epoch to a Gregorian civil date.
    // A wall clock stays far inside i64, so wrapping never happens here.
    let z = days.wrapping_add(719_468);
    let era = z.div_euclid(146_097);
    let doe = z.rem_euclid(146_097);
    let yoe = doe
        .wrapping_sub(doe / 1460)
        .wrapping_add(doe / 36_524)
        .wrapping_sub(doe / 146_096)
        / 365;
    let doy = doe.wrapping_sub(
        yoe.wrapping_mul(365)
            .wrapping_add(yoe / 4)
            .wrapping_sub(yoe / 100),
    );
    let mp = doy.wrapping_mul(5).wrapping_add(2) / 153;
    let day = doy
        .wrapping_sub(mp.wrapping_mul(153).wrapping_add(2) / 5)
        .wrapping_add(1);
    let month = if mp < 10 {
        mp.wrapping_add(3)
    } else {
        mp.wrapping_sub(9)
    };
    let year = yoe
        .wrapping_add(era.wrapping_mul(400))
        .wrapping_add(i64::from(month <= 2));
    format!(
        "{year:04}-{month:02}-{day:02}T{:02}:{:02}:{:02}Z",
        day_secs / 3600,
        day_secs % 3600 / 60,
        day_secs % 60
    )
}

/// An AccessKey pair, or a temporary STS triple from an Alibaba Cloud sign-in.
#[derive(Clone, Eq, PartialEq)]
pub struct AccessKey {
    pub id: String,
    pub secret: String,
    pub security_token: Option<String>,
}

impl std::fmt::Debug for AccessKey {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("AccessKey").finish_non_exhaustive()
    }
}

/// The signed `GenerateCLIAccessToken` call (ACS3-HMAC-SHA256, empty body).
/// An STS key also signs `x-acs-security-token`.
pub fn token_request(site: Site, key: &AccessKey, now_ms: i64, nonce: &str) -> HttpRequest {
    let host = site.model_studio_host();
    let body_hash = hex(&Sha256::digest(b""));
    let mut headers = Headers::from([
        (Header::Host, host.clone().into()),
        (Header::AcsAction, TOKEN_ACTION.into()),
        (Header::AcsVersion, TOKEN_VERSION.into()),
        (Header::AcsDate, acs_date(now_ms).into()),
        (Header::AcsNonce, nonce.to_owned().into()),
        (Header::AcsBodyHash, body_hash.clone().into()),
        (Header::ContentType, "application/json".into()),
    ]);
    if let Some(token) = &key.security_token {
        headers.insert(Header::AcsToken, token.clone());
    }
    // `Headers` is a sorted list, so this is the canonical header order.
    let canonical: String = headers.iter().map(|(k, v)| format!("{k}:{v}\n")).collect();
    let signed = headers.iter().map(|(k, _)| k).collect::<Vec<_>>().join(";");
    let request = format!("POST\n{TOKEN_PATH}\n\n{canonical}\n{signed}\n{body_hash}");
    let to_sign = format!(
        "ACS3-HMAC-SHA256\n{}",
        hex(&Sha256::digest(request.as_bytes()))
    );
    let signature = hex(&hmac_sha256(key.secret.as_bytes(), to_sign.as_bytes()));
    headers.insert(
        Header::Authorization,
        format!(
            "ACS3-HMAC-SHA256 Credential={},SignedHeaders={signed},Signature={signature}",
            key.id
        ),
    );
    headers.insert(Header::Accept, "application/json");
    headers.remove(Header::Host);
    HttpRequest {
        method: Method::Post,
        url: format!("https://{host}{TOKEN_PATH}"),
        headers,
        body: Vec::new(),
    }
}

/// A minted token and the wall time after which it is minted again.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ConsoleToken {
    pub token: String,
    pub expires_at_ms: i64,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct TokenReply<'a> {
    #[serde(rename = "Success", deserialize_with = "flag")]
    success: Option<bool>,
    #[serde(rename = "cliAccessToken", borrow, deserialize_with = "text")]
    token: Cow<'a, str>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Claims {
    #[serde(deserialize_with = "integer")]
    exp: Option<i64>,
}

/// The token of a `GenerateCLIAccessToken` answer. A JWT keeps its own `exp`.
pub fn parse_token(status: u16, body: &str, now_ms: i64) -> Option<ConsoleToken> {
    let reply: TokenReply<'_> = read(body).ok()?;
    let token = reply.token.trim();
    if !(200..300).contains(&status) || reply.success == Some(false) || token.is_empty() {
        return None;
    }
    let exp = token
        .split('.')
        .nth(1)
        .and_then(|part| {
            base64::engine::general_purpose::URL_SAFE_NO_PAD
                .decode(part.trim_end_matches('='))
                .ok()
        })
        .and_then(|bytes| read::<Claims>(str::from_utf8(&bytes).ok()?).ok()?.exp)
        .map(|exp| exp.saturating_mul(1000).saturating_sub(60_000));
    Some(ConsoleToken {
        token: token.into(),
        expires_at_ms: exp.unwrap_or(now_ms.saturating_add(TOKEN_TTL_MS)),
    })
}

/// The parameters of a console call. The field order is the order on the wire.
#[derive(Serialize)]
#[serde(rename_all = "PascalCase")]
struct Params<'a> {
    api: &'a str,
    v: &'static str,
    data: Data,
}

#[derive(Serialize)]
struct Data {
    #[serde(
        rename = "queryCodingPlanInstanceInfoRequest",
        skip_serializing_if = "Option::is_none"
    )]
    coding: Option<CodingQuery>,
    #[serde(rename = "cornerstoneParam")]
    cornerstone: Cornerstone,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct CodingQuery {
    commodity_code: &'static str,
    only_latest_one: bool,
}

/// The part of the console that asks.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Cornerstone {
    protocol: &'static str,
    console: &'static str,
    product_code: &'static str,
    switch_user_type: u8,
    console_site: &'static str,
}

/// The console quota call of `provider`, or `None` for another provider.
pub fn usage_request(provider: &str, site: Site, token: &str) -> Option<HttpRequest> {
    let (api, coding) = match provider {
        "alibaba-coding-plan" => {
            let query = CodingQuery {
                commodity_code: if site.international {
                    "sfm_codingplan_public_intl"
                } else {
                    "sfm_codingplan_public_cn"
                },
                only_latest_one: true,
            };
            (CODING_API, Some(query))
        }
        "alibaba-token-plan" => (TOKEN_PLAN_API, None),
        _ => return None,
    };
    let cornerstone = Cornerstone {
        protocol: "V2",
        console: "ONE_CONSOLE",
        product_code: "p_efm",
        switch_user_type: 3,
        console_site: "BAILIAN_ALIYUN",
    };
    let params = Params {
        api,
        v: "1.0",
        data: Data {
            coding,
            cornerstone,
        },
    };
    let params = vis_codec::json::to_string(&params).ok()?;
    let mut url = format!(
        "https://{}/cli/api.json?action={}&product=sfm_bailian&api=",
        site.console_gateway(),
        site.action()
    );
    url.push_str(&encoded(api));
    Some(HttpRequest {
        method: Method::Post,
        url,
        headers: Headers::from([
            (Header::Authorization, format!("Bearer {token}").into()),
            (Header::Accept, "application/json".into()),
            (
                Header::ContentType,
                "application/x-www-form-urlencoded".into(),
            ),
        ]),
        body: form(&[("params", &params), ("region", site.region)]).into_bytes(),
    })
}

/// What one console answer means.
#[derive(Clone, Debug, PartialEq)]
pub enum Answer {
    /// The quota rows, and a note when there are none.
    Rows(Vec<LimitRow>, Option<&'static str>),
    /// The token is no longer signed in: mint a new one.
    SignedOut,
    /// `GenerateCLIAccessToken` refused the AccessKey pair with this HTTP status.
    Rejected(u16),
    /// Any other refusal: the HTTP status and the console code when it gave one.
    Failed(u16, Option<String>),
    /// The Alibaba Cloud sign-in is gone or refused: connect the account again.
    Unlinked,
    /// The console gave no answer, or it has no quota for this provider.
    Silent(ReportStatus),
}

/// One layer of the console envelope, or the payload in it.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Layer<'a> {
    #[serde(deserialize_with = "flag")]
    success: Option<bool>,
    #[serde(rename = "errorCode", deserialize_with = "shown")]
    error_code: Option<String>,
    #[serde(rename = "DataV2", borrow, deserialize_with = "maybe")]
    data_v2: Option<Box<Layer<'a>>>,
    #[serde(borrow, deserialize_with = "maybe")]
    data: Option<Box<Layer<'a>>>,
    #[serde(rename = "codingPlanInstanceInfos", borrow, deserialize_with = "rows")]
    coding_plans: Vec<CodingPlan<'a>>,
    /// The windows of a Token Plan. Their names have the window in them.
    #[serde(flatten)]
    windows: Map<String, Value>,
}

impl Layer<'_> {
    /// The payload, as `unwrapResponse` of the CLI finds it: `data`, `data.data`,
    /// `data.DataV2` or `data.DataV2.data.data`. A layer without an inner one is the payload.
    fn payload(mut self) -> Self {
        let Some(mut data) = self.data.take() else {
            return self;
        };
        if let Some(mut data_v2) = data.data_v2.take() {
            let Some(inner) = data_v2.data.take() else {
                return *data_v2;
            };
            data = inner;
        }
        match data.data.take() {
            Some(inner) => *inner,
            None => *data,
        }
    }
}

/// One plan window. The amounts are `[used, limit]`.
fn plan_row(
    (id, label, kind): (String, String, LimitKind),
    (unit, size, reset): (WindowUnit, u64, Option<i64>),
    [used, limit]: [f64; 2],
) -> LimitRow {
    let form = if unit == WindowUnit::Month {
        WindowKind::Calendar
    } else {
        WindowKind::Rolling
    };
    LimitRow {
        window: Some(window(form, Some(unit), Some(size), reset)),
        used: Some(used),
        limit: Some(limit),
        remaining: Some((limit - used).max(0.0)),
        ..row(id, label, LimitScope::Plan, kind, LimitPrecision::Exact)
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CodingPlan<'a> {
    #[serde(borrow, deserialize_with = "text")]
    status: Cow<'a, str>,
    #[serde(rename = "codingPlanQuotaInfo", deserialize_with = "object")]
    quota: CodingQuota,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct CodingQuota {
    #[serde(deserialize_with = "number")]
    per5_hour_used_quota: Option<f64>,
    #[serde(deserialize_with = "number")]
    per5_hour_total_quota: Option<f64>,
    #[serde(deserialize_with = "integer")]
    per5_hour_quota_next_refresh_time: Option<i64>,
    #[serde(deserialize_with = "number")]
    per_week_used_quota: Option<f64>,
    #[serde(deserialize_with = "number")]
    per_week_total_quota: Option<f64>,
    #[serde(deserialize_with = "integer")]
    per_week_quota_next_refresh_time: Option<i64>,
    #[serde(deserialize_with = "number")]
    per_bill_month_used_quota: Option<f64>,
    #[serde(deserialize_with = "number")]
    per_bill_month_total_quota: Option<f64>,
    #[serde(deserialize_with = "integer")]
    per_bill_month_quota_next_refresh_time: Option<i64>,
}

fn coding_rows(plans: &[CodingPlan<'_>]) -> (Vec<LimitRow>, Option<&'static str>) {
    let Some(plan) = plans.iter().find(|plan| plan.status == "VALID") else {
        return (
            Vec::new(),
            Some("No active Alibaba Coding Plan subscription found."),
        );
    };
    let quota = &plan.quota;
    let rows: Vec<_> = [
        (
            ("5h", WindowUnit::Hour, 5),
            quota.per5_hour_used_quota,
            quota.per5_hour_total_quota,
            quota.per5_hour_quota_next_refresh_time,
        ),
        (
            ("7d", WindowUnit::Day, 7),
            quota.per_week_used_quota,
            quota.per_week_total_quota,
            quota.per_week_quota_next_refresh_time,
        ),
        (
            ("month", WindowUnit::Month, 1),
            quota.per_bill_month_used_quota,
            quota.per_bill_month_total_quota,
            quota.per_bill_month_quota_next_refresh_time,
        ),
    ]
    .into_iter()
    .filter_map(|((tag, unit, size), used, limit, reset)| {
        Some(plan_row(
            (
                format!("alibaba-coding-plan-{tag}"),
                format!("Alibaba Coding Plan {tag}"),
                LimitKind::Requests,
            ),
            (unit, size, reset),
            [used?, limit.filter(|n| *n > 0.0)?],
        ))
    })
    .collect();
    let note = rows
        .is_empty()
        .then_some("The Alibaba console reported no Coding Plan quota windows.");
    (rows, note)
}

/// `per5Hour` -> (5, hour). The CLI reads the same names.
fn token_window(key: &str) -> Option<(u64, WindowUnit)> {
    let rest = key.strip_prefix("per")?;
    let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
    let (count, unit) = rest.split_at_checked(digits)?;
    let count = count.parse().ok().filter(|n| *n > 0)?;
    let unit = match unit {
        "Hour" => WindowUnit::Hour,
        "Day" => WindowUnit::Day,
        "Week" => WindowUnit::Week,
        "Month" => WindowUnit::Month,
        _ => return None,
    };
    Some((count, unit))
}

fn token_rows(fields: &Map<String, Value>) -> (Vec<LimitRow>, Option<&'static str>) {
    let mut windows: Vec<_> = fields
        .iter()
        .filter_map(|(k, value)| {
            let key = k.strip_suffix("Percentage")?;
            let (count, unit) = token_window(key)?;
            let reset = fields.get(&format!("{key}ResetTime"));
            Some((
                count,
                unit,
                value.as_f64().filter(|n| n.is_finite())?,
                reset.and_then(Value::as_i64),
            ))
        })
        .collect();
    let hours = |unit: WindowUnit| match unit {
        WindowUnit::Hour => 1,
        WindowUnit::Day => 24,
        WindowUnit::Week => 168,
        _ => 720,
    };
    windows.sort_by_key(|(count, unit, ..)| count.saturating_mul(hours(*unit)));
    let rows: Vec<_> = windows
        .into_iter()
        .map(|(count, unit, used, reset)| {
            // A week is seven days, as the coding plan counts it.
            let (unit, size) = if unit == WindowUnit::Week {
                (WindowUnit::Day, count.saturating_mul(7))
            } else {
                (unit, count)
            };
            let tag = match (size, unit) {
                (1, WindowUnit::Month) => "month".to_owned(),
                (n, WindowUnit::Hour) => format!("{n}h"),
                (n, WindowUnit::Day) => format!("{n}d"),
                (n, _) => format!("{n}mo"),
            };
            plan_row(
                (
                    format!("alibaba-token-plan-{tag}"),
                    format!("Alibaba Token Plan {tag} quota (%)"),
                    LimitKind::Rate,
                ),
                (unit, size, reset),
                [(used * 100.0).clamp(0.0, 100.0), 100.0],
            )
        })
        .collect();
    let note = rows
        .is_empty()
        .then_some("The Alibaba console reported no Token Plan quota windows.");
    (rows, note)
}

/// Read one console answer for `provider`. A `body` that is not JSON has no keys.
pub fn parse_usage(provider: &str, status: u16, body: &str) -> Answer {
    let reply: Option<Layer<'_>> = serde_json::from_str(body).ok();
    let data = reply.as_ref().and_then(|reply| reply.data.as_deref());
    if let Some(data) = data.filter(|data| data.success == Some(false)) {
        let code = data.error_code.clone();
        if code.as_deref().is_some_and(|c| c.contains("NotLogined")) {
            return Answer::SignedOut;
        }
        return Answer::Failed(status, code);
    }
    if matches!(status, 401 | 403) {
        return Answer::SignedOut;
    }
    if !(200..300).contains(&status) {
        return Answer::Failed(status, None);
    }
    let payload = reply.map(Layer::payload);
    let (rows, note) = match (provider, payload) {
        ("alibaba-coding-plan", payload) => coding_rows(&payload.unwrap_or_default().coding_plans),
        ("alibaba-token-plan", Some(payload)) => token_rows(&payload.windows),
        ("alibaba-token-plan", None) => (
            Vec::new(),
            Some("The Alibaba console returned no Token Plan quota."),
        ),
        _ => return Answer::Failed(status, None),
    };
    Answer::Rows(rows, note)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn acs_date_is_utc_seconds() {
        assert_eq!(acs_date(1_796_811_630_456), "2026-12-09T10:20:30Z");
        assert_eq!(acs_date(951_782_400_000), "2000-02-29T00:00:00Z");
    }
}
