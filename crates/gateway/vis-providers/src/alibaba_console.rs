//! Alibaba Model Studio console quota, as the official `bailian-cli` reads it.
//!
//! An API key cannot read the plan quota. An AccessKey pair can: it mints a CLI
//! token with `GenerateCLIAccessToken`, and the console gateway answers the
//! quota for that token. Nothing here does I/O; the host sends the requests.
use crate::{
    auth::{encoded, form},
    ports::{Headers, HttpRequest, Method},
};
use base64::Engine as _;
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::fmt::Write as _;

pub mod oauth;

/// How long a minted token is used when it carries no expiry of its own.
pub const TOKEN_TTL_MS: i64 = 30 * 60 * 1000;
/// How long a good console report stays fresh. The console is not a quota API.
pub const LIMITS_FRESH_MS: u64 = 60_000;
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
        .into()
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
        ("host".into(), host.clone()),
        ("x-acs-action".into(), TOKEN_ACTION.into()),
        ("x-acs-version".into(), TOKEN_VERSION.into()),
        ("x-acs-date".into(), acs_date(now_ms)),
        ("x-acs-signature-nonce".into(), nonce.into()),
        ("x-acs-content-sha256".into(), body_hash.clone()),
        ("content-type".into(), "application/json".into()),
    ]);
    if let Some(token) = &key.security_token {
        headers.insert("x-acs-security-token".into(), token.clone());
    }
    // Headers is a sorted map, so this is the canonical header order.
    let canonical: String = headers.iter().map(|(k, v)| format!("{k}:{v}\n")).collect();
    let signed = headers.keys().cloned().collect::<Vec<_>>().join(";");
    let request = format!("POST\n{TOKEN_PATH}\n\n{canonical}\n{signed}\n{body_hash}");
    let to_sign = format!(
        "ACS3-HMAC-SHA256\n{}",
        hex(&Sha256::digest(request.as_bytes()))
    );
    let signature = hex(&hmac_sha256(key.secret.as_bytes(), to_sign.as_bytes()));
    headers.insert(
        "authorization".into(),
        format!(
            "ACS3-HMAC-SHA256 Credential={},SignedHeaders={signed},Signature={signature}",
            key.id
        ),
    );
    headers.insert("accept".into(), "application/json".into());
    headers.remove("host");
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

/// The token of a `GenerateCLIAccessToken` answer. A JWT keeps its own `exp`.
pub fn parse_token(status: u16, v: &Value, now_ms: i64) -> Option<ConsoleToken> {
    if !(200..300).contains(&status) || v["Success"] == false {
        return None;
    }
    let token = v["cliAccessToken"].as_str()?.trim();
    if token.is_empty() {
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
        .and_then(|bytes| serde_json::from_slice::<Value>(&bytes).ok())
        .and_then(|claims| claims.get("exp").and_then(Value::as_i64))
        .map(|exp| exp.saturating_mul(1000).saturating_sub(60_000));
    Some(ConsoleToken {
        token: token.into(),
        expires_at_ms: exp.unwrap_or(now_ms.saturating_add(TOKEN_TTL_MS)),
    })
}

/// The console quota call of `provider`, or `None` for another provider.
pub fn usage_request(provider: &str, site: Site, token: &str) -> Option<HttpRequest> {
    let cornerstone = json!({"protocol":"V2","console":"ONE_CONSOLE","productCode":"p_efm","switchUserType":3,"consoleSite":"BAILIAN_ALIYUN"});
    let (api, data) = match provider {
        "alibaba-coding-plan" => (
            CODING_API,
            json!({"queryCodingPlanInstanceInfoRequest":{
                "commodityCode": if site.international {"sfm_codingplan_public_intl"} else {"sfm_codingplan_public_cn"},
                "onlyLatestOne": true},
                "cornerstoneParam": cornerstone}),
        ),
        "alibaba-token-plan" => (TOKEN_PLAN_API, json!({"cornerstoneParam": cornerstone})),
        _ => return None,
    };
    let params = json!({"Api":api,"V":"1.0","Data":data}).to_string();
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
            ("authorization".into(), format!("Bearer {token}")),
            ("accept".into(), "application/json".into()),
            (
                "content-type".into(),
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
    Rows(Vec<Value>, Option<&'static str>),
    /// The token is no longer signed in: mint a new one.
    SignedOut,
    /// `GenerateCLIAccessToken` refused the AccessKey pair with this HTTP status.
    Rejected(u16),
    /// Any other refusal: the HTTP status and the console code when it gave one.
    Failed(u16, Option<String>),
    /// The Alibaba Cloud sign-in is gone or refused: connect the account again.
    Unlinked,
}

/// The payload inside the console envelope, as `unwrapResponse` of the CLI reads it.
fn unwrap(v: &Value) -> &Value {
    let Some(data) = present(v, "data") else {
        return v;
    };
    present(data, "DataV2").map_or_else(
        || present(data, "data").unwrap_or(data),
        |v2| present(v2, "data").map_or(v2, |inner| present(inner, "data").unwrap_or(inner)),
    )
}

/// The field `key` of `v` when it is there and not null.
fn present<'a>(v: &'a Value, key: &str) -> Option<&'a Value> {
    v.get(key).filter(|d| !d.is_null())
}

fn number(v: &Value) -> Option<f64> {
    v.as_f64().filter(|n| n.is_finite())
}

/// One plan window. The amounts are `[used, limit]`.
fn row(
    (id, label, kind): (&str, &str, &str),
    (unit, size, reset): (&str, u64, Option<i64>),
    [used, limit]: [f64; 2],
) -> Value {
    let mut window = serde_json::Map::from_iter([
        (
            "kind".to_owned(),
            json!(if unit == "month" {
                "calendar"
            } else {
                "rolling"
            }),
        ),
        ("unit".to_owned(), json!(unit)),
        ("size".to_owned(), json!(size)),
    ]);
    if let Some(reset) = reset {
        window.insert("resets_at_ms".into(), json!(reset));
    }
    json!({"id":id,"label":label,"scope":"plan","kind":kind,"precision":"exact",
           "source":"provider-api","is_unlimited":false,"window":window,
           "used":used,"limit":limit,"remaining":(limit - used).max(0.0)})
}

fn coding_rows(v: &Value) -> (Vec<Value>, Option<&'static str>) {
    let Some(plan) = v["codingPlanInstanceInfos"]
        .as_array()
        .into_iter()
        .flatten()
        .find(|p| p["status"] == "VALID")
    else {
        return (
            Vec::new(),
            Some("No active Alibaba Coding Plan subscription found."),
        );
    };
    let quota = &plan["codingPlanQuotaInfo"];
    let rows: Vec<Value> = [
        ("per5Hour", "5h", "Alibaba Coding Plan 5h", "hour", 5),
        ("perWeek", "7d", "Alibaba Coding Plan 7d", "day", 7),
        (
            "perBillMonth",
            "month",
            "Alibaba Coding Plan month",
            "month",
            1,
        ),
    ]
    .into_iter()
    .filter_map(|(key, tag, label, unit, size)| {
        let field = |name: &str| quota.get(format!("{key}{name}"));
        let used = number(field("UsedQuota")?)?;
        let limit = number(field("TotalQuota")?).filter(|n| *n > 0.0)?;
        let reset = field("QuotaNextRefreshTime").and_then(Value::as_i64);
        Some(row(
            (&format!("alibaba-coding-plan-{tag}"), label, "requests"),
            (unit, size, reset),
            [used, limit],
        ))
    })
    .collect();
    let note = rows
        .is_empty()
        .then_some("The Alibaba console reported no Coding Plan quota windows.");
    (rows, note)
}

/// `per5Hour` -> (5, "hour"). The CLI reads the same names.
fn token_window(key: &str) -> Option<(u64, &'static str)> {
    let rest = key.strip_prefix("per")?;
    let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
    let (count, unit) = rest.split_at_checked(digits)?;
    let count = count.parse().ok().filter(|n| *n > 0)?;
    let unit = match unit {
        "Hour" => "hour",
        "Day" => "day",
        "Week" => "week",
        "Month" => "month",
        _ => return None,
    };
    Some((count, unit))
}

fn token_rows(v: &Value) -> (Vec<Value>, Option<&'static str>) {
    let Some(fields) = v.as_object() else {
        return (
            Vec::new(),
            Some("The Alibaba console returned no Token Plan quota."),
        );
    };
    let mut windows: Vec<(u64, &str, f64, Option<i64>)> = fields
        .iter()
        .filter_map(|(k, value)| {
            let key = k.strip_suffix("Percentage")?;
            let (count, unit) = token_window(key)?;
            let used = number(value)?;
            let reset = fields
                .get(&format!("{key}ResetTime"))
                .and_then(Value::as_i64);
            Some((count, unit, used, reset))
        })
        .collect();
    let hours = |unit: &str| match unit {
        "hour" => 1,
        "day" => 24,
        "week" => 168,
        _ => 720,
    };
    windows.sort_by_key(|(count, unit, ..)| count.saturating_mul(hours(unit)));
    let rows: Vec<Value> = windows
        .into_iter()
        .map(|(count, unit, used, reset)| {
            // A week is seven days, as the coding plan counts it.
            let (unit, size) = if unit == "week" {
                ("day", count.saturating_mul(7))
            } else {
                (unit, count)
            };
            let tag = match (size, unit) {
                (1, "month") => "month".to_owned(),
                (n, "hour") => format!("{n}h"),
                (n, "day") => format!("{n}d"),
                (n, _) => format!("{n}mo"),
            };
            row(
                (
                    &format!("alibaba-token-plan-{tag}"),
                    &format!("Alibaba Token Plan {tag} quota (%)"),
                    "rate",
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

/// Read one console answer for `provider`.
pub fn parse_usage(provider: &str, status: u16, v: &Value) -> Answer {
    let data = &v["data"];
    if data["success"] == false {
        let code = present(data, "errorCode").map(|code| {
            code.as_str()
                .map_or_else(|| code.to_string(), str::to_owned)
        });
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
    let (rows, note) = match provider {
        "alibaba-coding-plan" => coding_rows(unwrap(v)),
        "alibaba-token-plan" => token_rows(unwrap(v)),
        _ => return Answer::Failed(status, None),
    };
    Answer::Rows(rows, note)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn hmac_matches_rfc_4231_case_two() {
        assert_eq!(
            hex(&hmac_sha256(b"Jefe", b"what do ya want for nothing?")),
            "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
        );
    }

    #[test]
    fn acs_date_is_utc_seconds() {
        assert_eq!(acs_date(1_796_811_630_456), "2026-12-09T10:20:30Z");
        assert_eq!(acs_date(951_782_400_000), "2000-02-29T00:00:00Z");
    }

    /// The vector comes from the signer of `bailian-cli` 2.21.0 with the same inputs.
    #[test]
    fn token_request_signs_like_the_official_cli() {
        let site = site("https://coding-intl.dashscope.aliyuncs.com/v1").unwrap();
        let key = AccessKey {
            id: "LTAI-test-id".into(),
            secret: "test-secret".into(),
            security_token: None,
        };
        let request = token_request(site, &key, 1_796_811_630_456, "nonce-0001");
        assert_eq!(
            request.url,
            "https://modelstudio.ap-southeast-1.aliyuncs.com/modelstudio/cli/generateAccessToken"
        );
        assert_eq!(
            request.headers["x-acs-content-sha256"],
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        );
        assert_eq!(
            request.headers["authorization"],
            "ACS3-HMAC-SHA256 Credential=LTAI-test-id,SignedHeaders=content-type;host;x-acs-action;\
             x-acs-content-sha256;x-acs-date;x-acs-signature-nonce;x-acs-version,\
             Signature=3c1d580cc26b5c7fd18fa3f4ce8360f99130029e39706b74d7eccdc39db2fc13"
        );
        assert!(request.body.is_empty());
    }
}
