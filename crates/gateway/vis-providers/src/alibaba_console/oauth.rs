//! Alibaba Cloud sign-in for the console quota, as `bailian-cli auth login --oauth`
//! does it.
//!
//! The browser sign-in gives an OAuth token. `/v1/exchange` turns that token into a
//! temporary STS key, and the STS key signs `GenerateCLIAccessToken`. The sign-in
//! only reads the quota: the API key still runs the models.
//!
//! Vis does not need `bailian-cli` installed. It reuses the public OAuth client of
//! `bailian-cli` 2.21.0: the client ids, endpoints, scope and callback below.
//! Alibaba can change them without notice. When the sign-in breaks, compare these
//! constants with a new `bailian-cli` from npm (packages `bailian-cli-core` and
//! `bailian-cli-commands`). Do the same for the console calls in `alibaba_console.rs`.
use super::{AccessKey, Site};
use crate::{
    auth::{Pkce, form, post_form},
    ports::{Headers, HttpRequest, Method},
};
use serde_json::{Value, json};

/// The loopback port of the sign-in callback. `bailian-cli` registers this redirect.
pub const CALLBACK_PORT: u16 = 12_345;
pub const REDIRECT_URI: &str = "http://127.0.0.1:12345/oauth/callback";
const SCOPE: &str = "openid /internal/bailian/cli";
/// A token this close to its expiry is refreshed first.
const EARLY_MS: i64 = 60_000;

/// Client id, authorization endpoint and token service of one site.
const fn client(site: Site) -> (&'static str, &'static str, &'static str) {
    if site.international {
        (
            "4102369295402391842",
            "https://signin.alibabacloud.com/oauth2/v1/auth",
            "https://oauth.alibabacloud.com",
        )
    } else {
        (
            "4001958595402383681",
            "https://signin.aliyun.com/oauth2/v1/auth",
            "https://oauth.aliyun.com",
        )
    }
}

/// The file of the sign-in of one site. Both plans of a site share it.
pub const fn file(site: Site) -> &'static str {
    if site.international {
        "alibaba-cloud-intl-auth.json"
    } else {
        "alibaba-cloud-cn-auth.json"
    }
}

/// The browser address that starts the sign-in.
pub fn authorize_url(site: Site, pkce: &Pkce) -> String {
    let (id, endpoint, _) = client(site);
    let challenge = pkce.challenge();
    let query = form(&[
        ("response_type", "code"),
        ("client_id", id),
        ("scope", SCOPE),
        ("redirect_uri", REDIRECT_URI),
        ("state", pkce.state()),
        ("code_challenge", &challenge),
        ("code_challenge_method", "S256"),
    ]);
    format!("{endpoint}?{query}")
}

/// The code exchange, or `None` when the code or its state does not fit the flow.
pub fn code_request(
    site: Site,
    pkce: &Pkce,
    code: &str,
    state: Option<&str>,
    manual: bool,
) -> Option<HttpRequest> {
    if code.trim().is_empty() || !pkce.accepts_state(state, manual) {
        return None;
    }
    let (id, _, base) = client(site);
    Some(accept_json(post_form(
        format!("{base}/v1/token"),
        &[
            ("grant_type", "authorization_code"),
            ("client_id", id),
            ("code", code),
            ("redirect_uri", REDIRECT_URI),
            ("code_verifier", pkce.verifier()),
        ],
    )))
}

pub fn refresh_request(site: Site, refresh_token: &str) -> HttpRequest {
    let (id, _, base) = client(site);
    accept_json(post_form(
        format!("{base}/v1/token"),
        &[
            ("grant_type", "refresh_token"),
            ("client_id", id),
            ("refresh_token", refresh_token),
        ],
    ))
}

/// Revoke a refresh token when the person disconnects the account.
pub fn revoke_request(site: Site, token: &str) -> HttpRequest {
    let (id, _, base) = client(site);
    accept_json(post_form(
        format!("{base}/v1/revoke"),
        &[("client_id", id), ("token", token)],
    ))
}

/// The STS key of a valid access token.
pub fn exchange_request(site: Site, access_token: &str) -> HttpRequest {
    let (_, _, base) = client(site);
    HttpRequest {
        method: Method::Post,
        url: format!("{base}/v1/exchange"),
        headers: Headers::from([
            ("authorization".into(), format!("Bearer {access_token}")),
            ("content-type".into(), "application/json".into()),
            ("accept".into(), "application/json".into()),
        ]),
        body: Vec::new(),
    }
}

fn accept_json(mut request: HttpRequest) -> HttpRequest {
    request
        .headers
        .insert("accept".into(), "application/json".into());
    request
}

/// A saved Alibaba Cloud sign-in.
#[derive(Clone, Eq, PartialEq)]
pub struct Session {
    pub access_token: String,
    pub refresh_token: String,
    pub expires_at_ms: i64,
}

impl std::fmt::Debug for Session {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Session").finish_non_exhaustive()
    }
}

impl Session {
    pub fn file_bytes(&self) -> Vec<u8> {
        json!({
            "access_token": self.access_token,
            "refresh_token": self.refresh_token,
            "expires_at_ms": self.expires_at_ms,
        })
        .to_string()
        .into_bytes()
    }

    pub fn from_file(bytes: &[u8]) -> Option<Self> {
        let v: Value = serde_json::from_slice(bytes).ok()?;
        Some(Self {
            access_token: text(&v, "access_token")?.into(),
            refresh_token: text(&v, "refresh_token")?.into(),
            expires_at_ms: v.get("expires_at_ms")?.as_i64()?,
        })
    }

    /// Whether the access token must be refreshed before use.
    pub const fn is_stale(&self, now_ms: i64) -> bool {
        now_ms >= self.expires_at_ms.saturating_sub(EARLY_MS)
    }
}

fn text<'a>(v: &'a Value, key: &str) -> Option<&'a str> {
    v.get(key)?
        .as_str()
        .map(str::trim)
        .filter(|s| !s.is_empty())
}

/// What a token answer means.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Grant {
    Session(Session),
    /// The sign-in is gone. The person must connect the account again.
    Rejected,
    /// The service failed. Try again later.
    Failed(u16),
}

/// Read a token answer. A refresh answer may keep the previous refresh token.
pub fn parse_session(status: u16, v: &Value, previous: Option<&str>, now_ms: i64) -> Grant {
    if !(200..300).contains(&status) {
        let refused = matches!(status, 400 | 401 | 403)
            && (status != 400 || v.get("error").and_then(Value::as_str) == Some("invalid_grant"));
        return if refused {
            Grant::Rejected
        } else {
            Grant::Failed(status)
        };
    }
    let expires_in = v.get("expires_in").and_then(|n| {
        n.as_i64().or_else(|| {
            n.as_str()
                .and_then(|s| s.trim().parse::<f64>().ok())
                .map(seconds)
        })
    });
    let bearer = v.get("token_type").is_none_or(|kind| {
        kind.as_str()
            .is_some_and(|k| k.eq_ignore_ascii_case("bearer"))
    });
    let granted = v.get("scope").and_then(Value::as_str).is_none_or(|scope| {
        SCOPE
            .split(' ')
            .all(|want| scope.split_whitespace().any(|have| have == want))
    });
    let refresh = text(v, "refresh_token").or(previous);
    match (text(v, "access_token"), refresh, expires_in) {
        (Some(access), Some(refresh), Some(secs)) if secs > 0 && bearer && granted => {
            Grant::Session(Session {
                access_token: access.into(),
                refresh_token: refresh.into(),
                expires_at_ms: now_ms.saturating_add(secs.saturating_mul(1000)),
            })
        }
        _ => Grant::Failed(status),
    }
}

#[expect(
    clippy::cast_possible_truncation,
    clippy::as_conversions,
    reason = "a token lifetime in seconds is far inside i64"
)]
fn seconds(n: f64) -> i64 {
    if n.is_finite() { n as i64 } else { 0 }
}

/// The STS key of an exchange answer, and the wall time when it ends. A refusal
/// gives its HTTP status.
pub fn parse_sts(status: u16, v: &Value, now_ms: i64) -> Result<(AccessKey, i64), u16> {
    if !(200..300).contains(&status) || v.get("Success") == Some(&Value::Bool(false)) {
        return Err(if (200..300).contains(&status) {
            401
        } else {
            status
        });
    }
    let field = |upper: &str, lower: &str| text(v, upper).or_else(|| text(v, lower));
    let id = field("AccessKeyId", "accessKeyId");
    let secret = field("AccessKeySecret", "accessKeySecret");
    let token = field("SecurityToken", "securityToken");
    let ends = field("Expiration", "expiration").and_then(parse_utc);
    match (id, secret, token, ends) {
        (Some(id), Some(secret), Some(token), Some(ends)) if ends > now_ms => Ok((
            AccessKey {
                id: id.into(),
                secret: secret.into(),
                security_token: Some(token.into()),
            },
            ends,
        )),
        _ => Err(502),
    }
}

/// Unix milliseconds of `YYYY-MM-DDTHH:MM:SS[.fff]Z`.
fn parse_utc(s: &str) -> Option<i64> {
    let s = s.strip_suffix('Z')?;
    let (date, time) = s.split_once('T')?;
    let mut date = date.splitn(3, '-').map(|n| n.parse::<i64>().ok());
    let (year, month, day) = (date.next()??, date.next()??, date.next()??);
    let (clock, fraction) = time.split_once('.').unwrap_or((time, ""));
    let mut clock = clock.splitn(3, ':').map(|n| n.parse::<i64>().ok());
    let (hour, minute, second) = (clock.next()??, clock.next()??, clock.next()??);
    if !(1..=12).contains(&month)
        || !(1..=31).contains(&day)
        || hour > 23
        || minute > 59
        || second > 60
        || !fraction.bytes().all(|b| b.is_ascii_digit())
    {
        return None;
    }
    let millis = fraction
        .get(..3.min(fraction.len()))
        .and_then(|digits| format!("{digits:0<3}").parse::<i64>().ok())
        .unwrap_or(0);
    days_from_civil(year, month, day)?
        .checked_mul(86_400)?
        .checked_add(hour.checked_mul(3600)?)?
        .checked_add(minute.checked_mul(60)?)?
        .checked_add(second)?
        .checked_mul(1000)?
        .checked_add(millis)
}

/// Days since 1970-01-01 of a Gregorian civil date (Howard Hinnant's algorithm).
fn days_from_civil(year: i64, month: i64, day: i64) -> Option<i64> {
    let y = if month <= 2 {
        year.checked_sub(1)?
    } else {
        year
    };
    let era = y.div_euclid(400);
    let yoe = y.checked_sub(era.checked_mul(400)?)?;
    let shifted = if month > 2 {
        month.checked_sub(3)?
    } else {
        month.checked_add(9)?
    };
    let doy = shifted
        .checked_mul(153)?
        .checked_add(2)?
        .checked_div(5)?
        .checked_add(day)?
        .checked_sub(1)?;
    let doe = yoe
        .checked_mul(365)?
        .checked_add(yoe / 4)?
        .checked_sub(yoe / 100)?
        .checked_add(doy)?;
    era.checked_mul(146_097)?
        .checked_add(doe)?
        .checked_sub(719_468)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn utc_times_parse_to_unix_milliseconds() {
        assert_eq!(parse_utc("2026-12-09T10:20:30Z"), Some(1_796_811_630_000));
        assert_eq!(
            parse_utc("2026-12-09T10:20:30.456Z"),
            Some(1_796_811_630_456)
        );
        assert_eq!(parse_utc("2000-02-29T00:00:00Z"), Some(951_782_400_000));
        assert_eq!(parse_utc("2026-13-09T10:20:30Z"), None);
        assert_eq!(parse_utc("2026-12-09 10:20:30"), None);
    }
}
