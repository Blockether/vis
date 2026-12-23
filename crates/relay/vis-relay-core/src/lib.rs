//! Stateless Companion push relay. The host owns transport, limits and time.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::collections::BTreeMap;

// Requests, provider posts and responses may contain bearer credentials.
macro_rules! redacted {
    ($($name:ident),+) => {$(
        impl std::fmt::Debug for $name {
            fn fmt(&self, f:&mut std::fmt::Formatter<'_>)->std::fmt::Result {
                f.debug_struct(stringify!($name)).finish_non_exhaustive()
            }
        }
    )+};
}

redacted!(Request, Response, Post, Relay);

pub type Config = BTreeMap<String, String>;
#[derive(Deserialize)]
pub struct Request {
    pub method: String,
    pub path: String,
    pub origin: String,
    pub address: String,
    pub authorization: String,
    pub length: Option<u64>,
    pub now: u64,
}

#[derive(Serialize)]
pub struct Response {
    pub status: u16,
    pub body: Value,
}

impl Response {
    pub fn headers(&self) -> Vec<(&'static str, &'static str)> {
        let mut headers = vec![
            ("content-type", "application/json; charset=utf-8"),
            ("cache-control", "no-store"),
            ("x-content-type-options", "nosniff"),
            ("referrer-policy", "no-referrer"),
            ("access-control-allow-origin", "*"),
        ];
        if self.status == 204 {
            headers.extend([
                ("access-control-allow-methods", "GET, POST, OPTIONS"),
                (
                    "access-control-allow-headers",
                    "authorization, content-type",
                ),
                ("access-control-max-age", "86400"),
            ]);
        }
        headers
    }
}

#[derive(Serialize, Clone)]
pub struct Post {
    pub url: String,
    pub headers: BTreeMap<String, String>,
    pub body: String,
}

#[derive(Debug, Clone, Copy, Serialize)]
pub enum Limit {
    Mint,
    Address,
    Device,
}

#[derive(Debug)]
pub struct Unavailable;
#[derive(Debug)]
pub struct TooLarge;
pub trait Host {
    fn read(&mut self, limit: usize) -> impl Future<Output = Result<Vec<u8>, TooLarge>>;
    fn allow(&self, limit: Limit, key: String) -> impl Future<Output = Result<bool, Unavailable>>;
    fn post(&self, request: Post) -> impl Future<Output = Result<(u16, String), Unavailable>>;
    fn delay(&self, ms: u32) -> impl Future<Output = ()>;
}

mod grant;
mod payload;
mod providers;
use grant::Grant;
use providers::{Delivery, Provider, Tokens};
use vis_contract::{Method, relay};

fn text(v: &Value) -> &str {
    v.as_str().unwrap_or_default().trim()
}

fn var<'a>(env: &'a Config, key: &str) -> Option<&'a str> {
    env.get(key).map(|s| s.trim()).filter(|s| !s.is_empty())
}

fn number(env: &Config, key: &str, default: u32) -> u32 {
    var(env, key)
        .and_then(|s| s.parse().ok())
        .filter(|&n| n > 0)
        .unwrap_or(default)
}

/// An operator can tighten the body limit but never raise it.
pub fn max_request_bytes(env: &Config) -> u32 {
    number(env, "MAX_REQUEST_BYTES", 16_384).min(16_384)
}

fn environment(s: &str) -> &'static str {
    if s == "sandbox" {
        "sandbox"
    } else {
        "production"
    }
}

fn fail(status: u16, code: &str, message: &str) -> Response {
    Response {
        status,
        body: json!({"error":{"code":code,"message":message}}),
    }
}

fn internal() -> Response {
    fail(
        500,
        "internal_error",
        "the relay failed to handle this request",
    )
}

/// One cache per server or isolate. Only provider credentials are cached.
#[derive(Default)]
pub struct Relay {
    tokens: Tokens,
}

fn route(
    req: &Request,
    env: &Config,
    accepting: bool,
    cap: u32,
) -> Result<(Limit, &'static str, &'static str), Response> {
    let path = req.path.trim_end_matches('/');
    let route = match (Method::parse(&req.method), path) {
        (Some(Method::Get), "" | "/healthz") => {
            return Err(Response {
                status: 200,
                body: json!({
                    "is_ok": true, "service": "vis-companion-relay",
                    "is_accepting_grants": accepting,
                    "apns": Provider::health(env, true), "fcm": Provider::health(env, false),
                    "limits": {
                        "max_request_bytes": cap,
                        "max_apns_payload_bytes": payload::MAX_BYTES,
                        "max_fcm_payload_bytes": payload::MAX_BYTES,
                    }
                }),
            });
        }
        (Some(Method::Post), relay::GRANTS) => {
            (Limit::Mint, "mint", "too many grants from this address")
        }
        (Some(Method::Post), relay::PUSH) => (
            Limit::Address,
            "push",
            "too many push attempts from this address",
        ),
        _ => {
            return Err(fail(
                404,
                "not_found",
                &format!("{} {path} is not a route of this relay", req.method),
            ));
        }
    };
    Ok(route)
}

impl Request {
    fn authenticate(&self, body: &Value, keys: &[&str]) -> Result<Grant, Response> {
        let header = self
            .authorization
            .split_once(' ')
            .filter(|(scheme, _)| scheme.eq_ignore_ascii_case("bearer"))
            .map(|(_, value)| value.trim())
            .filter(|v| !v.is_empty());
        let presented = header.unwrap_or_else(|| body.get("grant").map(text).unwrap_or_default());
        if presented.is_empty() {
            return Err(fail(
                401,
                "no_grant",
                "an Authorization: Bearer <grant> header is required",
            ));
        }
        let Some(grant) = Grant::open(presented, keys, self.now) else {
            return Err(fail(
                404,
                "unknown_grant",
                "this grant is not valid on this relay, or has expired",
            ));
        };
        Ok(grant)
    }
}

impl Relay {
    pub async fn handle(&self, req: Request, env: &Config, host: &mut impl Host) -> Response {
        let cap = max_request_bytes(env);
        let oversized = || {
            fail(
                413,
                "too_large",
                &format!("a request body may not exceed {cap} bytes"),
            )
        };
        if req.length.is_some_and(|n| n > u64::from(cap)) {
            return oversized();
        }
        if req.method == "OPTIONS" {
            return Response {
                status: 204,
                body: Value::Null,
            };
        }
        let keys: Vec<_> = ["RELAY_SEAL_KEY", "RELAY_SEAL_KEY_PREVIOUS"]
            .into_iter()
            .filter_map(|k| var(env, k))
            .collect();
        let (limit, prefix, denied) = match route(&req, env, !keys.is_empty(), cap) {
            Ok(route) => route,
            Err(response) => return response,
        };
        // A flood of bogus grants must not even buy a body read or decryption.
        match host.allow(limit, format!("{prefix}:{}", req.address)).await {
            Ok(true) => (),
            Ok(false) => return fail(429, "rate_limited", denied),
            Err(_) => return internal(),
        }
        let Some(&key) = keys.first() else {
            return fail(
                503,
                "relay_unconfigured",
                "this relay has no RELAY_SEAL_KEY and cannot issue or open grants",
            );
        };
        let Ok(bytes) = host.read(usize::try_from(cap).unwrap_or(usize::MAX)).await else {
            return oversized();
        };
        let body: Value = serde_json::from_slice(&bytes).unwrap_or_default();
        if matches!(limit, Limit::Mint) {
            return mint(&req, env, &body, key);
        }
        let grant = match req.authenticate(&body, &keys) {
            Ok(grant) => grant,
            Err(response) => return response,
        };
        self.push(host, env, req.now, grant, &body).await
    }
    async fn push(
        &self,
        host: &impl Host,
        env: &Config,
        now: u64,
        grant: Grant,
        body: &Value,
    ) -> Response {
        let apple = grant.platform != "android";
        let Some(payload) = payload::notification(body, (!apple).then_some(&grant.token)) else {
            return fail(400, "bad_request", "title or body is required");
        };
        match host.allow(Limit::Device, grant.fingerprint()).await {
            Ok(true) => (),
            Ok(false) => return fail(429, "rate_limited", "this device is over its push quota"),
            Err(_) => return internal(),
        }
        let Some(provider) = Provider::load(env, apple) else {
            return fail(
                503,
                "provider_unconfigured",
                &format!("this relay cannot push to {}", grant.platform),
            );
        };
        let Some((payload, truncated)) = payload::fit(payload, apple) else {
            return fail(
                413,
                "payload_too_large",
                &format!(
                    "a {} push may carry {} bytes and this notification's data alone exceeds them",
                    grant.platform,
                    payload::MAX_BYTES
                ),
            );
        };
        Delivery {
            provider,
            token: &grant.token,
            collapse: text(&body["collapse_id"]),
            payload,
            cache: &self.tokens,
            now,
        }
        .send(host, &grant.environment, truncated)
        .await
    }
}

fn mint(req: &Request, env: &Config, body: &Value, key: &str) -> Response {
    if !body.is_object() {
        return fail(400, "bad_request", "a JSON object body is required");
    }
    let platform = if body["platform"].is_null() || body["platform"] == "" {
        "ios"
    } else {
        text(&body["platform"])
    };
    if !matches!(platform, "ios" | "ipados" | "android") {
        return fail(
            400,
            "bad_request",
            "platform must be one of ios, ipados, android",
        );
    }
    let grant = Grant {
        token: text(&body["device_token"]).into(),
        platform: platform.into(),
        environment: environment(text(&body["environment"])).into(),
        expires: req.now.saturating_add(
            u64::from(number(env, "GRANT_TTL_DAYS", 90)).saturating_mul(86_400_000),
        ),
    };
    if !grant.valid() {
        return fail(
            400,
            "bad_request",
            &format!("device_token is not a valid {platform} registration token"),
        );
    }
    let Ok(sealed) = grant.seal(key) else {
        return internal();
    };
    Response {
        status: 201,
        body: json!({
            "grant": sealed, "relay_url": req.origin, "platform": platform,
            "environment": grant.environment, "expires_at": grant.expires,
        }),
    }
}
