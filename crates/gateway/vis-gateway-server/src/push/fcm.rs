//! Firebase Cloud Messaging HTTP v1 with the service-account OAuth grant.
use super::{failed, mobile};
use ring::{rand, signature};
use serde_json::{Value, json};
use std::{fs, path::Path};
use vis_contract::push::FcmStatus;
use vis_gateway_core::devices::{Alert, Verdict, usable_relay};
use vis_llm_providers::ports::{BoxFuture, Headers, HttpPort, HttpRequest, Method};

const OAUTH: &str = "https://oauth2.googleapis.com/token";
const FCM: &str = "https://fcm.googleapis.com";

struct Config {
    project: Option<String>,
    email: Option<String>,
    key: Option<String>,
    source: Option<&'static str>,
    oauth: Option<String>,
}

impl Config {
    fn read(home: &Path) -> Self {
        let (raw, source) = if let Some(raw) = crate::nonblank("VIS_FCM_SERVICE_ACCOUNT") {
            (Some(raw), Some("env"))
        } else if let Some(path) = crate::nonblank("VIS_FCM_SERVICE_ACCOUNT_PATH") {
            (fs::read_to_string(path).ok(), Some("file"))
        } else if let Some(path) = mobile::discover(&home.join("fcm"), "json") {
            (fs::read_to_string(path).ok(), Some("file"))
        } else {
            (None, None)
        };
        let sa: Value = raw
            .as_deref()
            .and_then(|s| serde_json::from_str(s).ok())
            .unwrap_or_default();
        Self {
            project: crate::nonblank("VIS_FCM_PROJECT_ID")
                .or_else(|| mobile::setting(&sa, "project_id")),
            email: mobile::setting(&sa, "client_email"),
            key: mobile::setting(&sa, "private_key"),
            oauth: mobile::setting(&sa, "token_uri"),
            source,
        }
    }

    fn missing(&self) -> Vec<String> {
        [
            (self.key.is_none(), "service_account"),
            (self.email.is_none(), "client_email"),
            (self.project.is_none(), "project_id"),
        ]
        .into_iter()
        .filter(|(absent, _)| *absent)
        .map(|(_, key)| key.to_owned())
        .collect()
    }
}

pub(crate) fn status(home: &Path) -> FcmStatus {
    let config = Config::read(home);
    let missing = config.missing();
    FcmStatus {
        is_available: missing.is_empty(),
        project_id: config.project,
        source: config.source.map(str::to_owned),
        missing,
    }
}

async fn access(http: &dyn HttpPort, cache: &mobile::Token, config: &Config) -> Option<String> {
    let key = config.key.as_deref()?;
    let email = config.email.as_deref()?;
    let uri = usable_relay(config.oauth.as_deref().unwrap_or(OAUTH))?;
    let stamp = mobile::stamp(&[key, email, uri]);
    if let Some(token) = cache.get(stamp) {
        return Some(token);
    }
    let pair = signature::RsaKeyPair::from_pkcs8(&mobile::pem(key)?).ok()?;
    let now = mobile::now();
    let assertion = mobile::jwt(
        &rand::SystemRandom::new(),
        r#"{"alg":"RS256","typ":"JWT"}"#,
        json!({"iss":email,"scope":"https://www.googleapis.com/auth/firebase.messaging","aud":uri,"iat":now,"exp":now+3600}),
        mobile::JwtKey::Rs256(&pair),
    )?;
    let (status, response) = mobile::request(http, HttpRequest {
        method: Method::Post,
        url: uri.into(),
        headers: Headers::from([("content-type".into(), "application/x-www-form-urlencoded".into())]),
        body: format!("grant_type=urn%3Aietf%3Aparams%3Aoauth%3Agrant-type%3Ajwt-bearer&assertion={assertion}").into_bytes(),
    }).await?;
    if status != 200 {
        return None;
    }
    let token = mobile::setting(&response, "access_token")?;
    let ttl = response["expires_in"]
        .as_u64()
        .unwrap_or(3600)
        .saturating_sub(60)
        .min(3000);
    cache.put(stamp, ttl, &token);
    Some(token)
}

fn reason(v: &Value) -> &str {
    let code = v["error"]["details"]
        .get(0)
        .and_then(|detail| detail["errorCode"].as_str())
        .or_else(|| v["error"]["status"].as_str())
        .unwrap_or_default();
    // Do not return an arbitrary error string. It can contain a registration ID.
    match code {
        "UNREGISTERED"
        | "NOT_FOUND"
        | "INVALID_ARGUMENT"
        | "SENDER_ID_MISMATCH"
        | "QUOTA_EXCEEDED"
        | "UNAVAILABLE"
        | "INTERNAL"
        | "THIRD_PARTY_AUTH_ERROR"
        | "PERMISSION_DENIED"
        | "UNAUTHENTICATED"
        | "" => code,
        _ => "fcm-error",
    }
}

pub(super) fn send<'a>(
    http: &'a dyn HttpPort,
    home: &'a Path,
    cache: &'a mobile::Token,
    token: &'a str,
    alert: &'a Alert,
) -> BoxFuture<'a, Verdict> {
    Box::pin(async move {
        let config = Config::read(home);
        let Some(project) = config
            .project
            .as_deref()
            .filter(|s| s.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'-'))
        else {
            return failed("not-configured");
        };
        if config.email.is_none() || config.key.is_none() {
            return failed("not-configured");
        }
        let Some(access) = access(http, cache, &config).await else {
            return failed("oauth-failed");
        };
        let endpoint = crate::nonblank("VIS_FCM_ENDPOINT");
        let base = endpoint.as_deref().and_then(usable_relay).unwrap_or(FCM);
        let mut android = json!({"priority":"HIGH","notification":{"sound":"default"}});
        if let Some(thread) = alert.thread_id() {
            android["notification"]["tag"] = json!(thread);
        }
        if let Some(collapse) = alert.collapse_id() {
            android["collapse_key"] = json!(collapse);
        }
        let data: serde_json::Map<String, Value> = json!(alert.data)
            .as_object()
            .into_iter()
            .flatten()
            .map(|(k, v)| {
                let text = if let Some(s) = v.as_str() {
                    s.into()
                } else if v.is_null() {
                    String::new()
                } else {
                    v.to_string()
                };
                (k.clone(), Value::String(text))
            })
            .collect();
        let body = json!({"message":{"token":token,"notification":{"title":alert.title,"body":alert.body},"data":data,"android":android}});
        let Some((status, v)) = mobile::request(
            http,
            HttpRequest {
                method: Method::Post,
                url: format!("{base}/v1/projects/{project}/messages:send"),
                headers: Headers::from([
                    ("authorization".into(), format!("Bearer {access}")),
                    ("content-type".into(), "application/json".into()),
                ]),
                body: body.to_string().into_bytes(),
            },
        )
        .await
        else {
            return failed("transport-error");
        };
        let reason = reason(&v);
        Verdict {
            status,
            reason: reason.into(),
            evict: status == 404 || matches!(reason, "UNREGISTERED" | "NOT_FOUND"),
            environment: None,
        }
    })
}
