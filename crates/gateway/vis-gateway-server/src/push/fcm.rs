//! Firebase Cloud Messaging HTTP v1 with the service-account OAuth grant.
use super::{failed, mobile};
use ring::{rand, signature};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{borrow::Cow, fs, path::Path};
use vis_contract::{
    env::Var,
    foreign,
    push::{FcmStatus, PushSetting, PushSource},
};
use vis_gateway_core::devices::{Alert, Verdict, usable_relay};
use vis_llm_providers::ports::{BoxFuture, Header, Headers, HttpPort, HttpRequest, Method};

const OAUTH: &str = "https://oauth2.googleapis.com/token";
const FCM: &str = "https://fcm.googleapis.com";

/// A key file of a Google service account.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ServiceAccount {
    #[serde(deserialize_with = "foreign::trimmed")]
    project_id: Option<String>,
    #[serde(deserialize_with = "foreign::trimmed")]
    client_email: Option<String>,
    #[serde(deserialize_with = "foreign::trimmed")]
    private_key: Option<String>,
    #[serde(deserialize_with = "foreign::trimmed")]
    token_uri: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Grant {
    #[serde(deserialize_with = "foreign::trimmed")]
    access_token: Option<String>,
    #[serde(deserialize_with = "foreign::count")]
    expires_in: Option<u64>,
}

/// The answer to a message. It has no error when Google took the message.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Answer {
    #[serde(deserialize_with = "foreign::object")]
    error: Refusal,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Refusal {
    #[serde(deserialize_with = "foreign::rows")]
    details: Vec<Detail>,
    #[serde(deserialize_with = "foreign::filled")]
    status: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Detail {
    #[serde(rename = "errorCode", deserialize_with = "foreign::filled")]
    error_code: Option<String>,
}

#[derive(Serialize)]
struct Envelope<'a> {
    message: Message<'a>,
}

#[derive(Serialize)]
struct Message<'a> {
    token: &'a str,
    notification: Notification<'a>,
    /// Google takes only texts.
    data: serde_json::Map<String, Value>,
    android: Android<'a>,
}

#[derive(Serialize)]
struct Notification<'a> {
    title: &'a str,
    body: &'a str,
}

#[derive(Serialize)]
struct Android<'a> {
    priority: &'static str,
    notification: AndroidNotification<'a>,
    #[serde(skip_serializing_if = "Option::is_none")]
    collapse_key: Option<Cow<'a, str>>,
}

#[derive(Serialize)]
struct AndroidNotification<'a> {
    sound: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    tag: Option<Cow<'a, str>>,
}

impl<'a> Message<'a> {
    fn new(token: &'a str, alert: &'a Alert) -> Self {
        let data = json!(alert.data);
        let data = data.as_object().into_iter().flatten().map(|(key, value)| {
            let text = match value {
                Value::String(text) => text.clone(),
                Value::Null => String::new(),
                Value::Bool(_) | Value::Number(_) | Value::Array(_) | Value::Object(_) => {
                    value.to_string()
                }
            };
            (key.clone(), Value::String(text))
        });
        Self {
            token,
            notification: Notification {
                title: &alert.title,
                body: &alert.body,
            },
            data: data.collect(),
            android: Android {
                priority: "HIGH",
                notification: AndroidNotification {
                    sound: "default",
                    tag: alert.thread_id(),
                },
                collapse_key: alert.collapse_id(),
            },
        }
    }
}

struct Config {
    project: Option<String>,
    email: Option<String>,
    key: Option<String>,
    source: Option<PushSource>,
    oauth: Option<String>,
}

impl Config {
    fn read(home: &Path) -> Self {
        let (raw, source) = if let Some(raw) = Var::VisFcmServiceAccount.text() {
            (Some(raw), Some(PushSource::Env))
        } else if let Some(path) = Var::VisFcmServiceAccountPath.text() {
            (fs::read_to_string(path).ok(), Some(PushSource::File))
        } else if let Some(path) = mobile::discover(&home.join("fcm"), "json") {
            (fs::read_to_string(path).ok(), Some(PushSource::File))
        } else {
            (None, None)
        };
        let account: ServiceAccount = mobile::known(raw.unwrap_or_default().as_bytes());
        Self {
            project: Var::VisFcmProjectId.text().or(account.project_id),
            email: account.client_email,
            key: account.private_key,
            oauth: account.token_uri,
            source,
        }
    }

    fn missing(&self) -> Vec<PushSetting> {
        [
            (self.key.is_none(), PushSetting::ServiceAccount),
            (self.email.is_none(), PushSetting::ClientEmail),
            (self.project.is_none(), PushSetting::ProjectId),
        ]
        .into_iter()
        .filter(|(absent, _)| *absent)
        .map(|(_, setting)| setting)
        .collect()
    }
}

pub(crate) fn status(home: &Path) -> FcmStatus {
    let config = Config::read(home);
    let missing = config.missing();
    FcmStatus {
        is_available: missing.is_empty(),
        project_id: config.project,
        source: config.source,
        missing,
    }
}

#[derive(Serialize)]
struct Claims<'a> {
    iss: &'a str,
    scope: &'static str,
    aud: &'a str,
    iat: u64,
    exp: u64,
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
        &mobile::JwtHeader {
            alg: "RS256",
            kid: None,
            typ: Some("JWT"),
        },
        &Claims {
            iss: email,
            scope: "https://www.googleapis.com/auth/firebase.messaging",
            aud: uri,
            iat: now,
            exp: now + 3600,
        },
        mobile::JwtKey::Rs256(&pair),
    )?;
    let (status, grant): (_, Grant) = mobile::request(http, HttpRequest {
        method: Method::Post,
        url: uri.into(),
        headers: Headers::from([(Header::ContentType, "application/x-www-form-urlencoded".into())]),
        body: format!("grant_type=urn%3Aietf%3Aparams%3Aoauth%3Agrant-type%3Ajwt-bearer&assertion={assertion}").into_bytes(),
    }).await?;
    if status != 200 {
        return None;
    }
    let token = grant.access_token?;
    let ttl = grant
        .expires_in
        .unwrap_or(3600)
        .saturating_sub(60)
        .min(3000);
    cache.put(stamp, ttl, &token);
    Some(token)
}

fn reason(answer: &Answer) -> &str {
    let refusal = &answer.error;
    let detail = refusal.details.first();
    let code = detail
        .and_then(|detail| detail.error_code.as_deref())
        .or(refusal.status.as_deref())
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
        let endpoint = Var::VisFcmEndpoint.text();
        let base = endpoint.as_deref().and_then(usable_relay).unwrap_or(FCM);
        let body = crate::json_text(&Envelope {
            message: Message::new(token, alert),
        });
        let Some((status, answer)) = mobile::request(
            http,
            HttpRequest {
                method: Method::Post,
                url: format!("{base}/v1/projects/{project}/messages:send"),
                headers: Headers::from([
                    (Header::Authorization, format!("Bearer {access}").into()),
                    (Header::ContentType, "application/json".into()),
                ]),
                body: body.into_bytes(),
            },
        )
        .await
        else {
            return failed("transport-error");
        };
        let reason = reason(&answer);
        Verdict {
            status,
            reason: reason.into(),
            evict: status == 404 || matches!(reason, "UNREGISTERED" | "NOT_FOUND"),
            environment: None,
        }
    })
}
