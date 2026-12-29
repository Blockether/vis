//! Deliver an Apple alert over HTTP/2 using a cached ES256 provider token.
use super::{failed, mobile};
use ring::{rand, signature::EcdsaKeyPair};
use serde::{Deserialize, Serialize};
use std::{
    borrow::Cow,
    fs,
    path::{Path, PathBuf},
};
use vis_contract::{
    env::Var,
    foreign,
    push::{ApnsEnvironment, ApnsStatus, PushSetting, PushSource},
};
use vis_gateway_core::devices::{Alert, AlertData, Device, Verdict, usable_relay};
use vis_llm::native::NativeHttp;
use vis_llm_providers::ports::{BoxFuture, Header, Headers, HttpRequest, Method};

/// `apns.json`. An environment variable goes before its key.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Settings {
    #[serde(deserialize_with = "foreign::trimmed")]
    key_id: Option<String>,
    #[serde(deserialize_with = "foreign::trimmed")]
    key_path: Option<String>,
    #[serde(deserialize_with = "foreign::trimmed")]
    team_id: Option<String>,
    #[serde(deserialize_with = "foreign::trimmed")]
    topic: Option<String>,
    #[serde(deserialize_with = "foreign::trimmed")]
    environment: Option<String>,
}

/// The answer of Apple. It is empty when Apple took the alert.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Answer {
    #[serde(deserialize_with = "foreign::filled")]
    reason: Option<String>,
}

/// The data of the alert is beside `aps`.
#[derive(Serialize)]
struct Push<'a> {
    #[serde(flatten)]
    data: &'a AlertData,
    aps: Aps<'a>,
}

#[derive(Serialize)]
#[serde(rename_all = "kebab-case")]
struct Aps<'a> {
    alert: Banner<'a>,
    sound: &'static str,
    interruption_level: &'static str,
    mutable_content: u8,
    #[serde(skip_serializing_if = "Option::is_none")]
    thread_id: Option<Cow<'a, str>>,
}

#[derive(Serialize)]
struct Banner<'a> {
    title: &'a str,
    body: &'a str,
}

impl<'a> Push<'a> {
    fn new(alert: &'a Alert) -> Self {
        Self {
            data: &alert.data,
            aps: Aps {
                alert: Banner {
                    title: &alert.title,
                    body: &alert.body,
                },
                sound: "default",
                interruption_level: "active",
                mutable_content: 1,
                thread_id: alert.thread_id(),
            },
        }
    }
}

struct Config {
    path: Option<PathBuf>,
    kid: Option<String>,
    team: Option<String>,
    topic: Option<String>,
    environment: ApnsEnvironment,
}

impl Config {
    fn read(home: &Path) -> Self {
        let dir = home.join("apns");
        let side = fs::read(dir.join("apns.json")).unwrap_or_default();
        let side: Settings = mobile::known(&side);
        let discovered = mobile::discover(&dir, "p8");
        let setting = |var: Var, side| var.text().or(side);
        let kid = setting(Var::VisApnsKeyId, side.key_id).or_else(|| {
            let stem = discovered.as_ref()?.file_stem()?.to_str()?;
            let (prefix, id) = stem.split_once('_')?;
            (prefix.eq_ignore_ascii_case("AuthKey") && !id.is_empty()).then(|| id.to_owned())
        });
        Self {
            path: setting(Var::VisApnsKeyPath, side.key_path)
                .map(PathBuf::from)
                .or(discovered),
            kid,
            team: setting(Var::VisApnsTeamId, side.team_id),
            topic: setting(Var::VisApnsTopic, side.topic),
            environment: ApnsEnvironment::read(
                setting(Var::VisApnsEnv, side.environment).as_deref(),
            ),
        }
    }

    fn missing(&self) -> Vec<PushSetting> {
        [
            (
                !self.path.as_ref().is_some_and(|p| p.is_file()),
                PushSetting::Key,
            ),
            (self.kid.is_none(), PushSetting::KeyId),
            (self.team.is_none(), PushSetting::TeamId),
            (self.topic.is_none(), PushSetting::Topic),
        ]
        .into_iter()
        .filter(|(absent, _)| *absent)
        .map(|(_, setting)| setting)
        .collect()
    }
}

pub(crate) fn status(home: &Path) -> ApnsStatus {
    let config = Config::read(home);
    let missing = config.missing();
    ApnsStatus {
        is_available: missing.is_empty(),
        environment: config.environment,
        topic: config.topic,
        missing,
        key_source: PushSource::File,
    }
}

#[derive(Serialize)]
struct Claims<'a> {
    iss: &'a str,
    iat: u64,
}

fn provider(config: &Config, cache: &mobile::Token) -> Option<String> {
    let pem = fs::read_to_string(config.path.as_ref()?).ok()?;
    let kid = config.kid.as_deref()?;
    let team = config.team.as_deref()?;
    let stamp = mobile::stamp(&[&pem, kid, team]);
    if let Some(token) = cache.get(stamp) {
        return Some(token);
    }
    let rng = rand::SystemRandom::new();
    let key = EcdsaKeyPair::from_pkcs8(mobile::ES256, &mobile::pem(&pem)?, &rng).ok()?;
    let token = mobile::jwt(
        &rng,
        &mobile::JwtHeader {
            alg: "ES256",
            kid: Some(kid),
            typ: None,
        },
        &Claims {
            iss: team,
            iat: mobile::now(),
        },
        mobile::JwtKey::Es256(&key),
    )?;
    cache.put(stamp, 2700, &token);
    Some(token)
}

fn verdict(status: u16, body: &[u8]) -> Verdict {
    let answer: Answer = mobile::known(body);
    let reason = match answer.reason.as_deref().unwrap_or_default() {
        code @ (""
        | "BadDeviceToken"
        | "BadEnvironmentKeyInToken"
        | "Unregistered"
        | "DeviceTokenNotForTopic"
        | "BadTopic"
        | "ExpiredProviderToken"
        | "InvalidProviderToken"
        | "TopicDisallowed"
        | "TooManyRequests"
        | "PayloadTooLarge"
        | "ServiceUnavailable"
        | "Shutdown"
        | "InternalServerError") => code,
        _ => "apns-error",
    };
    Verdict {
        status,
        reason: reason.into(),
        evict: matches!(
            reason,
            "BadDeviceToken" | "Unregistered" | "DeviceTokenNotForTopic"
        ),
        environment: None,
    }
}

pub(super) fn send<'a>(
    http: &'a NativeHttp,
    home: &'a Path,
    cache: &'a mobile::Token,
    device: &'a Device,
    alert: &'a Alert,
) -> BoxFuture<'a, Verdict> {
    Box::pin(async move {
        let config = Config::read(home);
        let Some(topic) = config.topic.as_deref() else {
            return failed("not-configured");
        };
        let Some(jwt) = provider(&config, cache) else {
            return failed("not-configured");
        };
        let Some(token) = device.token.as_deref().filter(|s| {
            !s.is_empty()
                && s.bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'-' || b == b'_')
        }) else {
            return failed("invalid-device-token");
        };
        let mut headers = Headers::from([
            (Header::Authorization, format!("bearer {jwt}").into()),
            (Header::ApnsTopic, topic.to_owned().into()),
            (Header::ApnsPushType, "alert".into()),
            (Header::ApnsPriority, "10".into()),
            (Header::ContentType, "application/json".into()),
        ]);
        if let Some(collapse) = alert.collapse_id() {
            let mut end = collapse.len().min(64);
            while !collapse.is_char_boundary(end) {
                end -= 1;
            }
            let collapse = collapse.get(..end).unwrap_or_default();
            headers.insert(Header::ApnsCollapseId, collapse.to_owned());
        }
        let body = crate::json_text(&Push::new(alert)).into_bytes();
        let mut environment = device.environment;
        loop {
            let (var, host) = match environment {
                ApnsEnvironment::Sandbox => (
                    Var::VisApnsSandboxEndpoint,
                    "https://api.sandbox.push.apple.com",
                ),
                ApnsEnvironment::Production => (Var::VisApnsEndpoint, "https://api.push.apple.com"),
            };
            let base = var.text();
            let url = base.as_deref().and_then(usable_relay).unwrap_or(host);
            let request = HttpRequest {
                method: Method::Post,
                url: format!("{url}/3/device/{token}"),
                headers: headers.clone(),
                body: body.clone(),
            };
            let Ok((status, bytes)) = http.bounded_h2_post(request).await else {
                return failed("transport-error");
            };
            let mut result = verdict(status, &bytes);
            if matches!(
                result.reason.as_str(),
                "BadDeviceToken" | "BadEnvironmentKeyInToken"
            ) && environment == device.environment
            {
                environment = environment.other();
            } else {
                if status == 200 && environment != device.environment {
                    result.environment = Some(environment);
                }
                return result;
            }
        }
    })
}
