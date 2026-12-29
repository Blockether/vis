//! Push registry records and a local port for host storage and delivery.
mod banner;
pub use banner::{answer_banner, question_banner};

use crate::services::ApiFuture;
use serde::{Deserialize, Serialize};
use std::borrow::Cow;
use vis_contract::{
    automations::RunStatus,
    ids::SessionId,
    open::or_default,
    push::{
        ApnsEnvironment, ApnsStatus, DevicePlatform, DeviceView, FcmStatus, PushStatus,
        RelayStatus, WebPushStatus,
    },
};

#[derive(Clone, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct Device {
    pub id: String,
    pub token: Option<String>,
    pub grant: Option<String>,
    pub relay_url: Option<String>,
    /// The word of the client. [`Self::system`] reads it.
    #[serde(default, deserialize_with = "or_default")]
    pub platform: String,
    #[serde(default, deserialize_with = "or_default")]
    pub environment: ApnsEnvironment,
    #[serde(default, deserialize_with = "or_default")]
    pub client: String,
    #[serde(default, deserialize_with = "or_default")]
    pub client_version: Option<String>,
    #[serde(default, deserialize_with = "or_default")]
    pub label: Option<String>,
    #[serde(default, deserialize_with = "or_default")]
    pub bundle_id: Option<String>,
    pub registered_at: u64,
    pub last_seen: u64,
}

impl std::fmt::Debug for Device {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Device { .. }")
    }
}

pub fn mask(text: &str) -> String {
    let chars = text.chars().collect::<Vec<_>>();
    if chars.len() <= 12 {
        return "…".into();
    }
    chars
        .iter()
        .take(6)
        .chain(&['…'])
        .chain(chars.iter().skip(chars.len() - 4))
        .collect()
}

impl Device {
    /// The system of the device, or `None` for one that no push service reaches.
    pub fn system(&self) -> Option<DevicePlatform> {
        DevicePlatform::from_wire(&self.platform)
    }

    pub fn unavailable(&self) -> Verdict {
        let reason = if self.token.is_none() {
            "relay-not-configured"
        } else if self.system().is_none() {
            "unsupported-platform"
        } else {
            "not-configured"
        };
        Verdict {
            reason: reason.into(),
            ..Verdict::default()
        }
    }

    /// The device without its token and grant.
    pub fn view(&self) -> DeviceView {
        let secret = self.token.as_deref().or(self.grant.as_deref());
        DeviceView {
            token_preview: mask(secret.unwrap_or_default()),
            is_relayed: self.grant.is_some(),
            relay_url: self.relay_url.clone(),
            platform: self.platform.clone(),
            environment: self.environment.wire().to_owned(),
            client: self.client.clone(),
            client_version: self.client_version.clone(),
            label: self.label.clone(),
            bundle_id: self.bundle_id.clone(),
            registered_at: self.registered_at,
            last_seen: self.last_seen,
        }
    }
}

#[derive(Clone, Debug)]
pub struct Alert {
    pub title: String,
    pub body: String,
    pub data: AlertData,
}

/// What a device needs to open the right place for an alert.
#[derive(Clone, Debug, Serialize)]
#[serde(tag = "type")]
pub enum AlertData {
    #[serde(rename = "turn.end")]
    TurnEnd {
        session_id: String,
        turn_id: Option<String>,
        status: &'static str,
        gateway_id: String,
    },
    #[serde(rename = "view.open")]
    ViewOpen {
        session_id: String,
        view_id: Option<String>,
        gateway_id: String,
    },
    #[serde(rename = "automation.run")]
    AutomationRun {
        automation_id: String,
        run_id: String,
        status: RunStatus,
        gateway_id: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        session_id: Option<SessionId>,
    },
    #[serde(rename = "test")]
    Test,
}

impl Alert {
    pub fn thread_id(&self) -> Option<Cow<'_, str>> {
        match &self.data {
            AlertData::TurnEnd { session_id, .. } | AlertData::ViewOpen { session_id, .. } => {
                Some(session_id.into())
            }
            AlertData::AutomationRun { automation_id, .. } => {
                Some(format!("automation:{automation_id}").into())
            }
            AlertData::Test => None,
        }
    }

    pub fn collapse_id(&self) -> Option<Cow<'_, str>> {
        match &self.data {
            AlertData::ViewOpen { session_id, .. } => {
                Some(format!("{session_id}:input-view").into())
            }
            AlertData::AutomationRun { run_id, .. } => Some(format!("automation:{run_id}").into()),
            AlertData::TurnEnd { .. } | AlertData::Test => self.thread_id(),
        }
    }
}

#[derive(Clone, Debug, Default)]
pub struct Verdict {
    pub status: u16,
    /// The word of the push service, or a word of Vis when no service answered.
    pub reason: String,
    pub evict: bool,
    /// The service that took the token, when it was not the saved one.
    pub environment: Option<ApnsEnvironment>,
}

pub trait PushSender: Send + Sync {
    fn send(&self, device: Device, alert: Alert) -> ApiFuture<'_, Verdict>;
}

pub trait Devices: Send + Sync {
    fn devices(&self) -> ApiFuture<'_, Vec<Device>>;
    fn register(&self, device: Device) -> ApiFuture<'_, Device>;
    fn remove(&self, id: String) -> ApiFuture<'_, bool>;
    fn machine_order(&self, leading: String, incoming: Vec<String>) -> ApiFuture<'_, Vec<String>>;
    fn status(&self) -> ApiFuture<'_, PushStatus>;
    fn sender(&self) -> Option<&dyn PushSender> {
        None
    }
}

/// The two plaintext hosts never leave the machine. Do not accept user info,
/// fragments or a query as part of the relay base URL.
pub fn usable_relay(url: &str) -> Option<&str> {
    let url = url.trim().trim_end_matches('/');
    let (tls, route) = if let Some(s) = url.strip_prefix("https://") {
        (true, s)
    } else {
        (false, url.strip_prefix("http://")?)
    };
    if route
        .chars()
        .any(|c| c.is_control() || c.is_whitespace() || matches!(c, '?' | '#' | '\\'))
    {
        return None;
    }
    let authority = route
        .split('/')
        .next()
        .filter(|s| !s.is_empty() && !s.contains(['@', '%']))?;
    let (host, port) = if let Some(s) = authority.strip_prefix('[') {
        let (host, tail) = s.split_once(']')?;
        (
            host,
            if tail.is_empty() {
                None
            } else {
                Some(tail.strip_prefix(':')?)
            },
        )
    } else {
        authority
            .split_once(':')
            .map_or((authority, None), |(h, p)| (h, Some(p)))
    };
    if host.is_empty() || port.is_some_and(|p| p.parse::<u16>().is_err()) {
        return None;
    }
    if tls
        || host.eq_ignore_ascii_case("localhost")
        || matches!(host, "127.0.0.1" | "::1" | "0:0:0:0:0:0:0:1")
    {
        Some(url)
    } else {
        None
    }
}

/// The status of a host without push services.
pub fn unavailable() -> PushStatus {
    let names = |missing: &[&str]| missing.iter().map(|&name| name.to_owned()).collect();
    let apns = ApnsStatus {
        is_available: false,
        environment: ApnsEnvironment::Production.wire().to_owned(),
        topic: None,
        missing: names(&["key", "key_id", "team_id", "topic"]),
        key_source: "file".into(),
    };
    PushStatus {
        is_available: false,
        provider: "apns".into(),
        environment: apns.environment.clone(),
        topic: None,
        missing: apns.missing.clone(),
        apns,
        fcm: FcmStatus {
            is_available: false,
            project_id: None,
            source: None,
            missing: names(&["service_account", "client_email", "project_id"]),
        },
        web_push: WebPushStatus {
            is_available: false,
            application_server_key: None,
            subject: "mailto:vis@localhost".into(),
            source: None,
            missing: Vec::new(),
        },
        relay: RelayStatus {
            is_available: false,
            url: None,
            source: "none".into(),
            is_insecure: false,
        },
        devices: 0,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn relay_never_accepts_lookalike_loopback_or_user_info() {
        for (url, expected) in [
            (" http://[::1]:8080/ ", Some("http://[::1]:8080")),
            (
                "https://push.example.com/relay/",
                Some("https://push.example.com/relay"),
            ),
            ("http://localhost.example.com", None),
            ("http://localhost@evil.example", None),
            ("http://127.0.0.1:42@evil", None),
            ("https://token@relay.example", None),
            ("http://[::1]example", None),
        ] {
            assert_eq!(usable_relay(url), expected, "{url}");
        }
    }

    #[test]
    fn public_registry_record_does_not_copy_credentials() {
        let d = Device {
            id: "hidden id".into(),
            token: Some("token12345678suffix".into()),
            grant: Some("hidden grant".into()),
            ..Device::default()
        };
        let sent = serde_json::json!(d.view());
        assert_eq!(sent["token_preview"], "token1…ffix");
        for key in ["id", "grant", "token"] {
            assert!(sent.get(key).is_none());
        }
    }
}
