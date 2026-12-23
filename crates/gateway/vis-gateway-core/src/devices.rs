//! Push registry records and a local port for host storage and delivery.
mod banner;
pub use banner::{answer_banner, question_banner};

use crate::services::ApiFuture;
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::borrow::Cow;

#[derive(Clone, Default, PartialEq, Deserialize, Serialize)]
pub struct Device {
    pub id: String,
    pub token: Option<String>,
    pub grant: Option<String>,
    pub relay_url: Option<String>,
    pub platform: Value,
    pub environment: String,
    pub client: Value,
    pub client_version: Value,
    pub label: Value,
    pub bundle_id: Value,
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
    pub fn unavailable(&self) -> Verdict {
        let reason = if self.token.is_none() {
            "relay-not-configured"
        } else if !matches!(
            self.platform.as_str(),
            Some("ios" | "ipados" | "android" | "web")
        ) {
            "unsupported-platform"
        } else {
            "not-configured"
        };
        Verdict {
            reason: reason.into(),
            ..Verdict::default()
        }
    }

    pub fn wire(&self) -> Value {
        let preview = mask(
            self.token
                .as_deref()
                .or(self.grant.as_deref())
                .unwrap_or_default(),
        );
        json!({"token_preview":preview,"is_relayed":self.grant.is_some(), "relay_url":self.relay_url,
            "platform":self.platform,"environment":self.environment,"client":self.client,"client_version":self.client_version,
            "label":self.label,"bundle_id":self.bundle_id,"registered_at":self.registered_at,"last_seen":self.last_seen})
    }
}

#[derive(Clone, Debug)]
pub struct Alert {
    pub title: String,
    pub body: String,
    pub data: Value,
}

impl Alert {
    pub fn thread_id(&self) -> Option<Cow<'_, str>> {
        match self.data["type"].as_str()? {
            "turn.end" | "view.open" => self.data["session_id"].as_str().map(Cow::Borrowed),
            "automation.run" => self.automation_key("automation_id"),
            _ => None,
        }
    }

    pub fn collapse_id(&self) -> Option<Cow<'_, str>> {
        match self.data["type"].as_str()? {
            "view.open" => Some(format!("{}:input-view", self.data["session_id"].as_str()?).into()),
            "automation.run" => self.automation_key("run_id"),
            _ => self.thread_id(),
        }
    }

    fn automation_key(&self, key: &str) -> Option<Cow<'_, str>> {
        Some(format!("automation:{}", self.data[key].as_str()?).into())
    }
}

#[derive(Clone, Debug, Default)]
pub struct Verdict {
    pub status: u16,
    pub reason: String,
    pub evict: bool,
    pub environment: Option<String>,
}

pub trait PushSender: Send + Sync {
    fn send(&self, device: Device, alert: Alert) -> ApiFuture<'_, Verdict>;
}

pub trait Devices: Send + Sync {
    fn devices(&self) -> ApiFuture<'_, Vec<Device>>;
    fn register(&self, device: Device) -> ApiFuture<'_, Device>;
    fn remove(&self, id: String) -> ApiFuture<'_, bool>;
    fn machine_order(&self, leading: String, incoming: Vec<String>) -> ApiFuture<'_, Vec<String>>;
    fn status(&self) -> ApiFuture<'_, Value>;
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

pub fn unavailable() -> Value {
    json!({"is_available":false,"provider":"apns","environment":"production","topic":null,
        "missing":["key","key_id","team_id","topic"],
        "apns":{"is_available":false,"environment":"production","topic":null,"missing":["key","key_id","team_id","topic"],"key_source":"file"},
        "fcm":{"is_available":false,"project_id":null,"source":null,"missing":["service_account","client_email","project_id"]},
        "web_push":{"is_available":false,"application_server_key":null,"subject":"mailto:vis@localhost","source":null,"missing":[]},
        "relay":{"is_available":false,"url":null,"source":"none","is_insecure":false},"devices":0})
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
        assert_eq!(d.wire()["token_preview"], "token1…ffix");
        for key in ["id", "grant", "token"] {
            assert!(d.wire().get(key).is_none());
        }
    }
}
