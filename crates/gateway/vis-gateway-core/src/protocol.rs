use crate::{
    ApiError, Request, Response,
    contract_data::{MIN_CLIENT, MIN_GATEWAY, PROTOCOL},
};
use serde_json::{Value, json};

pub(crate) fn handshake(version: Option<&str>, build: Option<&str>, dev: bool) -> Value {
    json!({"protocol": PROTOCOL, "min_client": MIN_CLIENT, "min_gateway": MIN_GATEWAY, "version": version, "build": build, "dev": dev})
}

#[derive(Debug)]
pub struct Verdict<'a> {
    pub reason: &'static str,
    pub upgrade: Option<&'static str>,
    pub behind: Option<&'static str>,
    pub gateway_version: Option<&'a str>,
    pub client_protocol: Option<i64>,
    pub client_min_gateway: Option<i64>,
    pub client_version: Option<&'a str>,
    pub client_name: &'a str,
}

fn version_parts(value: Option<&str>) -> Option<Vec<u64>> {
    let head = value?.trim().split(['-', '+']).next()?;
    head.trim_end_matches('.')
        .split('.')
        .map(|s| {
            (!s.is_empty() && s.bytes().all(|b| b.is_ascii_digit()))
                .then(|| s.parse::<i64>().ok().map(|n| n as u64))
                .flatten()
        })
        .collect::<Option<Vec<_>>>()
        .map(|mut parts| {
            while parts.last() == Some(&0) {
                parts.pop();
            }
            parts
        })
}

impl<'a> Verdict<'a> {
    pub(crate) fn new(request: &'a Request, version: Option<&'a str>) -> Self {
        let text = |name| request.headers.get(name).filter(|v| !v.is_empty());
        let number = |name| text(name).and_then(|s| s.trim().parse::<i64>().ok());
        let client_protocol = number("x-vis-protocol");
        let client_min_gateway = number("x-vis-min-gateway-protocol").or(client_protocol);
        let client_version = text("x-vis-client-version");
        let (reason, upgrade) = match client_protocol {
            None => ("unknown", Some("client")),
            Some(pr) if pr < MIN_CLIENT => ("client-too-old", Some("client")),
            Some(_) if client_min_gateway.is_some_and(|pr| PROTOCOL < pr) => {
                ("gateway-too-old", Some("gateway"))
            }
            _ => ("ok", None),
        };
        let behind = version_parts(version)
            .zip(version_parts(client_version))
            .and_then(|(g, c)| {
                use std::cmp::Ordering::*;
                match g.cmp(&c) {
                    Greater => Some("client"),
                    Less => Some("gateway"),
                    Equal => None,
                }
            });
        Self {
            reason,
            upgrade,
            behind,
            gateway_version: version,
            client_protocol,
            client_min_gateway,
            client_version,
            client_name: text("x-vis-client").unwrap_or("client"),
        }
    }

    pub fn compatible(&self) -> bool {
        self.reason == "ok"
    }

    pub fn wire(&self) -> Value {
        json!({"is_compatible": self.compatible(), "reason": self.reason, "upgrade": self.upgrade,
               "behind": self.behind, "gateway_protocol": PROTOCOL, "gateway_min_client": MIN_CLIENT,
               "gateway_version": self.gateway_version, "client_protocol": self.client_protocol,
               "client_min_gateway": self.client_min_gateway, "client_version": self.client_version,
               "client_name": self.client_name})
    }

    pub(crate) fn refusal(&self, protocol: Value) -> Response {
        let name = self.client_name;
        let client_remedy = [
            "Update Vis on this device to the version running the gateway.",
            "Reload the app (or restart the TUI) once the update lands.",
        ];
        let (title, summary, remedy) = match self.reason {
            "client-too-old" => (
                "Update this client",
                format!(
                    "The gateway speaks protocol {PROTOCOL} and no longer serves clients below protocol {MIN_CLIENT}. This {name} speaks protocol {}.",
                    self.client_protocol.unwrap_or_default()
                ),
                client_remedy,
            ),
            "gateway-too-old" => (
                "Update the gateway",
                format!(
                    "This {name} needs gateway protocol {} or newer, but the gateway speaks protocol {PROTOCOL}.",
                    self.client_min_gateway.unwrap_or_default()
                ),
                [
                    "Update Vis on the machine hosting the gateway.",
                    "Restart it: vis-agent gateway stop && vis-agent gateway start",
                ],
            ),
            _ => (
                "Missing or invalid Vis protocol",
                format!(
                    "This {name} sent no valid X-Vis-Protocol header. The gateway speaks protocol {PROTOCOL}. In a Vis session, use the functions bound in your runtime instead of calling the gateway over HTTP."
                ),
                [
                    "Open Companion or connect with the Vis client.",
                    "For an API integration, use the Vis SDK or advertise the protocol your client implements.",
                ],
            ),
        };
        let message = format!("{title} — {summary}");
        let error = ApiError::new(426, "incompatible_protocol", "Protocol mismatch")
            .public(message)
            .extra("title", title)
            .extra("remedy", json!(remedy))
            .fields();
        let body = json!({"error": error, "protocol": protocol, "compatibility": self.wire()});
        Response::json(426, &body)
    }
}
