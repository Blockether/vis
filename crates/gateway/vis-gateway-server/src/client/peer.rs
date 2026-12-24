//! What a gateway tells about itself. It can be older or newer than this client, so a field that
//! does not fit reads as absent.

use super::PROTOCOL;
use crate::{build_id, release_version};
use serde::Deserialize;
use vis_contract::open::or_default;

/// The answer of `/healthz` and of `/v1/admin/status`.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Peer {
    #[serde(deserialize_with = "or_default")]
    pub status: String,
    #[serde(deserialize_with = "or_default")]
    pub pid: Option<i64>,
    #[serde(deserialize_with = "or_default")]
    pub host: Option<String>,
    #[serde(deserialize_with = "or_default")]
    pub port: Option<u16>,
    #[serde(deserialize_with = "or_default")]
    pub db: Option<String>,
    #[serde(deserialize_with = "or_default")]
    pub require_token: bool,
    /// False for a daemon that the user started.
    #[serde(deserialize_with = "or_default")]
    pub managed: Option<bool>,
    #[serde(deserialize_with = "or_default")]
    pub clients: Option<u64>,
    #[serde(deserialize_with = "or_default")]
    pub running_turns: Option<u64>,
    /// The request had the token of the gateway.
    #[serde(deserialize_with = "or_default")]
    pub secret_match: bool,
    #[serde(deserialize_with = "or_default")]
    pub protocol: Handshake,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Handshake {
    #[serde(deserialize_with = "or_default")]
    pub protocol: Option<i64>,
    #[serde(deserialize_with = "or_default")]
    pub min_client: Option<i64>,
    #[serde(deserialize_with = "or_default")]
    pub version: Option<String>,
    #[serde(deserialize_with = "or_default")]
    pub build: Option<String>,
}

/// The answer of `/v1/clients`.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Lease {
    #[serde(deserialize_with = "or_default")]
    pub client_id: String,
}

/// The answer of `/v1/admin/stop`.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(super) struct Stopping {
    #[serde(deserialize_with = "or_default")]
    pub stopping: bool,
}

/// The numbers of a version such as `1.2.0-rc1`, without zeros at the end.
pub(super) fn release(version: &str) -> Option<Vec<i64>> {
    let head = version.trim().split(['-', '+']).next()?;
    let mut parts: Vec<_> = head
        .split('.')
        .map(|part| {
            let is_number = !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit());
            is_number.then(|| part.parse::<i64>().ok()).flatten()
        })
        .collect::<Option<_>>()?;
    while parts.last() == Some(&0) {
        parts.pop();
    }
    Some(parts)
}

pub(super) fn plural(n: u64, unit: &str) -> String {
    format!("{n} {unit}{}", if n == 1 { "" } else { "s" })
}

fn printed(number: Option<impl ToString>) -> String {
    number.map_or_else(String::new, |number| number.to_string())
}

/// This build as people read it.
pub(super) fn build_label() -> String {
    let version = release_version();
    match build_id() {
        Some(build) if version == "dev" => format!("{version} ({build})"),
        _ => version.into(),
    }
}

impl Peer {
    /// The clients, as `2 clients`.
    pub(super) fn client_count(&self) -> String {
        plural(self.clients.unwrap_or(0), "client")
    }

    /// The turns that run, as `1 running turn`.
    pub(super) fn turn_count(&self) -> String {
        plural(self.running_turns.unwrap_or(0), "running turn")
    }

    pub(super) fn is_idle(&self) -> bool {
        self.status == "running"
            && self.managed == Some(true)
            && (self.clients, self.running_turns) == (Some(0), Some(0))
    }

    /// The gateway and this client can work together.
    pub(super) fn is_compatible(&self) -> bool {
        self.protocol.protocol.is_some_and(|n| n >= PROTOCOL)
            && self.protocol.min_client.is_some_and(|n| n <= PROTOCOL)
    }

    /// This build is newer than the gateway, or another build of the same version.
    pub(super) fn should_upgrade(&self) -> bool {
        let peer = self.protocol.version.as_deref().and_then(release);
        if let Some((ours, peer)) = release(release_version()).zip(peer)
            && ours != peer
        {
            return ours > peer;
        }
        build_id()
            .zip(self.protocol.build.as_deref())
            .is_some_and(|(ours, peer)| ours != peer)
    }

    fn version(&self) -> &str {
        self.protocol.version.as_deref().unwrap_or("unknown")
    }

    fn line(&self) -> String {
        let host = self.host.as_deref().unwrap_or_default();
        let host = if host.contains(':') {
            format!("[{}]", crate::server::host_name(host))
        } else {
            host.into()
        };
        let auth = if self.require_token {
            "token"
        } else {
            "loopback-disabled"
        };
        let build = self.protocol.build.as_ref();
        let build = build.map_or_else(String::new, |build| format!(" build={build}"));
        format!(
            "gateway running pid={} url=http://{host}:{} db={} clients={} running-turns={} auth={auth} version={}{build}\n",
            printed(self.pid),
            printed(self.port),
            self.db.as_deref().unwrap_or_default(),
            printed(self.clients),
            printed(self.running_turns),
            self.version(),
        )
    }

    /// When this newer build takes the place of the gateway.
    fn upgrade_note(&self) -> String {
        if self.is_idle() {
            "the next session starts on it".into()
        } else if self.managed == Some(false) {
            let pid = self.pid;
            let pid = pid.map_or_else(String::new, |pid| format!(" (pid {pid})"));
            format!(
                "the running daemon is user-owned{pid} - stop and start it yourself to pick it up"
            )
        } else if self.clients.is_some() && self.running_turns.is_some() {
            format!(
                "it is picked up once nothing is using this one ({}, {})",
                self.client_count(),
                self.turn_count()
            )
        } else {
            "it is picked up once this one is no longer in use".into()
        }
    }

    /// The text of `gateway status`.
    pub(super) fn report(&self, is_local: bool) -> String {
        if self.status != "running" {
            let db = self.db.as_ref();
            let db = db.map_or_else(String::new, |db| format!(" db={db}"));
            return format!("gateway stopped{db}\n");
        }
        let mut report = self.line();
        let ours = build_label();
        let is_newer = release(self.version())
            .zip(release(release_version()))
            .is_some_and(|(peer, our)| peer > our);
        if is_newer {
            report.push_str(&format!("a newer Vis is running the gateway: {} - this build is {ours} - install it here with: vis-agent update\n", self.version()));
        } else if is_local && self.should_upgrade() {
            report.push_str(&format!("this build is {ours} - {}\n", self.upgrade_note()));
        }
        report
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn release_order_matches_numeric_dotted_segments() {
        assert_eq!(release(" 0.2-rc1 "), release("0.2.0+build"));
        assert!(release("0.1.10") > release("0.1.9"));
        assert!(release("dev").is_none());
        assert!(release("0..2").is_none());
    }

    #[test]
    fn a_status_of_another_version_still_reads() {
        let status = json!({"status":"running","pid":7,"host":"::1","port":7890,"db":"/v.mdb",
            "managed":"yes","clients":1,"running_turns":null,"secret_match":"true",
            "protocol":{"protocol":25,"version":"0.0.1","build":3}});
        let peer: Peer = serde_json::from_value(status).unwrap();
        assert_eq!((peer.managed, peer.secret_match), (None, false));
        assert!(!peer.is_idle() && !peer.is_compatible());
        assert_eq!(
            peer.line(),
            "gateway running pid=7 url=http://[::1]:7890 db=/v.mdb clients=1 running-turns= auth=loopback-disabled version=0.0.1\n"
        );
        let stopped: Peer = serde_json::from_value(json!({"db":"/v.mdb"})).unwrap();
        assert_eq!(stopped.report(true), "gateway stopped db=/v.mdb\n");
    }
}
