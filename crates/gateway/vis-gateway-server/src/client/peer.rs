//! What a gateway tells about itself. A new build also reads the answer of the gateway that it
//! replaces, so these types have only the fields that each version sends.

use super::PROTOCOL;
use crate::{build_id, release_version};
use serde::Deserialize;
use std::borrow::Cow;
use vis_contract::gateway::GatewayState;

/// The answer of `/healthz`. A gateway that asks for a token does not tell its state without it.
#[derive(Deserialize)]
#[serde(untagged)]
pub(super) enum Health {
    Full(Box<Peer>),
    Public {},
}

/// The state of a gateway, from `/healthz` or `/v1/admin/status`.
#[derive(Deserialize)]
pub(super) struct Peer {
    pub status: GatewayState,
    pub pid: Option<i64>,
    pub host: String,
    pub port: u16,
    pub db: Option<String>,
    pub require_token: bool,
    /// False for a daemon that the user started.
    pub managed: bool,
    pub clients: u64,
    pub running_turns: u64,
    /// The request had the token of the gateway. Only `/healthz` tells it.
    pub secret_match: Option<bool>,
    pub protocol: Handshake,
}

#[derive(Deserialize)]
pub(super) struct Handshake {
    pub protocol: i64,
    pub min_client: i64,
    pub version: String,
    pub build: Option<String>,
}

/// The answer of `/v1/clients`.
#[derive(Deserialize)]
pub(super) struct Lease {
    pub client_id: String,
}

/// The answer of `/v1/admin/stop`.
#[derive(Deserialize)]
pub(super) struct Stopping {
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
        plural(self.clients, "client")
    }

    /// The turns that run, as `1 running turn`.
    pub(super) fn turn_count(&self) -> String {
        plural(self.running_turns, "running turn")
    }

    pub(super) fn is_idle(&self) -> bool {
        self.status == GatewayState::Running
            && self.managed
            && (self.clients, self.running_turns) == (0, 0)
    }

    /// The gateway and this client can work together.
    pub(super) fn is_compatible(&self) -> bool {
        self.protocol.protocol >= PROTOCOL && self.protocol.min_client <= PROTOCOL
    }

    /// This build is newer than the gateway, or another build of the same version.
    pub(super) fn should_upgrade(&self) -> bool {
        let peer = release(&self.protocol.version);
        if let Some((ours, peer)) = release(release_version()).zip(peer)
            && ours != peer
        {
            return ours > peer;
        }
        build_id()
            .zip(self.protocol.build.as_deref())
            .is_some_and(|(ours, peer)| ours != peer)
    }

    fn line(&self, auth: &str) -> String {
        let host = if self.host.contains(':') {
            Cow::Owned(format!("[{}]", crate::server::host_name(&self.host)))
        } else {
            Cow::Borrowed(self.host.as_str())
        };
        let pid = self.pid.map_or_else(String::new, |pid| pid.to_string());
        let build = self.protocol.build.as_ref();
        let build = build.map_or_else(String::new, |build| format!(" build={build}"));
        format!(
            "gateway running pid={pid} url=http://{host}:{} db={} clients={} running-turns={} auth={auth} version={}{build}\n",
            self.port,
            self.db.as_deref().unwrap_or_default(),
            self.clients,
            self.running_turns,
            self.protocol.version,
        )
    }

    /// When this newer build takes the place of the gateway.
    fn upgrade_note(&self) -> String {
        if self.is_idle() {
            "the next session starts on it".into()
        } else if !self.managed {
            let pid = self.pid;
            let pid = pid.map_or_else(String::new, |pid| format!(" (pid {pid})"));
            format!(
                "the running daemon is user-owned{pid} - stop and start it yourself to pick it up"
            )
        } else {
            format!(
                "it is picked up once nothing is using this one ({}, {})",
                self.client_count(),
                self.turn_count()
            )
        }
    }

    /// The text of `gateway status`.
    pub(super) fn report(&self, is_local: bool) -> String {
        let auth = if self.require_token {
            "token"
        } else {
            "loopback-disabled"
        };
        self.report_as(is_local, auth)
    }

    pub(super) fn report_local_identity(&self) -> String {
        self.report_as(true, "local-identity")
    }

    pub(super) fn report_remote_identity(&self) -> String {
        self.report_as(false, "remote-identity")
    }

    fn report_as(&self, is_local: bool, auth: &str) -> String {
        if self.status != GatewayState::Running {
            let db = self.db.as_ref();
            let db = db.map_or_else(String::new, |db| format!(" db={db}"));
            return format!("gateway stopped{db}\n");
        }
        let mut report = self.line(auth);
        let ours = build_label();
        let is_newer = release(&self.protocol.version)
            .zip(release(release_version()))
            .is_some_and(|(peer, our)| peer > our);
        if is_newer {
            report.push_str(&format!("a newer Vis is running the gateway: {} - this build is {ours} - install it here with: vis-agent update\n", self.protocol.version));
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
        let mut status = json!({"status":"running","pid":7,"host":"::1","port":7890,"db":"/v.mdb",
            "require_token":false,"managed":false,"clients":1,"running_turns":2,"later":[1],
            "protocol":{"protocol":25,"min_client":25,"version":"0.0.1","build":null}});
        let read = |status: &serde_json::Value| Peer::deserialize(status).unwrap();
        let peer = read(&status);
        assert!(peer.secret_match.is_none() && !peer.is_idle() && !peer.is_compatible());
        assert_eq!(
            peer.report(false),
            "gateway running pid=7 url=http://[::1]:7890 db=/v.mdb clients=1 running-turns=2 auth=loopback-disabled version=0.0.1\n"
        );
        status["status"] = "stopped".into();
        assert_eq!(read(&status).report(true), "gateway stopped db=/v.mdb\n");
    }
}
