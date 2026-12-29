use crate::{
    Header, Request, Response,
    contract_data::{MIN_CLIENT, PROTOCOL},
};
use std::cmp::Ordering;
use vis_contract::gateway::{
    IncompatibleProtocol, ProtocolCompatibility, ProtocolInfo, ProtocolMismatch,
    ProtocolMismatchType, ProtocolSide, ProtocolVerdict,
};

#[derive(Debug)]
pub struct Verdict<'a> {
    pub reason: ProtocolVerdict,
    pub upgrade: Option<ProtocolSide>,
    pub behind: Option<ProtocolSide>,
    pub gateway_version: Option<&'a str>,
    pub client_protocol: Option<i64>,
    pub client_min_gateway: Option<i64>,
    pub client_version: Option<&'a str>,
    pub client_name: &'a str,
}

/// The numbers of a release version, for example `1.2.0-rc.1`: 1, 2 and 0.
fn version_parts(value: Option<&str>) -> Option<impl Iterator<Item = u64> + '_> {
    let head = value?.trim().split(['-', '+']).next()?;
    let parts = || {
        head.trim_end_matches('.').split('.').map(|part| {
            let is_number = !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit());
            let number = part.parse::<i64>().ok().filter(|_| is_number)?;
            u64::try_from(number).ok()
        })
    };
    // Each part must be a number, not only those that decide.
    parts()
        .all(|part| part.is_some())
        .then(|| parts().flatten())
}

/// A missing part counts as 0.
fn compare_versions(
    mut left: impl Iterator<Item = u64>,
    mut right: impl Iterator<Item = u64>,
) -> Ordering {
    loop {
        let (a, b) = (left.next(), right.next());
        if a.is_none() && b.is_none() {
            return Ordering::Equal;
        }
        let order = a.unwrap_or_default().cmp(&b.unwrap_or_default());
        if order.is_ne() {
            return order;
        }
    }
}

impl<'a> Verdict<'a> {
    pub(crate) fn new(request: &'a Request, version: Option<&'a str>) -> Self {
        let text = |name| request.headers.get(name).filter(|v| !v.is_empty());
        let number = |name| text(name).and_then(|s| s.trim().parse::<i64>().ok());
        let client_protocol = number(Header::Protocol);
        let client_min_gateway = number(Header::MinGateway).or(client_protocol);
        let client_version = text(Header::ClientVersion);
        let (reason, upgrade) = match client_protocol {
            None => (ProtocolVerdict::Unknown, Some(ProtocolSide::Client)),
            Some(pr) if pr < MIN_CLIENT => {
                (ProtocolVerdict::ClientTooOld, Some(ProtocolSide::Client))
            }
            Some(_) if client_min_gateway.is_some_and(|pr| PROTOCOL < pr) => {
                (ProtocolVerdict::GatewayTooOld, Some(ProtocolSide::Gateway))
            }
            _ => (ProtocolVerdict::Ok, None),
        };
        let behind = version_parts(version)
            .zip(version_parts(client_version))
            .and_then(
                |(gateway, client)| match compare_versions(gateway, client) {
                    Ordering::Greater => Some(ProtocolSide::Client),
                    Ordering::Less => Some(ProtocolSide::Gateway),
                    Ordering::Equal => None,
                },
            );
        Self {
            reason,
            upgrade,
            behind,
            gateway_version: version,
            client_protocol,
            client_min_gateway,
            client_version,
            client_name: text(Header::ClientName).unwrap_or("client"),
        }
    }

    pub fn compatible(&self) -> bool {
        self.reason == ProtocolVerdict::Ok
    }

    pub fn wire(&self) -> ProtocolCompatibility {
        ProtocolCompatibility {
            behind: self.behind,
            client_min_gateway: self.client_min_gateway,
            client_name: self.client_name.into(),
            client_protocol: self.client_protocol,
            client_version: self.client_version.map(Into::into),
            gateway_min_client: MIN_CLIENT,
            gateway_protocol: PROTOCOL,
            gateway_version: self.gateway_version.unwrap_or_default().into(),
            is_compatible: self.compatible(),
            reason: self.reason,
            upgrade: self.upgrade,
        }
    }

    pub(crate) fn refusal(&self, protocol: ProtocolInfo) -> Response {
        let name = self.client_name;
        let client_remedy = [
            "Update Vis on this device to the version running the gateway.",
            "Reload the app (or restart the TUI) once the update lands.",
        ];
        let (title, summary, remedy) = match self.reason {
            ProtocolVerdict::ClientTooOld => (
                "Update this client",
                format!(
                    "The gateway speaks protocol {PROTOCOL} and no longer serves clients below protocol {MIN_CLIENT}. This {name} speaks protocol {}.",
                    self.client_protocol.unwrap_or_default()
                ),
                client_remedy,
            ),
            ProtocolVerdict::GatewayTooOld => (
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
            ProtocolVerdict::Ok | ProtocolVerdict::Unknown => (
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
        let refusal = IncompatibleProtocol {
            error: ProtocolMismatch {
                r#type: ProtocolMismatchType::IncompatibleProtocol,
                message: format!("{title} — {summary}"),
                is_public: true,
                title: title.into(),
                remedy: remedy.map(Into::into).into(),
            },
            protocol,
            compatibility: self.wire(),
        };
        Response::json(426, &refusal)
    }
}
