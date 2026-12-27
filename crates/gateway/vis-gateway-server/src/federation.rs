//! Local routing hints. No network, discovery, or profile access.

use std::net::{Ipv4Addr, Ipv6Addr, SocketAddr};
use vis_crypto::{
    IdentityId,
    genesis::{
        Kind,
        history::{History, Journal},
    },
    jws::PublicPair,
};

#[cfg(test)]
mod tests;

#[cfg_attr(test, derive(Debug, PartialEq, Eq))]
pub(crate) enum Endpoint {
    Ip(SocketAddr),
    Dns { absolute_name: String, port: u16 },
}

// Deliberately not a URL: it cannot carry credentials, a path, a query, or
// a transport selector. No trimming, decoding, or browser URL normalization.
impl Endpoint {
    fn parse(input: &str) -> Option<Self> {
        if input.len() > 260 {
            return None;
        }
        let (host, port) = input.rsplit_once(':')?;
        if !port.bytes().all(|byte| byte.is_ascii_digit()) {
            return None;
        }
        let port = port.parse::<u16>().ok().filter(|&port| port != 0)?;
        if let Ok(ip) = host.parse::<Ipv4Addr>() {
            return Some(Self::Ip(SocketAddr::from((ip, port))));
        }
        if let Some(inner) = host
            .strip_prefix('[')
            .and_then(|host| host.strip_suffix(']'))
        {
            return Some(Self::Ip(SocketAddr::from((
                inner.parse::<Ipv6Addr>().ok()?,
                port,
            ))));
        }
        let name = host.strip_suffix('.').unwrap_or(host);
        // Never reinterpret malformed IPv4 or legacy numeric literals as DNS.
        let last = name.rsplit('.').next()?;
        if name.len() > 253 || !last.starts_with(|c: char| c.is_ascii_alphabetic()) {
            return None;
        }
        for label in name.split('.') {
            if label.is_empty()
                || label.len() > 63
                || label.starts_with('-')
                || label.ends_with('-')
                || !label
                    .bytes()
                    .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-')
            {
                return None;
            }
        }
        // No resolver search suffixes. The transport must use the absolute name for lookup.
        Some(Self::Dns {
            absolute_name: format!("{}.", name.to_ascii_lowercase()),
            port,
        })
    }
}

#[derive(Debug, PartialEq, Eq)]
pub(crate) enum RouteError {
    InvalidEndpoint,
    UnavailableAuthority,
}

/// The peer pin comes from local trust, never the address or a response from it.
/// Do not populate this record from a profile, referral, redirect or peer payload.
pub(crate) struct PeerRoute {
    pin: IdentityId,
    endpoint: Endpoint,
}

pub(crate) struct DialPlan<'a> {
    pub(crate) endpoint: &'a Endpoint,
    /// Expected stable ID, regardless of where DNS or the address leads.
    pub(crate) peer: IdentityId,
    pub(crate) epoch: u64,
    pub(crate) keys: &'a PublicPair,
}

impl PeerRoute {
    /// Only call with a locally approved pin and address.
    pub(crate) fn new(pin: IdentityId, address: &str) -> Result<Self, RouteError> {
        let endpoint = Endpoint::parse(address).ok_or(RouteError::InvalidEndpoint)?;
        Ok(Self { pin, endpoint })
    }

    /// Only local policy may replace the hint; replacing it cannot re-pair.
    pub(crate) fn replace_endpoint(&mut self, address: &str) -> Result<(), RouteError> {
        self.endpoint = Endpoint::parse(address).ok_or(RouteError::InvalidEndpoint)?;
        Ok(())
    }

    /// A snapshot for dialing, not channel authentication. FED-03 must prove
    /// possession against the pinned authority before disclosure, then recheck
    /// under the host's route/history synchronization before using the channel.
    pub(crate) fn resolve<'a>(
        &'a self,
        history: &'a History,
        journal: &impl Journal,
    ) -> Result<DialPlan<'a>, RouteError> {
        if history.kind() != Kind::Gateway || history.id() != self.pin {
            return Err(RouteError::UnavailableAuthority);
        }
        let (epoch, keys) = history
            .active(journal)
            .ok_or(RouteError::UnavailableAuthority)?;
        Ok(DialPlan {
            endpoint: &self.endpoint,
            peer: self.pin,
            epoch,
            keys,
        })
    }
}
