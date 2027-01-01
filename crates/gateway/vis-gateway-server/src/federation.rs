//! Local routing hints. No network, discovery, or profile access.

use crate::endpoint::Endpoint;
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
