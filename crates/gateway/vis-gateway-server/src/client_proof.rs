//! Host only. Keep one pending challenge per exchange. Never persist or
//! reconstruct it from a response. Restart cancels all pending exchanges.
#![cfg(any(target_os = "macos", target_os = "linux"))]
pub mod authority;
pub mod credentials;
pub mod enrollment;
pub mod invitation;
pub(crate) mod portal;
pub mod roster;
pub mod session;
pub(crate) mod site;
pub mod sse;
#[cfg(any(target_arch = "aarch64", target_arch = "x86_64"))]
pub mod worker;
use std::time::{Duration, Instant, SystemTime};
use vis_crypto::{
    IdentityId,
    genesis::{
        Kind,
        history::{History, Journal},
    },
    jws::{Context, Invalid, Purpose},
};

const LIFETIME: Duration = Duration::from_secs(60);

#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Action {
    Enroll,
    Authenticate,
}

/// The host supplies its pinned gateway ID and intended action, not the peer.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Audience {
    pub gateway: IdentityId,
    pub action: Action,
}

struct Pending {
    audience: Audience,
    client: IdentityId,
    epoch: u64,
    started: Instant,
    issued: SystemTime,
    document: Vec<u8>,
}

pub struct Challenge(Option<Pending>);

impl std::fmt::Debug for Challenge {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Challenge(..)")
    }
}

#[derive(serde::Serialize)]
#[serde(rename_all = "lowercase")]
enum Terms {
    Credential(credentials::Terms),
    Enrollment(enrollment::Terms),
    // Flattened between client and epoch in the signed document.
    #[serde(rename = "client_invitation")]
    Invitation(invitation::Terms),
}

impl Challenge {
    pub fn issue(
        audience: Audience,
        client: &History,
        journal: &impl Journal,
    ) -> Result<Self, Invalid> {
        Self::issue_bound(audience, client, journal, None)
    }

    fn issue_bound(
        audience: Audience,
        client: &History,
        journal: &impl Journal,
        terms: Option<Terms>,
    ) -> Result<Self, Invalid> {
        #[derive(serde::Serialize)]
        struct Body<'a> {
            action: Action,
            client: &'a [u8; 32],
            #[serde(flatten)]
            terms: Option<Terms>,
            epoch: u64,
            expires_at: u64,
            gateway: &'a [u8; 32],
            issued_at: u64,
            nonce: [u8; 32],
        }
        if client.kind() != Kind::Client || client.id() == audience.gateway {
            return Err(Invalid);
        }
        let (epoch, _) = client.active(journal).ok_or(Invalid)?;
        let mut nonce = [0; 32];
        getrandom::fill(&mut nonce).map_err(|_| Invalid)?;
        let started = Instant::now();
        let issued = SystemTime::now();
        let expires = issued.checked_add(LIFETIME).ok_or(Invalid)?;
        let document = serde_json::to_vec(&Body {
            action: audience.action,
            client: client.id().as_bytes(),
            terms,
            epoch,
            expires_at: millis(expires)?,
            gateway: audience.gateway.as_bytes(),
            issued_at: millis(issued)?,
            nonce,
        })
        .map_err(|_| Invalid)?;
        Ok(Self(Some(Pending {
            audience,
            client: client.id(),
            epoch,
            started,
            issued,
            document,
        })))
    }

    /// Sign these exact bytes with ClientProof and the named client epoch.
    pub fn document(&self) -> Option<&[u8]> {
        self.0.as_ref().map(|pending| pending.document.as_slice())
    }

    /// Consume even on failure. Serialize with journal changes through use.
    /// Success proves key possession only. It grants no rights or session.
    pub fn verify(
        &mut self,
        expected: Audience,
        client: &History,
        journal: &impl Journal,
        proof: &[u8],
    ) -> Result<(), Invalid> {
        let checked = self.check(expected, client, journal, proof);
        self.0 = None;
        checked
    }

    /// The same check. It consumes nothing.
    fn check(
        &self,
        expected: Audience,
        client: &History,
        journal: &impl Journal,
        proof: &[u8],
    ) -> Result<(), Invalid> {
        let pending = self.0.as_ref().ok_or(Invalid)?;
        if expected != pending.audience
            || client.kind() != Kind::Client
            || client.id() != pending.client
        {
            return Err(Invalid);
        }
        let (epoch, keys) = client.active(journal).ok_or(Invalid)?;
        if epoch != pending.epoch {
            return Err(Invalid);
        }
        let context = Context {
            signer: pending.client,
            epoch,
            purpose: Purpose::ClientProof,
        };
        keys.verify(context, &pending.document, proof)?;
        pending.fresh(Instant::now(), SystemTime::now())
    }
}

fn millis(time: SystemTime) -> Result<u64, Invalid> {
    let value = time
        .duration_since(SystemTime::UNIX_EPOCH)
        .map_err(|_| Invalid)?
        .as_millis();
    u64::try_from(value).map_err(|_| Invalid)
}

impl Pending {
    fn fresh(&self, now: Instant, wall: SystemTime) -> Result<(), Invalid> {
        Self::check_window(self.started, self.issued, now, wall)
    }

    fn check_window(
        started: Instant,
        issued: SystemTime,
        now: Instant,
        wall: SystemTime,
    ) -> Result<(), Invalid> {
        if now.checked_duration_since(started).ok_or(Invalid)? >= LIFETIME
            || wall < issued
            || millis(wall)? >= millis(issued.checked_add(LIFETIME).ok_or(Invalid)?)?
        {
            return Err(Invalid);
        }
        Ok(())
    }
}

#[cfg(test)]
pub(crate) mod tests;
