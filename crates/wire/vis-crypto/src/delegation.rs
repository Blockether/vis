//! One signed grant at the genesis key epoch. The caller pins the parties and
//! exact terms independently. A checked link is not an authorization decision:
//! trust the root, check the full chain and refresh revocation and key state.
mod policy;

use crate::IdentityId;
use crate::genesis::{Genesis, Kind};
use crate::jws::{Context, Invalid, Purpose, SigningPair};
use base64ct::{Base64UrlUnpadded as Url, Encoding};
use serde::Serialize;
use sha2::{Digest, Sha256};

/// One exact resource/action pair. No wildcard or prefix matching.
#[derive(Clone, Copy, Debug)]
pub struct Right<'a> {
    pub resource: [u8; 32],
    pub action: &'a str,
    pub delegable: bool,
}

impl Right<'_> {
    fn key(&self) -> (&[u8; 32], &str) {
        (&self.resource, self.action)
    }
}

fn validate_rights(rights: &[Right<'_>]) -> Result<(), Invalid> {
    if !(1..=128).contains(&rights.len()) {
        return Err(Invalid);
    }
    let mut previous = None;
    for right in rights {
        if !(1..=64).contains(&right.action.len())
            || !right.action.bytes().all(|b| {
                b.is_ascii_lowercase() || b.is_ascii_digit() || matches!(b, b'-' | b'.' | b'_')
            })
            || previous.is_some_and(|key| key >= right.key())
        {
            return Err(Invalid);
        }
        previous = Some(right.key());
    }
    Ok(())
}

#[derive(Clone, Copy, Debug)]
pub struct Grant<'a> {
    pub issuer: &'a Genesis,
    pub subject: &'a Genesis,
    pub audience: &'a Genesis,
    /// A fresh value per issuance, retained for retries.
    pub nonce: [u8; 32],
    pub issued_at: u64,
    pub expires_at: u64,
    /// Remaining hops, not counting this grant.
    pub depth: u8,
    /// Sorted by raw resource bytes then ASCII action, without duplicates.
    pub rights: &'a [Right<'a>],
}

/// Signature-checked terms and digest of the canonical body, not the JWS.
#[derive(Debug)]
pub struct Checked<'a> {
    grant: Grant<'a>,
    id: [u8; 32],
}

impl Checked<'_> {
    pub fn id(&self) -> &[u8; 32] {
        &self.id
    }

    /// Stable IDs of the issuer, subject and enforcing gateway, in that order.
    pub fn parties(&self) -> [IdentityId; 3] {
        [
            self.grant.issuer.id(),
            self.grant.subject.id(),
            self.grant.audience.id(),
        ]
    }
}

/// Permanent issuer denial or a single admission challenge answered by the gateway.
/// The trusted gateway must synchronize revocations and key state before signing
/// a live response. This type does not establish that trust or transport.
#[derive(Clone, Copy, Debug)]
pub enum Status {
    Revoked,
    Live {
        challenge: [u8; 32],
        observed_at: u64,
    },
}

impl Checked<'_> {
    fn authority(&self, status: Status) -> &Genesis {
        match status {
            Status::Revoked => self.grant.issuer,
            Status::Live { .. } => self.grant.audience,
        }
    }

    fn status_document(&self, status: Status) -> Result<(Context, Vec<u8>), Invalid> {
        let grant = Url::encode_string(&self.id);
        let (purpose, body) = match status {
            Status::Revoked => (Purpose::Revocation, serde_json::to_vec(&Revoked { grant })),
            Status::Live {
                challenge,
                observed_at,
            } => {
                if !policy::active(self.grant.issued_at, self.grant.expires_at, observed_at) {
                    return Err(Invalid);
                }
                (
                    Purpose::GrantStatus,
                    serde_json::to_vec(&Live {
                        challenge: Url::encode_string(&challenge),
                        grant,
                        observed_at,
                    }),
                )
            }
        };
        let context = Context {
            purpose,
            signer: self.authority(status).id(),
            epoch: 0,
        };
        Ok((context, body.map_err(|_| Invalid)?))
    }

    /// Encoding for a synchronized gateway signer. Not evidence of liveness.
    pub fn live_document(
        &self,
        challenge: [u8; 32],
        observed_at: u64,
    ) -> Result<(Context, Vec<u8>), Invalid> {
        self.status_document(Status::Live {
            challenge,
            observed_at,
        })
    }

    pub fn sign_revocation(&self, keys: &SigningPair) -> Result<Vec<u8>, Invalid> {
        let status = Status::Revoked;
        let (context, body) = self.status_document(status)?;
        let wire = keys.sign(context, &body)?;
        self.verify_status(status, &wire)?;
        Ok(wire)
    }

    pub fn verify_status(&self, status: Status, wire: &[u8]) -> Result<(), Invalid> {
        let (context, body) = self.status_document(status)?;
        self.authority(status)
            .identity()
            .verify(context, &body, wire)
    }
}

// Keep fields in canonical order. Strings are restricted to ASCII tokens.
#[derive(Serialize)]
struct Revoked {
    grant: String,
}

#[derive(Serialize)]
struct Live {
    challenge: String,
    grant: String,
    observed_at: u64,
}

#[derive(Serialize)]
struct Body<'a> {
    audience: String,
    depth: u8,
    expires_at: u64,
    issued_at: u64,
    issuer: String,
    nonce: String,
    parent: Option<String>,
    rights: Vec<Entry<'a>>,
    subject: String,
}

#[derive(Serialize)]
struct Entry<'a> {
    action: &'a str,
    delegable: bool,
    resource: String,
}

impl<'a> Grant<'a> {
    fn context(&self) -> Context {
        Context {
            signer: self.issuer.id(),
            epoch: 0,
            purpose: Purpose::Delegation,
        }
    }

    fn validate(&self, now: u64) -> Result<(), Invalid> {
        validate_rights(self.rights)?;
        if self.audience.kind() != Kind::Gateway
            || self.issuer.id() == self.subject.id()
            || !policy::active(self.issued_at, self.expires_at, now)
            || (self.depth > 0) != self.rights.iter().any(|r| r.delegable)
        {
            return Err(Invalid);
        }
        Ok(())
    }

    fn narrows(&self, parent: &Grant<'_>) -> bool {
        self.issuer.id() == parent.subject.id()
            && self.audience.id() == parent.audience.id()
            && policy::narrows(
                self.depth,
                self.issued_at,
                self.expires_at,
                parent.depth,
                parent.issued_at,
                parent.expires_at,
            )
            && self.rights.iter().all(|right| {
                parent
                    .rights
                    .iter()
                    .any(|p| policy::permits(p.key() == right.key(), p.delegable, true))
            })
    }

    fn document(&self, now: u64, parent: Option<&Checked<'_>>) -> Result<Vec<u8>, Invalid> {
        self.validate(now)?;
        if parent.is_some_and(|p| !self.narrows(&p.grant)) {
            return Err(Invalid);
        }
        let encode = |party: &Genesis| Url::encode_string(party.id().as_bytes());
        let rights = self
            .rights
            .iter()
            .map(|r| Entry {
                action: r.action,
                delegable: r.delegable,
                resource: Url::encode_string(&r.resource),
            })
            .collect();
        serde_json::to_vec(&Body {
            audience: encode(self.audience),
            depth: self.depth,
            expires_at: self.expires_at,
            issued_at: self.issued_at,
            issuer: encode(self.issuer),
            nonce: Url::encode_string(&self.nonce),
            parent: parent.map(|p| Url::encode_string(p.id())),
            rights,
            subject: encode(self.subject),
        })
        .map_err(|_| Invalid)
    }

    /// None denotes a root claim, never a grant of root trust.
    pub fn issue(
        &self,
        keys: &SigningPair,
        now: u64,
        parent: Option<&Checked<'_>>,
    ) -> Result<Vec<u8>, Invalid> {
        let document = self.document(now, parent)?;
        let wire = keys.sign(self.context(), &document)?;
        self.issuer
            .identity()
            .verify(self.context(), &document, &wire)?;
        Ok(wire)
    }

    /// Verify both signatures against the expected terms and parent, not relay claims.
    pub fn verify(
        &self,
        wire: &[u8],
        now: u64,
        parent: Option<&Checked<'_>>,
    ) -> Result<Checked<'a>, Invalid> {
        let document = self.document(now, parent)?;
        self.issuer
            .identity()
            .verify(self.context(), &document, wire)?;
        let id = Sha256::new()
            .chain_update(b"vis:grant\0")
            .chain_update(document)
            .finalize()
            .into();
        Ok(Checked { grant: *self, id })
    }
}
/// Pins from local policy, never inferred from the submitted path. Select the
/// trusted issuer for this gateway and resource before checking a chain.
#[derive(Clone, Copy, Debug)]
pub struct ChainPolicy<'a> {
    pub root: &'a Genesis,
    pub gateway: &'a Genesis,
    /// Maximum remaining hops on the first grant. Zero permits a direct grant.
    pub max_depth: u8,
}

/// Verified links in root-to-leaf order at one instant and key epoch zero.
/// Not permission to execute: check live key status and revocation for every link.
#[derive(Debug)]
pub struct Chain<'a> {
    links: Vec<Checked<'a>>,
}

impl<'a> Chain<'a> {
    /// Time validity only; neither freshness nor authorization.
    pub fn valid_at(&self, now: u64) -> bool {
        !self.links.is_empty()
            && self
                .links
                .iter()
                .all(|link| policy::active(link.grant.issued_at, link.grant.expires_at, now))
    }

    /// Intersect the verified path with a trusted local ceiling in the same
    /// sorted, unique format as grant rights. A delegable request asks for
    /// one further hop. This checks scope only, not revocation or key status.
    pub fn covers(&self, now: u64, request: Right<'_>, local: &[Right<'_>]) -> bool {
        let allows = |rights: &[Right<'_>], delegate: bool| {
            rights
                .iter()
                .any(|r| policy::permits(r.key() == request.key(), r.delegable, delegate))
        };
        self.valid_at(now)
            && validate_rights(local).is_ok()
            && allows(local, request.delegable)
            && self
                .links
                .iter()
                .rev()
                .enumerate()
                .all(|(remaining, link)| {
                    let grant = link.grant;
                    policy::sufficient(usize::from(grant.depth), remaining, request.delegable)
                        && allows(grant.rights, remaining > 0 || request.delegable)
                })
    }

    pub fn links(&self) -> &[Checked<'a>] {
        &self.links
    }
}

impl ChainPolicy<'_> {
    /// Check the entire path, including every ancestor proof, against the same
    /// clock and pinned recipient. Never accept a cached prefix in place of it.
    pub fn verify<'a>(
        &self,
        subject: &Genesis,
        now: u64,
        path: &[(Grant<'a>, &[u8])],
    ) -> Result<Chain<'a>, Invalid> {
        let ((first, _), rest) = path.split_first().ok_or(Invalid)?;
        let (last, _) = path.last().ok_or(Invalid)?;
        if first.issuer.id() != self.root.id()
            || last.subject.id() != subject.id()
            || !policy::fits(
                usize::from(first.depth),
                usize::from(self.max_depth),
                rest.len(),
            )
            || self.gateway.kind() != Kind::Gateway
        {
            return Err(Invalid);
        }
        let mut seen = std::collections::HashSet::from([self.root.id()]);
        let mut links = Vec::with_capacity(path.len());
        for (grant, wire) in path {
            if grant.audience.id() != self.gateway.id() || !seen.insert(grant.subject.id()) {
                return Err(Invalid);
            }
            links.push(grant.verify(wire, now, links.last())?);
        }
        Ok(Chain { links })
    }
}
