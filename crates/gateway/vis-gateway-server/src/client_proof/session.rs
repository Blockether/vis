//! Private host only. The host serializes membership changes with dispatch,
//! approves the root and runtime separately, and never accepts row IDs from peers.
pub mod settings;
use super::{
    IdentityId, Invalid,
    authority::Authority,
    credentials::{Approved, Credential},
    enrollment::{ClientPurpose, Parties, Registry, Target},
    roster::{Person, Roster},
};
use vis_gateway_core::membership::Role;
use vis_store::{NewSession, SessionRecord};
use vis_store_sqlite::{
    SqliteStore,
    ownership::session::{
        self, Binding,
        browse::{Page, Query},
    },
};

/// Read the live Space roster under the authority's login lock.
pub(crate) trait Admissions: Approved {
    fn active_people(&self) -> Result<Vec<(IdentityId, Role)>, Invalid>;
    fn admission(&self, gateway: IdentityId, human: IdentityId) -> Result<(Person, bool), Invalid>;
}

impl Admissions for Roster {
    fn active_people(&self) -> Result<Vec<(IdentityId, Role)>, Invalid> {
        Ok(self.people())
    }

    fn admission(&self, gateway: IdentityId, human: IdentityId) -> Result<(Person, bool), Invalid> {
        if self.gateway() != gateway {
            return Err(Invalid);
        }
        Ok((self.person(human)?, self.returning(human)))
    }
}

pub(crate) fn label(gateway: IdentityId, human: IdentityId) -> String {
    let mut bytes = b"vis:session-owner\0".to_vec();
    bytes.extend_from_slice(gateway.as_bytes());
    bytes.extend_from_slice(human.as_bytes());
    vis_codec::etag::sha256_hex(&bytes)
}

/// First admissions keep their existing place. A return never reuses a place.
pub(crate) fn personal_label(
    gateway: IdentityId,
    human: IdentityId,
    returning: Option<[u8; 32]>,
) -> String {
    let Some(admission) = returning else {
        return label(gateway, human);
    };
    let mut bytes = b"vis:personal-admission\0".to_vec();
    bytes.extend_from_slice(gateway.as_bytes());
    bytes.extend_from_slice(human.as_bytes());
    bytes.extend_from_slice(&admission);
    vis_codec::etag::sha256_hex(&bytes)
}

/// Provision once on admission. Persist the returned pin in trusted host state.
pub(crate) fn provision(
    store: &SqliteStore,
    gateway: IdentityId,
    human: IdentityId,
) -> Result<String, Invalid> {
    session::provision(store, &label(gateway, human)).map_err(|_| Invalid)
}

pub trait Members {
    /// Return the pinned row only for an active member of this gateway.
    fn owner(&self, gateway: IdentityId, human: IdentityId) -> Result<String, Invalid>;
}

pub struct Sessions<'a, R> {
    pub authority: &'a Authority<R>,
    pub store: &'a SqliteStore,
    pub members: &'a dyn Members,
}

impl<R> std::fmt::Debug for Sessions<'_, R> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Sessions(..)")
    }
}

impl<R: Approved> Sessions<'_, R> {
    pub(crate) fn binding(&self, target: Target) -> Result<Binding, Invalid> {
        if target.client_purpose != ClientPurpose::Interactive {
            return Err(Invalid);
        }
        Ok(Binding {
            row: self.members.owner(target.gateway, target.human)?,
            subject: label(target.gateway, target.human),
        })
    }

    pub fn create(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        input: &NewSession,
    ) -> Result<String, Invalid> {
        self.authority.dispatch(credential, target, parties, || {
            // Only the gateway can bind an authorized model to a private session.
            if input.provider.is_some() || input.model.is_some() {
                return Err(Invalid);
            }
            let binding = self.binding(target)?;
            Ok(move || binding.create(self.store, input).map_err(|_| Invalid))
        })
    }

    /// Host recovery reads one queued row. The host supplies the Personal pin.
    /// This does not authorize a claim, worker launch or provider call.
    pub fn queued_turn(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        id: &str,
        turn: &str,
        personal: Option<session::PersonalPin<'_>>,
    ) -> Result<vis_store::PendingTurn, Invalid> {
        self.authority.dispatch(credential, target, parties, || {
            let pin = session::SessionPin {
                owner: self.binding(target)?,
                id,
                personal,
            };
            let row = pin
                .queued_turn(self.store, turn)
                .map_err(|_| Invalid)?
                .ok_or(Invalid)?;
            Ok(move || Ok(row))
        })
    }

    /// Claim one private text request. Launch still requires a fresh worker grant.
    pub fn claim_queued_turn(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        expected: &vis_store::PendingTurn,
        personal: Option<session::PersonalPin<'_>>,
    ) -> Result<vis_store::TurnRun, Invalid> {
        self.authority
            .interactive(credential, target, parties, |proof| {
                let pin = session::SessionPin {
                    owner: self.binding(target)?,
                    id: &expected.session_id,
                    personal,
                };
                pin.claim_queued_turn(self.store, expected, || proof.current())
                    .map_err(|_| Invalid)
            })?
    }

    /// Read one page under live membership. A page is not a continuation grant.
    pub fn browse(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        query: Query<'_>,
    ) -> Result<Page, Invalid> {
        self.authority.dispatch(credential, target, parties, || {
            let page = self
                .binding(target)?
                .browse(self.store, query)
                .map_err(|_| Invalid)?;
            Ok(move || Ok(page))
        })
    }

    /// Return metadata only, never a runtime or filesystem grant.
    pub fn resume(
        &self,
        credential: &Credential,
        target: Target,
        parties: &Parties<'_>,
        id: &str,
    ) -> Result<SessionRecord, Invalid> {
        self.authority.dispatch(credential, target, parties, || {
            let mut session = self
                .binding(target)?
                .resume(self.store, id)
                .map_err(|_| Invalid)?
                .ok_or(Invalid)?;
            // Stored routing and account pins belong to the gateway. A session
            // can outlive a model grant, even across a restart.
            session.model_pref = None;
            session.provider = None;
            session.model = None;
            Ok(move || Ok(session))
        })
    }
}
