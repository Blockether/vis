//! Explicit Council membership only. A verified member still needs a resource grant.
use crate::client_proof::{
    authority::Interactive,
    session::{Members, label},
};
use std::num::NonZeroU64;
use vis_codec::id::SpaceId;
use vis_crypto::{
    IdentityId,
    genesis::{Genesis, HostedSession, HumanId, Kind, Participant},
};
use vis_store::{Error, Result};
use vis_store_sqlite::ownership::session::{CouncilPin, CouncilProject, Pinned, SessionStorePins};
use vis_store_sqlite::spaces::{Spaces, membership::Address};

/// Local host assignments only. Resolve by hosted session, never by a message
/// field or an owner name found in a session database.
pub(in crate::store) struct Assigned<'a> {
    pub owner: HumanId,
    pub members: &'a dyn Members,
    pub store: &'a vis_store_sqlite::SqliteStore,
    pub project: Option<CouncilProject<'a>>,
    pub expires_at: u64,
}

pub(in crate::store) struct Roster(Vec<(SpaceId, String)>);

impl Roster {
    pub(in crate::store) fn load(host: &Genesis, spaces: &Spaces) -> Result<Self> {
        Ok(Self(spaces.local_sessions(&identity(host.id()), host)?))
    }

    pub(in crate::store) fn resolve<'a, 'host: 'a>(
        &'a self,
        host: &Genesis,
        spaces: &Spaces,
        assigned: impl Fn(&str) -> Option<Assigned<'host>>,
    ) -> Result<Vec<Ownership<'a>>> {
        self.0
            .iter()
            .map(|(space, id)| {
                let session = host.session(id).map_err(|_| denied())?;
                let assigned = assigned(id).ok_or_else(denied)?;
                let generation = |actor| -> Result<NonZeroU64> {
                    let member = spaces.membership(space, &actor)?.ok_or_else(denied)?;
                    if member.role() == vis_store_sqlite::spaces::membership::Role::Guest {
                        return Err(denied());
                    }
                    NonZeroU64::new(member.generation().cast_unsigned()).ok_or_else(denied)
                };
                Ok(Ownership {
                    space,
                    session,
                    owner: assigned.owner,
                    store: assigned.store,
                    project: assigned.project,
                    members: assigned.members,
                    expires_at: assigned.expires_at,
                    membership: generation(Address::person(assigned.owner))?,
                    incarnation: generation(Address::verified(
                        Participant::Session(session),
                        host,
                    )?)?,
                })
            })
            .collect()
    }
}

/// The host pins both generations when it verifies the assignment. Reassignment
/// requires removing and re-admitting the session, not editing its owner in place.
#[derive(Clone, Copy)]
pub(in crate::store) struct Ownership<'a> {
    pub space: &'a SpaceId,
    pub owner: HumanId,
    pub members: &'a dyn Members,
    pub store: &'a vis_store_sqlite::SqliteStore,
    pub project: Option<CouncilProject<'a>>,
    pub session: HostedSession<'a>,
    pub membership: NonZeroU64,
    pub incarnation: NonZeroU64,
    pub expires_at: u64,
}

pub(in crate::store) fn identity(id: IdentityId) -> String {
    use std::fmt::Write;
    let mut text = String::with_capacity(64);
    for byte in id.as_bytes() {
        write!(text, "{byte:02x}").expect("writing to String cannot fail");
    }
    text
}

fn denied() -> Error {
    Error::Invalid("Council membership denied")
}

/// Only valid inside the roster transaction. Never refresh credentials here.
pub(in crate::store) struct Locked<'a>(&'a Genesis, &'a [Ownership<'a>]);

impl Locked<'_> {
    pub(in crate::store) fn caller(
        &self,
        client: &Interactive<'_>,
        scope: &str,
        session: &str,
        membership: NonZeroU64,
        incarnation: NonZeroU64,
    ) -> Result<()> {
        let target = client.target();
        let now = crate::server::wall_ms();
        if now == 0
            || !client.current()
            || target.gateway != self.0.id()
            || !self.1.iter().any(|row| {
                row.space.as_str() == scope
                    && row.owner.id() == target.human
                    && row.session.local_id(self.0).ok() == Some(session)
                    && row.membership == membership
                    && row.incarnation == incarnation
                    && now < row.expires_at
            })
        {
            return Err(denied());
        }
        Ok(())
    }
}

/// Serialize local ownership changes with this call. No network I/O in the callback.
pub(in crate::store) fn with_roster<T>(
    host: &Genesis,
    spaces: &mut Spaces,
    owners: &[Ownership<'_>],
    operation: impl FnOnce(Locked<'_>, &Pinned<'_, '_>) -> Result<T>,
) -> Result<T> {
    let gateway = identity(host.id());
    if host.kind() != Kind::Gateway {
        return Err(denied());
    }
    let mut session_owners = std::collections::BTreeMap::new();
    let mut selected = Vec::new();
    let mut pins: Vec<SessionStorePins<'_>> = Vec::new();
    let mut stores = std::collections::BTreeMap::new();
    let mut isolated = std::collections::BTreeMap::new();
    let mut people = std::collections::BTreeMap::new();

    for row in owners {
        let id = row.session.local_id(host).map_err(|_| denied())?;
        let pin = row
            .members
            .owner(host.id(), row.owner.id())
            .map_err(|_| denied())?;
        let binding = vis_store_sqlite::ownership::session::Binding {
            row: pin,
            subject: label(host.id(), row.owner.id()),
        };
        let index = *stores
            .entry(std::ptr::from_ref(row.store))
            .or_insert_with(|| {
                pins.push(SessionStorePins {
                    store: row.store,
                    sessions: Vec::new(),
                });
                pins.len() - 1
            });
        // A dedicated project store cannot also serve another owner or unscoped sessions.
        let dedicated = row.project.map(|_| row.owner);
        if isolated
            .insert(index, dedicated)
            .is_some_and(|prior| prior != dedicated)
        {
            return Err(denied());
        }
        // Neither another space nor a second copy of a store can rebind a leader.
        let identity = (index, binding.row.clone());
        if people
            .insert(*row.owner.id().as_bytes(), identity.clone())
            .is_some_and(|prior| prior != identity)
        {
            return Err(denied());
        }
        if session_owners
            .insert(id, (row.owner, row.project))
            .is_some_and(|prior| prior != (row.owner, row.project))
        {
            return Err(denied());
        }
        pins[index].sessions.push(CouncilPin {
            owner: binding,
            id,
            project: row.project,
        });
        let session = Address::verified(Participant::Session(row.session), host)?;
        for (address, generation) in [
            (Address::person(row.owner), row.membership),
            (session, row.incarnation),
        ] {
            let member = spaces.membership(row.space, &address)?.ok_or_else(denied)?;
            if member.generation().cast_unsigned() != generation.get() {
                return Err(denied());
            }
            selected.push(member);
        }
    }
    spaces.with_session_roster(&gateway, host, &selected, || {
        vis_store_sqlite::ownership::session::with_pinned_writer(&pins, |pinned| {
            operation(Locked(host, owners), pinned)
        })
    })?
}
