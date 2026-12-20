//! Private, synchronous host adapter. A client proof authenticates a key, not
//! a session owner. Only the host can supply the reviewed ownership records.
pub(in crate::store) mod policy;
use super::{message::Binding, *};
use crate::client_proof::{
    authority::{Client, Interactive},
    credentials::Approved,
    session::{Members, label},
};
pub(in crate::store) use policy::Policy;
use vis_codec::id::SpaceId;
use vis_crypto::{
    IdentityId,
    genesis::{Genesis, HostedSession, HumanId, Kind, Participant},
};
use vis_store_sqlite::spaces::{Spaces, membership::Address};

/// Local host assignments only. Resolve by hosted session, never by a message
/// field or an owner name found in a session database.
pub(in crate::store) struct Assigned<'a> {
    pub owner: HumanId,
    pub members: &'a dyn Members,
    pub store: &'a vis_store_sqlite::SqliteStore,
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

/// No raw archive, grant, or general fetch may escape the roster check.
pub(in crate::store) struct Attachments<'a>(&'a mut Archive, &'a Policy);

impl Attachments<'_> {
    fn admit<'a>(
        &mut self,
        current: &'a dyn Fn() -> bool,
        (id, access): (&'a str, Access<'_>),
    ) -> Result<(message::Session<'a>, NonZeroU64)> {
        let mut session = message::Session {
            id,
            current,
            request: self.0.admit(access)?,
        };
        let incarnation = self.0.bind(&mut session)?;
        Ok((session, incarnation))
    }

    fn caller(client: &Interactive<'_>, access: &Access<'_>) -> Result<()> {
        let Actor::User { audience, subject } = access.actor else {
            return Err(denied());
        };
        let target = client.target();
        if !client.current()
            || audience != identity(target.gateway)
            || subject != identity(target.human)
        {
            return Err(denied());
        }
        Ok(())
    }

    pub(in crate::store) fn attach(
        mut self,
        council: &vis_store_sqlite::SqliteStore,
        client: &Interactive<'_>,
        author: (&str, Access<'_>),
        recipient: (&str, Access<'_>),
        mut entry: vis_store::NewCouncilEntry,
        snapshot: &Snapshot,
    ) -> Result<i64> {
        use vis_store::CouncilStore;
        Self::caller(client, &author.1)?;
        let current = || client.current();
        let (mut author, sender) = self.admit(&current, author)?;
        let (mut recipient, receiver) = self.admit(&current, recipient)?;
        let descriptor = snapshot.descriptor();
        self.0.grants.extend(
            self.1
                .pair((&author, sender), (&recipient, receiver), descriptor)?,
        );
        let deadline = self
            .0
            .prepare(&mut author, &mut recipient, &mut entry, descriptor)?;
        let revision = revision(&author.request.scope, descriptor);
        if !self.0.db.contains(revision)? {
            if council
                .council_replay(author.id, &entry.idempotency_key)?
                .is_some()
            {
                return Err(denied());
            }
            // Separate stores: a retry can reuse a staged revision. Never publish a
            // Council reference before the immutable content is durable.
            self.0.db.insert(revision, snapshot.bytes(), || {
                live(deadline) && client.current()
            })?;
        }
        self.0.attach(council, author, recipient, entry, descriptor)
    }

    pub(in crate::store) fn read_attachment(
        mut self,
        council: &vis_store_sqlite::SqliteStore,
        client: &Interactive<'_>,
        reader: (&str, Access<'_>),
        entry: i64,
        deliver: impl FnOnce(Vec<u8>),
    ) -> Result<()> {
        Self::caller(client, &reader.1)?;
        let current = || client.current();
        let (reader, incarnation) = self.admit(&current, reader)?;
        let root = council
            .council_direct_root(entry, &reader.request.scope, reader.id)?
            .ok_or_else(denied)?;
        let sender = message::sender_tag(&root)?;
        self.0.grants.extend(
            self.1
                .reads(&reader, incarnation, &root.author_session_id, sender),
        );
        self.0
            .deliver_attachment(reader, incarnation, &root, deliver)
    }
}

struct Reset<'a>(&'a mut Archive);

impl Drop for Reset<'_> {
    fn drop(&mut self) {
        self.0.replace(Vec::new());
    }
}

impl Archive {
    /// Authenticate first. Keep the client gate through roster checks and delivery.
    pub(in crate::store) fn dispatch<'p, 'a, T>(
        &mut self,
        client: Client<'_, impl Approved>,
        host: &Genesis,
        spaces: &mut Spaces,
        assigned: impl Fn(&str) -> Option<Assigned<'a>>,
        load_policy: impl FnOnce() -> Result<&'p Policy>,
        operation: impl FnOnce(Attachments<'_>, &Interactive<'_>) -> Result<T>,
    ) -> Result<T> {
        if client.target.gateway != host.id() {
            return Err(denied());
        }
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                let roster = Roster::load(host, spaces)?;
                let owners = roster.resolve(host, spaces, assigned)?;
                self.with_sessions(host, spaces, &owners, load_policy, |attachments| {
                    operation(attachments, proof)
                })
            })
            .map_err(|_| denied())?
    }

    /// Under the host authority lock, use a complete gateway snapshot for one
    /// operation. Do not retain authority after returning or unwinding.
    pub(super) fn with_sessions<'p, T>(
        &mut self,
        host: &Genesis,
        spaces: &mut Spaces,
        owners: &[Ownership<'_>],
        load_policy: impl FnOnce() -> Result<&'p Policy>,
        operation: impl FnOnce(Attachments<'_>) -> Result<T>,
    ) -> Result<T> {
        self.replace(Vec::new());
        let gateway = identity(host.id());
        if host.kind() != Kind::Gateway || gateway != self.gateway {
            return Err(denied());
        }
        let mut session_owners = std::collections::BTreeMap::new();
        let mut selected = Vec::new();
        let mut bindings = Vec::new();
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
            binding
                .resume(row.store, id)
                .map_err(|_| denied())?
                .ok_or_else(denied)?;
            // Membership is space-specific, but ownership belongs to the hosted session.
            if session_owners
                .insert(id, row.owner)
                .is_some_and(|owner| owner != row.owner)
            {
                return Err(denied());
            }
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
            bindings.push(Binding {
                gateway: gateway.clone(),
                scope: row.space.as_str().into(),
                id: id.into(),
                subject: identity(row.owner.id()),
                membership: row.membership,
                incarnation: row.incarnation,
                expires_at: row.expires_at,
            });
        }
        spaces.with_session_roster(&gateway, host, &selected, || {
            // Read local policy only after the roster is locked. Never reuse prior grants.
            let policy = load_policy()?;
            self.replace_bound(Vec::new(), bindings)?;
            let active = Reset(self);
            operation(Attachments(active.0, policy))
        })?
    }
}
