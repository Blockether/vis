//! Private, synchronous host adapter. A client proof authenticates a key, not
//! a session owner. Only the host can supply the reviewed ownership records.
pub(in crate::store) mod policy;
use super::{message::Binding, *};
use crate::client_proof::{
    authority::{Client, Interactive},
    credentials::Approved,
};
use crate::store::backend::council::{Assigned, Locked, Ownership, Roster, identity, with_roster};
pub(in crate::store) use policy::Policy;
use vis_crypto::genesis::Genesis;
use vis_store_sqlite::{ownership::session::Pinned, spaces::Spaces};

pub(in crate::store) struct Caller<'a> {
    pub session: &'a str,
    pub incarnation: NonZeroU64,
    pub access: Access<'a>,
}

/// No raw archive, grant, or general fetch may escape the roster check.
pub(in crate::store) struct Attachments<'a, 'tx> {
    archive: &'a mut Archive,
    sessions: &'a [Ownership<'a>],
    policy: &'a Policy,
    proof: &'a Interactive<'a>,
    caller: Caller<'a>,
    /// Saves an answer only under the roster and session checks of this call.
    pub(in crate::store) pinned: &'a Pinned<'a, 'tx>,
}

pub(super) fn separate_store(
    sessions: &vis_store_sqlite::SqliteStore,
    council: &vis_store_sqlite::SqliteStore,
) -> Result<()> {
    // Never re-enter the session writer through the Council store.
    if sessions.same_database(council)? {
        return Err(denied());
    }
    Ok(())
}

impl Attachments<'_, '_> {
    fn admit<'a>(
        archive: &Archive,
        current: &'a dyn Fn() -> bool,
        (id, access): (&'a str, Access<'_>),
    ) -> Result<(message::Session<'a>, NonZeroU64)> {
        let mut session = message::Session {
            id,
            current,
            request: archive.admit(access)?,
        };
        let incarnation = archive.bind(&mut session)?;
        Ok((session, incarnation))
    }
    pub(in crate::store) fn attach(
        self,
        council: &vis_store_sqlite::SqliteStore,
        recipient: (&str, Access<'_>),
        mut entry: vis_store::NewCouncilEntry,
        snapshot: &Snapshot,
        project_id: &str,
    ) -> Result<i64> {
        use vis_store::CouncilStore;
        for row in self.sessions {
            separate_store(row.store, council)?;
        }
        let current = || self.proof.current();
        let (mut author, sender) = Self::admit(
            self.archive,
            &current,
            (self.caller.session, self.caller.access),
        )?;
        let (mut recipient, receiver) = Self::admit(self.archive, &current, recipient)?;
        let descriptor = snapshot.descriptor();
        let project = self.archive.assignment(self.proof, project_id)?;
        self.archive.grants.extend(self.policy.pair(
            (&author, sender),
            (&recipient, receiver),
            descriptor,
            &project,
        )?);
        let deadline = self
            .archive
            .prepare(&mut author, &mut recipient, &mut entry, descriptor)?;
        let revision = revision(&author.request.scope, descriptor);
        if !self.archive.db.contains(revision)? {
            if council
                .council_replay(author.id, &entry.idempotency_key)?
                .is_some()
            {
                return Err(denied());
            }
            // Separate stores: a retry can reuse a staged revision. Never publish a
            // Council reference before the immutable content is durable.
            self.archive
                .db
                .insert(revision, snapshot.bytes(), || live(deadline) && current())?;
        }
        self.archive
            .attach(council, author, recipient, entry, descriptor)
    }

    /// Check the private destination under the same roster and session locks
    /// as the direct attachment. A second session never becomes a direct reader.
    pub(in crate::store) fn linked(&self, host: &Genesis, id: &str, generation: u64) -> bool {
        self.sessions.iter().any(|row| {
            row.space.as_str() == self.caller.access.scope
                && row.owner.id() == self.proof.target().human
                && row.session.local_id(host).ok() == Some(id)
                && row.incarnation.get() == generation
                && Some(row.membership) == self.caller.access.membership
                && row.project.is_some()
                && live(row.expires_at)
        })
    }

    pub(in crate::store) fn read_attachment(
        self,
        council: &vis_store_sqlite::SqliteStore,
        entry: i64,
        deliver: impl FnOnce(Vec<u8>),
    ) -> Result<()> {
        for row in self.sessions {
            separate_store(row.store, council)?;
        }
        let current = || self.proof.current();
        let (reader, incarnation) = Self::admit(
            self.archive,
            &current,
            (self.caller.session, self.caller.access),
        )?;
        let root = council
            .council_direct_root(entry, &reader.request.scope, reader.id)?
            .ok_or_else(denied)?;
        let sender = message::sender_tag(&root)?;
        self.archive.grants.extend(self.policy.reads(
            &reader,
            incarnation,
            &root.author_session_id,
            sender,
        ));
        self.archive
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
    pub(in crate::store) fn assignment<'a>(
        &'a self,
        proof: &'a Interactive<'a>,
        project: &str,
    ) -> Result<super::super::project::Assignment<'a>> {
        self.projects.resolve(proof, project)
    }

    /// Only the host worker applies trusted decisions, outside request dispatch.
    pub(in crate::store) fn replace_project(
        &mut self,
        human: vis_crypto::genesis::HumanId,
        project: &str,
        rights: &[(super::super::project::Right, u64)],
    ) -> Result<super::super::project::Pin> {
        self.projects.replace(human, project, rights)
    }

    /// A host decision containing Manage is inert until the named client accepts.
    pub(in crate::store) fn accept_project(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        offer: &super::super::project::Pin,
    ) -> Result<super::super::project::Pin> {
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                self.projects.accept(proof, project, offer)
            })
            .map_err(|_| denied())?
    }

    pub(in crate::store) fn accept_for_recipient(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        offer: &super::super::project::Pin,
        recipient: vis_crypto::genesis::HumanId,
    ) -> Result<(super::super::project::Pin, u64)> {
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                self.projects.accept_for(proof, project, offer, recipient)
            })
            .map_err(|_| denied())?
    }

    pub(in crate::store) fn recipient_revision(
        &self,
        client: Client<'_, impl Approved>,
        target: vis_crypto::genesis::HumanId,
        project: &str,
    ) -> Result<u64> {
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                self.projects.recipient_revision(proof, target, project)
            })
            .map_err(|_| denied())?
    }

    /// Apply a host-reviewed decision under the manager's live client gate.
    /// Replace the full set; an empty set withdraws the manager's grant.
    pub(in crate::store) fn manage_project(
        &mut self,
        client: Client<'_, impl Approved>,
        target: vis_crypto::genesis::HumanId,
        project: &str,
        mandate: &super::super::project::Pin,
        revision: u64,
        rights: &[(super::super::project::Right, u64)],
    ) -> Result<super::super::project::Pin> {
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                self.projects
                    .manage(proof, target, project, mandate, revision, rights)
            })
            .map_err(|_| denied())?
    }

    /// Authenticate first. Keep the client gate through roster checks and delivery.
    pub(in crate::store) fn dispatch<'p, 'a, T>(
        &mut self,
        (client, caller): (Client<'_, impl Approved>, Caller<'_>),
        host: &Genesis,
        spaces: &mut Spaces,
        assigned: impl Fn(&str) -> Option<Assigned<'a>>,
        load_policy: impl FnOnce() -> Result<&'p Policy>,
        operation: impl FnOnce(Attachments<'_, '_>) -> Result<T>,
    ) -> Result<T> {
        if client.target.gateway != host.id() {
            return Err(denied());
        }
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                let roster = Roster::load(host, spaces)?;
                let owners = roster.resolve(host, spaces, assigned)?;
                let check = |locked: Locked<'_>| {
                    let Actor::User { audience, subject } = caller.access.actor else {
                        return Err(denied());
                    };
                    if audience != identity(host.id())
                        || subject != identity(proof.target().human)
                        || !live(caller.access.expires_at)
                    {
                        return Err(denied());
                    }
                    locked.caller(
                        proof,
                        caller.access.scope,
                        caller.session,
                        caller.access.membership.ok_or_else(denied)?,
                        caller.incarnation,
                    )?;
                    Ok((load_policy()?, caller))
                };
                self.with_pinned_sessions(
                    host,
                    spaces,
                    &owners,
                    check,
                    |archive, (policy, caller), pinned| {
                        operation(Attachments {
                            pinned,
                            archive,
                            sessions: &owners,
                            policy,
                            proof,
                            caller,
                        })
                    },
                )
            })
            .map_err(|_| denied())?
    }

    /// Under the host authority lock, use a complete gateway snapshot for one
    /// operation. Do not retain authority after returning or unwinding.
    #[cfg(test)]
    pub(super) fn with_sessions<A, T>(
        &mut self,
        host: &Genesis,
        spaces: &mut Spaces,
        owners: &[Ownership<'_>],
        authorize: impl FnOnce(Locked<'_>) -> Result<A>,
        operation: impl FnOnce(&mut Archive, A) -> Result<T>,
    ) -> Result<T> {
        self.with_pinned_sessions(host, spaces, owners, authorize, |archive, allowed, _| {
            operation(archive, allowed)
        })
    }

    fn with_pinned_sessions<A, T>(
        &mut self,
        host: &Genesis,
        spaces: &mut Spaces,
        owners: &[Ownership<'_>],
        authorize: impl FnOnce(Locked<'_>) -> Result<A>,
        operation: impl FnOnce(&mut Archive, A, &Pinned<'_, '_>) -> Result<T>,
    ) -> Result<T> {
        self.replace(Vec::new());
        let gateway = identity(host.id());
        if gateway != self.gateway {
            return Err(denied());
        }
        with_roster(host, spaces, owners, |locked, pinned| {
            let authorized = authorize(locked)?;
            let mut bindings = Vec::with_capacity(owners.len());
            for row in owners {
                let id = row.session.local_id(host).map_err(|_| denied())?;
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
            self.replace_bound(Vec::new(), bindings)?;
            let active = Reset(self);
            operation(active.0, authorized, pinned)
        })
    }
}
