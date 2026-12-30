//! Private host policy. The host authenticates the actor for each command and
//! serializes it with identity revocation. An address or snapshot is not a token.
//! After a backup restore, reconcile membership before accepting commands.
pub mod history;
mod invitations;
mod links;
pub mod questions;
pub use invitations::Invitation;

use super::{Connection, Error, Result, SharedSpaceId, Spaces};
use rusqlite::{OptionalExtension, TransactionBehavior, params};
use vis_crypto::genesis::{Genesis, HumanId, Participant};

// Keep departures so the space revision never goes backwards on removal.
pub(super) const SCHEMA: &str = "CREATE TABLE IF NOT EXISTS space_member (
    space BLOB NOT NULL REFERENCES space(id),
    participant BLOB NOT NULL,
    role TEXT CHECK(role IN ('owner','admin','member','guest')),
    generation INTEGER NOT NULL CHECK(generation>0),
    PRIMARY KEY(space, participant), UNIQUE(space,generation)
) STRICT;
CREATE UNIQUE INDEX IF NOT EXISTS space_owner ON space_member(space) WHERE role='owner';
CREATE TABLE IF NOT EXISTS space_invite (
    id BLOB PRIMARY KEY CHECK(length(id)=32),
    space BLOB NOT NULL REFERENCES space(id),
    issuer BLOB NOT NULL, issuer_generation INTEGER NOT NULL,
    recipient BLOB NOT NULL, revision INTEGER NOT NULL,
    role TEXT NOT NULL CHECK(role IN ('admin','member','guest')),
    issued_at INTEGER NOT NULL, expires_at INTEGER NOT NULL CHECK(expires_at>issued_at),
    consumed_at INTEGER, revoked_at INTEGER,
    CHECK(consumed_at IS NULL OR (revoked_at IS NULL AND consumed_at>=issued_at AND consumed_at<expires_at))
) STRICT;
CREATE TABLE IF NOT EXISTS space_question (
    id BLOB PRIMARY KEY CHECK(length(id)=16), space BLOB NOT NULL REFERENCES space(id),
    sender BLOB NOT NULL, sender_generation INTEGER NOT NULL,
    recipient BLOB NOT NULL, recipient_generation INTEGER NOT NULL,
    question TEXT NOT NULL, answer TEXT, CHECK(sender<>recipient),
    FOREIGN KEY(space,sender) REFERENCES space_member(space,participant),
    FOREIGN KEY(space,recipient) REFERENCES space_member(space,participant)
) STRICT;
CREATE INDEX IF NOT EXISTS space_questions ON space_question(space,recipient) WHERE answer IS NULL;
CREATE VIEW IF NOT EXISTS live_question AS
    SELECT q.id,q.space,s.gateway,q.answer IS NOT NULL AS answered,
        CASE WHEN q.answer IS NULL THEN q.recipient ELSE q.sender END AS destination,
        CASE WHEN q.answer IS NULL THEN q.recipient_generation ELSE q.sender_generation END AS generation,
        CASE WHEN q.answer IS NULL THEN q.sender ELSE q.recipient END AS source,
        coalesce(q.answer,q.question) AS body
    FROM space_question q JOIN space s ON s.id=q.space
    JOIN space_member a ON a.space=q.space AND a.participant=q.sender
    JOIN space_member b ON b.space=q.space AND b.participant=q.recipient
    WHERE a.generation=q.sender_generation AND b.generation=q.recipient_generation
      AND a.role IN ('owner','admin','member') AND b.role IN ('owner','admin','member');";

fn denied() -> Error {
    Error::Invalid("Council membership denied")
}

/// One type byte and one fixed-width identity, followed only for sessions by
/// the exact local ID. Never derive the host from a session name.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Address(Vec<u8>);

impl Address {
    pub fn person(person: HumanId) -> Self {
        let mut key = vec![0];
        key.extend_from_slice(person.id().as_bytes());
        Self(key)
    }

    fn session_prefix(host: &Genesis) -> Vec<u8> {
        let mut prefix = vec![1];
        prefix.extend_from_slice(host.id().as_bytes());
        prefix
    }

    pub fn verified(participant: Participant<'_>, principal: &Genesis) -> Result<Self> {
        match participant {
            Participant::Person(person) if person.id() == principal.id() => {
                Ok(Self::person(person))
            }
            Participant::Person(_) => Err(denied()),
            Participant::Session(session) => {
                let local = session.local_id(principal).map_err(|_| denied())?;
                let mut key = Self::session_prefix(principal);
                key.extend_from_slice(local.as_bytes());
                Ok(Self(key))
            }
        }
    }

    fn is_session(&self) -> bool {
        self.0[0] == 1
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Role {
    Owner,
    Admin,
    Member,
    Guest,
}

impl Role {
    fn name(self) -> &'static str {
        match self {
            Self::Owner => "owner",
            Self::Admin => "admin",
            Self::Member => "member",
            Self::Guest => "guest",
        }
    }

    fn parse(name: &str) -> Result<Self> {
        match name {
            "owner" => Ok(Self::Owner),
            "admin" => Ok(Self::Admin),
            "member" => Ok(Self::Member),
            "guest" => Ok(Self::Guest),
            _ => Err(denied()),
        }
    }

    fn may_add(self, who: &Address, role: Self) -> bool {
        self.manages(role) && (!who.is_session() || self == Self::Owner)
    }

    fn manages(self, role: Self) -> bool {
        match self {
            Self::Owner => role != Self::Owner,
            Self::Admin => matches!(role, Self::Member | Self::Guest),
            Self::Member | Self::Guest => false,
        }
    }
}

#[derive(Debug)]
pub enum Change<'a> {
    Join(&'a Address, Role),
    SetRole(&'a Address, Role),
    Remove(&'a Address),
    Leave,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Membership {
    space: SharedSpaceId,
    actor: Address,
    role: Role,
    generation: i64,
    revision: i64,
}

impl Membership {
    pub fn role(&self) -> Role {
        self.role
    }
    pub fn generation(&self) -> i64 {
        self.generation
    }
}

fn lookup(
    db: &Connection,
    gateway: &str,
    space: &SharedSpaceId,
    actor: &Address,
) -> Result<Option<Membership>> {
    let row = db.query_row(
        "SELECT m.role,m.generation,(SELECT max(generation) FROM space_member WHERE space=m.space)
         FROM space_member m JOIN space s ON s.id=m.space
         WHERE s.gateway=?1 AND m.space=?2 AND m.participant=?3 AND m.role IS NOT NULL",
        params![gateway,space.to_bytes(),actor.0],
        |row| Ok((row.get::<_, String>(0)?,row.get(1)?,row.get(2)?)),
    ).optional()?;
    let Some((name, generation, revision)) = row else {
        return Ok(None);
    };
    let role = Role::parse(&name)?;
    Ok(Some(Membership {
        space: space.clone(),
        actor: actor.clone(),
        role,
        generation,
        revision,
    }))
}

fn sessions(
    db: &Connection,
    gateway: &str,
    host: &Genesis,
) -> Result<Vec<(SharedSpaceId, String)>> {
    let prefix = Address::session_prefix(host);
    let mut query = db.prepare(
        "SELECT m.space, substr(m.participant,length(?2)+1)
         FROM space_member m JOIN space s ON s.id=m.space
         WHERE s.gateway=?1 AND m.role IN ('owner','admin','member')
         AND substr(m.participant,1,length(?2))=?2 ORDER BY m.space,m.participant",
    )?;
    let mut rows = query.query(params![gateway, prefix])?;
    let mut sessions = Vec::new();
    while let Some(row) = rows.next()? {
        let id = String::from_utf8(row.get(1)?).map_err(|_| denied())?;
        host.session(&id).map_err(|_| denied())?;
        sessions.push((SharedSpaceId::from_bytes(row.get(0)?), id));
    }
    Ok(sessions)
}

impl Spaces {
    pub(super) fn project_membership_epoch(&self, space: &SharedSpaceId) -> Result<Option<u64>> {
        // Departures still advance the epoch, even if the current roster is unchanged.
        Ok(self.db.query_row(
            "SELECT max(m.generation) FROM space_member m JOIN space s ON s.id=m.space
             WHERE m.space=?1 AND s.gateway=?2",
            params![space.to_bytes(), self.gateway],
            |row| row.get(0),
        )?)
    }

    /// A new space and its sole owner commit together. Existing IDs cannot be claimed.
    pub fn create_owned(&mut self, owner: HumanId) -> Result<SharedSpaceId> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let space = Self::insert(&tx, &self.gateway)?;
        tx.execute(
            "INSERT INTO space_member(space,participant,role,generation) VALUES (?1,?2,'owner',1)",
            params![space.to_bytes(), Address::person(owner).0],
        )?;
        tx.commit()?;
        Ok(space)
    }

    /// Check the exact space, address and generation before using a resource grant.
    pub fn membership(&self, space: &SharedSpaceId, actor: &Address) -> Result<Option<Membership>> {
        lookup(&self.db, &self.gateway, space, actor)
    }

    /// Whether a recorded session link is still the live membership. A stop
    /// between a membership change and its record leaves an old record.
    pub fn session_is_current(
        &self,
        host: &Genesis,
        space: &SharedSpaceId,
        id: &str,
        generation: i64,
    ) -> Result<bool> {
        let mut address = Address::session_prefix(host);
        address.extend_from_slice(id.as_bytes());
        let member = lookup(&self.db, &self.gateway, space, &Address(address))?;
        Ok(member.is_some_and(|m| m.generation == generation))
    }

    /// Host inventory only. Revalidate under the write lock before use.
    pub fn local_sessions(
        &self,
        gateway: &str,
        host: &Genesis,
    ) -> Result<Vec<(SharedSpaceId, String)>> {
        if gateway != self.gateway || host.kind() != vis_crypto::genesis::Kind::Gateway {
            return Err(denied());
        }
        sessions(&self.db, gateway, host)
    }

    /// Retire every hosted session outside `live`. A link ends with the gateway
    /// or its person, but its rows stay and would block the roster check.
    pub fn retire_sessions(
        &mut self,
        host: &Genesis,
        live: &[(SharedSpaceId, String)],
    ) -> Result<()> {
        let gateway = self.gateway.clone();
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        for (space, id) in sessions(&tx, &gateway, host)? {
            if live.iter().any(|(s, l)| *s == space && *l == id) {
                continue;
            }
            let mut address = Address::session_prefix(host);
            address.extend_from_slice(id.as_bytes());
            tx.execute(
                "UPDATE space_member SET role=NULL,
                 generation=(SELECT max(generation)+1 FROM space_member WHERE space=?1)
                 WHERE space=?1 AND participant=?2",
                params![space.to_bytes(), address],
            )?;
        }
        tx.commit()?;
        Ok(())
    }

    /// Reconciliation permanently retires absent assignments. Require every active
    /// non-guest session hosted here, across all spaces, under the same write lock.
    /// Never reenter this store or wait for network I/O inside the operation.
    pub fn with_session_roster<T>(
        &mut self,
        gateway: &str,
        host: &Genesis,
        selected: &[Membership],
        operation: impl FnOnce() -> T,
    ) -> Result<T> {
        if gateway != self.gateway {
            return Err(denied());
        }
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let prefix = Address::session_prefix(host);
        let mut sessions = std::collections::BTreeSet::new();
        for member in selected {
            if member.actor.is_session()
                && (!member.actor.0.starts_with(&prefix)
                    || !sessions.insert((member.space.as_str(), &member.actor.0)))
            {
                return Err(denied());
            }
            if member.role == Role::Guest
                || lookup(&tx, gateway, &member.space, &member.actor)?.as_ref() != Some(member)
            {
                return Err(denied());
            }
        }
        // Each selected session is distinct and live. Equal cardinality proves coverage.
        let count: usize = tx.query_row(
            "SELECT count(*) FROM space_member m JOIN space s ON s.id=m.space
             WHERE s.gateway=?1 AND m.role IN ('owner','admin','member')
             AND substr(m.participant,1,length(?2))=?2",
            params![gateway, prefix],
            |row| row.get(0),
        )?;
        if count != sessions.len() {
            return Err(denied());
        }
        let result = operation();
        tx.commit()?;
        Ok(result)
    }

    /// Bind the authenticated command to the reviewed roster. Never retry a
    /// stale command against a fresh snapshot without a new decision.
    pub fn change(&mut self, actor: &Membership, change: Change<'_>) -> Result<()> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::apply(&tx, &self.gateway, actor, change)?;
        tx.commit()?;
        Ok(())
    }

    fn apply(
        tx: &rusqlite::Transaction<'_>,
        gateway: &str,
        actor: &Membership,
        change: Change<'_>,
    ) -> Result<()> {
        let read = |who| lookup(tx, gateway, &actor.space, who);
        if read(&actor.actor)?.as_ref() != Some(actor) {
            return Err(denied());
        }
        let role = actor.role;
        let (target, next) = match change {
            Change::Leave if role != Role::Owner => (&actor.actor, None),
            Change::Join(who, new) if role.may_add(who, new) && read(who)?.is_none() => {
                (who, Some(new))
            }
            Change::SetRole(who, new)
                if role.manages(new)
                    && read(who)?.is_some_and(|old| role.manages(old.role) && old.role != new) =>
            {
                (who, Some(new))
            }
            Change::Remove(who) if read(who)?.is_some_and(|old| role.manages(old.role)) => {
                (who, None)
            }
            _ => return Err(denied()),
        };
        let generation = actor.revision.checked_add(1).ok_or_else(denied)?;
        tx.execute("INSERT INTO space_member(space,participant,role,generation) VALUES (?1,?2,?3,?4)
            ON CONFLICT(space,participant) DO UPDATE SET role=excluded.role,generation=excluded.generation",
            params![actor.space.to_bytes(),target.0,next.map(Role::name),generation])?;
        Ok(())
    }
}
