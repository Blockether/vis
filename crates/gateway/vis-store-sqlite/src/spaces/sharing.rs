//! Explicit sharing for an existing session in a Space. The host resolves the
//! live session owner, assignment, boot and roster under its authority fences.
//! No database row, ID or scope supplied by a client can prove those facts.

use super::{Connection, Error, Result, SharedSpaceId, Spaces};
use ring::{
    digest::{Context, SHA256},
    rand::{SecureRandom, SystemRandom},
};
use rusqlite::{OptionalExtension, Row, TransactionBehavior, params};
use std::{collections::BTreeMap, fmt};

/// Independently consented capabilities for an existing session.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Right {
    Send,
    Direct,
    Read,
    Interrupt,
    Approve,
}

// Create these only on explicit attach, in the existing Space store.
const SCHEMA: &str = "CREATE TABLE IF NOT EXISTS space_session_share (
    space BLOB NOT NULL REFERENCES space(id), session TEXT NOT NULL,
    binding BLOB NOT NULL CHECK(length(binding)=32),
    revision BLOB NOT NULL CHECK(length(revision)=32),
    PRIMARY KEY(space, session)
) STRICT, WITHOUT ROWID;
CREATE TABLE IF NOT EXISTS space_session_grant (
    space BLOB NOT NULL, session TEXT NOT NULL,
    id BLOB NOT NULL UNIQUE CHECK(length(id)=32),
    recipient BLOB NOT NULL CHECK(length(recipient)=32),
    right INTEGER NOT NULL CHECK(right BETWEEN 1 AND 5),
    accepted INTEGER NOT NULL CHECK(accepted IN (0,1)),
    PRIMARY KEY(space, session, recipient, right),
    FOREIGN KEY(space, session) REFERENCES space_session_share(space, session) ON DELETE CASCADE
) STRICT, WITHOUT ROWID;";

type Stamp = [u8; 32];
type Key = (String, SharedSpaceId, String);

/// One instance per live host/store. Preserve it across connection opens but
/// never persist, clone or rebuild it from SQLite. The caller serializes it
/// with roster and owner changes, and holds those fences through protected use.
#[derive(Default)]
pub struct Sharing {
    live: BTreeMap<Key, Continuity>,
}

impl fmt::Debug for Sharing {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Sharing")
            .field("links", &self.live.len())
            .finish()
    }
}

#[derive(Clone, Copy)]
struct Continuity {
    owner: Stamp,
    binding: Stamp,
    revision: Stamp,
    lifetime: Stamp,
}

/// Authenticated live facts, not reviewed or client-supplied values. The owner
/// is the existing session owner, not necessarily the Space owner. Use the same
/// roster stamps for the owner, actors and recipients, and sort the full audience.
#[derive(Clone, Copy)]
pub struct Scope<'a> {
    pub space: &'a SharedSpaceId,
    pub session: &'a str,
    pub owner: Stamp,
    pub assignment: Stamp,
    pub boot: Stamp,
    pub audience: &'a [Stamp],
}

impl fmt::Debug for Scope<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Scope").finish_non_exhaustive()
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum GrantState {
    Pending,
    Granted,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Grant {
    pub id: Stamp,
    pub recipient: Stamp,
    pub right: Right,
    pub state: GrantState,
}

#[derive(Clone, Copy, Debug)]
pub enum Change {
    Invite { recipient: Stamp, right: Right },
    Accept { invite: Stamp },
    Decline { invite: Stamp },
    Cancel { invite: Stamp },
    Revoke { grant: Stamp },
    Leave { grant: Stamp },
    Detach,
}

/// Proof of one active owner link or accepted grant, never a bearer token. Revalidate it against
/// live facts under the host fences immediately before each protected use.
#[derive(Clone)]
pub struct Consent {
    lifetime: Stamp,
    basis: Basis,
}

#[derive(Clone, Copy)]
enum Basis {
    OwnerMention(Stamp),
    Accepted(Grant),
}

impl fmt::Debug for Consent {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Consent")
            .field(
                "right",
                &match self.basis {
                    Basis::OwnerMention(_) => Right::Send,
                    Basis::Accepted(grant) => grant.right,
                },
            )
            .finish_non_exhaustive()
    }
}

fn denied() -> Error {
    Error::Invalid("Space session sharing denied")
}

fn fresh() -> Result<Stamp> {
    let mut stamp = [0; 32];
    SystemRandom::new()
        .fill(&mut stamp)
        .map_err(|_| Error::Invalid("Space consent randomness unavailable"))?;
    Ok(stamp)
}

impl Scope<'_> {
    fn contains(self, stamp: Stamp) -> bool {
        self.audience.binary_search(&stamp).is_ok()
    }

    fn binding(self) -> Result<Stamp> {
        if self.session.is_empty()
            || self.session.trim() != self.session
            || self.session.chars().any(char::is_control)
            || [self.owner, self.assignment, self.boot].contains(&[0; 32])
            || self.audience.first() == Some(&[0; 32])
            || self
                .audience
                .array_windows()
                .any(|[left, right]| left >= right)
            || !self.contains(self.owner)
        {
            return Err(denied());
        }
        let mut digest = Context::new(&SHA256);
        digest.update(b"vis-space-session-consent");
        digest.update(&self.owner);
        digest.update(&self.assignment);
        digest.update(&self.boot);
        for stamp in self.audience {
            digest.update(stamp);
        }
        let mut binding = [0; 32];
        binding.copy_from_slice(digest.finish().as_ref());
        Ok(binding)
    }

    fn key(self, gateway: &str) -> Key {
        (
            gateway.to_owned(),
            self.space.clone(),
            self.session.to_owned(),
        )
    }
}

fn right_code(right: Right) -> i64 {
    match right {
        Right::Send => 1,
        Right::Read => 2,
        Right::Interrupt => 3,
        Right::Approve => 4,
        Right::Direct => 5,
    }
}

fn read_grant(row: &Row<'_>) -> rusqlite::Result<Grant> {
    let right = match row.get(2)? {
        1 => Right::Send,
        2 => Right::Read,
        3 => Right::Interrupt,
        4 => Right::Approve,
        5 => Right::Direct,
        invalid => return Err(rusqlite::Error::IntegralValueOutOfRange(2, invalid)),
    };
    let state = match row.get(3)? {
        0 => GrantState::Pending,
        1 => GrantState::Granted,
        invalid => return Err(rusqlite::Error::IntegralValueOutOfRange(3, invalid)),
    };
    Ok(Grant {
        id: row.get(0)?,
        recipient: row.get(1)?,
        right,
        state,
    })
}

fn accepted(
    db: &Connection,
    scope: Scope<'_>,
    actor: Stamp,
    right: Right,
) -> Result<Option<Grant>> {
    Ok(db
        .query_row(
            "SELECT id,recipient,right,accepted FROM space_session_grant
         WHERE space=?1 AND session=?2 AND recipient=?3 AND right=?4 AND accepted=1",
            params![
                scope.space.to_bytes(),
                scope.session,
                actor,
                right_code(right)
            ],
            read_grant,
        )
        .optional()?)
}

impl Sharing {
    /// Forget continuity at the host's session/room lifecycle boundary, before
    /// any new roster or assignment takes effect. No I/O and no automatic relink.
    pub fn retire(&mut self, space: &SharedSpaceId, session: &str) {
        self.live
            .retain(|(_, room, local), _| room != space || local != session);
    }

    /// Private host inventory of candidates, not an access check. Revalidate
    /// the live owner and scope with `revision` before showing or using one.
    pub fn linked(&self, store: &Spaces, space: &SharedSpaceId) -> Vec<(String, Stamp)> {
        self.live
            .iter()
            .filter(|((gateway, room, _), _)| gateway == &store.gateway && room == space)
            .map(|((_, _, session), link)| (session.clone(), link.owner))
            .collect()
    }

    fn active(
        &mut self,
        db: &Connection,
        gateway: &str,
        scope: Scope<'_>,
    ) -> Result<Option<Continuity>> {
        let key = scope.key(gateway);
        let Some(expected) = self.live.get(&key).copied() else {
            scope.binding()?;
            return Ok(None);
        };
        let check = (|| {
            let binding = scope.binding()?;
            if binding != expected.binding {
                return Ok(false);
            }
            let current = db.query_row(
                "SELECT h.binding,h.revision FROM space_session_share h JOIN space s ON s.id=h.space
                 WHERE s.gateway=?1 AND h.space=?2 AND h.session=?3",
                params![gateway, scope.space.to_bytes(), scope.session],
                |row| Ok((row.get::<_, Stamp>(0)?, row.get::<_, Stamp>(1)?)),
            ).optional()?;
            Ok(current == Some((binding, expected.revision)))
        })();
        if matches!(check, Ok(true)) {
            return Ok(Some(expected));
        }
        // Missing schema (for example a restore before the first link) and a
        // mismatched row both retire continuity, not just this operation.
        self.live.remove(&key);
        check.map(|_| None)
    }

    /// Local optimistic revision. Never reuse an earlier revision after a
    /// mutation; host callers compare it while holding the same authority fence.
    pub fn revision(&mut self, store: &Spaces, scope: Scope<'_>) -> Result<Option<Stamp>> {
        Ok(self
            .active(&store.db, &store.gateway, scope)?
            .map(|link| link.revision))
    }

    /// An owner explicitly shares their session before anyone can be invited.
    /// A fresh link discards all old rows, including after restart or rollback.
    pub fn link(&mut self, store: &mut Spaces, scope: Scope<'_>, actor: Stamp) -> Result<()> {
        if actor != scope.owner {
            return Err(denied());
        }
        let binding = scope.binding()?;
        let tx = store
            .db
            .transaction_with_behavior(TransactionBehavior::Exclusive)?;
        tx.execute_batch(SCHEMA)?;
        if self.active(&tx, &store.gateway, scope)?.is_some() {
            tx.commit()?;
            return Ok(());
        }
        let lifetime = fresh()?;
        remove_link(&tx, &store.gateway, scope)?;
        if tx.execute(
            "INSERT INTO space_session_share(space,session,binding,revision)
             SELECT id,?3,?4,?5 FROM space WHERE gateway=?1 AND id=?2",
            params![
                store.gateway,
                scope.space.to_bytes(),
                scope.session,
                binding,
                lifetime
            ],
        )? != 1
        {
            return Err(denied());
        }
        tx.commit()?;
        self.live.insert(
            scope.key(&store.gateway),
            Continuity {
                owner: actor,
                binding,
                revision: lifetime,
                lifetime,
            },
        );
        Ok(())
    }

    /// All changes are scoped to one live link. Detach is also allowed for the
    /// current owner after continuity is lost, and never reconstructs a link.
    pub fn change(
        &mut self,
        store: &mut Spaces,
        scope: Scope<'_>,
        actor: Stamp,
        change: Change,
    ) -> Result<()> {
        scope.binding()?;
        if !scope.contains(actor) {
            return Err(denied());
        }
        let tx = store
            .db
            .transaction_with_behavior(TransactionBehavior::Exclusive)?;
        if matches!(change, Change::Detach) {
            if actor != scope.owner {
                return Err(denied());
            }
            if tx.query_row(
                "SELECT EXISTS(SELECT 1 FROM sqlite_schema WHERE name='space_session_share')",
                [],
                |row| row.get::<_, bool>(0),
            )? {
                remove_link(&tx, &store.gateway, scope)?;
            }
            tx.commit()?;
            self.live.remove(&scope.key(&store.gateway));
            return Ok(());
        }
        let Some(mut live) = self.active(&tx, &store.gateway, scope)? else {
            return Err(denied());
        };
        apply(&tx, scope, actor, change)?;
        live.revision = fresh()?;
        if tx.execute(
            "UPDATE space_session_share SET revision=?3 WHERE space=?1 AND session=?2",
            params![scope.space.to_bytes(), scope.session, live.revision],
        )? != 1
        {
            return Err(denied());
        }
        tx.commit()?;
        self.live.insert(scope.key(&store.gateway), live);
        Ok(())
    }

    /// Only the owner sees all rights. A participant sees just their own rows.
    pub fn grants(&mut self, store: &Spaces, scope: Scope<'_>, actor: Stamp) -> Result<Vec<Grant>> {
        if !scope.contains(actor) {
            return Err(denied());
        }
        let tx = store.db.unchecked_transaction()?;
        if self.active(&tx, &store.gateway, scope)?.is_none() {
            return Ok(Vec::new());
        }
        let mut query = tx.prepare(
            "SELECT id,recipient,right,accepted FROM space_session_grant
             WHERE space=?1 AND session=?2 AND (?3=?4 OR recipient=?3) ORDER BY recipient,right",
        )?;
        Ok(query
            .query_map(
                params![scope.space.to_bytes(), scope.session, actor, scope.owner],
                read_grant,
            )?
            .collect::<rusqlite::Result<_>>()?)
    }

    pub fn authorize(
        &mut self,
        store: &Spaces,
        scope: Scope<'_>,
        actor: Stamp,
        right: Right,
    ) -> Result<Consent> {
        if !scope.contains(actor) {
            return Err(denied());
        }
        let tx = store.db.unchecked_transaction()?;
        let link = self
            .active(&tx, &store.gateway, scope)?
            .ok_or_else(denied)?;
        let basis = if actor == scope.owner && right == Right::Send {
            Basis::OwnerMention(actor)
        } else {
            Basis::Accepted(accepted(&tx, scope, actor, right)?.ok_or_else(denied)?)
        };
        Ok(Consent {
            lifetime: link.lifetime,
            basis,
        })
    }

    pub fn current(&mut self, store: &Spaces, scope: Scope<'_>, consent: &Consent) -> Result<bool> {
        let tx = store.db.unchecked_transaction()?;
        let Some(link) = self.active(&tx, &store.gateway, scope)? else {
            return Ok(false);
        };
        if link.lifetime != consent.lifetime {
            return Ok(false);
        }
        Ok(match consent.basis {
            Basis::OwnerMention(actor) => actor == scope.owner && scope.contains(actor),
            Basis::Accepted(grant) => {
                scope.contains(grant.recipient)
                    && accepted(&tx, scope, grant.recipient, grant.right)? == Some(grant)
            }
        })
    }
}

fn remove_link(db: &Connection, gateway: &str, scope: Scope<'_>) -> Result<()> {
    db.execute(
        "DELETE FROM space_session_share WHERE space=?2 AND session=?3
         AND EXISTS(SELECT 1 FROM space WHERE gateway=?1 AND id=?2)",
        params![gateway, scope.space.to_bytes(), scope.session],
    )?;
    Ok(())
}

fn apply(db: &Connection, scope: Scope<'_>, actor: Stamp, change: Change) -> Result<()> {
    let owner = actor == scope.owner;
    let space = scope.space.to_bytes();
    if let Change::Invite { recipient, right } = change {
        if !owner || recipient == actor || !scope.contains(recipient) {
            return Err(denied());
        }
        if db.execute(
            "INSERT INTO space_session_grant(space,session,id,recipient,right,accepted)
             VALUES (?1,?2,?3,?4,?5,0) ON CONFLICT(space,session,recipient,right) DO NOTHING",
            params![space, scope.session, fresh()?, recipient, right_code(right)],
        )? != 1
        {
            return Err(denied());
        }
        return Ok(());
    }
    let (id, state, by_owner) = match change {
        Change::Accept { invite } | Change::Decline { invite } => {
            (invite, GrantState::Pending, false)
        }
        Change::Cancel { invite } => (invite, GrantState::Pending, true),
        Change::Revoke { grant } => (grant, GrantState::Granted, true),
        Change::Leave { grant } => (grant, GrantState::Granted, false),
        Change::Invite { .. } | Change::Detach => return Err(denied()),
    };
    let row = db.query_row(
        "SELECT id,recipient,right,accepted FROM space_session_grant WHERE space=?1 AND session=?2 AND id=?3",
        params![space, scope.session, id], read_grant,
    ).optional()?.filter(|row| row.state == state && if by_owner { owner } else { row.recipient == actor })
        .ok_or_else(denied)?;
    let changed = if matches!(change, Change::Accept { .. }) {
        db.execute(
            "UPDATE space_session_grant SET id=?4,accepted=1 WHERE space=?1 AND session=?2 AND id=?3",
            params![space, scope.session, row.id, fresh()?],
        )?
    } else {
        db.execute(
            "DELETE FROM space_session_grant WHERE space=?1 AND session=?2 AND id=?3",
            params![space, scope.session, row.id],
        )?
    };
    if changed != 1 {
        return Err(denied());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::private::tests::Directory;

    const OWNER: Stamp = [1; 32];
    const BOB: Stamp = [2; 32];
    const CAROL: Stamp = [3; 32];
    const ROSTER: &[Stamp] = &[OWNER, BOB, CAROL];

    fn scope(space: &SharedSpaceId) -> Scope<'_> {
        Scope {
            space,
            session: "session",
            owner: OWNER,
            assignment: [8; 32],
            boot: [9; 32],
            audience: ROSTER,
        }
    }

    fn invite(right: Right) -> Change {
        Change::Invite {
            recipient: BOB,
            right,
        }
    }

    fn id(
        sharing: &mut Sharing,
        db: &Spaces,
        scope: Scope<'_>,
        right: Right,
        state: GrantState,
    ) -> Stamp {
        sharing
            .grants(db, scope, BOB)
            .unwrap()
            .into_iter()
            .find(|row| row.right == right && row.state == state)
            .unwrap()
            .id
    }

    fn grant(sharing: &mut Sharing, db: &mut Spaces, scope: Scope<'_>, right: Right) -> Stamp {
        sharing.change(db, scope, OWNER, invite(right)).unwrap();
        let pending = id(sharing, db, scope, right, GrantState::Pending);
        sharing
            .change(db, scope, BOB, Change::Accept { invite: pending })
            .unwrap();
        let granted = id(sharing, db, scope, right, GrantState::Granted);
        assert_ne!(pending, granted);
        granted
    }

    #[test]
    fn owner_mention_requires_a_live_link_not_a_self_invite() {
        let dir = Directory::new();
        let mut db = Spaces::open(&dir.0, "host").unwrap();
        let space = db.create().unwrap();
        let scope = scope(&space);
        let mut sharing = Sharing::default();
        assert!(sharing.authorize(&db, scope, OWNER, Right::Send).is_err());
        sharing.link(&mut db, scope, OWNER).unwrap();
        let proof = sharing.authorize(&db, scope, OWNER, Right::Send).unwrap();
        assert!(sharing.current(&db, scope, &proof).unwrap());
        assert!(sharing.grants(&db, scope, OWNER).unwrap().is_empty());
        for right in [Right::Direct, Right::Read, Right::Interrupt, Right::Approve] {
            assert!(sharing.authorize(&db, scope, OWNER, right).is_err());
        }
        sharing
            .change(&mut db, scope, OWNER, Change::Detach)
            .unwrap();
        assert!(!sharing.current(&db, scope, &proof).unwrap());
        sharing.link(&mut db, scope, OWNER).unwrap();
        assert!(!sharing.current(&db, scope, &proof).unwrap());
    }

    #[test]
    fn owner_link_and_recipient_acceptance_are_both_required() {
        let dir = Directory::new();
        let mut db = Spaces::open(&dir.0, "host").unwrap();
        let space = db.create().unwrap();
        let scope = scope(&space);
        let mut sharing = Sharing::default();
        let right = Right::Send;
        assert!(sharing.link(&mut db, scope, BOB).is_err());
        assert!(
            sharing
                .change(&mut db, scope, OWNER, invite(right))
                .is_err()
        );
        assert!(sharing.authorize(&db, scope, BOB, right).is_err());
        let schema: bool = db
            .db
            .query_row(
                "SELECT EXISTS(SELECT 1 FROM sqlite_schema WHERE name='space_session_share')",
                [],
                |row| row.get(0),
            )
            .unwrap();
        assert!(!schema);
        sharing.link(&mut db, scope, OWNER).unwrap();
        let linked = sharing.revision(&db, scope).unwrap().unwrap();
        assert_eq!(sharing.linked(&db, &space), [("session".to_owned(), OWNER)]);
        assert!(sharing.change(&mut db, scope, BOB, invite(right)).is_err());
        assert!(
            sharing
                .change(
                    &mut db,
                    scope,
                    OWNER,
                    Change::Invite {
                        recipient: [7; 32],
                        right
                    }
                )
                .is_err()
        );
        assert!(
            sharing
                .change(
                    &mut db,
                    scope,
                    OWNER,
                    Change::Invite {
                        recipient: OWNER,
                        right
                    }
                )
                .is_err()
        );
        assert_eq!(sharing.revision(&db, scope).unwrap(), Some(linked));
        sharing
            .change(&mut db, scope, OWNER, invite(right))
            .unwrap();
        let pending_revision = sharing.revision(&db, scope).unwrap().unwrap();
        assert_ne!(pending_revision, linked);
        let pending = id(&mut sharing, &db, scope, right, GrantState::Pending);
        assert!(sharing.authorize(&db, scope, BOB, right).is_err());
        assert!(sharing.grants(&db, scope, CAROL).unwrap().is_empty());
        assert_eq!(sharing.grants(&db, scope, OWNER).unwrap().len(), 1);
        assert!(
            sharing
                .change(&mut db, scope, CAROL, Change::Accept { invite: pending })
                .is_err()
        );
        assert!(
            sharing
                .change(&mut db, scope, OWNER, Change::Accept { invite: pending })
                .is_err()
        );
        assert!(
            sharing
                .change(&mut db, scope, OWNER, invite(right))
                .is_err()
        );
        sharing
            .change(&mut db, scope, BOB, Change::Accept { invite: pending })
            .unwrap();
        assert_ne!(
            sharing.revision(&db, scope).unwrap(),
            Some(pending_revision)
        );
        assert!(
            sharing
                .change(&mut db, scope, BOB, Change::Accept { invite: pending })
                .is_err()
        );
        assert!(sharing.authorize(&db, scope, BOB, right).is_ok());
        assert!(sharing.authorize(&db, scope, OWNER, right).is_ok());
        assert!(sharing.authorize(&db, scope, CAROL, right).is_err());
    }

    #[test]
    fn rights_revoke_and_leave_independently() {
        let dir = Directory::new();
        let mut db = Spaces::open(&dir.0, "host").unwrap();
        let space = db.create().unwrap();
        let scope = scope(&space);
        let mut sharing = Sharing::default();
        sharing.link(&mut db, scope, OWNER).unwrap();
        let send = grant(&mut sharing, &mut db, scope, Right::Send);
        let consent = sharing.authorize(&db, scope, BOB, Right::Send).unwrap();
        fn reusable<T: Clone + Send + Sync>(_: &T) {}
        reusable(&consent);
        let other = [Right::Direct, Right::Read, Right::Interrupt, Right::Approve];
        for right in other {
            assert!(sharing.authorize(&db, scope, BOB, right).is_err());
        }
        let others = other.map(|right| {
            let id = grant(&mut sharing, &mut db, scope, right);
            let consent = sharing.authorize(&db, scope, BOB, right).unwrap();
            (id, consent)
        });
        assert!(sharing.current(&db, scope, &consent).unwrap());
        assert!(
            sharing
                .change(&mut db, scope, BOB, Change::Revoke { grant: send })
                .is_err()
        );
        assert!(
            sharing
                .change(&mut db, scope, OWNER, Change::Leave { grant: send })
                .is_err()
        );
        sharing
            .change(&mut db, scope, OWNER, Change::Revoke { grant: send })
            .unwrap();
        assert!(!sharing.current(&db, scope, &consent).unwrap());
        assert_ne!(grant(&mut sharing, &mut db, scope, Right::Send), send);
        assert!(!sharing.current(&db, scope, &consent).unwrap());
        for (id, consent) in others {
            assert!(sharing.current(&db, scope, &consent).unwrap());
            assert!(
                sharing
                    .change(&mut db, scope, CAROL, Change::Leave { grant: id })
                    .is_err()
            );
            sharing
                .change(&mut db, scope, BOB, Change::Leave { grant: id })
                .unwrap();
            assert!(!sharing.current(&db, scope, &consent).unwrap());
        }
        assert!(sharing.authorize(&db, scope, BOB, Right::Send).is_ok());
    }

    #[test]
    fn direct_requires_separate_consent_and_is_not_regranted() {
        let dir = Directory::new();
        let mut db = Spaces::open(&dir.0, "host").unwrap();
        let space = db.create().unwrap();
        let scope = scope(&space);
        let mut sharing = Sharing::default();
        sharing.link(&mut db, scope, OWNER).unwrap();
        assert!(sharing.authorize(&db, scope, BOB, Right::Direct).is_err());
        let send = grant(&mut sharing, &mut db, scope, Right::Send);
        assert!(sharing.authorize(&db, scope, BOB, Right::Direct).is_err());

        let before_invite = sharing.revision(&db, scope).unwrap();
        sharing
            .change(&mut db, scope, OWNER, invite(Right::Direct))
            .unwrap();
        let before_accept = sharing.revision(&db, scope).unwrap();
        assert_ne!(before_accept, before_invite);
        assert!(sharing.authorize(&db, scope, BOB, Right::Direct).is_err());
        let pending = id(&mut sharing, &db, scope, Right::Direct, GrantState::Pending);
        sharing
            .change(&mut db, scope, BOB, Change::Accept { invite: pending })
            .unwrap();
        assert_ne!(sharing.revision(&db, scope).unwrap(), before_accept);
        let consent = sharing.authorize(&db, scope, BOB, Right::Direct).unwrap();
        let direct = id(&mut sharing, &db, scope, Right::Direct, GrantState::Granted);

        sharing
            .change(&mut db, scope, OWNER, Change::Revoke { grant: send })
            .unwrap();
        assert!(sharing.current(&db, scope, &consent).unwrap());
        for right in [Right::Send, Right::Read, Right::Interrupt, Right::Approve] {
            assert!(sharing.authorize(&db, scope, BOB, right).is_err());
        }
        sharing
            .change(&mut db, scope, OWNER, Change::Revoke { grant: direct })
            .unwrap();
        assert!(!sharing.current(&db, scope, &consent).unwrap());
        grant(&mut sharing, &mut db, scope, Right::Send);
        assert!(sharing.authorize(&db, scope, BOB, Right::Direct).is_err());

        assert_ne!(grant(&mut sharing, &mut db, scope, Right::Direct), direct);
        assert!(!sharing.current(&db, scope, &consent).unwrap());
        let consent = sharing.authorize(&db, scope, BOB, Right::Direct).unwrap();
        sharing
            .change(&mut db, scope, OWNER, Change::Detach)
            .unwrap();
        sharing.link(&mut db, scope, OWNER).unwrap();
        assert!(sharing.grants(&db, scope, OWNER).unwrap().is_empty());
        assert!(sharing.authorize(&db, scope, BOB, Right::Direct).is_err());
        assert!(!sharing.current(&db, scope, &consent).unwrap());
    }

    #[test]
    fn decline_cancel_and_detach_do_not_reuse_consent() {
        let dir = Directory::new();
        let mut db = Spaces::open(&dir.0, "host").unwrap();
        let space = db.create().unwrap();
        let scope = scope(&space);
        let mut sharing = Sharing::default();
        sharing.link(&mut db, scope, OWNER).unwrap();
        sharing
            .change(&mut db, scope, OWNER, invite(Right::Read))
            .unwrap();
        let declined = id(&mut sharing, &db, scope, Right::Read, GrantState::Pending);
        assert!(
            sharing
                .change(&mut db, scope, OWNER, Change::Decline { invite: declined })
                .is_err()
        );
        sharing
            .change(&mut db, scope, BOB, Change::Decline { invite: declined })
            .unwrap();
        sharing
            .change(&mut db, scope, OWNER, invite(Right::Read))
            .unwrap();
        let canceled = id(&mut sharing, &db, scope, Right::Read, GrantState::Pending);
        assert_ne!(declined, canceled);
        assert!(
            sharing
                .change(&mut db, scope, BOB, Change::Accept { invite: declined })
                .is_err()
        );
        assert!(
            sharing
                .change(&mut db, scope, BOB, Change::Cancel { invite: canceled })
                .is_err()
        );
        sharing
            .change(&mut db, scope, OWNER, Change::Cancel { invite: canceled })
            .unwrap();
        assert!(
            sharing
                .change(&mut db, scope, BOB, Change::Accept { invite: canceled })
                .is_err()
        );
        grant(&mut sharing, &mut db, scope, Right::Read);
        let consent = sharing.authorize(&db, scope, BOB, Right::Read).unwrap();
        assert!(sharing.change(&mut db, scope, BOB, Change::Detach).is_err());
        sharing
            .change(&mut db, scope, OWNER, Change::Detach)
            .unwrap();
        assert!(!sharing.current(&db, scope, &consent).unwrap());
        assert_eq!(sharing.revision(&db, scope).unwrap(), None);
        assert!(sharing.linked(&db, &space).is_empty());
        sharing.link(&mut db, scope, OWNER).unwrap();
        assert!(sharing.grants(&db, scope, OWNER).unwrap().is_empty());
        assert!(sharing.authorize(&db, scope, BOB, Right::Read).is_err());
    }

    #[test]
    fn scope_binds_gateway_space_session_owner_assignment_roster_and_boot() {
        let dir = Directory::new();
        let mut db = Spaces::open(&dir.0, "host").unwrap();
        let foreign = Spaces::open(&dir.0, "foreign").unwrap();
        let space = db.create().unwrap();
        let second = db.create().unwrap();
        let scope = scope(&space);
        let mut sharing = Sharing::default();
        for changed in [
            Scope {
                space: &second,
                ..scope
            },
            Scope {
                session: "other",
                ..scope
            },
            Scope {
                owner: CAROL,
                ..scope
            },
            Scope {
                assignment: [5; 32],
                ..scope
            },
            Scope {
                boot: [5; 32],
                ..scope
            },
            Scope {
                audience: &[OWNER, BOB, [4; 32]],
                ..scope
            },
            Scope {
                audience: &[OWNER, BOB, BOB],
                ..scope
            },
            Scope {
                audience: &[OWNER, BOB],
                ..scope
            },
        ] {
            sharing.link(&mut db, scope, OWNER).unwrap();
            grant(&mut sharing, &mut db, scope, Right::Send);
            let consent = sharing.authorize(&db, scope, BOB, Right::Send).unwrap();
            assert!(foreign.ids().unwrap().is_empty());
            assert!(sharing.linked(&foreign, &space).is_empty());
            assert!(!sharing.current(&foreign, scope, &consent).unwrap());
            assert!(!sharing.current(&db, changed, &consent).unwrap_or(false));
            if changed.space == scope.space && changed.session == scope.session {
                assert!(!sharing.current(&db, scope, &consent).unwrap());
                assert!(sharing.grants(&db, scope, OWNER).unwrap().is_empty());
            } else {
                assert!(sharing.current(&db, scope, &consent).unwrap());
            }
            sharing.retire(&space, scope.session);
            assert!(!sharing.current(&db, scope, &consent).unwrap());
        }
    }

    #[test]
    fn archive_restore_denies_prior_session_grants() {
        use vis_store::{NewSession, SessionStore};

        let dir = Directory::new();
        let mut db = Spaces::open(&dir.0, "host").unwrap();
        let space = db.create().unwrap();
        let sessions = crate::SqliteStore::memory().unwrap();
        let sid = sessions
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let live_scope = || {
            let mut assignment = [0; 32];
            assignment[..8]
                .copy_from_slice(&sessions.steering_assignment(&sid).unwrap().to_le_bytes());
            Scope {
                session: &sid,
                assignment,
                ..scope(&space)
            }
        };
        let mut sharing = Sharing::default();
        let before = live_scope();
        sharing.link(&mut db, before, OWNER).unwrap();
        let rights = [
            Right::Send,
            Right::Direct,
            Right::Read,
            Right::Interrupt,
            Right::Approve,
        ];
        let consents = rights.map(|right| {
            grant(&mut sharing, &mut db, before, right);
            sharing.authorize(&db, before, BOB, right).unwrap()
        });
        sessions.session_set_archived(&sid, false).unwrap();
        assert_eq!(live_scope().assignment, before.assignment);

        // The host never looks up sharing while the session is archived.
        sessions.session_set_archived(&sid, true).unwrap();
        let archived = live_scope().assignment;
        sessions.session_set_archived(&sid, false).unwrap();
        let restored = live_scope();
        for (right, consent) in rights.into_iter().zip(consents) {
            assert!(!sharing.current(&db, restored, &consent).unwrap());
            assert!(sharing.authorize(&db, restored, BOB, right).is_err());
        }
        assert_eq!(sharing.revision(&db, restored).unwrap(), None);
        assert_ne!(before.assignment, archived);
        assert_ne!(restored.assignment, archived);
    }

    #[test]
    fn reopen_keeps_continuity_but_restart_and_rollback_fail_closed() {
        let dir = Directory::new();
        let open = || Spaces::open(&dir.0, "host").unwrap();
        let snapshot = |db: &Spaces, name| {
            db.db
                .execute("VACUUM INTO ?1", [dir.0.join(name).to_str().unwrap()])
                .unwrap();
        };
        let restore = |name| {
            std::fs::copy(dir.0.join(name), dir.0.join("council-spaces.sqlite")).unwrap();
            open()
        };
        let mut db = open();
        let space = db.create().unwrap();
        let scope = scope(&space);
        let mut sharing = Sharing::default();
        snapshot(&db, "before-link");
        sharing.link(&mut db, scope, OWNER).unwrap();
        let send = grant(&mut sharing, &mut db, scope, Right::Send);
        let consent = sharing.authorize(&db, scope, BOB, Right::Send).unwrap();
        snapshot(&db, "before-revoke");
        drop(db);
        let mut db = open();
        assert!(sharing.current(&db, scope, &consent).unwrap());
        assert!(!Sharing::default().current(&db, scope, &consent).unwrap());
        sharing
            .change(&mut db, scope, OWNER, Change::Revoke { grant: send })
            .unwrap();
        drop(db);
        let mut db = restore("before-revoke");
        assert!(!sharing.current(&db, scope, &consent).unwrap());
        assert!(sharing.authorize(&db, scope, BOB, Right::Send).is_err());
        assert!(sharing.linked(&db, &space).is_empty());
        sharing.link(&mut db, scope, OWNER).unwrap();
        assert!(sharing.grants(&db, scope, OWNER).unwrap().is_empty());
        grant(&mut sharing, &mut db, scope, Right::Send);
        let next = sharing.authorize(&db, scope, BOB, Right::Send).unwrap();
        snapshot(&db, "current");
        drop(db);
        let db = restore("before-link");
        assert!(sharing.revision(&db, scope).is_err());
        drop(db);
        let db = restore("current");
        assert!(!sharing.current(&db, scope, &next).unwrap());
    }

    #[test]
    fn failed_mutation_keeps_the_previous_consent_revision() {
        let dir = Directory::new();
        let mut db = Spaces::open(&dir.0, "host").unwrap();
        let space = db.create().unwrap();
        let scope = scope(&space);
        let mut sharing = Sharing::default();
        sharing.link(&mut db, scope, OWNER).unwrap();
        let send = grant(&mut sharing, &mut db, scope, Right::Send);
        let consent = sharing.authorize(&db, scope, BOB, Right::Send).unwrap();
        let before = sharing.revision(&db, scope).unwrap();
        db.db
            .execute_batch(
                "CREATE TEMP TRIGGER fail_rotation BEFORE UPDATE ON space_session_share
            BEGIN SELECT RAISE(ABORT, 'fail revision'); END;",
            )
            .unwrap();
        assert!(
            sharing
                .change(&mut db, scope, OWNER, Change::Revoke { grant: send })
                .is_err()
        );
        assert_eq!(sharing.revision(&db, scope).unwrap(), before);
        assert!(sharing.current(&db, scope, &consent).unwrap());
    }
}
