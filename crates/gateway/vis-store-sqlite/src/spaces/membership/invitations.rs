//! The host supplies authenticated addresses and a trusted, nondecreasing
//! millisecond clock. Return None if time is uncertain. Never accept caller time.
use super::*;
use ring::rand::{SecureRandom, SystemRandom};

/// Private lookup key, not a credential. The role and audience live in SQLite.
#[derive(Clone, Copy)]
pub struct Invitation([u8; 32]);

impl std::fmt::Debug for Invitation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Invitation").finish_non_exhaustive()
    }
}

impl Spaces {
    pub fn invite(
        &mut self,
        issuer: &Membership,
        recipient: &Address,
        role: Role,
        backlog: history::Backlog,
        expires_at: i64,
        clock: impl FnOnce() -> Option<i64>,
    ) -> Result<Invitation> {
        let mut id = [0; 32];
        SystemRandom::new().fill(&mut id).map_err(|_| denied())?;
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let space = &issuer.space;
        if !issuer.role.may_add(recipient, role)
            || lookup(&tx, &self.gateway, space, &issuer.actor)?.as_ref() != Some(issuer)
            || lookup(&tx, &self.gateway, space, recipient)?.is_some()
        {
            return Err(denied());
        }
        let now = clock()
            .filter(|&t| t >= 0 && t < expires_at)
            .ok_or_else(denied)?;
        tx.execute(
            "INSERT INTO space_invite
            (id,space,issuer,issuer_generation,recipient,revision,role,issued_at,expires_at)
            VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9)",
            params![
                id,
                space.to_bytes(),
                issuer.actor.0,
                issuer.generation,
                recipient.0,
                issuer.revision,
                role.name(),
                now,
                expires_at
            ],
        )?;
        backlog.bind(&tx, issuer, &id)?;
        tx.commit()?;
        Ok(Invitation(id))
    }

    /// Only the current owner or the original issuer in the same tenure may revoke.
    pub fn revoke_invitation(
        &mut self,
        actor: &Membership,
        invitation: Invitation,
        clock: impl FnOnce() -> Option<i64>,
    ) -> Result<()> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if lookup(&tx, &self.gateway, &actor.space, &actor.actor)?.as_ref() != Some(actor) {
            return Err(denied());
        }
        let now = clock().ok_or_else(denied)?;
        if tx.execute(
            "UPDATE space_invite SET revoked_at=?1 WHERE id=?2 AND space=?3
            AND (?4 OR (issuer=?5 AND issuer_generation=?6))
            AND consumed_at IS NULL AND revoked_at IS NULL AND issued_at<=?1",
            params![
                now,
                invitation.0,
                actor.space.to_bytes(),
                actor.role == Role::Owner,
                actor.actor.0,
                actor.generation
            ],
        )? != 1
        {
            return Err(denied());
        }
        tx.commit()?;
        Ok(())
    }

    /// Acquire the writer before reading. A failed final time check rolls back
    /// the provisional join. Even another pending invite cannot undo a removal.
    pub fn accept_invitation(
        &mut self,
        space: &SpaceId,
        recipient: &Address,
        invitation: Invitation,
        clock: impl FnOnce() -> Option<i64>,
    ) -> Result<()> {
        self.accept(space, recipient, None, invitation, clock)
            .map(|_| ())
    }

    /// The host authenticates the person and pins every selected session.
    /// Only an owner can admit them together without sharing prior history.
    /// Return the person’s generation, then session generations in request order.
    pub fn accept_invitation_with_sessions(
        &mut self,
        space: &SpaceId,
        recipient: &Address,
        sessions: &[Address],
        invitation: Invitation,
        clock: impl FnOnce() -> Option<i64>,
    ) -> Result<(u64, Vec<u64>)> {
        if !(1..=100).contains(&sessions.len()) {
            return Err(denied());
        }
        self.accept(space, recipient, Some(sessions), invitation, clock)?
            .ok_or_else(denied)
    }

    fn accept(
        &mut self,
        space: &SpaceId,
        recipient: &Address,
        sessions: Option<&[Address]>,
        invitation: Invitation,
        clock: impl FnOnce() -> Option<i64>,
    ) -> Result<Option<(u64, Vec<u64>)>> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let (issuer, generation, role) = tx.query_row(
            "SELECT issuer,issuer_generation,role FROM space_invite i
             WHERE id=?1 AND space=?2 AND recipient=?3 AND consumed_at IS NULL AND revoked_at IS NULL
             AND NOT EXISTS (SELECT 1 FROM space_member m WHERE m.space=i.space
                 AND m.participant=i.recipient AND m.generation>i.revision)",
            params![invitation.0, space.to_bytes(), recipient.0],
            |r| Ok((Address(r.get(0)?), r.get::<_, i64>(1)?, r.get::<_, String>(2)?)),
        ).optional()?.ok_or_else(denied)?;
        let current = lookup(&tx, &self.gateway, space, &issuer)?
            .filter(|m| m.generation == generation)
            .ok_or_else(denied)?;
        let role = Role::parse(&role)?;
        Self::apply(&tx, &self.gateway, &current, Change::Join(recipient, role))?;
        let joined = if let Some(sessions) = sessions {
            // Any roster change since issue invalidates consent.
            if current.role != Role::Owner
                || role != Role::Member
                || recipient.is_session()
                || !tx.query_row(
                    "SELECT NOT EXISTS (SELECT 1 FROM invite_backlog WHERE invite=i.id)
                     AND i.revision=?2 FROM space_invite i WHERE i.id=?1",
                    params![invitation.0, current.revision],
                    |row| row.get::<_, bool>(0),
                )?
            {
                return Err(denied());
            }
            let member = |who| lookup(&tx, &self.gateway, space, who)?.ok_or_else(denied);
            let mut generations = Vec::with_capacity(sessions.len());
            for session in sessions {
                // A verified session starts with its tag and host ID.
                if !session.is_session()
                    || !tx.query_row(
                        "SELECT lower(hex(substr(?1,2,32)))=?2",
                        params![session.0, self.gateway],
                        |row| row.get::<_, bool>(0),
                    )?
                {
                    return Err(denied());
                }
                Self::apply(
                    &tx,
                    &self.gateway,
                    &member(&issuer)?,
                    Change::Join(session, Role::Member),
                )?;
                generations.push(member(session)?.generation.cast_unsigned());
            }
            Some((member(recipient)?.generation.cast_unsigned(), generations))
        } else {
            history::disclose(&tx, &current, recipient, &invitation.0)?;
            None
        };
        let now = clock().ok_or_else(denied)?;
        if tx.execute(
            "UPDATE space_invite SET consumed_at=?1 WHERE id=?2
            AND issued_at<=?1 AND expires_at>?1 AND consumed_at IS NULL AND revoked_at IS NULL",
            params![now, invitation.0],
        )? != 1
        {
            return Err(denied());
        }
        tx.commit()?;
        Ok(joined)
    }
}
