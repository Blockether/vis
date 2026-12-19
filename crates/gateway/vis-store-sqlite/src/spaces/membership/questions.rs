//! Directed questions are not timeline entries. The host authenticates the
//! acting member on every call and supplies only explicitly shared, reviewed
//! text. Never attach transcripts, context, credentials or resource grants.
use super::*;
use ring::rand::{SecureRandom, SystemRandom};

/// Correlation only. The identifier cannot authorize a read or a reply.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct QuestionId([u8; 16]);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Kind {
    Question,
    Answer,
}

fn check_text(text: &str) -> Result<()> {
    if text.len() > 65536 || text.trim().is_empty() {
        return Err(denied());
    }
    Ok(())
}

impl Spaces {
    /// Both selected memberships must still be live in the sender's space.
    /// A change to an unrelated member does not invalidate either selection.
    pub fn ask(
        &mut self,
        sender: &Membership,
        recipient: &Membership,
        text: &str,
    ) -> Result<QuestionId> {
        check_text(text)?;
        if sender.space != recipient.space || sender.actor == recipient.actor {
            return Err(denied());
        }
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        for selected in [sender, recipient] {
            let current =
                lookup(&tx, &self.gateway, &sender.space, &selected.actor)?.ok_or_else(denied)?;
            if current.generation != selected.generation || current.role == Role::Guest {
                return Err(denied());
            }
        }
        let mut id = [0; 16];
        SystemRandom::new().fill(&mut id).map_err(|_| denied())?;
        tx.execute(
            "INSERT INTO space_question
            (id,space,sender,sender_generation,recipient,recipient_generation,question)
            VALUES (?1,?2,?3,?4,?5,?6,?7)",
            params![
                id,
                sender.space.to_bytes(),
                sender.actor.0,
                sender.generation,
                recipient.actor.0,
                recipient.generation,
                text
            ],
        )?;
        tx.commit()?;
        Ok(QuestionId(id))
    }

    /// Only IDs cross the queue. Resolve both parties again on delivery.
    /// Page a snapshot in ID order. Start a new scan for newly arrived items.
    pub fn inbox(
        &self,
        reader: &Membership,
        kind: Kind,
        after: Option<QuestionId>,
    ) -> Result<Vec<QuestionId>> {
        let mut stmt = self.db.prepare(
            "SELECT id FROM live_question WHERE gateway=?1 AND space=?2
            AND destination=?3 AND generation=?4 AND answered=?5
            AND (?6 IS NULL OR id>?6) ORDER BY id LIMIT 32",
        )?;
        let rows = stmt.query_map(
            params![
                self.gateway,
                reader.space.to_bytes(),
                reader.actor.0,
                reader.generation,
                kind == Kind::Answer,
                after.map(|id| id.0)
            ],
            |r| Ok(QuestionId(r.get(0)?)),
        )?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    /// A single final reply. Its destination is always the original sender.
    pub fn answer(&mut self, responder: &Membership, id: QuestionId, text: &str) -> Result<()> {
        check_text(text)?;
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if tx.execute(
            "UPDATE space_question SET answer=?1 WHERE id=?2 AND answer IS NULL
            AND EXISTS (SELECT 1 FROM live_question WHERE id=?2 AND gateway=?3 AND space=?4
                AND destination=?5 AND generation=?6 AND NOT answered)",
            params![
                text,
                id.0,
                self.gateway,
                responder.space.to_bytes(),
                responder.actor.0,
                responder.generation
            ],
        )? != 1
        {
            return Err(denied());
        }
        tx.commit()?;
        Ok(())
    }

    /// Synchronous handoff under the writer lock, as for history. Do not
    /// block, reenter the store or defer delivery of the text.
    pub fn deliver_question(
        &mut self,
        reader: &Membership,
        id: QuestionId,
        deliver: impl FnOnce(Kind, &Address, &str),
    ) -> Result<()> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let (answered, from, text) = tx
            .query_row(
                "SELECT answered,source,body FROM live_question
            WHERE id=?1 AND gateway=?2 AND space=?3 AND destination=?4 AND generation=?5",
                params![
                    id.0,
                    self.gateway,
                    reader.space.to_bytes(),
                    reader.actor.0,
                    reader.generation
                ],
                |row| {
                    Ok((
                        row.get::<_, bool>(0)?,
                        Address(row.get(1)?),
                        row.get::<_, String>(2)?,
                    ))
                },
            )
            .optional()?
            .ok_or_else(denied)?;
        deliver(
            if answered {
                Kind::Answer
            } else {
                Kind::Question
            },
            &from,
            &text,
        );
        Ok(())
    }
}
