//! The original inputs stay with an answer. Removing a link prevents another
//! fetch, not access to a previously saved answer in the recipient's session.
use super::*;
use vis_contract::answer::{AnswerSources, AttachmentSource, MessageSource};

impl SqliteStore {
    /// Call after session admission. Never consult a live Space or follow a label.
    /// This describes delivered inputs, not which words influenced the model.
    pub fn answer_sources(
        &self,
        session: &str,
        turn: &str,
        state: &TurnStateId,
    ) -> vis_store::Result<Option<AnswerSources>> {
        self.read(|db| {
            const ANSWER: &str = text!(
                CHAIN,
                " SELECT q.id,s.content_json FROM chain c
                JOIN session_turn_soul q ON q.session_state_id=c.id
                JOIN session_turn_state s ON s.session_turn_soul_id=q.id
                WHERE q.id=?2 AND s.id=?3 AND s.status='done'"
            );
            let Some(Some(blocks)) =
                one(db, ANSWER, params![session, turn, state.as_str()], |r| {
                    answer(&mut Cells::new(r))
                })?
            else {
                return Ok(None);
            };
            if blocks.is_empty() {
                return Ok(None);
            }
            let messages = message_sources(db, turn, state)?;
            let turn_council_pings = rows(
                db,
                "SELECT p.entry_id FROM council_ping p
                 WHERE p.recipient_sid=?1 AND p.delivered_turn_id=?2 AND p.delivered_at IS NOT NULL
                   AND NOT EXISTS (SELECT 1 FROM session_message m
                                   WHERE m.turn_id=?2 AND m.council_entry_id=p.entry_id)
                 ORDER BY p.delivered_at,p.entry_id",
                params![session, turn],
                |row| row.get(0),
            )?;
            Ok(Some(AnswerSources {
                messages,
                turn_council_pings,
            }))
        })
    }
}

/// The messages that this state of `turn` got, each with its files.
fn message_sources(db: &Connection, turn: &str, state: &TurnStateId) -> Result<Vec<MessageSource>> {
    let mut messages: Vec<MessageSource> = Vec::new();
    let mut statement = db.prepare_cached(
        "SELECT m.id,m.council_entry_id,a.id,a.version,o.value
         FROM session_message m
         LEFT JOIN session_turn_iteration i ON i.id=m.iteration_id
         LEFT JOIN session_attachment a ON a.session_turn_soul_id=m.turn_id
           AND a.session_turn_iteration_id IS NULL AND a.audience!='user'
           AND (a.queued_turn_id=m.queued_turn_id OR
               (m.position=1 AND a.queued_turn_id IS NULL))
         LEFT JOIN session_attachment_meta o ON o.attachment_id=a.id AND o.key='origin'
         WHERE m.turn_id=?1 AND ((m.queued_turn_id IS NULL AND m.iteration_id IS NULL)
           OR i.session_turn_state_id=?2)
         ORDER BY m.position,a.position,a.id",
    )?;
    let mut inputs = statement.query(params![turn, state.as_str()])?;
    while let Some(row) = inputs.next()? {
        let message_id: String = row.get(0)?;
        if messages
            .last()
            .is_none_or(|last| last.message_id != message_id)
        {
            messages.push(MessageSource {
                message_id,
                council_entry_id: row.get(1)?,
                attachments: Vec::new(),
            });
        }
        if let Some(attachment_id) = row.get::<_, Option<String>>(2)? {
            let reported_origin = row
                .get::<_, Option<String>>(4)?
                .as_deref()
                .map(serde_json::from_str)
                .transpose()?;
            messages
                .last_mut()
                .ok_or(Error::Invalid("Missing input message"))?
                .attachments
                .push(AttachmentSource {
                    attachment_id,
                    version: row.get(3)?,
                    reported_origin,
                });
        }
    }
    Ok(messages)
}
