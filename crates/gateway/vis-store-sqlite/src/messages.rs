//! The messages of a turn: `session_message` holds one row for each.
use crate::{Result, new_id, payload};
use rusqlite::{Connection, params};
use vis_contract::gateway::StepUserInput;
use vis_store::NewTurn;

/// The text that started turn `q`. A Council message keeps its text in its entry.
macro_rules! request {
    () => {
        "(SELECT coalesce(m.content,e.content) FROM session_message m
    LEFT JOIN council_entry e ON e.id=m.council_entry_id WHERE m.turn_id=q.id AND m.position=1)"
    };
}
pub(crate) use request;

/// The messages sent into step `i`, as the JSON of `StepUserInput`. NULL without one.
macro_rules! step_input {
    () => {
        "(SELECT json_group_array(json_patch('{}',json_object(
    'queued_turn_id',m.queued_turn_id,'request',m.content,'display_request',m.display_content,
    'attachment_previews',json(m.attachments))) ORDER BY m.position)
    FROM session_message m WHERE m.iteration_id=i.id HAVING count(*)>0)"
    };
}
pub(crate) use step_input;

/// Save the messages that start a turn, after the turn row. The author of a Council message
/// is the session of its entry. A verified login supplies a person.
pub(crate) fn start(db: &Connection, turn: &str, input: &NewTurn, now: i64) -> Result<()> {
    let Some(first) = input.council_entry_id else {
        let request = input.user_request.as_deref().unwrap_or_default();
        let shown = input
            .display_request
            .as_deref()
            .filter(|shown| !shown.trim().is_empty() && *shown != request);
        crate::execute_cached(
            db,
            "INSERT INTO session_message(id,turn_id,position,author_kind,content,display_content,created_at,author_person_id)
             VALUES(?1,?2,1,CASE WHEN ?6 IS NULL THEN 'unknown' ELSE 'person' END,?3,?4,?5,?6)",
            params![new_id(db)?, turn, request, shown, now,input.author_person_id],
        )?;
        return Ok(());
    };
    for (position, entry) in std::iter::once(&first)
        .chain(&input.council_later_entry_ids)
        .enumerate()
    {
        crate::execute_cached(
            db,
            "INSERT INTO session_message(id,turn_id,position,author_kind,author_session_id,council_entry_id,created_at)
             VALUES(?1,?2,?3+1,'agent',(SELECT author_sid FROM council_entry WHERE id=?4),?4,?5)",
            params![new_id(db)?, turn, position, entry, now],
        )?;
    }
    Ok(())
}

#[cfg(test)]
mod tests;

/// The queue receipt can commit before the step. Keep authorship across that gap.
pub(crate) fn stage(db: &Connection, sent: &vis_store::SentMessage, now: i64) -> Result<()> {
    let changed = crate::execute_cached(db,
        "INSERT INTO session_message(id,turn_id,position,author_kind,author_person_id,queued_turn_id,created_at)
         SELECT ?1,?2,(SELECT max(position)+1 FROM session_message WHERE turn_id=?2),
                CASE WHEN ?3 IS NULL THEN 'unknown' ELSE 'person' END,?3,?4,?5
         WHERE NOT EXISTS(SELECT 1 FROM session_message WHERE turn_id=?2 AND queued_turn_id=?4)",
        params![new_id(db)?,sent.into_turn_id,sent.author_person_id,sent.queued_turn_id,now])?;
    if changed != 1 {
        return Err(crate::Error::Invalid("Duplicate queued message"));
    }
    Ok(())
}

/// Save the messages that the running turn received before this step.
pub(crate) fn deliver(
    db: &Connection,
    turn: &str,
    iteration: &str,
    input: &[StepUserInput],
    now: i64,
) -> Result<()> {
    for message in input {
        if crate::execute_cached(db,
            "UPDATE session_message SET iteration_id=?3,content=?4,display_content=?5,attachments=?6
             WHERE turn_id=?1 AND queued_turn_id=?2 AND iteration_id IS NULL AND content IS NULL",
            params![turn,message.queued_turn_id.as_str(),iteration,message.request,message.display_request,message.attachment_previews.as_ref().map(payload::pack).transpose()?])?==1 { continue; }
        // A legacy delivery without a receipt has no verified author.
        crate::execute_cached(
            db,
            "INSERT INTO session_message(id,turn_id,position,iteration_id,author_kind,content,display_content,attachments,queued_turn_id,created_at)
             VALUES(?1,?2,(SELECT coalesce(max(position),0)+1 FROM session_message WHERE turn_id=?2),?3,'unknown',?4,?5,?6,?7,?8)",
            params![
                new_id(db)?,
                turn,
                iteration,
                message.request,
                message.display_request,
                message.attachment_previews.as_ref().map(payload::pack).transpose()?,
                message.queued_turn_id.as_str(),
                now
            ],
        )?;
    }
    Ok(())
}

/// Copy the messages of a turn to its copy `new`. `step` gives the copy of an iteration;
/// a message of an iteration without a copy stays out.
pub(crate) fn copy<'a>(
    db: &Connection,
    old: &str,
    new: &str,
    step: impl Fn(&str) -> Option<&'a str>,
) -> Result<()> {
    let found = crate::rows(
        db,
        "SELECT id,iteration_id FROM session_message WHERE turn_id=?1
         AND (queued_turn_id IS NULL OR iteration_id IS NOT NULL) ORDER BY position",
        [old],
        |r| Ok((r.get::<_, String>(0)?, r.get::<_, Option<String>>(1)?)),
    )?;
    for (id, iteration) in found {
        let to = iteration.as_deref().map(&step);
        if to == Some(None) {
            continue;
        }
        crate::execute_cached(
            db,
            "INSERT INTO session_message(id,turn_id,position,iteration_id,author_kind,author_person_id,author_session_id,
                content,display_content,council_entry_id,attachments,queued_turn_id,created_at)
             SELECT ?2,?3,position,?4,author_kind,author_person_id,author_session_id,
                content,display_content,council_entry_id,attachments,queued_turn_id,created_at
             FROM session_message WHERE id=?1",
            params![id, new_id(db)?, new, to.flatten()],
        )?;
    }
    Ok(())
}
