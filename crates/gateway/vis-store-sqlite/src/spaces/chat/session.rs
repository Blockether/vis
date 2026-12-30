//! Publish selected output from an existing shared session into ordinary chat.
use super::{
    Append, Connection, File, OptionalExtension, Origin, Result, SharedSpaceId, Spaces, Text,
    TransactionBehavior, append, denied, params, read_file,
};

type Stamp = [u8; 32];
const MAX_FILES: usize = 8;
const MAX_FILE_BYTES: usize = 1024 * 1024;
const MAX_TEXT_BYTES: usize = 256 * 1024;

/// Check a complete snapshot before offering it or publishing it to Space chat.
pub fn validate_files(files: &[File]) -> Result<()> {
    if files.len() > MAX_FILES {
        return Err(denied());
    }
    let mut remaining = MAX_FILE_BYTES;
    for (index, file) in files.iter().enumerate() {
        let name = &file.name;
        if name.is_empty()
            || name.len() > 255
            || name.trim() != name
            || name.ends_with('.')
            || name.contains(['/', '\\', ':'])
            || name.chars().any(char::is_control)
            || files.iter().take(index).any(|other| other.name == *name)
            || file.media_type.trim().is_empty()
            || file.media_type.len() > 255
            || file.media_type.chars().any(char::is_control)
        {
            return Err(denied());
        }
        remaining = remaining.checked_sub(file.bytes.len()).ok_or_else(denied)?;
    }
    Ok(())
}

#[derive(Clone, Copy)]
pub struct SessionPost<'a> {
    pub key: Stamp,
    pub session: &'a str,
    pub sender: &'a str,
    pub audience: &'a [Stamp],
    pub sent_at: i64,
    /// Empty only for a publication with files.
    pub body: &'a str,
    pub files: &'a [File],
}

impl std::fmt::Debug for SessionPost<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("SessionPost(..)")
    }
}

impl Spaces {
    /// Call with the gateway's publication fences held. The caller verifies the
    /// session link and reviewed admissions; `current` rechecks authority at commit.
    /// An exact retry returns the original ID and retains the original timestamp.
    pub fn chat_publish_session(
        &mut self,
        space: &SharedSpaceId,
        post: SessionPost<'_>,
        current: impl Fn() -> bool,
    ) -> Result<i64> {
        let body = if post.body.is_empty() && !post.files.is_empty() {
            None
        } else if post.body.trim().is_empty() || post.body.len() > MAX_TEXT_BYTES {
            return Err(denied());
        } else {
            Some(post.body)
        };
        if post.session.is_empty()
            || post.session.chars().any(char::is_control)
            || post.sender.trim().is_empty()
            || post.sender.chars().any(char::is_control)
            || post.audience.is_empty()
            || post.audience.contains(&[0; 32])
            || post.key == [0; 32]
        {
            return Err(denied());
        }
        validate_files(post.files)?;
        let mut audience = post.audience.to_vec();
        audience.sort_unstable();
        if audience.array_windows().any(|[left, right]| left == right) {
            return Err(denied());
        }
        let space = space.to_bytes();
        // DELETE journal mode must drain readers before the final authority check.
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Exclusive)?;
        let id = match matching_publication(&tx, &self.gateway, &space, post, body, &audience)? {
            Some(id) => id,
            None => append(
                &tx,
                &self.gateway,
                &space,
                Origin::Session(post.session),
                Append {
                    key: &post.key,
                    sender: post.sender,
                    audience: &audience,
                    sent_at: post.sent_at,
                    text: body.map(|body| Text {
                        body,
                        mentions: &[],
                        target: None,
                    }),
                    files: post.files,
                },
            )?,
        };
        if !current() {
            return Err(denied());
        }
        tx.commit()?;
        Ok(id)
    }
}

fn matching_publication(
    db: &Connection,
    gateway: &str,
    space: &[u8; 16],
    post: SessionPost<'_>,
    body: Option<&str>,
    audience: &[Stamp],
) -> Result<Option<i64>> {
    let id = db
        .query_row(
            "SELECT m.id FROM space_chat m JOIN space s ON s.id=m.space
         LEFT JOIN space_chat_text t ON t.space=m.space AND t.message=m.id
         WHERE s.gateway=?1 AND m.space=?2 AND m.request_key=?3
             AND m.session=?4 AND m.sender=?5 AND t.body IS ?6",
            params![gateway, space, post.key, post.session, post.sender, body],
            |row| row.get::<_, i64>(0),
        )
        .optional()?;
    // Any other row with this request key is rejected by the unique constraint.
    let Some(id) = id else { return Ok(None) };
    let stored_audience = db
        .prepare(
            "SELECT stamp FROM space_chat_audience WHERE space=?1 AND message=?2 ORDER BY stamp",
        )?
        .query_map(params![space, id], |row| row.get::<_, Stamp>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    if stored_audience != audience {
        return Err(denied());
    }
    let stored_files = db.prepare(
        "SELECT name,media_type,bytes FROM space_chat_file WHERE space=?1 AND message=?2 ORDER BY position",
    )?.query_map(params![space, id], read_file)?.collect::<rusqlite::Result<Vec<_>>>()?;
    if stored_files != post.files {
        return Err(denied());
    }
    Ok(Some(id))
}
