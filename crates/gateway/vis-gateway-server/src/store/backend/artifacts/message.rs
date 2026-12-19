//! One private reference per root message. The host resolves both sessions
//! from trusted Council membership rows under the store worker's authority
//! lock. Never infer a subject from a ping or accept these values on the wire.
use super::*;
use vis_store::{CouncilStore, NewCouncilEntry};

pub(in crate::store) struct Session<'a> {
    pub id: &'a str,
    pub request: Request,
}

/// The message fingerprint commits to the attachment in the same transaction
/// as its recipients. Neither the descriptor nor an access token is in the text.
pub(in crate::store) struct Attachment {
    entry: i64,
    author: String,
    key: String,
    fingerprint: String,
    recipient: String,
    session: String,
    membership: NonZeroU64,
    scope: String,
    descriptor: Descriptor,
}

impl Archive {
    pub(in crate::store) fn attach(
        &self,
        council: &vis_store_sqlite::SqliteStore,
        author: Session<'_>,
        recipient: Session<'_>,
        mut message: NewCouncilEntry,
        descriptor: &Descriptor,
    ) -> Result<Attachment> {
        let publish = self.deadline(&author.request, Action::Publish, descriptor)?;
        let fetch = self.deadline(&recipient.request, Action::Fetch, descriptor)?;
        let scope = &author.request.scope;
        if scope != &recipient.request.scope
            || message.group_id.as_ref() != Some(scope)
            || message.author_session_id != author.id
            || author.id == recipient.id
            || [
                author.id,
                recipient.id,
                &message.idempotency_key,
                &message.activation_id,
            ]
            .iter()
            .any(|id| id.is_empty() || id.trim() != *id)
            || message.source != "host"
            || message.source_ref.is_some()
            || message.thread_id.is_some()
            || message.reply_to.is_some()
            || !self.db.contains(revision(scope, descriptor))?
        {
            return Err(denied());
        }
        let binding = serde_json::json!([
            "council-artifact",
            scope,
            author.id,
            author.request.membership,
            recipient.id,
            recipient.request.subject,
            recipient.request.membership,
            message.idempotency_key,
            message.activation_id,
            message.title,
            message.content,
            message.reply_required,
            descriptor.publisher(),
            descriptor.name(),
            descriptor.revision(),
            descriptor.media_type(),
            descriptor.size(),
            descriptor.digest()
        ]);
        message.fingerprint =
            vis_codec::etag::sha256_hex(&serde_json::to_vec(&binding).map_err(|_| denied())?);
        let recipients = [recipient.id.to_owned()];
        if !live(publish.min(fetch)) {
            return Err(denied());
        }
        let stored = council
            .council_insert_guarded(&message, &recipients, false, || live(publish.min(fetch)))?;
        if stored.fingerprint != message.fingerprint
            || stored.entry.ping != recipients
            || stored.entry.group_id != message.group_id
            || stored.entry.author_session_id != author.id
        {
            return Err(denied());
        }
        Ok(Attachment {
            entry: stored.entry.entry_id,
            author: author.id.into(),
            key: message.idempotency_key,
            fingerprint: message.fingerprint,
            recipient: recipient.request.subject,
            session: recipient.id.into(),
            membership: recipient.request.membership,
            scope: recipient.request.scope,
            descriptor: descriptor.clone(),
        })
    }

    /// Check the persisted message and a new fetch request at delivery time.
    pub(in crate::store) fn read_attachment(
        &self,
        council: &dyn CouncilStore,
        reader: Session<'_>,
        attachment: &Attachment,
        deliver: impl FnOnce(Vec<u8>),
    ) -> Result<()> {
        if reader.id != attachment.session
            || reader.request.scope != attachment.scope
            || reader.request.subject != attachment.recipient
            || reader.request.membership != attachment.membership
        {
            return Err(denied());
        }
        self.deadline(&reader.request, Action::Fetch, &attachment.descriptor)?;
        let stored = council
            .council_replay(&attachment.author, &attachment.key)?
            .ok_or_else(denied)?;
        if stored.entry.entry_id != attachment.entry
            || stored.fingerprint != attachment.fingerprint
            || stored.entry.group_id.as_ref() != Some(&attachment.scope)
            || stored.entry.author_session_id != attachment.author
            || stored.entry.ping != [reader.id]
        {
            return Err(denied());
        }
        self.fetch(reader.request, &attachment.descriptor, deliver)
    }
}
