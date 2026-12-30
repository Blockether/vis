//! One private reference per root message. The host resolves both sessions
//! from trusted Council membership rows under the store worker's authority
//! lock. Never infer a subject from a ping or accept these values on the wire.
use super::*;
use vis_contract::council::CouncilSource;
use vis_store::NewCouncilEntry;

/// Active host rows from the same authority snapshot as the grants. Never
/// derive these from message fields. Renew incarnation on reassignment or rejoin.
pub(in crate::store) struct Binding {
    pub gateway: String,
    pub scope: String,
    pub id: String,
    pub subject: String,
    pub membership: NonZeroU64,
    pub incarnation: NonZeroU64,
    pub expires_at: u64,
}

pub(in crate::store) struct Session<'a> {
    pub id: &'a str,
    pub request: Request,
    pub current: &'a dyn Fn() -> bool,
}

// Hash the message once, even when the recipient can fetch many revisions.
fn message_hash(
    message: &NewCouncilEntry,
    sender: &str,
    receiver: NonZeroU64,
    recipient: &Session<'_>,
) -> Result<String> {
    hash(&(
        "council-artifact",
        &message.space_id,
        &message.author_session_id,
        sender,
        receiver,
        recipient.id,
        &recipient.request.subject,
        recipient.request.membership,
        &message.idempotency_key,
        &message.activation_id,
        &message.title,
        &message.content,
        message.reply_required,
    ))
}

fn hash(value: &impl serde::Serialize) -> Result<String> {
    Ok(vis_codec::etag::sha256_hex(
        &vis_codec::json::to_vec(value).map_err(|_| denied())?,
    ))
}

#[cfg(test)]
pub(super) fn sender_tag(message: &NewCouncilEntry) -> Result<&str> {
    message
        .fingerprint
        .strip_prefix("artifact:")
        .and_then(|suffix| suffix.split_once(':'))
        .map(|(sender, _)| sender)
        .ok_or_else(denied)
}

fn fingerprint(sender: &str, message_hash: &str, descriptor: &Descriptor) -> Result<String> {
    let digest = hash(&(
        message_hash,
        descriptor.publisher(),
        descriptor.name(),
        descriptor.revision(),
        descriptor.media_type(),
        descriptor.size(),
        descriptor.digest(),
    ))?;
    Ok(format!("artifact:{sender}:{digest}"))
}

impl Archive {
    /// Supply all current sessions for this gateway, not just grant holders.
    /// On any failure invalidate queued requests and leave no authority installed.
    pub(super) fn replace_bound(
        &mut self,
        grants: Vec<Grant>,
        bindings: Vec<Binding>,
    ) -> Result<()> {
        self.replace(Vec::new());
        let mut assignments = Vec::with_capacity(bindings.len());
        for row in &bindings {
            if row.gateway != self.gateway || !live(row.expires_at) {
                return Err(denied());
            }
            assignments.push(vis_store_sqlite::artifacts::Assignment {
                scope: &row.scope,
                session: &row.id,
                subject: &row.subject,
                membership: row.membership,
                incarnation: row.incarnation,
            });
        }
        self.db.reconcile(&self.gateway, &assignments)?;
        self.grants = grants;
        self.bindings = bindings;
        Ok(())
    }

    pub(super) fn bind(&self, session: &mut Session<'_>) -> Result<NonZeroU64> {
        let request = &mut session.request;
        let mut rows = self.bindings.iter().filter(|row| {
            row.gateway == self.gateway && row.scope == request.scope && row.id == session.id
        });
        let row = rows.next().ok_or_else(denied)?;
        if rows.next().is_some()
            || row.subject != request.subject
            || row.membership != request.membership
            || !live(row.expires_at)
            || session.id.is_empty()
            || session.id.trim() != session.id
            || session.id.chars().any(char::is_control)
        {
            return Err(denied());
        }
        request.expires_at = request.expires_at.min(row.expires_at);
        Ok(row.incarnation)
    }

    pub(super) fn prepare(
        &self,
        author: &mut Session<'_>,
        recipient: &mut Session<'_>,
        message: &mut NewCouncilEntry,
        descriptor: &Descriptor,
    ) -> Result<u64> {
        let sender = self.bind(author)?;
        let receiver = self.bind(recipient)?;
        let publish = self.deadline(&author.request, Action::Publish, descriptor)?;
        let fetch = self.deadline(&recipient.request, Action::Fetch, descriptor)?;
        let scope = &author.request.scope;
        if scope != &recipient.request.scope
            || &message.space_id != scope
            || message.author_session_id != author.id
            || author.id == recipient.id
            || [&message.idempotency_key, &message.activation_id]
                .iter()
                .any(|id| id.is_empty() || id.trim() != *id)
            || message.source != CouncilSource::Host
            || message.source_ref.is_some()
            || message.thread_id.is_some()
            || message.reply_to.is_some()
        {
            return Err(denied());
        }
        let sender = format!("{}.{sender}", author.request.membership);
        let binding = message_hash(message, &sender, receiver, recipient)?;
        message.fingerprint = fingerprint(&sender, &binding, descriptor)?;
        Ok(publish.min(fetch))
    }

    pub(in crate::store) fn attach(
        &self,
        council: &vis_store_sqlite::SqliteStore,
        mut author: Session<'_>,
        mut recipient: Session<'_>,
        mut message: NewCouncilEntry,
        descriptor: &Descriptor,
    ) -> Result<u64> {
        let deadline = self.prepare(&mut author, &mut recipient, &mut message, descriptor)?;
        let recipients = [recipient.id.to_owned()];
        if !self
            .db
            .contains(revision(&author.request.scope, descriptor))?
            || !live(deadline)
        {
            return Err(denied());
        }
        let stored = council.council_insert_guarded(&message, &recipients, false, || {
            live(deadline) && (author.current)()
        })?;
        if stored.fingerprint != message.fingerprint
            || stored.entry.ping != recipients
            || stored.entry.space_id.as_ref() != Some(&message.space_id)
            || stored.entry.author_session_id.as_str() != author.id
        {
            return Err(denied());
        }
        Ok(stored.entry.entry_id)
    }

    /// The entry ID is a locator, not a capability. Rebuild the binding only
    /// from current fetch grants and check authority again at delivery.
    #[cfg(test)]
    pub(super) fn read_attachment(
        &self,
        council: &vis_store_sqlite::SqliteStore,
        mut reader: Session<'_>,
        entry: u64,
        deliver: impl FnOnce(Vec<u8>),
    ) -> Result<()> {
        let receiver = self.bind(&mut reader)?;
        let message = council
            .council_direct_root(entry, &reader.request.scope, reader.id)?
            .ok_or_else(denied)?;
        self.deliver_attachment(reader, receiver, &message, deliver)
    }

    #[cfg(test)]
    pub(super) fn deliver_attachment(
        &self,
        reader: Session<'_>,
        receiver: NonZeroU64,
        message: &NewCouncilEntry,
        deliver: impl FnOnce(Vec<u8>),
    ) -> Result<()> {
        let descriptor = self.resolve_attachment(message, &reader, receiver)?;
        let mut result = Err(denied());
        self.fetch(reader.request, &descriptor, |bytes| {
            if (reader.current)() {
                deliver(bytes);
                result = Ok(());
            }
        })?;
        result
    }

    #[cfg(test)]
    fn resolve_attachment(
        &self,
        message: &NewCouncilEntry,
        reader: &Session<'_>,
        receiver: NonZeroU64,
    ) -> Result<Descriptor> {
        let grants = self.matching(&reader.request, Action::Fetch)?;
        let sender = sender_tag(message)?;
        let binding = message_hash(message, sender, receiver, reader)?;
        for grant in grants {
            if fingerprint(sender, &binding, &grant.descriptor)? == message.fingerprint {
                return Ok(grant.descriptor.clone());
            }
        }
        Err(denied())
    }
}

#[cfg(test)]
mod tests {
    use super::hash;
    use serde_json::json;

    /// Stored messages keep these hashes, so they must not change.
    #[test]
    fn the_hash_of_a_row_is_the_hash_of_its_json_list() {
        let row = ("a \"ż\"\n", 7_u64, None::<String>, Some("x"), true);
        let list = json!(["a \"ż\"\n", 7, null, "x", true]);
        assert_eq!(hash(&row).unwrap(), hash(&list).unwrap());
    }
}
