//! Local approvals only. The host replaces the complete set on policy changes.
//! No recovery from messages, stored bytes, or space membership after restart.
use super::*;
use crate::store::backend::project::Pin;

/// A host review of one selected snapshot. Never construct from request fields.
/// The publisher must have source access; the reader gets only the immutable copy.
pub(in crate::store) struct Review<'a> {
    pub author: &'a Ownership<'a>,
    pub reader: &'a Ownership<'a>,
    pub snapshot: &'a Snapshot,
    pub project: Pin,
    pub source_read_until: u64,
    pub publish_until: u64,
    pub fetch_until: u64,
}

struct Approval {
    session: String,
    incarnation: NonZeroU64,
    grant: Grant,
}

impl Approval {
    fn matches(&self, session: &message::Session<'_>, incarnation: NonZeroU64) -> bool {
        let g = &self.grant;
        self.session == session.id
            && self.incarnation == incarnation
            && g.subject == session.request.subject
            && g.scope == session.request.scope
            && g.membership == session.request.membership
            && g.action == session.request.allowed
            && live(g.expires_at)
    }
}

struct Share {
    project: Pin,
    publish: Approval,
    fetch: Approval,
}

#[derive(Default)]
pub(in crate::store) struct Policy(Vec<Share>);

impl Policy {
    /// Replace the complete local policy. An invalid review clears old approvals.
    pub(in crate::store) fn replace<'a>(
        &mut self,
        host: &Genesis,
        reviews: impl IntoIterator<Item = Review<'a>>,
    ) -> Result<()> {
        self.0.clear();
        let gateway = identity(host.id());
        let mut next = Vec::new();
        for review in reviews {
            let descriptor = review.snapshot.descriptor();
            let (audience, publisher) = descriptor.publisher();
            if audience != gateway
                || publisher != identity(review.author.owner.id())
                || review.author.space != review.reader.space
                || review.author.session == review.reader.session
            {
                return Err(denied());
            }
            let approve = |row: &Ownership<'_>, action, deadline: u64| -> Result<Approval> {
                Ok(Approval {
                    session: row.session.local_id(host).map_err(|_| denied())?.into(),
                    incarnation: row.incarnation,
                    grant: Grant {
                        subject: identity(row.owner.id()),
                        scope: row.space.as_str().into(),
                        membership: row.membership,
                        descriptor: descriptor.clone(),
                        source_read: true,
                        action,
                        expires_at: deadline.min(row.expires_at),
                    },
                })
            };
            let publish = approve(
                review.author,
                Action::Publish,
                review.source_read_until.min(review.publish_until),
            )?;
            let fetch = approve(review.reader, Action::Fetch, review.fetch_until)?;
            if live(fetch.grant.expires_at) {
                next.push(Share {
                    project: review.project,
                    publish,
                    fetch,
                });
            }
        }
        self.0 = next;
        Ok(())
    }

    /// Never combine the live halves of two different shares.
    pub(super) fn pair(
        &self,
        author: (&message::Session<'_>, NonZeroU64),
        reader: (&message::Session<'_>, NonZeroU64),
        descriptor: &Descriptor,
        project: &Project,
        proof: &Interactive<'_>,
    ) -> Result<[Grant; 2]> {
        let share = self
            .0
            .iter()
            .find(|s| {
                project.current(&s.project)
                    && &s.publish.grant.descriptor == descriptor
                    && s.publish.matches(author.0, author.1)
                    && s.fetch.matches(reader.0, reader.1)
            })
            .ok_or_else(denied)?;
        let mut publish = share.publish.grant.clone();
        publish.expires_at = publish
            .expires_at
            .min(project.publication(proof, &share.project)?);
        Ok([publish, share.fetch.grant.clone()])
    }

    pub(super) fn reads(
        &self,
        reader: &message::Session<'_>,
        incarnation: NonZeroU64,
        author: &str,
        sender: &str,
    ) -> impl Iterator<Item = Grant> {
        // Match the original publisher, not their current right to publish again.
        self.0
            .iter()
            .filter(move |s| {
                s.fetch.matches(reader, incarnation)
                    && s.publish.session == author
                    && format!("{}.{}", s.publish.grant.membership, s.publish.incarnation) == sender
            })
            .map(|s| s.fetch.grant.clone())
    }
}
