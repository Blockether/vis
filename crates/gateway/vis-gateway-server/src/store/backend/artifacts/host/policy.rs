//! Local approvals only. The host replaces the complete set on policy changes.
//! No recovery from messages, stored bytes, or space membership after restart.
use super::*;

struct Approval {
    session: String,
    incarnation: NonZeroU64,
    grant: Grant,
}

#[derive(Default)]
pub(in crate::store) struct Policy(Vec<Approval>);

impl Policy {
    /// Accept only host decisions, never wire input. Failure clears prior authority.
    pub(in crate::store) fn replace<'a>(
        &mut self,
        host: &Genesis,
        decisions: impl IntoIterator<Item = (&'a Ownership<'a>, Grant)>,
    ) -> Result<()> {
        self.0.clear();
        let gateway = identity(host.id());
        let mut next = Vec::new();
        for (row, mut grant) in decisions {
            let session = row.session.local_id(host).map_err(|_| denied())?;
            let (audience, publisher) = grant.descriptor.publisher();
            if host.kind() != Kind::Gateway
                || audience != gateway
                || grant.scope != row.space.as_str()
                || grant.subject != identity(row.owner.id())
                || grant.membership != row.membership
                || grant.action == Action::List
                || (grant.action == Action::Publish && publisher != grant.subject)
            {
                return Err(denied());
            }
            grant.expires_at = grant.expires_at.min(row.expires_at);
            if grant.source_read && live(grant.expires_at) {
                next.push(Approval {
                    session: session.into(),
                    incarnation: row.incarnation,
                    grant,
                });
            }
        }
        self.0 = next;
        Ok(())
    }

    pub(super) fn select(
        &self,
        session: &message::Session<'_>,
        incarnation: NonZeroU64,
    ) -> impl Iterator<Item = Grant> {
        self.0
            .iter()
            .filter(move |approval| {
                let g = &approval.grant;
                approval.session == session.id
                    && approval.incarnation == incarnation
                    && g.subject == session.request.subject
                    && g.scope == session.request.scope
                    && g.membership == session.request.membership
                    && g.action == session.request.allowed
                    && live(g.expires_at)
            })
            .map(|approval| approval.grant.clone())
    }
}
