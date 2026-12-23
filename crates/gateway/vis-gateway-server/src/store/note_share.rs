//! An explicit one-use copy of a Personal text attachment. No source path, project
//! grant or session history is part of the published snapshot.
use super::{Pin, Requests, project_files::FileContent};
use crate::{
    client_proof::{authority::Client, credentials::Approved},
    store::backend::{
        artifacts::{
            Access, Action,
            host::{Caller, Policy, policy::Review},
        },
        council::{Assigned, Roster, identity},
    },
};
use std::time::{Duration, Instant};
use vis_codec::id::SpaceId;
use vis_crypto::genesis::{Genesis, HumanId};
use vis_gateway_core::{
    council::artifact::{Descriptor, Snapshot},
    membership::Actor,
};
use vis_store::{Error, NewCouncilEntry, Result};
use vis_store_sqlite::{
    SqliteStore,
    ownership::session::{CouncilProject, Pinned},
    spaces::Spaces,
};

#[path = "note_share/agent.rs"]
mod agent;
#[path = "note_share/invitation.rs"]
pub(crate) mod invitation;
#[cfg(test)]
#[path = "note_share/tests.rs"]
pub(crate) mod tests;

/// One host-selected direct conversation per review. Changing either
/// participant, the destination or the publication grant discards the review.
pub(crate) struct Conversation {
    pub space: SpaceId,
    pub author: String,
    pub recipient: String,
    pub destinations: Vec<(String, u64)>,
    pub reader: HumanId,
    pub publication: String,
    pub pin: Pin,
    pub expires_at: u64,
    pub generations: [u64; 4],
}

pub(crate) struct Pending {
    route: Conversation,
    source: String,
    read_until: u64,
    ticket: String,
    started: Instant,
    snapshot: Snapshot,
    content: FileContent<String>,
}

pub(crate) struct Delivery {
    descriptor: Descriptor,
    delivery_id: String,
    opened: Option<agent::Opened>,
    check: Option<ReportConsent>,
    policy: Policy,
    route: Conversation,
    entry: i64,
}

struct ReportConsent {
    sender: vis_crypto::IdentityId,
    gateway: vis_crypto::IdentityId,
    project: String,
    ticket: String,
    used: bool,
}

pub(crate) struct Council<'a, F> {
    pub host: &'a Genesis,
    pub spaces: &'a mut Spaces,
    pub messages: &'a SqliteStore,
    pub assigned: F,
}

fn nonce() -> Result<String> {
    let mut bytes = [0; 16];
    getrandom::fill(&mut bytes).map_err(|_| Error::Closed)?;
    Ok(format!("{:032x}", u128::from_be_bytes(bytes)))
}

impl Requests<'_> {
    pub(crate) fn review_note(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        path: &str,
        route: Conversation,
        show: impl FnOnce(&str, &Snapshot),
    ) -> Result<Pending> {
        let format = super::picker::TextFormat::from_path(path).ok_or(Error::Closed)?;
        let id = path
            .strip_prefix("note-")
            .and_then(|s| s.rsplit_once('.').map(|(id, _)| id))
            .ok_or(Error::Closed)?;
        if id.len() != 32
            || !id
                .bytes()
                .all(|b| b.is_ascii_hexdigit() && !b.is_ascii_uppercase())
            || project == route.publication
            || client.target.human == route.reader.id()
            || route.author == route.recipient
            || self.binding(project)?.personal != Some(client.target.human)
        {
            return Err(Error::Closed);
        }
        let (pin, read_until) = client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                let archive = self.0.project_archive()?;
                archive
                    .assignment(proof, &route.publication)?
                    .publication(&route.pin)?;
                let source = archive.assignment(proof, project)?;
                let pin = source.read_pin()?;
                let until = source.deadline(&pin, super::Right::Read)?;
                Ok::<_, Error>((pin, until))
            })
            .map_err(|_| Error::Closed)??;
        let Client {
            authority,
            credential,
            target,
            parties,
        } = client;
        let caller = || Client {
            authority,
            credential,
            target,
            parties,
        };
        let ticket = nonce()?;
        let read = |requests: &mut Requests<'_>| {
            requests
                .file_size(caller(), project, &pin, path)?
                .preview(requests, caller())
        };
        let content = read(self)?;
        let gateway = identity(target.gateway);
        let author = identity(target.human);
        let actor = Actor::User {
            audience: &gateway,
            subject: &author,
        };
        let name = format!("result-{}.{}", nonce()?, format.extension());
        let mut snapshot = None;
        content.review(self, caller(), |text| {
            snapshot =
                Snapshot::first(&gateway, actor, &name, format.media_type(), text.as_bytes());
            if let Some(copy) = snapshot.as_ref() {
                show(&ticket, copy);
            }
        })?;
        Ok(Pending {
            snapshot: snapshot.ok_or(Error::Closed)?,
            route,
            source: project.into(),
            read_until,
            ticket,
            started: Instant::now(),
            content,
        })
    }
}

impl Pending {
    pub(crate) fn cancel(self, ticket: &str) -> Result<()> {
        if self.ticket != ticket {
            return Err(Error::Closed);
        }
        Ok(())
    }

    fn current(&self) -> bool {
        self.started.elapsed() < Duration::from_secs(60)
            && crate::server::wall_ms() < self.route.expires_at
    }

    pub(in crate::store) fn send<'a>(
        self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        project: &str,
        (ticket, allow_check): (&str, bool),
        council: Council<'_, impl Fn(&str) -> Option<Assigned<'a>>>,
    ) -> Result<Delivery> {
        if self.ticket != ticket || self.source != project || !self.current() {
            return Err(Error::Closed);
        }
        let route = self.route;
        let Council {
            host,
            spaces,
            messages,
            assigned,
        } = council;
        let gateway = identity(host.id());
        let author = identity(client.target.human);
        let reader = identity(route.reader.id());
        let actor = Actor::User {
            audience: &gateway,
            subject: &author,
        };
        let copy = self.snapshot;
        if copy.descriptor().publisher() != (gateway.as_str(), author.as_str()) {
            return Err(Error::Closed);
        }
        let mut matches = false;
        let Client {
            authority,
            credential,
            target,
            parties,
        } = client;
        self.content.publish(
            requests,
            Client {
                authority,
                credential,
                target,
                parties,
            },
            |text| {
                matches = text.as_bytes() == copy.bytes();
            },
        )?;
        if !matches {
            return Err(Error::Closed);
        }
        let roster = Roster::load(host, spaces)?;
        let rows = roster.resolve(host, spaces, &assigned)?;
        let find = |id: &str| {
            rows.iter()
                .find(|row| {
                    row.space == &route.space && row.session.local_id(host).ok() == Some(id)
                })
                .ok_or(Error::Closed)
        };
        let from = find(&route.author)?;
        let to = find(&route.recipient)?;
        if route.generations
            != [
                from.membership.get(),
                from.incarnation.get(),
                to.membership.get(),
                to.incarnation.get(),
            ]
            || from.owner.id() != target.human
            || to.owner != route.reader
            || !matches!(from.project, Some(CouncilProject::Personal(p)) if p.project == project)
        {
            return Err(Error::Closed);
        }
        let mut policy = Policy::default();
        policy.replace(
            host,
            [Review {
                author: from,
                reader: to,
                snapshot: &copy,
                project: route.pin.clone(),
                source_read_until: self.read_until.min(route.expires_at),
                publish_until: route.expires_at,
                fetch_until: route.expires_at,
            }],
        )?;
        let scope = route.space.as_str();
        let access = |actor, membership, allowed| Access {
            actor,
            scope,
            membership: Some(membership),
            allowed,
            expires_at: route.expires_at,
        };
        let caller = Caller {
            session: &route.author,
            incarnation: from.incarnation,
            access: access(actor, from.membership, Action::Publish),
        };
        let recipient = access(
            Actor::User {
                audience: &gateway,
                subject: &reader,
            },
            to.membership,
            Action::Fetch,
        );
        let delivery_id = nonce()?;
        let entry = NewCouncilEntry {
            group_id: Some(scope.into()),
            author_session_id: route.author.clone(),
            activation_id: nonce()?,
            source: "host".into(),
            idempotency_key: nonce()?,
            title: Some("Note".into()),
            content: "Shared note".into(),
            ..Default::default()
        };
        let hosted = requests.0.hosted.as_mut().ok_or(Error::Closed)?;
        let live = hosted.live.read().map_err(|_| Error::Closed)?;
        if !*live {
            return Err(Error::Closed);
        }
        let entry = hosted.archive.dispatch(
            (
                Client {
                    authority,
                    credential,
                    target,
                    parties,
                },
                caller,
            ),
            host,
            spaces,
            assigned,
            || Ok(&policy),
            |attachments| {
                attachments.attach(
                    messages,
                    (&route.recipient, recipient),
                    entry,
                    &copy,
                    &route.publication,
                )
            },
        )?;
        Ok(Delivery {
            descriptor: copy.descriptor().clone(),
            delivery_id,
            opened: None,
            check: allow_check.then_some(ReportConsent {
                sender: target.human,
                gateway: target.gateway,
                project: self.source,
                ticket: self.ticket,
                used: false,
            }),
            policy,
            route,
            entry,
        })
    }
}

impl Delivery {
    pub(in crate::store) fn revoke_check(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        ticket: &str,
    ) -> Result<()> {
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |_| {
                let grant = self.check.as_ref().ok_or(Error::Closed)?;
                if client.target.human != grant.sender
                    || client.target.gateway != grant.gateway
                    || ticket != grant.ticket
                    || project != grant.project
                    || grant.used
                {
                    return Err(Error::Closed);
                }
                self.check = None;
                Ok(())
            })
            .map_err(|_| Error::Closed)?
    }

    pub(in crate::store) fn check_expiry(&self) -> Option<u64> {
        self.check
            .as_ref()
            .filter(|grant| !grant.used && crate::server::wall_ms() < self.route.expires_at)
            .map(|_| self.route.expires_at)
    }

    pub(in crate::store) fn claim_check(
        &mut self,
        client: &Client<'_, impl Approved>,
        delivery: &str,
        open: &str,
    ) -> Result<()> {
        if self.check_expiry().is_none()
            || self.delivery_id != delivery
            || !matches!(self.descriptor.media_type(), "text/plain" | "text/markdown")
            || self.route.reader.id() != client.target.human
            || !self
                .opened
                .as_ref()
                .is_some_and(|o| o.matches(open, client.credential))
        {
            return Err(Error::Closed);
        }
        self.check.as_mut().ok_or(Error::Closed)?.used = true;
        Ok(())
    }

    pub(in crate::store) fn read<'a>(
        &self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        selected: &str,
        council: Council<'_, impl Fn(&str) -> Option<Assigned<'a>>>,
        deliver: impl FnOnce(Vec<u8>),
    ) -> Result<()> {
        if self.route.recipient != selected {
            return Err(Error::Closed);
        }
        self.read_for(requests, client, None, council, |bytes, _, _| {
            deliver(bytes)
        })
    }

    fn read_for<'a>(
        &self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        destination: Option<&str>,
        council: Council<'_, impl Fn(&str) -> Option<Assigned<'a>>>,
        deliver: impl FnOnce(Vec<u8>, Vec<String>, &Pinned<'_, '_>),
    ) -> Result<()> {
        let Council {
            host,
            spaces,
            messages,
            assigned,
        } = council;
        let roster = Roster::load(host, spaces)?;
        let rows = roster.resolve(host, spaces, &assigned)?;
        let route = &self.route;
        let to = rows
            .iter()
            .find(|row| {
                row.space == &route.space
                    && row.owner == route.reader
                    && row.session.local_id(host).ok() == Some(&route.recipient)
            })
            .ok_or(Error::Closed)?;
        let gateway = identity(host.id());
        let reader = identity(route.reader.id());
        let caller = Caller {
            session: &route.recipient,
            incarnation: to.incarnation,
            access: Access {
                actor: Actor::User {
                    audience: &gateway,
                    subject: &reader,
                },
                scope: route.space.as_str(),
                membership: Some(to.membership),
                allowed: Action::Fetch,
                expires_at: route.expires_at,
            },
        };
        let hosted = requests.0.hosted.as_mut().ok_or(Error::Closed)?;
        let live = hosted.live.read().map_err(|_| Error::Closed)?;
        if !*live {
            return Err(Error::Closed);
        }
        hosted.archive.dispatch(
            (client, caller),
            host,
            spaces,
            assigned,
            || Ok(&self.policy),
            |attachments| {
                let eligible: Vec<_> = route
                    .destinations
                    .iter()
                    .filter(|(id, generation)| attachments.linked(host, id, *generation))
                    .map(|(id, _)| id.clone())
                    .collect();
                if destination.is_some_and(|id| !eligible.iter().any(|session| session == id)) {
                    return Err(Error::Closed);
                }
                let pinned = attachments.pinned;
                let mut verified = false;
                attachments.read_attachment(messages, self.entry, |bytes| {
                    if self.descriptor.verifies(&bytes) {
                        verified = true;
                        deliver(bytes, eligible, pinned);
                    }
                })?;
                verified.then_some(()).ok_or(Error::Closed)
            },
        )
    }
}
