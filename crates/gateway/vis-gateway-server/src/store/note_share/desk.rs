//! Council links between a member and the gateway owner. The member writes from
//! one Personal session. The owner picks ordinary sessions of the main store.
pub(crate) use super::invitation::{Action, Reply};
use super::invitation::{Approval, Connection, Participants, Projects};
use super::*;
use crate::client_proof::session::Members;
use std::collections::BTreeMap;
use vis_crypto::{IdentityId, jws::Invalid};
use vis_store::{ArchiveFilter, NavigationStore, SessionStore};
use vis_store_sqlite::ownership::session::{MAIN_OWNER, PersonalPin};

/// The protocol accepts at most this many approved sessions.
const CHOICES: usize = 100;

/// One Personal session of a member. The host reads every field from its own
/// records, never from a request.
pub(crate) struct Seat {
    pub person: HumanId,
    pub store: SqliteStore,
    pub owner: String,
    pub project: String,
    pub root: String,
    pub session: String,
}

/// The owner row of one person who was active when the operation started.
struct Row<'a> {
    gateway: IdentityId,
    human: IdentityId,
    row: &'a str,
}

impl Members for Row<'_> {
    fn owner(
        &self,
        gateway: IdentityId,
        human: IdentityId,
    ) -> std::result::Result<String, Invalid> {
        (gateway == self.gateway && human == self.human)
            .then(|| self.row.to_owned())
            .ok_or(Invalid)
    }
}

struct Link {
    seat: Seat,
    connection: Option<Connection>,
    /// One reviewed file that waits for the member's confirmation.
    pending: Option<Pending>,
    /// The newest file that the member sent.
    delivery: Option<Delivery>,
}

/// How long the owner can open a sent file.
const OPEN_MS: u64 = 24 * 60 * 60 * 1000;

/// Both people of one link, with their rows for one operation.
fn rows<'a>(host: &Genesis, owner: HumanId, seat: &'a Seat) -> (Row<'a>, Row<'static>) {
    let gateway = host.id();
    (
        Row {
            gateway,
            human: seat.person.id(),
            row: &seat.owner,
        },
        Row {
            gateway,
            human: owner.id(),
            row: MAIN_OWNER,
        },
    )
}

fn member<'a>(seat: &'a Seat, row: &'a Row<'_>) -> Assigned<'a> {
    Assigned {
        owner: seat.person,
        members: row,
        store: &seat.store,
        project: Some(CouncilProject::Personal(PersonalPin {
            project: &seat.project,
            root: &seat.root,
        })),
        expires_at: u64::MAX,
    }
}

fn reader<'a>(main: &'a SqliteStore, owner: HumanId, row: &'a Row<'_>) -> Assigned<'a> {
    Assigned {
        owner,
        members: row,
        store: main,
        project: None,
        expires_at: u64::MAX,
    }
}

/// Owned by the store thread. Links end when the gateway stops.
pub(crate) struct Desk {
    host: Genesis,
    owner: HumanId,
    main: SqliteStore,
    /// Council messages. Never the database of the sessions.
    messages: SqliteStore,
    spaces: Spaces,
    links: BTreeMap<String, Link>,
}

/// Spaces of this gateway in the Council directory.
pub(crate) fn spaces(directory: &std::path::Path, host: &Genesis) -> Result<Spaces> {
    Spaces::open(directory, &super::identity(host.id())).map_err(|_| Error::Closed)
}

impl Desk {
    pub(crate) fn new(
        host: Genesis,
        owner: HumanId,
        (main, messages): (SqliteStore, SqliteStore),
        spaces: Spaces,
    ) -> Self {
        Self {
            host,
            owner,
            main,
            messages,
            spaces,
            links: BTreeMap::new(),
        }
    }

    /// The member acts on the own session. The caller checked that both people
    /// are active; the protocol checks the login again.
    pub(crate) fn author(
        &mut self,
        client: &Client<'_, impl Approved>,
        seat: Seat,
        action: Action<'_>,
    ) -> Result<Reply> {
        if !matches!(action, Action::Invite | Action::Status)
            || seat.person.id() != client.target.human
        {
            return Err(Error::Closed);
        }
        let session = seat.session.clone();
        let link = self.links.entry(session.clone()).or_insert(Link {
            seat,
            connection: None,
            pending: None,
            delivery: None,
        });
        if link.seat.person.id() != client.target.human {
            return Err(Error::Closed);
        }
        let reply = self.request(client, &session, action);
        // A refused first call leaves nothing behind.
        if self
            .links
            .get(&session)
            .is_some_and(|link| link.connection.is_none())
        {
            self.links.remove(&session);
        }
        reply
    }

    /// The gateway owner answers or edits the link of one member session.
    pub(crate) fn reader(
        &mut self,
        client: &Client<'_, impl Approved>,
        session: &str,
        action: Action<'_>,
    ) -> Result<Reply> {
        if matches!(action, Action::Invite | Action::Status)
            || client.target.human != self.owner.id()
        {
            return Err(Error::Closed);
        }
        self.request(client, session, action)
    }

    /// Prepare one Personal file of the member. Nothing is sent before `send`
    /// gets the ticket that `show` received with the exact copy.
    pub(crate) fn review(
        &mut self,
        requests: &mut Requests<'_>,
        client: &Client<'_, impl Approved>,
        (session, path): (&str, &str),
        (publication, pin): (&str, &Pin),
        show: impl FnOnce(&str, &Snapshot),
    ) -> Result<()> {
        let link = self.links.get_mut(session).ok_or(Error::Closed)?;
        if link.seat.person.id() != client.target.human {
            return Err(Error::Closed);
        }
        link.pending = None;
        if !matches!(
            self.request(client, session, Action::Status)?,
            Reply::Joined
        ) {
            return Err(Error::Closed);
        }
        let link = self.links.get_mut(session).ok_or(Error::Closed)?;
        let connection = link.connection.as_ref().ok_or(Error::Closed)?;
        let (space, generations) = connection.joined()?;
        let route = Conversation {
            space: space.clone(),
            author: session.to_owned(),
            recipient: connection.recipient()?.to_owned(),
            destinations: connection.destinations().to_vec(),
            reader: self.owner,
            publication: publication.to_owned(),
            pin: pin.clone(),
            expires_at: crate::server::wall_ms() + OPEN_MS,
            generations,
        };
        link.pending =
            Some(requests.review_note(copy(client), &link.seat.project, path, route, show)?);
        Ok(())
    }

    pub(crate) fn cancel(
        &mut self,
        client: &Client<'_, impl Approved>,
        session: &str,
        ticket: &str,
    ) -> Result<()> {
        let link = self.links.get_mut(session).ok_or(Error::Closed)?;
        if link.seat.person.id() != client.target.human {
            return Err(Error::Closed);
        }
        link.pending.take().ok_or(Error::Closed)?.cancel(ticket)
    }

    /// Send the reviewed copy. The ticket works once, also after a refusal.
    pub(crate) fn send(
        &mut self,
        requests: &mut Requests<'_>,
        client: &Client<'_, impl Approved>,
        session: &str,
        ticket: &str,
    ) -> Result<()> {
        let link = self.links.get_mut(session).ok_or(Error::Closed)?;
        if link.seat.person.id() != client.target.human {
            return Err(Error::Closed);
        }
        let pending = link.pending.take().ok_or(Error::Closed)?;
        let connection = link.connection.as_ref().ok_or(Error::Closed)?;
        let projects = approvals(&self.main, &linked(Some(connection)))?;
        let (from, to) = rows(&self.host, self.owner, &link.seat);
        let (main, owner, seat) = (&self.main, self.owner, &link.seat);
        let council = Council {
            host: &self.host,
            spaces: &mut self.spaces,
            messages: &self.messages,
            assigned: |id: &str| {
                if id == session {
                    Some(member(seat, &from))
                } else {
                    connection.destination(&projects, reader(main, owner, &to), id)
                }
            },
        };
        let sent = pending.send(requests, copy(client), &seat.project, ticket, council)?;
        link.delivery = Some(sent);
        Ok(())
    }

    /// The owner opens the newest file. `deliver` gets the bytes and the linked
    /// sessions that may receive a copy. No model runs.
    pub(crate) fn open(
        &mut self,
        requests: &mut Requests<'_>,
        client: &Client<'_, impl Approved>,
        session: &str,
        deliver: impl FnOnce(HumanId, Vec<u8>, Vec<String>, &str, &str, &Descriptor),
    ) -> Result<()> {
        if client.target.human != self.owner.id() {
            return Err(Error::Closed);
        }
        let link = self.links.get_mut(session).ok_or(Error::Closed)?;
        let connection = link.connection.as_ref().ok_or(Error::Closed)?;
        let delivery = link.delivery.as_mut().ok_or(Error::Closed)?;
        // The owner may have edited the links after the member sent the file.
        delivery.route.destinations = connection.destinations().to_vec();
        let projects = approvals(&self.main, &linked(Some(connection)))?;
        let (from, to) = rows(&self.host, self.owner, &link.seat);
        let (main, owner, seat) = (&self.main, self.owner, &link.seat);
        let council = Council {
            host: &self.host,
            spaces: &mut self.spaces,
            messages: &self.messages,
            assigned: |id: &str| {
                if id == session {
                    Some(member(seat, &from))
                } else {
                    connection.destination(&projects, reader(main, owner, &to), id)
                }
            },
        };
        delivery.open(
            requests,
            copy(client),
            council,
            |bytes, ids, sent, open, file| deliver(seat.person, bytes, ids, sent, open, file),
        )
    }

    /// Member sessions with an open invitation or a link, for the owner only.
    pub(crate) fn links(&self) -> impl Iterator<Item = (&str, HumanId)> {
        self.links
            .iter()
            .map(|(id, link)| (id.as_str(), link.seat.person))
    }

    /// The Space of a joined link. The owner names it when editing the link.
    pub(crate) fn space(&self, session: &str) -> Result<String> {
        let link = self.links.get(session).ok_or(Error::Closed)?;
        let connection = link.connection.as_ref().ok_or(Error::Closed)?;
        Ok(connection.joined()?.0.as_str().to_owned())
    }

    /// Drop every link of a removed person.
    pub(crate) fn forget(&mut self, person: IdentityId) {
        self.links.retain(|_, link| link.seat.person.id() != person);
    }

    /// Let the review of one session run out without waiting a minute.
    #[cfg(test)]
    pub(crate) fn expire_review(&mut self, session: &str) {
        let pending = self.links.get_mut(session).unwrap().pending.as_mut();
        let pending = pending.unwrap();
        pending.started = pending
            .started
            .checked_sub(Duration::from_secs(60))
            .unwrap();
    }

    fn request(
        &mut self,
        client: &Client<'_, impl Approved>,
        session: &str,
        action: Action<'_>,
    ) -> Result<Reply> {
        let link = self.links.get_mut(session).ok_or(Error::Closed)?;
        let projects = approvals(&self.main, &linked(link.connection.as_ref()))?;
        let (author, owner) = rows(&self.host, self.owner, &link.seat);
        let participants = Participants {
            host: &self.host,
            author: (session, member(&link.seat, &author)),
            reader: reader(&self.main, self.owner, &owner),
            projects: &projects,
        };
        participants.request(&mut self.spaces, &mut link.connection, client, action)
    }
}

fn linked(connection: Option<&Connection>) -> Vec<String> {
    connection
        .into_iter()
        .flat_map(|c| c.destinations())
        .map(|(id, _)| id.clone())
        .collect()
}

/// The same login for one more check.
fn copy<'a, R: Approved>(client: &Client<'a, R>) -> Client<'a, R> {
    Client {
        authority: client.authority,
        credential: client.credential,
        target: client.target,
        parties: client.parties,
    }
}

/// The gateway owner may use every ordinary session of the main store. Linked
/// sessions come first, so new sessions never push a link out of the limit.
fn approvals(main: &SqliteStore, linked: &[String]) -> Result<Projects> {
    let roots: BTreeMap<_, _> = main
        .project_list(None, ArchiveFilter::Exclude)?
        .into_iter()
        .filter_map(|p| Some((p.id, p.root?)))
        .collect();
    let mut rows = main.session_list(None)?;
    rows.sort_by_key(|row| (!linked.contains(&row.id), std::cmp::Reverse(row.created_at)));
    let mut open = BTreeMap::new();
    for row in rows {
        if open.len() == CHOICES {
            break;
        }
        let Some((project, root)) = row
            .project_id
            .as_ref()
            .and_then(|id| roots.get_key_value(id))
        else {
            continue;
        };
        let approval = Approval {
            project: project.clone(),
            root: root.clone(),
            main: true,
            generation: std::num::NonZeroU64::MIN,
        };
        // The store decides what an ordinary session is.
        let owner = vis_store_sqlite::ownership::session::Binding {
            row: MAIN_OWNER.into(),
            subject: String::new(),
        };
        if matches!(
            owner.council_choice(main, approval.pin(), &row.id),
            Ok(Some(_))
        ) {
            open.insert(row.id, approval);
        }
    }
    Ok(Projects(open))
}
