//! Council links between a member and the gateway owner. The member writes from
//! one Personal session. The owner picks ordinary sessions of the main store.
pub(crate) use super::invitation::{Action, Reply};
use super::invitation::{Approval, Connection, Participants, Projects};
use super::*;
use crate::client_proof::session::Members;
use std::collections::BTreeMap;
use vis_codec::id::SharedSpaceId;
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
        if matches!(action, Action::Status) {
            self.settle()?;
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
        if matches!(action, Action::Manage(_)) {
            self.settle()?;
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
        self.settle()?;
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
        self.settle()?;
        let table = Table::new(&self.host, &self.main, self.owner, &self.links)?;
        let seat = &self.links.get(session).ok_or(Error::Closed)?.seat;
        let council = Council {
            host: &self.host,
            spaces: &mut self.spaces,
            messages: &self.messages,
            assigned: |space: &SharedSpaceId, id: &str| table.assigned(space, id),
        };
        let sent = pending.send(requests, copy(client), &seat.project, ticket, council)?;
        self.links.get_mut(session).ok_or(Error::Closed)?.delivery = Some(sent);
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
        let destinations = connection.destinations().to_vec();
        // Taken out, because the roster reads every link. Always put back.
        let mut delivery = link.delivery.take().ok_or(Error::Closed)?;
        // The owner may have edited the links after the member sent the file.
        delivery.route.destinations = destinations;
        let opened = self.deliver(requests, client, session, &mut delivery, deliver);
        self.links.get_mut(session).ok_or(Error::Closed)?.delivery = Some(delivery);
        opened
    }

    fn deliver(
        &mut self,
        requests: &mut Requests<'_>,
        client: &Client<'_, impl Approved>,
        session: &str,
        delivery: &mut Delivery,
        deliver: impl FnOnce(HumanId, Vec<u8>, Vec<String>, &str, &str, &Descriptor),
    ) -> Result<()> {
        self.settle()?;
        let table = Table::new(&self.host, &self.main, self.owner, &self.links)?;
        let seat = &self.links.get(session).ok_or(Error::Closed)?.seat;
        let council = Council {
            host: &self.host,
            spaces: &mut self.spaces,
            messages: &self.messages,
            assigned: |space: &SharedSpaceId, id: &str| table.assigned(space, id),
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
        // Also without a session, so the owner can select one again.
        Ok(connection.space().as_str().to_owned())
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

    /// Make the roster match the links. A session that was archived, moved or
    /// deleted leaves its link, so it blocks neither this link nor another one.
    /// Only a new selection by the owner brings it back.
    fn settle(&mut self) -> Result<()> {
        let connections = self
            .links
            .values_mut()
            .filter_map(|l| l.connection.as_mut());
        for connection in connections {
            let used = linked(Some(connection));
            connection.keep_approved(&approvals(&self.main, &used, false)?);
        }
        self.spaces
            .retire_sessions(&self.host, &live(&self.links))
            .map_err(|_| Error::Closed)
    }

    fn request(
        &mut self,
        client: &Client<'_, impl Approved>,
        session: &str,
        action: Action<'_>,
    ) -> Result<Reply> {
        let link = self.links.get_mut(session).ok_or(Error::Closed)?;
        let projects = approvals(&self.main, &linked(link.connection.as_ref()), true)?;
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

/// Every link with the rows of its people. The roster covers all hosted
/// sessions, so one operation must know the other links too.
struct Table<'a> {
    main: &'a SqliteStore,
    owner: HumanId,
    projects: Projects,
    links: Vec<(&'a str, &'a Link, Row<'a>, Row<'static>)>,
}

impl<'a> Table<'a> {
    fn new(
        host: &Genesis,
        main: &'a SqliteStore,
        owner: HumanId,
        links: &'a BTreeMap<String, Link>,
    ) -> Result<Self> {
        let used: Vec<_> = links
            .values()
            .flat_map(|link| linked(link.connection.as_ref()))
            .collect();
        Ok(Self {
            main,
            owner,
            projects: approvals(main, &used, false)?,
            links: links
                .iter()
                .map(|(id, link)| {
                    let (from, to) = rows(host, owner, &link.seat);
                    (id.as_str(), link, from, to)
                })
                .collect(),
        })
    }

    /// Only the link that owns the Space decides. The same session can be in two
    /// links, and the approval of one never counts for the other.
    fn assigned(&self, space: &SharedSpaceId, id: &str) -> Option<Assigned<'_>> {
        let (own, link, from, to) = self.links.iter().find(|(_, link, ..)| {
            let connection = link.connection.as_ref();
            connection.is_some_and(|connection| connection.space() == space)
        })?;
        if *own != id {
            let reader = reader(self.main, self.owner, to);
            return link
                .connection
                .as_ref()?
                .destination(&self.projects, reader, id);
        }
        let mut assigned = member(&link.seat, from);
        // The roster takes one store for each person, compared by address.
        // Every seat of a person opens the same database.
        let same = |seat: &&Seat| {
            seat.person == link.seat.person
                && seat.owner == link.seat.owner
                && seat.project == link.seat.project
                && seat.root == link.seat.root
        };
        assigned.store = &self
            .links
            .iter()
            .map(|(_, l, ..)| &l.seat)
            .find(same)?
            .store;
        Some(assigned)
    }
}

/// The sessions that a link still holds, with their Space.
fn live(links: &BTreeMap<String, Link>) -> Vec<(SharedSpaceId, String)> {
    links
        .iter()
        .filter_map(|(id, link)| Some((id, link.connection.as_ref()?)))
        .flat_map(|(id, connection)| {
            std::iter::once(id.clone())
                .chain(linked(Some(connection)))
                .map(|session| (connection.space().clone(), session))
        })
        .collect()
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
/// Without `choices` only the linked sessions count, and all of them do.
fn approvals(main: &SqliteStore, linked: &[String], choices: bool) -> Result<Projects> {
    let roots: BTreeMap<_, _> = main
        .project_list(None, ArchiveFilter::Exclude)?
        .into_iter()
        .filter_map(|p| Some((p.id, p.root.filter(|root| !root.is_empty())?)))
        .collect();
    let mut rows = main.session_list(None)?;
    rows.sort_by_key(|row| (!linked.contains(&row.id), std::cmp::Reverse(row.created_at)));
    let mut open = BTreeMap::new();
    for row in rows {
        let done = if choices {
            open.len() == CHOICES
        } else {
            !linked.contains(&row.id)
        };
        if done {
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
        if owner.is_council_choice(main, approval.pin(), &row.id)? {
            open.insert(row.id, approval);
        }
    }
    Ok(Projects(open))
}
