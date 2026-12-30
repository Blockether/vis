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
use vis_store_sqlite::{
    ownership::session::{MAIN_OWNER, PersonalPin},
    spaces::council::{CouncilFile, CouncilLink, SentFile},
};

/// The protocol accepts at most this many approved sessions.
const CHOICES: usize = 100;

/// One Personal session of a member. The host reads every field from its own
/// records, never from a request.
pub(crate) struct Seat {
    pub person: HumanId,
    /// The private directory of the member.
    pub place: String,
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
    /// In-process assignment marks captured when the owner selected the anchors.
    assignments: BTreeMap<String, u64>,
    /// One reviewed file that waits for the member's confirmation.
    pending: Option<Pending>,
    /// One text of the owner that waits for the confirmation.
    outgoing: Option<Outgoing>,
}

/// The exact text that the owner saw in the preview.
struct Outgoing {
    ticket: String,
    login: crate::client_proof::credentials::Login,
    started: Instant,
    file: CouncilFile,
}

/// The largest text of one share. It must fit in one identity request.
const SHARE_BYTES: usize = 256 * 1024;

/// One sent file for a person of the link.
pub(crate) struct Opened {
    pub id: i64,
    pub author: HumanId,
    pub file: CouncilFile,
    /// The linked sessions of the owner. Empty for the member.
    pub sessions: Vec<String>,
}

/// The upper bound of one publication. A review ends much sooner.
const PUBLISH_MS: u64 = 24 * 60 * 60 * 1000;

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

/// Owned by the store thread. Joined links and sent files are durable. Open
/// invitations and reviews end when the gateway stops.
#[path = "chat.rs"]
pub(crate) mod chat;
#[path = "chat_answer.rs"]
pub(crate) mod chat_answer;
pub(crate) struct Desk {
    chat: chat::Chat,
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
    /// `person` returns None only for a person who is no longer a member. An
    /// error keeps every record and refuses the desk, so a later use tries again.
    pub(crate) fn new(
        host: Genesis,
        owner: HumanId,
        (main, messages): (SqliteStore, SqliteStore),
        spaces: Spaces,
        person: impl Fn(&[u8; 32]) -> std::result::Result<Option<HumanId>, Invalid>,
    ) -> Result<Self> {
        let mut desk = Self {
            chat: Default::default(),
            host,
            owner,
            main,
            messages,
            spaces,
            links: BTreeMap::new(),
        };
        // Before any roster check: it retires each session without a link.
        for mut row in desk.spaces.saved_links().map_err(|_| Error::Closed)? {
            let Some(person) = person(&row.person).map_err(|_| Error::Closed)? else {
                desk.spaces
                    .delete_link(&row.session)
                    .map_err(|_| Error::Closed)?;
                continue;
            };
            let place = std::path::Path::new(&row.place);
            let sessions = place.join("sessions");
            // Opening a missing store would create an empty one.
            if !sessions.is_dir() {
                return Err(Error::Closed);
            }
            let seat = Seat {
                person,
                place: row.place.clone(),
                store: SqliteStore::open(sessions)?,
                owner: row.owner_row.clone(),
                project: row.project.clone(),
                root: place
                    .join("files")
                    .to_str()
                    .ok_or(Error::Closed)?
                    .to_owned(),
                session: row.session.clone(),
            };
            let mut current = Vec::with_capacity(row.selected.len());
            for linked in std::mem::take(&mut row.selected) {
                let live = desk.spaces.session_is_current(
                    &desk.host,
                    &row.space,
                    &linked.session,
                    linked.generation,
                );
                if live.map_err(|_| Error::Closed)? {
                    current.push(linked);
                }
            }
            row.selected = current;
            // Sharing grants are boot-bound; a restored link starts with fresh marks.
            let assignments = row
                .selected
                .iter()
                .map(|anchor| {
                    Ok((
                        anchor.session.clone(),
                        desk.main.steering_assignment(&anchor.session)?,
                    ))
                })
                .collect::<Result<_>>()?;
            let connection = Connection::restore(&row, seat.person, owner);
            desk.links.insert(
                row.session,
                Link {
                    seat,
                    connection: Some(connection),
                    assignments,
                    pending: None,
                    outgoing: None,
                },
            );
        }
        Ok(desk)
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
            assignments: BTreeMap::new(),
            pending: None,
            outgoing: None,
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
        if matches!(action, Action::Manage(_) | Action::Replace(..)) {
            self.settle()?;
        }
        let changes = matches!(action, Action::Decide(..) | Action::Replace(..));
        let reply = self.request(client, session, action)?;
        if changes {
            self.save(session)?;
        }
        Ok(reply)
    }

    /// Write a joined link, so that it survives a restart.
    fn save(&mut self, session: &str) -> Result<()> {
        let Link {
            seat, connection, ..
        } = self.links.get(session).ok_or(Error::Closed)?;
        let connection = connection.as_ref().ok_or(Error::Closed)?;
        let Some((generations, selected)) = connection.saved() else {
            return Ok(());
        };
        let row = CouncilLink {
            session: session.to_owned(),
            space: connection.space().clone(),
            person: *seat.person.id().as_bytes(),
            owner_row: seat.owner.clone(),
            project: seat.project.clone(),
            place: seat.place.clone(),
            generations,
            selected,
        };
        self.spaces.save_link(&row).map_err(|_| Error::Closed)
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
            reader: self.owner,
            publication: publication.to_owned(),
            pin: pin.clone(),
            expires_at: crate::server::wall_ms() + PUBLISH_MS,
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
        let file = pending.record(client.target.human)?;
        pending.send(requests, copy(client), &seat.project, ticket, council)?;
        self.spaces
            .save_file(session, &file)
            .map(|_| ())
            .map_err(|_| Error::Closed)
    }

    /// Check the login, both memberships and the selection of a joined link.
    /// Returns the linked sessions, for the owner only.
    fn joined(&mut self, client: &Client<'_, impl Approved>, session: &str) -> Result<Vec<String>> {
        let person = self.links.get(session).ok_or(Error::Closed)?.seat.person;
        self.settle()?;
        if client.target.human == person.id() {
            return match self.request(client, session, Action::Status)? {
                Reply::Joined => Ok(Vec::new()),
                _ => Err(Error::Closed),
            };
        }
        if client.target.human != self.owner.id() {
            return Err(Error::Closed);
        }
        let space = self.space(session)?;
        // Reading a file must not end an edit of the links in another view.
        let link = self.links.get_mut(session).ok_or(Error::Closed)?;
        let edit = link.connection.as_mut().and_then(Connection::take_edit);
        let reply = self.request(client, session, Action::Manage(&space));
        let link = self.links.get_mut(session).ok_or(Error::Closed)?;
        if let Some(connection) = link.connection.as_mut() {
            connection.put_edit(edit);
        }
        match reply? {
            Reply::Editing { linked, .. } if !linked.is_empty() => Ok(linked),
            _ => Err(Error::Closed),
        }
    }

    /// The owner prepares one text from an ordinary session. The host never
    /// reads that session, so nothing else of it can reach the member.
    pub(crate) fn prepare(
        &mut self,
        client: &Client<'_, impl Approved>,
        session: &str,
        text: &str,
    ) -> Result<(String, CouncilFile)> {
        if client.target.human != self.owner.id() {
            return Err(Error::Closed);
        }
        self.links.get_mut(session).ok_or(Error::Closed)?.outgoing = None;
        if text.trim().is_empty() || text.len() > SHARE_BYTES {
            return Err(Error::Closed);
        }
        self.joined(client, session)?;
        let file = CouncilFile {
            author: *self.owner.id().as_bytes(),
            sent_at: 0,
            name: format!("result-{}.md", nonce()?),
            media_type: "text/markdown".into(),
            text: text.to_owned(),
        };
        let ticket = nonce()?;
        self.links.get_mut(session).ok_or(Error::Closed)?.outgoing = Some(Outgoing {
            ticket: ticket.clone(),
            login: client.credential.login(),
            started: Instant::now(),
            file: file.clone(),
        });
        Ok((ticket, file))
    }

    /// Send or drop the prepared text. The ticket works once, also after a
    /// refusal, and only for the login that saw the preview.
    pub(crate) fn confirm(
        &mut self,
        client: &Client<'_, impl Approved>,
        session: &str,
        ticket: &str,
        send: bool,
    ) -> Result<()> {
        if client.target.human != self.owner.id() {
            return Err(Error::Closed);
        }
        let link = self.links.get_mut(session).ok_or(Error::Closed)?;
        let Outgoing {
            ticket: expected,
            login,
            started,
            mut file,
        } = link.outgoing.take().ok_or(Error::Closed)?;
        if expected != ticket
            || !login.matches(client.credential)
            || started.elapsed() >= Duration::from_secs(60)
        {
            return Err(Error::Closed);
        }
        if !send {
            return Ok(());
        }
        self.joined(client, session)?;
        file.sent_at = crate::server::wall_ms().cast_signed();
        self.spaces
            .save_file(session, &file)
            .map(|_| ())
            .map_err(|_| Error::Closed)
    }

    /// The files of both people in one link, newest first.
    pub(crate) fn history(
        &mut self,
        client: &Client<'_, impl Approved>,
        session: &str,
    ) -> Result<Vec<SentFile>> {
        self.joined(client, session)?;
        self.spaces.sent_files(session).map_err(|_| Error::Closed)
    }

    /// Open one sent file, or the newest file of the other person. No model runs.
    pub(crate) fn open(
        &mut self,
        client: &Client<'_, impl Approved>,
        session: &str,
        id: Option<i64>,
    ) -> Result<Opened> {
        let sessions = self.joined(client, session)?;
        let id = match id {
            Some(id) => id,
            None => {
                self.spaces
                    .sent_files(session)
                    .map_err(|_| Error::Closed)?
                    .into_iter()
                    .find(|file| file.author != *client.target.human.as_bytes())
                    .ok_or(Error::Closed)?
                    .id
            }
        };
        let file = self
            .spaces
            .sent_file(session, id)
            .map_err(|_| Error::Closed)?
            .ok_or(Error::Closed)?;
        let member = self.links.get(session).ok_or(Error::Closed)?.seat.person;
        let author = [member, self.owner]
            .into_iter()
            .find(|person| *person.id().as_bytes() == file.author)
            .ok_or(Error::Closed)?;
        Ok(Opened {
            id,
            author,
            file,
            sessions,
        })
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
    pub(crate) fn forget(&mut self, person: IdentityId) -> Result<()> {
        self.chat.invalidate();
        self.links.retain(|_, link| link.seat.person.id() != person);
        self.spaces
            .delete_links_of(person.as_bytes())
            .map_err(|_| Error::Closed)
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
        let mut changed = Vec::new();
        for (id, link) in &mut self.links {
            let Some(connection) = link.connection.as_mut() else {
                continue;
            };
            let used = linked(Some(connection));
            let mut current = approvals(&self.main, &used, false)?;
            for id in &used {
                if current.0.contains_key(id)
                    && link.assignments.get(id) != Some(&self.main.steering_assignment(id)?)
                {
                    current.0.remove(id);
                }
            }
            connection.keep_approved(&current);
            link.assignments.retain(|id, _| {
                connection
                    .destinations()
                    .iter()
                    .any(|(selected, _)| id == selected)
            });
            if connection.destinations().len() != used.len() {
                self.chat.invalidate();
                changed.push(id.clone());
            }
        }
        for id in changed {
            self.save(&id)?;
        }
        // Retirement advances only the affected room membership epochs.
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
        let changes = matches!(action, Action::Replace(..) | Action::Decide(..));
        if changes {
            self.chat.invalidate();
        }
        let projects = approvals(&self.main, &linked(link.connection.as_ref()), true)?;
        let mut assignments = BTreeMap::new();
        if let Action::Decide(_, Some(ids)) | Action::Replace(_, ids) = action
            && ids.len() <= CHOICES
        {
            // Capture before the pinned request: a change after selection must
            // never be mistaken for the assignment the owner selected.
            for id in ids {
                if projects.0.contains_key(id) && !link.assignments.contains_key(id) {
                    assignments.insert(id.clone(), self.main.steering_assignment(id)?);
                }
            }
        }
        let (author, owner) = rows(&self.host, self.owner, &link.seat);
        let participants = Participants {
            host: &self.host,
            author: (session, member(&link.seat, &author)),
            reader: reader(&self.main, self.owner, &owner),
            projects: &projects,
        };
        let reply = participants.request(&mut self.spaces, &mut link.connection, client, action)?;
        if changes {
            link.assignments.append(&mut assignments);
            let selected = linked(link.connection.as_ref());
            link.assignments.retain(|id, _| selected.contains(id));
        }
        Ok(reply)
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
