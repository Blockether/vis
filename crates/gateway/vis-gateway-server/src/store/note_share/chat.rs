//! Person-to-person files on joined Spaces. A review keeps no copy of private bytes.
use super::{
    super::invitation::login_busy,
    Desk,
    chat_answer::{self as answer, Answer},
};
use crate::client_proof::{
    authority::{Client, RegistryAccess},
    credentials::Login,
    roster::Roster,
};
use crate::host::project_work;
use serde::Deserialize;
use std::{
    collections::BTreeMap,
    sync::Arc,
    time::{Duration, Instant},
};
use vis_codec::{id::SharedSpaceId, lock::Lock};
use vis_crypto::{IdentityId, jws::Invalid};
use vis_gateway_core::membership::Role;
use vis_store::{AttachmentStore, Error, NavigationStore, Result, SessionStore};
use vis_store_sqlite::spaces::{
    chat::{File, Post},
    sharing::Right,
};

#[path = "chat/sharing.rs"]
pub(crate) mod sharing;
use vis_contract::space_sharing::{SpaceRoom, SpaceShare, SpaceUpload, SpaceWrite};
type Stamp = [u8; 32];
#[derive(Deserialize, Clone)]
#[serde(deny_unknown_fields)]
pub(crate) struct Source {
    space: String,
    session: String,
    turn: String,
    attachment: String,
}
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Pins {
    space: String,
    session: Option<String>,
    attached: Option<bool>,
}
/// Input kept until the admission lock opens and the operation starts.
pub(crate) struct PreparedChat {
    action: Action,
    rooms: Option<PreparedRooms>,
}

struct PreparedRooms {
    wanted: Option<String>,
    links: Vec<Room>,
    version: Arc<Lock<u64>>,
    at: u64,
}

pub(crate) enum Action {
    Pins(Pins),
    List,
    Access(Local),
    Grant(Grant, bool),
    Write(SpaceWrite),
    SessionInterrupt(vis_contract::space_sharing::SpaceSessionInterrupt),
    SessionStatus(vis_contract::space_sharing::SpaceSessionTurn),
    SessionTurn(vis_contract::space_sharing::SpaceSessionTurn),
    SessionHistory(vis_contract::space_sharing::SpaceSessionRef),
    Sessions(SpaceRoom),
    SessionShare(SpaceShare),
    Review(Source),
    Send(Stamp),
    History(String, i64),
    Open(String, i64, usize),
    Withdraw(String, i64),
}
impl Action {
    // Match the portal's bounded admission retry policy.
    fn retries_admission(&self) -> bool {
        matches!(self, Self::SessionTurn(_))
            || matches!(self, Self::Write(input) if input.session.is_some() && input.revision.is_some())
    }
}

struct Review {
    person: IdentityId,
    at: Instant,
    login: Login,
    source: Source,
    audience: Vec<Stamp>,
    author: Stamp,
    hash: Stamp,
    epoch: u64,
}
#[derive(Default)]
pub(super) struct Chat {
    sharing: sharing::Links,
    reviews: BTreeMap<Stamp, Review>,
    access_epoch: Option<Stamp>,
    pub(super) version: Arc<Lock<u64>>,
}
impl Chat {
    pub(super) fn invalidate(&self) {
        let mut v = self.version.lock();
        *v = v.wrapping_add(1);
    }
}
pub(crate) struct Permit {
    pub(crate) question: Option<sharing::Question>,
    main: vis_store_sqlite::SqliteStore,
    rooms: Vec<Channel>,
    version: Arc<Lock<u64>>,
    at: u64,
    people: Vec<(IdentityId, Stamp)>,
}
impl Permit {
    pub(crate) fn deliver<T>(
        &self,
        roster: &Roster,
        release: impl FnOnce() -> std::result::Result<T, Invalid>,
    ) -> std::result::Result<T, Invalid> {
        for (person, admission) in &self.people {
            if roster.person(*person)?.admission != *admission {
                return Err(Invalid);
            }
        }
        crate::host::hand_over(|| {
            let sessions: Vec<_> = self
                .rooms
                .iter()
                .filter_map(|room| room.link.as_ref())
                .flat_map(|link| link.sessions(&self.main))
                .collect();
            vis_store_sqlite::handoff::with_session_pins(&sessions, |_| {
                if !self.rooms.iter().all(|room| room.live(&self.main)) {
                    return Err(Invalid);
                }
                let version = self.version.lock();
                if *version != self.at {
                    return Err(Invalid);
                }
                release()
            })
            .map_err(|_| Invalid)?
        })
    }
}
pub(super) fn digest(fields: &[&[u8]]) -> Stamp {
    let mut hash = ring::digest::Context::new(&ring::digest::SHA256);
    for field in fields {
        hash.update(&field.len().to_le_bytes());
        hash.update(field);
    }
    let mut stamp = [0; 32];
    stamp.copy_from_slice(hash.finish().as_ref());
    stamp
}
fn hex(bytes: &[u8]) -> String {
    crate::client_proof::portal::hex(bytes)
}
struct Anchor {
    session: String,
    project_epoch: u64,
    assignment: u64,
    approval: super::Approval,
}

impl Anchor {
    fn new(id: &str, approval: &super::Approval, assignment: u64) -> Self {
        Self {
            session: id.to_owned(),
            project_epoch: project_work::generation(id),
            assignment,
            approval: approval.clone(),
        }
    }
}

pub(super) struct Room {
    pub(super) personal: vis_store_sqlite::SqliteStore,
    pub(super) member: vis_store_sqlite::ownership::session::Binding,
    pub(super) project: String,
    pub(super) root: String,
    pub(super) session: String,
    member_assignment: u64,
    linked: Vec<Anchor>,
    pub(super) space: SharedSpaceId,
    pub(super) people: [IdentityId; 2],
    pub(super) generations: [u64; 2],
}
impl Room {
    fn sessions<'a>(
        &'a self,
        main: &'a vis_store_sqlite::SqliteStore,
    ) -> impl Iterator<Item = (&'a vis_store_sqlite::SqliteStore, &'a str)> {
        std::iter::once((&self.personal, self.session.as_str())).chain(
            self.linked
                .iter()
                .map(move |anchor| (main, anchor.session.as_str())),
        )
    }

    pub(super) fn live(&self, main: &vis_store_sqlite::SqliteStore) -> bool {
        use vis_store_sqlite::ownership::session::{CouncilProject, PersonalPin};
        let pin = CouncilProject::Personal(PersonalPin {
            project: &self.project,
            root: &self.root,
        });
        if !self
            .member
            .is_council_choice(&self.personal, pin, &self.session)
            .unwrap_or(false)
            || !self
                .personal
                .steering_assignment(&self.session)
                .is_ok_and(|mark| mark == self.member_assignment)
        {
            return false;
        }
        let owner = vis_store_sqlite::ownership::session::Binding {
            row: super::MAIN_OWNER.into(),
            subject: String::new(),
        };
        // An anchor must still be a live choice from the prepared room.
        // Archiving then restoring a session changes its assignment mark.
        self.linked.iter().any(|anchor| {
            project_work::accepts(&anchor.session, anchor.project_epoch)
                && owner
                    .is_council_choice(main, anchor.approval.pin(), &anchor.session)
                    .unwrap_or(false)
                && main
                    .steering_assignment(&anchor.session)
                    .is_ok_and(|mark| mark == anchor.assignment)
        })
    }
    fn stamps(&self, roster: &Roster) -> std::result::Result<[Stamp; 2], Invalid> {
        let stamp = |i: usize| {
            let id = self.people[i];
            let p = roster.person(id)?;
            Ok(digest(&[
                id.as_bytes(),
                &p.admission,
                &self.generations[i].to_le_bytes(),
            ]))
        };
        Ok([stamp(0)?, stamp(1)?])
    }
}
impl Desk {
    pub(super) fn room(
        &mut self,
        client: &Client<'_, impl super::Approved>,
        session: &str,
    ) -> Result<Room> {
        self.joined(client, session)?;
        let link = self.links.get(session).ok_or(Error::Closed)?;
        let connection = link.connection.as_ref().ok_or(Error::Closed)?;
        let (space, g) = connection.joined()?;
        let seat = &link.seat;
        Ok(Room {
            personal: seat.store.share(),
            member: vis_store_sqlite::ownership::session::Binding {
                row: seat.owner.clone(),
                subject: crate::client_proof::session::label(
                    client.target.gateway,
                    seat.person.id(),
                ),
            },
            project: seat.project.clone(),
            root: seat.root.clone(),
            session: seat.session.clone(),
            member_assignment: seat.store.steering_assignment(&seat.session)?,
            linked: connection
                .selected_projects()
                .map(|(id, approval)| {
                    let assignment = *link.assignments.get(id).ok_or(Error::Closed)?;
                    Ok(Anchor::new(id, approval, assignment))
                })
                .collect::<Result<_>>()?,
            space: space.clone(),
            people: [self.owner.id(), link.seat.person.id()],
            generations: [g[2], g[0]],
        })
    }
    pub(super) fn change_direct(
        &mut self,
        local: &str,
        owner: &Stamp,
        person: IdentityId,
        admission: &Stamp,
        allow: bool,
    ) -> vis_store_sqlite::Result<()> {
        if allow {
            self.spaces
                .direct_grant(local, owner, person.as_bytes(), admission)
        } else {
            self.spaces
                .direct_revoke(local, owner, person.as_bytes(), admission)
        }
    }
    fn check_session(&self, row: &str, sid: &str) -> Result<Option<String>> {
        if !self.main.session_is_owned(sid, row)? {
            return Err(Error::Closed);
        }
        let record = self
            .main
            .session_get(sid)?
            .filter(|s| s.archived_at.is_none())
            .ok_or(Error::Closed)?;
        if let Some(pid) = record.project_id {
            self.main
                .project_get(&pid)?
                .filter(|p| p.owner_id == row && p.archived_at.is_none())
                .ok_or(Error::Closed)?;
        } else if row != "local" {
            return Err(Error::Closed);
        }
        Ok(record.title)
    }
    fn selected_file(&self, row: &str, source: &Source) -> Result<File> {
        let sid = &source.session;
        self.check_session(row, sid)?;
        let items = crate::store::transcript::turn_attachments(
            &self.main,
            sid,
            &source.turn,
            Some(source.attachment.clone()),
            true,
        )?
        .ok_or(Error::Closed)?;
        let [item] = items.as_slice() else {
            return Err(Error::Closed);
        };
        let info = &item.info;
        if info.id != source.attachment
            || info.source != vis_contract::turns::TurnAttachmentSource::User
            || info.tool_call_id.is_some()
        {
            return Err(Error::Closed);
        }
        let name = info.filename.clone().unwrap_or_else(|| "attachment".into());
        if name.is_empty() || name.contains(['/', '\\']) || name.chars().any(char::is_control) {
            return Err(Error::Closed);
        }
        let bytes = self.main.attachment_bytes(&info.id)?.ok_or(Error::Closed)?;
        if usize::try_from(info.size).ok() != Some(bytes.len()) {
            return Err(Error::Closed);
        }
        Ok(File {
            name,
            media_type: info.media_type.clone(),
            bytes,
        })
    }
    pub(crate) fn prepare_chat(
        &mut self,
        client: &Client<'_, impl super::Approved>,
        action: Action,
    ) -> Result<PreparedChat> {
        self.chat
            .reviews
            .retain(|_, r| r.at.elapsed() < Duration::from_secs(300));
        // Retryable writes prepare their rooms inside the retry boundary. No
        // write callback runs until both this and the admission check pass.
        let rooms = if action.retries_admission() {
            None
        } else {
            Some(
                self.prepare_chat_rooms(client, &action)
                    .map_err(|_| Error::Closed)?,
            )
        };
        Ok(PreparedChat { action, rooms })
    }

    fn prepare_chat_rooms(
        &mut self,
        client: &Client<'_, impl super::Approved>,
        action: &Action,
    ) -> Result<PreparedRooms, RegistryAccess> {
        let me = client.target.human;
        let mut links = Vec::new();
        let wanted = match action {
            Action::List | Action::Access(_) | Action::Grant(_, _) => None,
            Action::Pins(input) => Some(&input.space),
            Action::SessionInterrupt(input) => Some(&input.space),
            Action::SessionStatus(input) | Action::SessionTurn(input) => Some(&input.space),
            Action::SessionHistory(input) => Some(&input.space),
            Action::Sessions(input) => Some(&input.space),
            Action::SessionShare(input) => Some(&input.space),
            Action::Write(input) => Some(&input.space),
            Action::Review(source) => Some(&source.space),
            Action::Send(key) => self.chat.reviews.get(key).map(|r| &r.source.space),
            Action::History(id, _) | Action::Withdraw(id, _) | Action::Open(id, _, _) => Some(id),
        };
        let wanted = wanted.cloned();
        let reads = matches!(
            action,
            Action::List | Action::Access(_) | Action::History(..)
        );
        let keys: Vec<_> = self
            .links()
            .filter(|(_, person)| me == self.owner.id() || me == person.id())
            .filter(|(sid, _)| {
                wanted
                    .as_ref()
                    .is_none_or(|id| self.space(sid).as_ref().ok() == Some(id))
            })
            .map(|(sid, _)| sid.to_owned())
            .collect();
        for key in keys {
            match self.room(client, &key) {
                Ok(room) => links.push(room),
                Err(error) if login_busy(&error) => {
                    if action.retries_admission() {
                        return Err(RegistryAccess::Busy);
                    }
                    // A partial answer would make a busy room look closed.
                    if reads {
                        return Err(RegistryAccess::Refused);
                    }
                }
                Err(_) => {}
            }
        }
        Ok(PreparedRooms {
            wanted,
            links,
            version: self.chat.version.clone(),
            at: *self.chat.version.lock(),
        })
    }

    fn prepare_chat_admission(
        &mut self,
        client: &Client<'_, impl super::Approved>,
        waiting: &mut PreparedChat,
    ) -> Result<(), RegistryAccess> {
        if waiting.rooms.is_none() {
            waiting.rooms = Some(self.prepare_chat_rooms(client, &waiting.action)?);
        }
        Ok(())
    }

    pub(crate) fn chat(
        &mut self,
        client: &Client<'_, Roster>,
        row: &str,
        names: &BTreeMap<Stamp, String>,
        prepared: &mut Option<PreparedChat>,
    ) -> std::result::Result<(Answer, Permit), RegistryAccess> {
        self.prepare_chat_admission(client, prepared.as_mut().ok_or(RegistryAccess::Refused)?)?;
        let me = client.target.human;
        let label = |id: &IdentityId| {
            format!(
                "{} · {}",
                names.get(id.as_bytes()).map_or("Person", String::as_str),
                hex(&id.as_bytes()[..5])
            )
        };
        let participants = |room: &Channel| {
            room.people
                .iter()
                .map(|id| answer::Participant {
                    id: hex(id.as_bytes()),
                    name: label(id),
                    mine: *id == me,
                })
                .collect()
        };
        let mut work = |roster: &Roster| {
            // Busy never enters this callback and leaves the input intact.
            let PreparedChat { action, rooms } = prepared.take().ok_or(Invalid)?;
            let PreparedRooms {
                wanted,
                links,
                version,
                at,
            } = rooms.ok_or(Invalid)?;
            if !links.is_empty()
                && (!Arc::ptr_eq(&version, &self.chat.version) || at != *version.lock())
            {
                return Err(Invalid);
            }
            let role = roster.person(me)?.role;
            let publish = role != Role::Guest;
            let mut people = Vec::new();
            let mut rooms = self.direct(roster, me, wanted.as_ref())?;
            for link in links {
                let name = format!(
                    "{} · {}",
                    label(&link.people[usize::from(me == link.people[0])]),
                    link.space.as_str().chars().take(8).collect::<String>()
                );
                rooms.push(Channel {
                    space: link.space.clone(),
                    name,
                    local: None,
                    people: link.people.to_vec(),
                    audience: link.stamps(roster)?.to_vec(),
                    link: Some(link),
                });
            }
            if let Action::Access(_) | Action::Grant(_, _) = &action {
                if me != self.owner.id() || role != Role::Owner {
                    return Err(Invalid);
                }
                let owner = roster.person(me)?.admission;
                // A confirmation applies only to this desk and this grant revision.
                let mut next = [0; 32];
                getrandom::fill(&mut next).map_err(|_| Invalid)?;
                let current = *self.chat.access_epoch.get_or_insert(next);
                let approval = |local: &str, id: IdentityId, admission: &Stamp| {
                    hex(&digest(&[
                        &current,
                        local.as_bytes(),
                        id.as_bytes(),
                        admission,
                    ]))
                };
                let value = match &action {
                    Action::Access(Local { local }) => {
                        let local_space = self
                            .main
                            .space_get(local)
                            .map_err(|_| Invalid)?
                            .filter(|s| s.owner_id == super::MAIN_OWNER)
                            .ok_or(Invalid)?;
                        let name = local_space.name;
                        let shared = self
                            .spaces
                            .direct_rooms()
                            .map_err(|_| Invalid)?
                            .into_iter()
                            .find(|r| r.local == *local && r.owner == owner);
                        let mut rows = Vec::new();
                        for (id, _) in roster.people() {
                            if id == me {
                                continue;
                            }
                            let admission = roster.person(id)?.admission;
                            people.push((id, admission));
                            let is_shared = shared.as_ref().is_some_and(|room| {
                                let mut grants = room.grants.iter();
                                grants.any(|grant| {
                                    grant.person == *id.as_bytes() && grant.admission == admission
                                })
                            });
                            rows.push(answer::Candidate {
                                id: hex(id.as_bytes()),
                                name: label(&id),
                                admission: approval(local, id, &admission),
                                shared: is_shared,
                            });
                        }
                        Answer::Access(answer::Access {
                            name,
                            people: rows,
                            archived: local_space.archived_at.is_some(),
                        })
                    }
                    Action::Grant(grant, allow) => {
                        let (id, _) = roster
                            .people()
                            .into_iter()
                            .find(|(id, _)| *id != me && hex(id.as_bytes()) == grant.person)
                            .ok_or(Invalid)?;
                        let admission = roster.person(id)?.admission;
                        if approval(&grant.local, id, &admission) != grant.admission
                            || !self
                                .main
                                .space_get(&grant.local)
                                .map_err(|_| Invalid)?
                                .is_some_and(|s| {
                                    s.owner_id == super::MAIN_OWNER
                                        && (!*allow || s.archived_at.is_none())
                                })
                        {
                            return Err(Invalid);
                        }
                        self.chat.access_epoch = Some(next);
                        self.chat.invalidate();
                        self.change_direct(&grant.local, &owner, id, &admission, *allow)
                            .map_err(|_| Invalid)?;
                        Answer::Granted { ok: true }
                    }
                    _ => return Err(Invalid),
                };
                return Ok((
                    value,
                    Permit {
                        question: None,
                        main: self.main.share(),
                        rooms: Vec::new(),
                        version: self.chat.version.clone(),
                        at: *self.chat.version.lock(),
                        people,
                    },
                ));
            }
            let mut receipt = None;
            if let Action::Send(key) = &action {
                for room in &rooms {
                    let author = room.author(me)?;
                    if let Some(id) = self
                        .spaces
                        .chat_receipt(&room.space, &author, key)
                        .map_err(|_| Invalid)?
                    {
                        receipt = Some((room.space.clone(), id));
                        break;
                    }
                }
                if let Some((space, _)) = &receipt {
                    rooms.retain(|r| r.space == *space);
                }
            }
            for room in &rooms {
                for &id in &room.people {
                    people.push((id, roster.person(id)?.admission));
                }
            }
            let mut question = None;
            let value = if let Some((_, id)) = receipt {
                Answer::Posted { id }
            } else if matches!(action, Action::List) {
                let owner = self.owner.id();
                let owns_local = me == owner && role == Role::Owner;
                let spaces: Vec<_> = rooms
                    .iter()
                    .map(|room| {
                        let author = room.author(me)?;
                        let pins = self
                            .spaces
                            .private_pins(&room.space, &author, None)
                            .map_err(|_| Invalid)?
                            .into_iter()
                            .filter_map(|id| {
                                let title = self.check_session(row, &id).ok()?;
                                Some(answer::Pin { id, title })
                            })
                            .collect();
                        Ok(answer::Space {
                            pins,
                            id: room.space.as_str().to_owned(),
                            name: room.name.clone(),
                            publish,
                            people: participants(room),
                            owner: room.local.as_ref().map(|_| label(&owner)),
                            local: if owns_local { room.local.clone() } else { None },
                        })
                    })
                    .collect::<std::result::Result<_, Invalid>>()?;
                Answer::Spaces { spaces }
            } else {
                let [room] = rooms.as_slice() else {
                    return Err(Invalid);
                };
                let audience = room.audience.clone();
                let audience_id = hex(&digest(&[&audience.concat()]));
                let author = room.author(me)?;
                let space = &room.space;
                let closed = |_| Invalid;
                let status_only = matches!(&action, Action::SessionStatus(_));
                match action {
                    Action::List | Action::Access(_) | Action::Grant(_, _) => return Err(Invalid),
                    Action::Pins(input) => {
                        let change = match (input.session.as_deref(), input.attached) {
                            (None, None) => None,
                            (Some(id), Some(on)) => {
                                self.check_session(row, id).map_err(|_| Invalid)?;
                                Some((id, on))
                            }
                            _ => return Err(Invalid),
                        };
                        let mut sessions = self
                            .spaces
                            .private_pins(space, &author, change)
                            .map_err(|_| Invalid)?;
                        sessions.retain(|sid| self.check_session(row, sid).is_ok());
                        Answer::Pins { sessions }
                    }
                    Action::SessionInterrupt(input) => {
                        if !publish
                            || input.audience != audience_id
                            || input.turn.is_empty()
                            || input.turn.len() > 128
                        {
                            return Err(Invalid);
                        }
                        let address = crate::host::hand_over(|| {
                            self.shared_access(
                                room,
                                me,
                                &input.session,
                                &input.revision,
                                Right::Interrupt,
                            )
                        })?;
                        question = Some(sharing::Question {
                            address,
                            text: String::new(),
                            kind: sharing::Kind::Interrupt(input.turn),
                            files: Vec::new(),
                            author: row.to_owned(),
                        });
                        Answer::Granted { ok: true }
                    }
                    Action::SessionStatus(input) | Action::SessionTurn(input) => {
                        if !publish
                            || input.audience != audience_id
                            || input.text.trim().is_empty()
                            || input.text.chars().count() > 4096
                            || !vis_codec::id::is_uuid(&input.request)
                        {
                            return Err(Invalid);
                        }
                        let address = crate::host::hand_over(|| {
                            self.shared_access(
                                room,
                                me,
                                &input.session,
                                &input.revision,
                                Right::Direct,
                            )
                        })?;
                        let request = input.request.to_ascii_lowercase();
                        let (kind, answer) = if status_only {
                            (
                                sharing::Kind::Receipt,
                                Answer::SessionStatus(self.direct_status(
                                    &address,
                                    room,
                                    me,
                                    &request,
                                    &input.text,
                                )?),
                            )
                        } else {
                            (sharing::Kind::Direct(request), Answer::Granted { ok: true })
                        };
                        question = Some(sharing::Question {
                            address,
                            text: input.text,
                            kind,
                            author: row.to_owned(),
                            files: Vec::new(),
                        });
                        answer
                    }
                    Action::SessionHistory(input) => {
                        if !publish || input.audience != audience_id {
                            return Err(Invalid);
                        }
                        crate::host::hand_over(|| {
                            let address = self.shared_access(
                                room,
                                me,
                                &input.session,
                                &input.revision,
                                Right::Read,
                            )?;
                            let history = self.shared_history(&address)?;
                            question = Some(sharing::Question {
                                address,
                                text: String::new(),
                                kind: sharing::Kind::Receipt,
                                files: Vec::new(),
                                author: row.to_owned(),
                            });
                            Ok(Answer::SessionHistory(history))
                        })?
                    }
                    Action::Sessions(input) => {
                        if input.audience != audience_id || !publish {
                            return Err(Invalid);
                        }
                        Answer::Sessions(crate::host::hand_over(|| {
                            self.shared_sessions(room, me, row)
                        })?)
                    }
                    Action::SessionShare(change) => {
                        if !publish {
                            return Err(Invalid);
                        }
                        crate::host::hand_over(|| self.change_session(room, me, row, change))?;
                        Answer::Granted { ok: true }
                    }
                    Action::Write(input) => {
                        if !publish
                            || input.audience != audience_id
                            || input.text.chars().count() > 4096
                            || input.mentions.len() > 32
                            || input.request.len() != 36
                            || !input
                                .request
                                .bytes()
                                .all(|b| b.is_ascii_hexdigit() || b == b'-')
                        {
                            return Err(Invalid);
                        }
                        let files = uploads(input.attachments.unwrap_or_default())?;
                        let text = write_text(input.text, !files.is_empty())?;
                        let mut mentions = Vec::new();
                        for id in input.mentions {
                            let person = room
                                .people
                                .iter()
                                .find(|p| **p != me && hex(p.as_bytes()) == id)
                                .ok_or(Invalid)?;
                            let name = label(person);
                            if mentions.contains(&name) {
                                return Err(Invalid);
                            }
                            mentions.push(name);
                        }
                        let target = match (input.session, input.revision) {
                            (None, None) => None,
                            (Some(session), Some(revision)) => Some((session, revision)),
                            _ => return Err(Invalid),
                        };
                        let post = vis_store_sqlite::spaces::chat::TextPost {
                            key: digest(&[b"chat-text", &author, input.request.as_bytes()]),
                            author,
                            sender: label(&me),
                            audience,
                            sent_at: i64::try_from(crate::server::wall_ms())
                                .map_err(|_| Invalid)?,
                            revision: target.as_ref().map(|(_, revision)| revision.clone()),
                            target: target.as_ref().map(|(session, _)| session.clone()),
                            text,
                            mentions,
                            files,
                        };
                        let id = crate::host::hand_over(|| {
                            if !room.live(&self.main) {
                                return Err(Invalid);
                            }
                            let Some((session, revision)) = target else {
                                return self.spaces.chat_write(space, &post).map_err(closed);
                            };
                            let address =
                                self.shared_access(room, me, &session, &revision, Right::Send)?;
                            // The original target, authorization revision and content must
                            // match. An explicit retry may finish a rejected admission;
                            // SessionQueue serializes retries under the same turn key.
                            let message = self.spaces.chat_write(space, &post).map_err(closed)?;
                            let kind = sharing::Kind::Mention(message);
                            question = Some(sharing::Question {
                                address,
                                text: post.text,
                                files: post.files,
                                kind,
                                author: row.to_owned(),
                            });
                            Ok(message)
                        })?;
                        Answer::Posted { id }
                    }
                    Action::History(_, after) => {
                        let rows = self
                            .spaces
                            .chat_history(space, &author, after)
                            .map_err(closed)?;
                        let more = rows.len() > 50;
                        Answer::History(answer::History {
                            messages: crate::host::hand_over(|| {
                                rows.into_iter()
                                    .take(50)
                                    .map(|row| {
                                        let mut message = answer::message(row);
                                        if message.mine
                                            && let Some(target) = message.target.as_deref()
                                        {
                                            message.status =
                                                self.own_status(room, message.id, target);
                                        }
                                        message
                                    })
                                    .collect()
                            }),
                            more,
                            people: participants(room),
                            audience: audience_id,
                        })
                    }
                    Action::Open(_, id, index) => {
                        let file = self
                            .spaces
                            .chat_open(space, &author, id, index)
                            .map_err(closed)?;
                        Answer::Opened {
                            data: vis_contract::base64::base64_encode(&file.bytes),
                        }
                    }
                    Action::Withdraw(_, id) => {
                        self.chat.invalidate();
                        self.spaces
                            .chat_withdraw(space, &author, id)
                            .map_err(closed)?;
                        Answer::Withdrawn { withdrawn: true }
                    }
                    Action::Review(source) => {
                        let epoch = project_work::generation(&source.session);
                        let file = self.selected_file(row, &source).map_err(|_| Invalid)?;
                        if !publish
                            || self
                                .chat
                                .reviews
                                .values()
                                .filter(|r| r.person == me)
                                .count()
                                >= 32
                            || !project_work::accepts(&source.session, epoch)
                        {
                            return Err(Invalid);
                        }
                        let mut key = [0; 32];
                        getrandom::fill(&mut key).map_err(|_| Invalid)?;
                        self.chat.reviews.insert(
                            key,
                            Review {
                                person: me,
                                at: Instant::now(),
                                login: client.credential.login(),
                                source,
                                epoch,
                                audience,
                                author,
                                hash: file_hash(&file),
                            },
                        );
                        Answer::Review(answer::Review {
                            ticket: hex(&key),
                            space: space.as_str().to_owned(),
                            size: file.bytes.len(),
                            name: file.name,
                            media_type: file.media_type,
                            audience: room.people.iter().map(label).collect(),
                        })
                    }
                    Action::Send(key) => {
                        let review = self.chat.reviews.get(&key).ok_or(Invalid)?;
                        if !publish
                            || !review.login.matches(client.credential)
                            || review.author != author
                            || review.audience != audience
                        {
                            return Err(Invalid);
                        }
                        let file = self
                            .selected_file(row, &review.source)
                            .map_err(|_| Invalid)?;
                        if review.hash != file_hash(&file) {
                            return Err(Invalid);
                        }
                        let post = Post {
                            key,
                            author,
                            sender: label(&me),
                            audience,
                            sent_at: i64::try_from(crate::server::wall_ms())
                                .map_err(|_| Invalid)?,
                            file,
                        };
                        let id = crate::host::hand_over(|| {
                            if !room.live(&self.main)
                                || !project_work::accepts(&review.source.session, review.epoch)
                            {
                                return Err(Invalid);
                            }
                            self.spaces.chat_post(space, &post).map_err(closed)
                        })?;
                        self.chat.reviews.remove(&key);
                        Answer::Posted { id }
                    }
                }
            };
            Ok((
                value,
                Permit {
                    question,
                    main: self.main.share(),
                    rooms,
                    version: self.chat.version.clone(),
                    at: *self.chat.version.lock(),
                    people,
                },
            ))
        };
        client.authority.try_interactive_registry(
            client.credential,
            client.target,
            client.parties,
            |_, roster| work(roster),
        )
    }
}
fn write_text(mut text: String, has_uploads: bool) -> std::result::Result<String, Invalid> {
    if text.chars().all(|c| c.is_whitespace() || c == '\u{feff}')
        || vis_gateway_core::prompt::blank(&text)
    {
        if !has_uploads {
            return Err(Invalid);
        }
        text.clear();
    }
    Ok(text)
}

const MAX_UPLOAD_BYTES: usize = 4 * 1024 * 1024;
const MAX_UPLOAD_FILES: usize = 4;
const MAX_UPLOAD_PIXELS: u64 = 40_000_000;

fn uploads(input: Vec<SpaceUpload>) -> std::result::Result<Vec<File>, Invalid> {
    if input.len() > MAX_UPLOAD_FILES {
        return Err(Invalid);
    }
    let mut remaining = MAX_UPLOAD_BYTES;
    input
        .into_iter()
        .map(|upload| {
            let name = upload.filename;
            if name.is_empty()
                || name.len() > 255
                || name.trim() != name
                || name.contains('\u{feff}')
                || name.ends_with('.')
                || name.contains(['/', '\\', ':'])
                || name.chars().any(char::is_control)
                || upload.base64.len() > remaining.div_ceil(3) * 4
            {
                return Err(Invalid);
            }
            let bytes = vis_contract::base64::base64_decode(&upload.base64).ok_or(Invalid)?;
            remaining = remaining.checked_sub(bytes.len()).ok_or(Invalid)?;
            let media_type = upload.media_type;
            let image_format = match media_type.as_str() {
                "text/plain" if !bytes.is_empty() && std::str::from_utf8(&bytes).is_ok() => None,
                "application/pdf" if bytes.starts_with(b"%PDF-") => None,
                "image/png" if bytes.starts_with(b"\x89PNG\r\n\x1a\n") => {
                    Some(image::ImageFormat::Png)
                }
                "image/jpeg" if bytes.starts_with(b"\xff\xd8\xff") => {
                    Some(image::ImageFormat::Jpeg)
                }
                _ => return Err(Invalid),
            };
            if let Some(format) = image_format {
                let (width, height) =
                    image::ImageReader::with_format(std::io::Cursor::new(&bytes), format)
                        .into_dimensions()
                        .map_err(|_| Invalid)?;
                if width == 0
                    || height == 0
                    || u64::from(width) * u64::from(height) > MAX_UPLOAD_PIXELS
                {
                    return Err(Invalid);
                }
            }
            Ok(File {
                name,
                media_type,
                bytes,
            })
        })
        .collect()
}

fn file_hash(file: &File) -> Stamp {
    digest(&[
        file.name.as_bytes(),
        file.media_type.as_bytes(),
        &file.bytes,
    ])
}
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Local {
    local: String,
}
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Grant {
    local: String,
    person: String,
    admission: String,
}

/// The private Space names a chat, never a set of readable sessions.
pub(super) struct Channel {
    pub(super) link: Option<Room>,
    pub(super) local: Option<String>,
    pub(super) name: String,
    pub(super) people: Vec<IdentityId>,
    pub(super) audience: Vec<Stamp>,
    pub(super) space: SharedSpaceId,
}
fn local_name(main: &vis_store_sqlite::SqliteStore, id: &str) -> Option<String> {
    main.space_get(id)
        .ok()
        .flatten()
        .filter(|s| s.owner_id == super::MAIN_OWNER && s.archived_at.is_none())
        .map(|s| s.name)
}
impl Channel {
    pub(super) fn live(&self, main: &vis_store_sqlite::SqliteStore) -> bool {
        match (&self.link, &self.local) {
            (Some(link), None) => link.live(main),
            (None, Some(local)) => local_name(main, local).as_ref() == Some(&self.name),
            _ => false,
        }
    }
    fn author(&self, me: IdentityId) -> std::result::Result<Stamp, Invalid> {
        self.people
            .iter()
            .position(|id| *id == me)
            .and_then(|i| self.audience.get(i).copied())
            .ok_or(Invalid)
    }
}
pub(crate) struct HistoryPin {
    main: vis_store_sqlite::SqliteStore,
    session: String,
    epoch: vis_store_sqlite::handoff::SessionEpoch,
}
impl HistoryPin {
    pub(crate) fn deliver<T>(
        &self,
        project: &str,
        release: impl FnOnce() -> Option<T>,
    ) -> Option<T> {
        let gate = vis_store_sqlite::handoff::SessionGate::open(&self.main, &self.session).ok()?;
        let pin = gate.pin(&self.main).ok()?;
        if !gate.current(&pin, &self.epoch) {
            return None;
        }
        let row = self.main.session_get(&self.session).ok()??;
        if row.project_id.as_deref() != Some(project) || row.archived_at.is_some() {
            return None;
        }
        release()
    }
}
impl Desk {
    pub(crate) fn history_pin(&self, session: String) -> Result<HistoryPin> {
        let gate = vis_store_sqlite::handoff::SessionGate::open(&self.main, &session)
            .map_err(|_| Error::Closed)?;
        let pin = gate.pin(&self.main).map_err(|_| Error::Closed)?;
        Ok(HistoryPin {
            main: self.main.share(),
            session,
            epoch: gate.capture(&pin),
        })
    }
}
pub(crate) struct ProjectRooms {
    main: vis_store_sqlite::SqliteStore,
    pub(crate) ids: std::collections::HashMap<String, String>,
    people: std::collections::HashMap<IdentityId, Stamp>,
    leases: BTreeMap<String, vis_store_sqlite::handoff::SpaceLease>,
    version: Arc<Lock<u64>>,
    at: u64,
}
impl ProjectRooms {
    pub(crate) fn main(&self) -> &vis_store_sqlite::SqliteStore {
        &self.main
    }
    /// Inside the login and project grant handoff. Pin Spaces before session rows.
    pub(crate) fn deliver<T>(
        &self,
        roster: &Roster,
        project: &str,
        issued: &[crate::store::project_admin::SharedSession],
        release: impl FnOnce() -> Option<T>,
    ) -> Option<T> {
        for (person, admission) in &self.people {
            if roster.person(*person).ok()?.admission != *admission {
                return None;
            }
        }
        let _spaces = self
            .leases
            .values()
            .map(vis_store_sqlite::handoff::SpaceLease::pin)
            .collect::<std::result::Result<Vec<_>, _>>()
            .ok()?;
        let sessions: Vec<_> = issued.iter().map(|s| (&self.main, s.id.as_str())).collect();
        vis_store_sqlite::handoff::with_session_pins(&sessions, |pins| {
            if issued.iter().any(|session| !pins.current(&session.epoch)) {
                return None;
            }
            let version = self.version.lock();
            if *version != self.at
                || self
                    .leases
                    .keys()
                    .any(|id| local_name(&self.main, id).is_none())
            {
                return None;
            }
            for saved in issued {
                let row = self.main.session_get(&saved.id).ok()??;
                if row.project_id.as_deref() != Some(project)
                    || row.archived_at.is_some()
                    || !row
                        .space_ids
                        .iter()
                        .filter_map(|s| self.ids.get(s))
                        .eq(&saved.spaces)
                {
                    return None;
                }
            }
            release()
        })
        .ok()?
    }
}
impl Desk {
    /// Only reveal the public room ID, and only to a current participant.
    pub(crate) fn shared_rooms(
        &self,
        roster: &Roster,
        me: IdentityId,
    ) -> std::result::Result<ProjectRooms, Invalid> {
        let mut ids = std::collections::HashMap::new();
        let mut leases = BTreeMap::new();
        let mut people = std::collections::HashMap::new();
        for channel in self.direct(roster, me, None)? {
            let id = channel.local.ok_or(Invalid)?;
            for person in channel.people {
                people.insert(person, roster.person(person)?.admission);
            }
            let lease = vis_store_sqlite::handoff::SpaceLease::capture(&self.main, &id)
                .map_err(|_| Invalid)?;
            ids.insert(id.clone(), channel.space.as_str().to_owned());
            leases.insert(id, lease);
        }
        Ok(ProjectRooms {
            main: self.main.share(),
            ids,
            people,
            leases,
            version: self.chat.version.clone(),
            at: *self.chat.version.lock(),
        })
    }

    pub(super) fn direct(
        &self,
        roster: &impl crate::client_proof::session::Admissions,
        me: IdentityId,
        wanted: Option<&String>,
    ) -> std::result::Result<Vec<Channel>, Invalid> {
        let owner = self.owner.id();
        let mut channels = Vec::new();
        let members = roster.active_people()?;
        for room in self.spaces.direct_rooms().map_err(|_| Invalid)? {
            if wanted.is_some_and(|id| id != room.space.as_str())
                || room.owner != roster.admission(self.host.id(), owner)?.0.admission
            {
                continue;
            }
            let mut people = vec![owner];
            let mut audience = vec![digest(&[
                b"owner",
                owner.as_bytes(),
                &room.owner,
                room.space.as_str().as_bytes(),
            ])];
            for grant in room.grants {
                let Some(&(person, _)) = members
                    .iter()
                    .find(|(id, _)| *id.as_bytes() == grant.person)
                else {
                    continue;
                };
                if person != owner
                    && roster.admission(self.host.id(), person)?.0.admission == grant.admission
                {
                    people.push(person);
                    audience.push(digest(&[
                        b"person",
                        person.as_bytes(),
                        &grant.admission,
                        &grant.nonce,
                    ]));
                }
            }
            if people.len() < 2 || !people.contains(&me) {
                continue;
            }
            let Some(name) = local_name(&self.main, &room.local) else {
                continue;
            };
            channels.push(Channel {
                link: None,
                local: Some(room.local),
                name,
                people,
                audience,
                space: room.space,
            });
        }
        Ok(channels)
    }
}

#[cfg(test)]
mod tests {
    #[path = "council_anchor_tests.rs"]
    mod council_anchor_tests;

    use super::*;
    use crate::client_proof::tests::{pair, verified_genesis};
    use vis_crypto::genesis::Kind;
    use vis_store::{NewProject, NewSession};
    use vis_store_sqlite::{
        SqliteStore,
        ownership::session::{Binding, provision},
    };

    #[test]
    fn chat_uploads_normalize_whitespace_only_text() {
        assert!(write_text(" \t\n".into(), true).unwrap().is_empty());
        assert!(write_text(" \t\n".into(), false).is_err());
        assert_eq!(write_text("  hello  ".into(), true).unwrap(), "  hello  ");
    }

    #[test]
    fn chat_uploads_check_paths_types_count_and_decoded_aggregate() {
        let upload = |name: &str, media: &str, bytes: &[u8]| SpaceUpload {
            filename: name.into(),
            media_type: media.into(),
            base64: vis_contract::base64::base64_encode(bytes),
        };
        let text = upload("note.txt", "text/plain", b"note");
        let pdf = upload("file.pdf", "application/pdf", b"%PDF-1.4");
        let png = upload(
            "image.png",
            "image/png",
            &crate::image_fit::tests::png(4, 4),
        );
        let mut jpeg = std::io::Cursor::new(Vec::new());
        image::DynamicImage::new_rgb8(4, 4)
            .write_to(&mut jpeg, image::ImageFormat::Jpeg)
            .unwrap();
        let jpeg = upload("image.jpg", "image/jpeg", jpeg.get_ref());
        assert_eq!(
            uploads(vec![text.clone(), pdf, png, jpeg]).unwrap().len(),
            4
        );
        assert!(uploads(vec![text.clone(); 5]).is_err());
        for invalid in [
            upload("\u{feff}", "text/plain", b"note"),
            upload("../note.txt", "text/plain", b"note"),
            upload("note.txt", "text/html", b"note"),
            upload("note.txt", "text/plain", b"\xff"),
            upload("image.png", "image/png", b"\x89PNG\r\n\x1a\n"),
            SpaceUpload {
                base64: "!".into(),
                ..text.clone()
            },
        ] {
            assert!(uploads(vec![invalid]).is_err());
        }
        let large = upload("large.txt", "text/plain", &vec![b'a'; MAX_UPLOAD_BYTES]);
        assert!(uploads(vec![large.clone()]).is_ok());
        assert!(uploads(vec![large, text]).is_err());
    }

    pub(super) struct CouncilFixture {
        pub main: SqliteStore,
        personal: SqliteStore,
        member: Binding,
        project: String,
        session: String,
        main_project: String,
        people: [IdentityId; 2],
    }

    impl CouncilFixture {
        pub(super) fn new(people: [IdentityId; 2]) -> Self {
            Self::for_subject(people, "council-member")
        }

        fn for_subject(people: [IdentityId; 2], subject: &str) -> Self {
            let main = SqliteStore::memory().unwrap();
            let personal = SqliteStore::memory().unwrap();
            let member_row = provision(&personal, subject).unwrap();
            let root = "/personal";
            let project = personal
                .project_create(&NewProject {
                    name: "Personal".into(),
                    root: Some(root.into()),
                    owner_id: Some(member_row.clone()),
                    ..Default::default()
                })
                .unwrap()
                .id;
            let member = || Binding {
                row: member_row.clone(),
                subject: subject.into(),
            };
            let session = member()
                .create_personal(&personal, &project, root, || true)
                .unwrap();
            let main_root = "/growth";
            let main_project = main
                .project_create(&NewProject {
                    name: "Growth".into(),
                    root: Some(main_root.into()),
                    ..Default::default()
                })
                .unwrap()
                .id;
            Self {
                main,
                personal,
                member: member(),
                project,
                session,
                main_project,
                people,
            }
        }

        pub(super) fn main_session(&self) -> String {
            self.named_session(None)
        }

        fn named_session(&self, title: Option<&str>) -> String {
            let id = self
                .main
                .session_create(&NewSession {
                    root: "/growth".into(),
                    title: title.map(str::to_owned),
                    claimed: Some(true),
                    ..Default::default()
                })
                .unwrap();
            self.main
                .session_set_project(&id, Some(&self.main_project))
                .unwrap();
            id
        }

        pub(super) fn capture(&self, space: SharedSpaceId, anchors: &[&str]) -> Room {
            Room {
                personal: self.personal.share(),
                member: Binding {
                    row: self.member.row.clone(),
                    subject: self.member.subject.clone(),
                },
                project: self.project.clone(),
                root: "/personal".into(),
                session: self.session.clone(),
                member_assignment: self.personal.steering_assignment(&self.session).unwrap(),
                linked: anchors
                    .iter()
                    .map(|id| {
                        Anchor::new(
                            id,
                            &super::super::Approval {
                                project: self.main_project.clone(),
                                root: "/growth".into(),
                                main: true,
                                generation: std::num::NonZeroU64::MIN,
                            },
                            self.main.steering_assignment(id).unwrap(),
                        )
                    })
                    .collect(),
                space,
                people: self.people,
                generations: [0; 2],
            }
        }
    }

    #[test]
    fn council_room_rejects_an_anchor_archived_and_restored_before_delivery() {
        let owner = verified_genesis(Kind::Human, pair(3), pair(4)).id();
        let person = verified_genesis(Kind::Human, pair(5), pair(6)).id();
        let fixture = CouncilFixture::new([owner, person]);
        let anchor = fixture.main_session();
        let other = fixture.main_session();
        let capture =
            |anchors: &[&str]| fixture.capture(SharedSpaceId::from_bytes([1; 16]), anchors);
        let (main, personal, session) = (&fixture.main, &fixture.personal, &fixture.session);
        let prepared = capture(&[&anchor]);
        let redundant = capture(&[&anchor, &other]);
        assert!(prepared.live(main));
        main.session_set_archived(&anchor, true).unwrap();
        main.session_set_archived(&anchor, false).unwrap();
        assert!(!prepared.live(main));
        assert!(redundant.live(main));
        let fresh = capture(&[&anchor]);
        assert!(fresh.live(main));
        personal.session_set_archived(session, true).unwrap();
        personal.session_set_archived(session, false).unwrap();
        assert!(!fresh.live(main));
        assert!(capture(&[&anchor]).live(main));
    }
}
