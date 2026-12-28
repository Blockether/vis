//! The author invites a person. Only that person selects their session.
//! The decision ticket binds the offered IDs to the recipient login.
use super::*;
use crate::client_proof::{credentials::Login, session::label};
use vis_crypto::genesis::Participant;
use vis_store_sqlite::{
    ownership::session::{Binding, CouncilPin, SessionStorePins, with_pinned_unlink},
    spaces::{
        council::{CouncilLink, LinkedSession},
        membership::{Address, Change, Invitation, Membership, Role, history::Backlog},
    },
};

pub(in crate::store) struct Participants<'a> {
    pub host: &'a Genesis,
    pub author: (&'a str, Assigned<'a>),
    pub reader: Assigned<'a>,
    /// Current host approvals for this reader's sessions outside Personal.
    /// No client-provided IDs, file grants or inferred directory access.
    pub projects: &'a Projects,
}

#[derive(Clone, Default, PartialEq, Eq)]
pub(in crate::store) struct Projects(pub std::collections::BTreeMap<String, Approval>);

/// The host issues a fresh generation on each approval, even at the same root.
#[derive(Clone, PartialEq, Eq)]
pub(in crate::store) struct Approval {
    pub project: String,
    pub root: String,
    /// The project is in the main store. Only for the gateway owner.
    pub main: bool,
    pub generation: std::num::NonZeroU64,
}

impl Projects {
    pub fn get(&self, id: &str) -> Option<CouncilProject<'_>> {
        self.0.get(id).map(Approval::pin)
    }
}

impl Approval {
    pub fn pin(&self) -> CouncilProject<'_> {
        let (project, root) = (self.project.as_str(), self.root.as_str());
        if self.main {
            CouncilProject::Main { project, root }
        } else {
            CouncilProject::Owned { project, root }
        }
    }
}

/// How long the reader can answer an invitation.
const INVITE_MS: i64 = 10 * 60 * 1000;

struct Offer {
    projects: Projects,
    key: Invitation,
    ticket: String,
    shown: Option<Login>,
    choices: Vec<String>,
    issued: Instant,
    expires_at: i64,
}

pub(in crate::store) struct Edit {
    projects: Projects,
    login: Login,
    ticket: String,
    issued: Instant,
    options: Vec<String>,
    admin: Membership,
    reader: Membership,
}

pub(in crate::store) struct Connection {
    projects: Projects,
    edit: Option<Edit>,
    space: SharedSpaceId,
    author: (HumanId, String),
    reader: HumanId,
    selected: Vec<(String, u64)>,
    offer: Option<Offer>,
    /// The last invitation ran out before the reader answered.
    expired: bool,

    generations: [u64; 4],
}

pub(crate) enum Action<'a> {
    Invite,
    Status,
    Manage(&'a str),
    Replace(&'a str, &'a [String]),
    Visit(&'a str, &'a str),
    Check,
    Decide(&'a str, Option<&'a [String]>),
}

pub(crate) enum Reply {
    Editing {
        ticket: String,
        choices: Vec<(String, String)>,
        linked: Vec<String>,
    },
    Updated,
    Pending,
    Declined,
    Expired,
    Joined,
    Ticket(String, Vec<(String, String)>),
}

fn now() -> Option<i64> {
    i64::try_from(crate::server::wall_ms())
        .ok()
        .filter(|v| *v > 0)
}

impl Connection {
    /// Refuse a stale link if the host withdrew or changed the project assignment.
    pub fn destination<'a>(
        &'a self,
        projects: &'a Projects,
        mut reader: Assigned<'a>,
        id: &str,
    ) -> Option<Assigned<'a>> {
        if reader.owner != self.reader
            || !self.selected.iter().any(|(s, _)| s == id)
            || projects.0.get(id) != self.projects.0.get(id)
        {
            return None;
        }
        let (None | Some(CouncilProject::Personal(_))) = reader.project else {
            return None;
        };
        // Without a Personal project only an approved session is a target.
        reader.project = Some(projects.get(id).or(reader.project)?);
        Some(reader)
    }

    pub fn recipient(&self) -> Result<&str> {
        self.selected
            .first()
            .map(|(id, _)| id.as_str())
            .ok_or(Error::Closed)
    }
    pub(super) fn selected_projects(&self) -> impl Iterator<Item = (&str, &Approval)> {
        self.selected
            .iter()
            .filter_map(|(id, _)| Some((id.as_str(), self.projects.0.get(id)?)))
    }

    pub fn destinations(&self) -> &[(String, u64)] {
        &self.selected
    }
    /// Drop every session whose approval ended or changed. The link stays, also
    /// without a session.
    pub fn keep_approved(&mut self, projects: &Projects) {
        let before = self.selected.len();
        let approved = &self.projects.0;
        self.selected.retain(|(id, _)| {
            projects.0.contains_key(id) && projects.0.get(id) == approved.get(id)
        });
        if self.selected.len() != before {
            self.generations[3] = self.selected.first().map_or(0, |(_, g)| *g);
            self.edit = None;
        }
    }
    /// Move the open invitation back in time.
    #[cfg(test)]
    pub fn age_offer(&mut self, by: Duration) {
        let offer = self.offer.as_mut().unwrap();
        offer.issued = offer.issued.checked_sub(by).unwrap();
        offer.expires_at -= i64::try_from(by.as_millis()).unwrap();
    }

    pub fn space(&self) -> &SharedSpaceId {
        &self.space
    }

    pub fn take_edit(&mut self) -> Option<Edit> {
        self.edit.take()
    }
    pub fn put_edit(&mut self, edit: Option<Edit>) {
        self.edit = edit;
    }

    /// What a restart must know about a joined link. None before the join.
    pub fn saved(&self) -> Option<([i64; 3], Vec<LinkedSession>)> {
        let [admin, session, reader, _] = self.generations.map(u64::cast_signed);
        let selected = self.selected.iter().filter_map(|(id, generation)| {
            let approval = self.projects.0.get(id)?;
            Some(LinkedSession {
                session: id.clone(),
                project: approval.project.clone(),
                root: approval.root.clone(),
                generation: generation.cast_signed(),
            })
        });
        (reader != 0).then(|| ([admin, session, reader], selected.collect()))
    }

    /// The link of an earlier gateway run. Every use compares its approvals and
    /// generations with the current ones, so an old row gives no right.
    pub fn restore(row: &CouncilLink, author: HumanId, reader: HumanId) -> Self {
        let selected: Vec<_> = row
            .selected
            .iter()
            .map(|s| (s.session.clone(), s.generation.cast_unsigned()))
            .collect();
        let approvals = row.selected.iter().map(|s| {
            let approval = Approval {
                project: s.project.clone(),
                root: s.root.clone(),
                main: true,
                generation: std::num::NonZeroU64::MIN,
            };
            (s.session.clone(), approval)
        });
        let [admin, session, joined] = row.generations.map(i64::cast_unsigned);
        Self {
            projects: Projects(approvals.collect()),
            edit: None,
            space: row.space.clone(),
            author: (author, row.session.clone()),
            reader,
            offer: None,
            expired: false,
            generations: [
                admin,
                session,
                joined,
                selected.first().map_or(0, |(_, g)| *g),
            ],
            selected,
        }
    }
    pub fn joined(&self) -> Result<(&SharedSpaceId, [u64; 4])> {
        (!self.selected.is_empty())
            .then_some((&self.space, self.generations))
            .ok_or(Error::Closed)
    }
}

impl Participants<'_> {
    pub fn request(
        &self,
        spaces: &mut Spaces,
        state: &mut Option<Connection>,
        client: &Client<'_, impl Approved>,
        action: Action<'_>,
    ) -> Result<Reply> {
        let (from, a) = &self.author;
        let b = &self.reader;
        if self.projects.0.len() > 100 {
            return Err(Error::Closed);
        }
        let selected = match action {
            Action::Decide(_, Some(ids)) if ids.is_empty() || ids.len() > 100 => {
                return Err(Error::Closed);
            }
            Action::Decide(_, Some(ids)) => ids.to_vec(),
            Action::Visit(_, id) => vec![id.to_owned()],
            Action::Replace(_, ids) if ids.len() > 100 => return Err(Error::Closed),
            Action::Replace(_, ids) => {
                let mut all: std::collections::BTreeSet<_> = ids.iter().cloned().collect();
                if all.len() != ids.len() {
                    return Err(Error::Closed);
                }
                let link = state.as_ref().ok_or(Error::Closed)?;
                all.extend(link.selected.iter().map(|(id, _)| id.clone()));
                all.into_iter().collect()
            }
            Action::Status | Action::Manage(_) => state
                .as_ref()
                .map(|link| link.selected.iter().map(|(id, _)| id.clone()).collect())
                .unwrap_or_default(),
            _ => Vec::new(),
        };
        // A changed approval can only retire the old link. Rejoining requires
        // a separate selection and a fresh Council membership generation.
        let mut stale = std::collections::BTreeMap::new();
        if let Some(link) = state.as_ref() {
            for (id, _) in &link.selected {
                let prior = link.projects.0.get(id);
                if prior != self.projects.0.get(id) {
                    stale.insert(id.clone(), prior.cloned());
                }
            }
        }
        let host = self.host;
        let actor = match action {
            Action::Invite | Action::Status => a.owner,
            _ => b.owner,
        };
        if a.owner == b.owner
            || selected.iter().any(|id| id == from)
            || client.target.human != actor.id()
            || client.target.gateway != host.id()
        {
            return Err(Error::Closed);
        }
        client
            .authority
            .interactive(client.credential, client.target, client.parties, |proof| {
                let pin = |row: &Assigned<'_>| {
                    let owner = row
                        .members
                        .owner(host.id(), row.owner.id())
                        .map_err(|_| Error::Closed)?;
                    Ok::<_, Error>(Binding {
                        row: owner,
                        subject: label(host.id(), row.owner.id()),
                    })
                };
                let first = SessionStorePins {
                    store: a.store,
                    sessions: vec![CouncilPin {
                        owner: pin(a)?,
                        id: from,
                        project: Some(a.project.ok_or(Error::Closed)?),
                    }],
                };
                let owner = pin(b)?;
                let personal = match b.project {
                    Some(CouncilProject::Personal(pin)) => Some(pin),
                    None => None,
                    Some(_) => return Err(Error::Closed),
                };
                let mut choices = Vec::new();
                if matches!(action, Action::Check | Action::Manage(_)) {
                    let linked: &[String] = match action {
                        Action::Manage(_) => &selected,
                        _ => &[],
                    };
                    let mut rows = match personal {
                        Some(pin) => {
                            owner.personal_link_choices(b.store, pin.project, pin.root, linked)?
                        }
                        None => Vec::new(),
                    };
                    rows.retain(|(id, _)| !stale.contains_key(id));
                    for id in self.projects.0.keys().filter(|id| !stale.contains_key(*id)) {
                        let project = self.projects.get(id).ok_or(Error::Closed)?;
                        if let Some(choice) = owner.council_choice(b.store, project, id)? {
                            rows.push(choice);
                        }
                    }
                    for (id, title) in rows {
                        let name = title
                            .filter(|t| !t.trim().is_empty())
                            .unwrap_or_else(|| format!("Untitled ({id})"));
                        choices.push((id, name));
                    }
                }
                let mut pins = vec![first];
                if !selected.is_empty() {
                    let mut sessions = Vec::new();
                    for id in &selected {
                        let project = if let Some(prior) = stale.get(id) {
                            match action {
                                Action::Manage(_) => (),
                                Action::Replace(_, after) if !after.contains(id) => (),
                                _ => return Err(Error::Closed),
                            }
                            prior.as_ref().map(Approval::pin)
                        } else {
                            self.projects.get(id)
                        };
                        sessions.push(CouncilPin {
                            owner: pin(b)?,
                            id,
                            project: Some(project.or(b.project).ok_or(Error::Closed)?),
                        });
                    }
                    pins.push(SessionStorePins {
                        store: b.store,
                        sessions,
                    });
                }
                let retired: Vec<_> = selected
                    .iter()
                    .filter(|id| match action {
                        Action::Manage(_) => !choices.iter().any(|(s, _)| s == *id),
                        Action::Replace(_, after) => !after.contains(id),
                        _ => false,
                    })
                    .map(String::as_str)
                    .collect();
                with_pinned_unlink(&pins, &retired, || {
                    let current = || {
                        now().filter(|t| {
                            proof.current() && t.cast_unsigned() < a.expires_at.min(b.expires_at)
                        })
                    };
                    let at = current().ok_or(Error::Closed)?;
                    let author = Address::person(a.owner);
                    let reader = Address::person(b.owner);
                    let session = |id| {
                        Address::verified(
                            Participant::Session(host.session(id).map_err(|_| Error::Closed)?),
                            host,
                        )
                    };
                    if state.is_none() && matches!(action, Action::Invite) {
                        let space = spaces.create_owned(a.owner)?;
                        let admin = spaces.membership(&space, &author)?.ok_or(Error::Closed)?;
                        spaces.change(&admin, Change::Join(&session(from)?, Role::Member))?;
                        let generation = spaces
                            .membership(&space, &session(from)?)?
                            .ok_or(Error::Closed)?
                            .generation()
                            .cast_unsigned();
                        *state = Some(Connection {
                            projects: Projects::default(),
                            edit: None,
                            generations: [admin.generation().cast_unsigned(), generation, 0, 0],
                            space,
                            author: (a.owner, from.to_string()),
                            reader: b.owner,
                            offer: None,
                            expired: false,
                            selected: Vec::new(),
                        });
                    }
                    let link = state.as_mut().ok_or(Error::Closed)?;
                    if link.author.0 != a.owner || link.author.1 != *from || link.reader != b.owner
                    {
                        return Err(Error::Closed);
                    }
                    let space = &link.space;
                    let admin = spaces.membership(space, &author)?.ok_or(Error::Closed)?;
                    let generation = |spaces: &Spaces, who: &Address| {
                        spaces
                            .membership(space, who)?
                            .map(|m| m.generation().cast_unsigned())
                            .ok_or(Error::Closed)
                    };
                    if admin.generation().cast_unsigned() != link.generations[0]
                        || generation(spaces, &session(from)?)? != link.generations[1]
                    {
                        return Err(Error::Closed);
                    }
                    if link.generations[2] != 0
                        && matches!(action, Action::Manage(_) | Action::Replace(_, _))
                    {
                        let member = spaces.membership(space, &reader)?.ok_or(Error::Closed)?;
                        if member.generation().cast_unsigned() != link.generations[2]
                            || member.role() != Role::Member
                            || admin.role() != Role::Owner
                        {
                            return Err(Error::Closed);
                        }
                        let mut before = Vec::new();
                        for (id, g) in &link.selected {
                            let address = session(id)?;
                            if generation(spaces, &address)? != *g {
                                return Err(Error::Closed);
                            }
                            before.push((address, *g));
                        }
                        match action {
                            Action::Manage(id) if id == space.as_str() => {
                                let linked: Vec<_> = link
                                    .selected
                                    .iter()
                                    .filter(|(s, _)| !retired.contains(&s.as_str()))
                                    .map(|(s, _)| s.clone())
                                    .collect();
                                let options: Vec<_> =
                                    choices.iter().map(|(s, _)| s.clone()).collect();
                                if !linked.iter().all(|id| options.contains(id))
                                    || current().is_none()
                                {
                                    return Err(Error::Closed);
                                }
                                let ticket = nonce()?;
                                link.edit = Some(Edit {
                                    projects: self.projects.clone(),
                                    login: client.credential.login(),
                                    ticket: ticket.clone(),
                                    issued: Instant::now(),
                                    options,
                                    admin,
                                    reader: member,
                                });
                                return Ok(Reply::Editing {
                                    ticket,
                                    choices,
                                    linked,
                                });
                            }
                            Action::Replace(ticket, ids) => {
                                let edit = link
                                    .edit
                                    .as_ref()
                                    .filter(|e| {
                                        e.ticket == ticket
                                            && e.login.matches(client.credential)
                                            && e.admin == admin
                                            && e.reader == member
                                            && ids.iter().all(|s| {
                                                e.options.contains(s)
                                                    && e.projects.0.get(s) == self.projects.0.get(s)
                                            })
                                    })
                                    .ok_or(Error::Closed)?;
                                let after = ids
                                    .iter()
                                    .map(|s| session(s))
                                    .collect::<std::result::Result<Vec<_>, _>>()?;
                                let generations = spaces.replace_linked_sessions(
                                    &admin,
                                    &member,
                                    &before,
                                    &after,
                                    || {
                                        current().is_some()
                                            && edit.issued.elapsed() < Duration::from_secs(60)
                                    },
                                )?;
                                link.generations[3] =
                                    generations.first().copied().unwrap_or_default();
                                link.projects = self.projects.clone();
                                link.selected = ids.iter().cloned().zip(generations).collect();
                                link.edit = None;
                                return Ok(Reply::Updated);
                            }
                            _ => return Err(Error::Closed),
                        }
                    }
                    if link.generations[2] != 0 && link.selected.is_empty() {
                        return Err(Error::Closed);
                    }
                    if !link.selected.is_empty() {
                        let visit = matches!(action, Action::Visit(id, _) if id == space.as_str());
                        for id in &selected {
                            let live = generation(spaces, &session(id)?)?;
                            if !link.selected.iter().any(|(s, g)| s == id && *g == live) {
                                return Err(Error::Closed);
                            }
                        }
                        return if (visit || matches!(action, Action::Status))
                            && current().is_some()
                            && generation(spaces, &reader)? == link.generations[2]
                        {
                            Ok(Reply::Joined)
                        } else {
                            Err(Error::Closed)
                        };
                    }
                    if link.offer.as_ref().is_some_and(|o| {
                        o.issued.elapsed() >= Duration::from_millis(INVITE_MS.unsigned_abs())
                            || at >= o.expires_at
                    }) {
                        link.offer = None;
                        link.expired = true;
                    }
                    match action {
                        Action::Invite if link.offer.is_none() => {
                            let expires_at = at.checked_add(INVITE_MS).ok_or(Error::Closed)?;
                            let ticket = nonce()?;
                            let key = spaces.invite(
                                &admin,
                                &reader,
                                Role::Member,
                                Backlog::FromJoin,
                                expires_at,
                                current,
                            )?;
                            link.offer = Some(Offer {
                                projects: Projects::default(),
                                key,
                                ticket,
                                shown: None,
                                choices: Vec::new(),
                                issued: Instant::now(),
                                expires_at,
                            });
                            link.expired = false;
                            Ok(Reply::Pending)
                        }
                        Action::Status => Ok(if link.offer.is_some() {
                            Reply::Pending
                        } else if link.expired {
                            Reply::Expired
                        } else {
                            Reply::Declined
                        }),
                        Action::Check => {
                            let offer = link.offer.as_mut().ok_or(Error::Closed)?;
                            offer.projects = self.projects.clone();
                            offer.shown = Some(client.credential.login());
                            offer.ticket = nonce()?;
                            offer.choices = choices.iter().map(|(id, _)| id.clone()).collect();
                            Ok(Reply::Ticket(offer.ticket.clone(), choices))
                        }
                        Action::Decide(ticket, choice) => {
                            let offer = link
                                .offer
                                .as_ref()
                                .filter(|o| {
                                    o.ticket == ticket
                                        && o.shown
                                            .as_ref()
                                            .is_some_and(|login| login.matches(client.credential))
                                })
                                .ok_or(Error::Closed)?;
                            if let Some(ids) = choice {
                                if ids.iter().any(|id| {
                                    !offer.choices.contains(id)
                                        || offer.projects.0.get(id) != self.projects.0.get(id)
                                }) {
                                    return Err(Error::Closed);
                                }
                                let addresses = ids
                                    .iter()
                                    .map(|id| session(id))
                                    .collect::<std::result::Result<Vec<_>, _>>()?;
                                let (person, joined) = spaces.accept_invitation_with_sessions(
                                    space, &reader, &addresses, offer.key, current,
                                )?;
                                link.generations[2..].copy_from_slice(&[person, joined[0]]);
                                link.projects = self.projects.clone();
                                link.selected = ids.iter().cloned().zip(joined).collect();
                            } else {
                                spaces.revoke_invitation(&admin, offer.key, current)?;
                            }
                            link.offer = None;
                            Ok(if choice.is_some() {
                                Reply::Joined
                            } else {
                                Reply::Declined
                            })
                        }
                        _ => Err(Error::Closed),
                    }
                })
            })
            .map_err(|_| Error::Closed)?
    }
}
