//! Test host. The recipient has her own credential, membership and session store.
use super::*;
use crate::client_proof::{
    session::{self, Members},
    tests::{enrollment::credentials::council, pair, verified_genesis},
};
use invitation::{Action as InviteAction, Connection, Participants, Projects, Reply};
use std::path::Path;
use vis_crypto::{IdentityId, genesis::Kind, jws::Invalid};
use vis_store::{NavigationStore, NewProject, NewSession, SessionStore};
use vis_store_sqlite::ownership::session::Binding;
use vis_store_sqlite::{
    ownership::session::PersonalPin,
    spaces::membership::{Address, Change, Role},
};

pub(crate) const PUBLICATION: &str = "77777777-2222-4333-8444-555555555555";

struct Member {
    person: HumanId,
    gateway: IdentityId,
    store: SqliteStore,
    owner: String,
    project: String,
    root: String,
    session: String,
}

impl Members for Member {
    fn owner(
        &self,
        gateway: IdentityId,
        human: IdentityId,
    ) -> std::result::Result<String, Invalid> {
        (gateway == self.gateway && human == self.person.id())
            .then(|| self.owner.clone())
            .ok_or(Invalid)
    }
}

impl Member {
    fn assigned(&self) -> Assigned<'_> {
        Assigned {
            owner: self.person,
            members: self,
            store: &self.store,
            project: Some(CouncilProject::Personal(PersonalPin {
                project: &self.project,
                root: &self.root,
            })),
            expires_at: u64::MAX,
        }
    }
}

pub(crate) struct Reader {
    pub person: HumanId,
    pub owner: String,
    pub project: String,
}

pub(crate) struct Pair {
    home: std::path::PathBuf,
    host: Genesis,
    author: Member,
    reader: Member,
    spaces: Spaces,
    messages: SqliteStore,
    projects: Projects,
    connection: Option<Connection>,
    publication: Pin,
    pending: Option<Pending>,
    delivery: Option<Delivery>,
}

impl Pair {
    pub(crate) fn new(
        home: &Path,
        person: HumanId,
        owner: String,
        project: String,
        session: String,
        publication: Pin,
        reader: Reader,
    ) -> Self {
        let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
        let gateway = host.id();
        let open = |person: HumanId, owner, project, session| {
            let base = home
                .join("projects")
                .join(session::label(gateway, person.id()));
            Member {
                person,
                gateway,
                store: SqliteStore::open(base.join("sessions")).unwrap(),
                owner,
                project,
                root: base.join("files").to_str().unwrap().into(),
                session,
            }
        };
        let author = open(person, owner, project, session);
        let reader = open(reader.person, reader.owner, reader.project, String::new());
        let growth = home.join("growth");
        std::fs::create_dir(&growth).unwrap();
        let root = growth.to_str().unwrap();
        let project = reader
            .store
            .project_create(&NewProject {
                owner_id: Some(reader.owner.clone()),
                name: "Growth".into(),
                root: Some(root.into()),
                ..Default::default()
            })
            .unwrap();
        let binding = Binding {
            row: reader.owner.clone(),
            subject: session::label(gateway, reader.person.id()),
        };
        let weekly = binding
            .create(
                &reader.store,
                &NewSession {
                    root: root.into(),
                    title: Some("User activation analysis".into()),
                    ..Default::default()
                },
            )
            .unwrap();
        reader
            .store
            .session_set_project(&weekly, Some(&project.id))
            .unwrap();
        let dir = home.join("shared/council");
        let spaces = Spaces::open(&dir, &identity(gateway)).unwrap();
        Self {
            home: home.to_owned(),
            host,
            author,
            reader,
            projects: Projects(
                [(
                    weekly,
                    invitation::Approval {
                        project: project.id,
                        root: root.into(),
                        generation: std::num::NonZeroU64::MIN,
                    },
                )]
                .into(),
            ),
            connection: None,
            spaces,
            messages: SqliteStore::memory().unwrap(),
            publication,
            pending: None,
            delivery: None,
        }
    }

    pub(crate) fn invitation(
        &mut self,
        client: &Client<'_, impl Approved>,
        action: InviteAction<'_>,
    ) -> Result<Reply> {
        let result = Participants {
            host: &self.host,
            author: (&self.author.session, self.author.assigned()),
            reader: self.reader.assigned(),
            projects: &self.projects,
        }
        .request(&mut self.spaces, &mut self.connection, client, action)?;
        if matches!(result, Reply::Updated) {
            self.pending = None;
            let link = self.connection.as_ref().unwrap();
            self.reader.session = link
                .destinations()
                .first()
                .map(|(id, _)| id.clone())
                .unwrap_or_default();
            if let Some(delivery) = &mut self.delivery {
                delivery.opened = None;
                if !link.destinations().iter().any(|(id, g)| {
                    id == &delivery.route.recipient && *g == delivery.route.generations[3]
                }) {
                    self.delivery = None;
                }
            }
        }
        if matches!(result, Reply::Joined) {
            self.reader.session = self.connection.as_ref().unwrap().recipient()?.to_owned();
        }
        Ok(result)
    }

    pub(crate) fn primary_session(&self) -> &str {
        &self.reader.session
    }

    /// Saved question and answer text of one reader session, oldest first.
    pub(crate) fn saved(&self, session: &str) -> Vec<String> {
        self.reader
            .store
            .session_transcript(session)
            .unwrap()
            .into_iter()
            .map(|row| serde_json::to_string(&row.turn).unwrap())
            .collect()
    }

    /// Keep one turn running in a reader session during `operation`.
    pub(crate) fn while_busy(&mut self, session: &str, operation: impl FnOnce(&mut Self)) {
        use vis_store::{FinishTurn, NewTurn, TurnStatus, TurnStore};
        let turn = self
            .reader
            .store
            .turn_create(&NewTurn {
                session_id: session.into(),
                user_request: Some("busy".into()),
                status: Some(TurnStatus::Running),
                ..Default::default()
            })
            .unwrap();
        operation(self);
        let done = FinishTurn {
            status: Some(TurnStatus::Done),
            ..Default::default()
        };
        assert!(self.reader.store.turn_finish(&turn, &done).unwrap());
    }

    /// Start a turn from a separate connection, as another device would.
    pub(crate) fn start_turn(&self, session: &str) -> impl FnOnce() + use<> {
        use vis_store::{NewTurn, TurnStatus, TurnStore};
        let sessions = self
            .home
            .join("projects")
            .join(session::label(self.reader.gateway, self.reader.person.id()))
            .join("sessions");
        let session = session.to_owned();
        move || {
            SqliteStore::open(sessions)
                .unwrap()
                .turn_create(&NewTurn {
                    session_id: session,
                    user_request: Some("newer turn".into()),
                    status: Some(TurnStatus::Running),
                    ..Default::default()
                })
                .unwrap();
        }
    }

    /// Finish the turn from `start_turn`.
    pub(crate) fn finish_newest(&self, session: &str) {
        use vis_store::{FinishTurn, TurnStatus, TurnStore};
        let turns = self.reader.store.session_turns(session).unwrap();
        let done = FinishTurn {
            status: Some(TurnStatus::Done),
            ..Default::default()
        };
        assert!(
            self.reader
                .store
                .turn_finish(&turns.last().unwrap().meta.id, &done)
                .unwrap()
        );
    }

    /// Remove the reader from the Space through a separate connection.
    pub(crate) fn reader_removal(&self) -> impl FnOnce() + use<> {
        let dir = self.home.join("shared/council");
        let gateway = identity(self.reader.gateway);
        let space = self
            .connection
            .as_ref()
            .unwrap()
            .joined()
            .unwrap()
            .0
            .clone();
        let (author, reader) = (self.author.person, self.reader.person);
        move || {
            let mut spaces = Spaces::open(&dir, &gateway).unwrap();
            let admin = spaces
                .membership(&space, &Address::person(author))
                .unwrap()
                .unwrap();
            spaces
                .change(&admin, Change::Remove(&Address::person(reader)))
                .unwrap();
        }
    }

    pub(crate) fn joined_space(&self) -> &str {
        self.connection
            .as_ref()
            .unwrap()
            .joined()
            .unwrap()
            .0
            .as_str()
    }

    pub(crate) fn check_archived(&mut self, client: &Client<'_, impl Approved>, id: &str) {
        let space = self.joined_space().to_owned();
        self.reader.store.session_set_archived(id, true).unwrap();
        let reply = self.invitation(client, InviteAction::Manage(&space));
        let Reply::Editing {
            choices,
            linked,
            ticket,
        } = reply.unwrap()
        else {
            panic!("missing editor")
        };
        assert!(!choices.iter().any(|(s, _)| s == id));
        assert_eq!(linked, std::slice::from_ref(&self.reader.session));
        assert!(matches!(
            self.invitation(client, InviteAction::Replace(&ticket, &linked)),
            Ok(Reply::Updated)
        ));
        self.reader.store.session_set_archived(id, false).unwrap();
        self.link_again(client, &space, id);
    }

    fn link_again(&mut self, client: &Client<'_, impl Approved>, space: &str, id: &str) {
        assert!(
            self.invitation(client, InviteAction::Visit(space, id))
                .is_err()
        );
        let Reply::Editing {
            ticket,
            mut linked,
            choices,
        } = self
            .invitation(client, InviteAction::Manage(space))
            .unwrap()
        else {
            panic!("missing editor")
        };
        assert!(choices.iter().any(|(s, _)| s == id));
        assert_eq!(linked, std::slice::from_ref(&self.reader.session));
        linked.push(id.to_owned());
        // Reissuing an unlinked choice invalidates the displayed edit even
        // when its project, root and session ID stay the same.
        let approval = self.projects.0.get_mut(id).unwrap();
        approval.generation = approval.generation.checked_add(1).unwrap();
        assert!(
            self.invitation(client, InviteAction::Replace(&ticket, &linked))
                .is_err()
        );
        let Reply::Editing { ticket, .. } = self
            .invitation(client, InviteAction::Manage(space))
            .unwrap()
        else {
            panic!("missing refreshed editor")
        };
        assert!(matches!(
            self.invitation(client, InviteAction::Replace(&ticket, &linked)),
            Ok(Reply::Updated)
        ));
    }

    pub(crate) fn check_withdrawal(&mut self, client: &Client<'_, impl Approved>, id: &str) {
        let space = self.joined_space().to_owned();
        let primary = self.reader.session.clone();
        let Reply::Editing { ticket, linked, .. } = self
            .invitation(client, InviteAction::Manage(&space))
            .unwrap()
        else {
            panic!("missing editor")
        };
        let mut approval = self.projects.0.remove(id).unwrap();
        assert!(
            self.invitation(client, InviteAction::Visit(&space, id))
                .is_err()
        );
        assert!(matches!(
            self.invitation(client, InviteAction::Visit(&space, &primary)),
            Ok(Reply::Joined)
        ));
        let Reply::Editing {
            choices,
            linked: remaining,
            ..
        } = self
            .invitation(client, InviteAction::Manage(&space))
            .unwrap()
        else {
            panic!("withdrawal blocked editor")
        };
        assert_eq!(remaining, std::slice::from_ref(&primary));
        assert!(!choices.iter().any(|(s, _)| s == id));
        approval.generation = std::num::NonZeroU64::new(3).unwrap();
        self.projects.0.insert(id.to_owned(), approval);
        assert!(
            self.invitation(client, InviteAction::Replace(&ticket, &linked))
                .is_err()
        );
        assert!(
            self.invitation(client, InviteAction::Visit(&space, id))
                .is_err()
        );
        let Reply::Editing {
            ticket,
            linked: remaining,
            choices,
        } = self
            .invitation(client, InviteAction::Manage(&space))
            .unwrap()
        else {
            panic!("missing editor")
        };
        assert_eq!(remaining, [primary]);
        assert!(!choices.iter().any(|(s, _)| s == id));
        assert!(
            self.invitation(client, InviteAction::Replace(&ticket, &linked))
                .is_err()
        );
        assert!(matches!(
            self.invitation(client, InviteAction::Replace(&ticket, &remaining)),
            Ok(Reply::Updated)
        ));
        self.link_again(client, &space, id);
    }

    pub(crate) fn assert_selected(&self, selected: &str, second: &str, other: &str) {
        assert_eq!(self.reader.session, selected);
        let project = |id| {
            self.reader
                .store
                .session_get(id)
                .unwrap()
                .unwrap()
                .project_id
                .unwrap()
        };
        assert_eq!(project(selected), self.reader.project);
        assert_eq!(project(second), self.projects.0[second].project);
        assert_ne!(project(second), self.reader.project);
        let link = self.connection.as_ref().unwrap();
        let mut reissued = self.projects.clone();
        reissued.0.get_mut(second).unwrap().generation = std::num::NonZeroU64::new(2).unwrap();
        assert!(
            link.destination(&reissued, self.reader.assigned(), second)
                .is_none()
        );
        assert!(
            link.destination(&Projects::default(), self.reader.assigned(), second)
                .is_none()
        );
        assert!(
            link.destination(&self.projects, self.author.assigned(), second)
                .is_none()
        );
        assert!(
            link.destination(&self.projects, self.reader.assigned(), other)
                .is_none()
        );
        let rows = self
            .spaces
            .local_sessions(&identity(self.host.id()), &self.host)
            .unwrap();
        assert_eq!(rows.len(), 3);
        assert!(rows.iter().any(|(_, id)| id == second));
        assert!(rows.iter().any(|(_, id)| id == selected));
        assert!(!rows.iter().any(|(_, id)| id == other));
    }

    pub(crate) fn review(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        project: &str,
        path: &str,
        show: impl FnOnce(&str, &Snapshot, u64),
    ) -> Result<()> {
        self.pending = None;
        if project != self.author.project {
            return Err(Error::Closed);
        }
        if !matches!(
            self.invitation(&client, InviteAction::Status)?,
            Reply::Joined
        ) {
            return Err(Error::Closed);
        }
        let (space, generations) = self.connection.as_ref().ok_or(Error::Closed)?.joined()?;
        let route = Conversation {
            space: space.clone(),
            author: self.author.session.clone(),
            recipient: self.reader.session.clone(),
            destinations: self.connection.as_ref().unwrap().destinations().to_vec(),
            reader: self.reader.person,
            publication: PUBLICATION.into(),
            pin: self.publication.clone(),
            expires_at: crate::server::wall_ms() + 60000,
            generations,
        };
        let expires = route.expires_at;
        self.pending =
            Some(
                requests.review_note(client, project, path, route, |ticket, snapshot| {
                    show(ticket, snapshot, expires)
                })?,
            );
        Ok(())
    }

    pub(crate) fn cancel(&mut self, ticket: &str) -> Result<()> {
        self.pending.take().ok_or(Error::Closed)?.cancel(ticket)
    }

    pub(crate) fn expire_source(&mut self) {
        self.pending.as_mut().unwrap().read_until = 1;
    }

    pub(crate) fn send(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        project: &str,
        ticket: &str,
        allow: bool,
    ) -> Result<()> {
        let pending = self.pending.take().ok_or(Error::Closed)?;
        let (route, delivery) = self.route();
        *delivery = Some(pending.send(requests, client, project, (ticket, allow), route)?);
        council::with_clients(|clients| {
            assert!(
                self.read(requests, clients.client(0), |_| panic!("outsider"))
                    .is_err()
            );
        });
        Ok(())
    }

    pub(crate) fn relink_destination(&mut self, id: &str) {
        assert_ne!(self.reader.session, id);
        let space = self.connection.as_ref().unwrap().joined().unwrap().0;
        let address = Address::verified(
            vis_crypto::genesis::Participant::Session(self.host.session(id).unwrap()),
            &self.host,
        )
        .unwrap();
        for change in [
            Change::Remove(&address),
            Change::Join(&address, Role::Member),
        ] {
            let admin = self
                .spaces
                .membership(space, &Address::person(self.author.person))
                .unwrap()
                .unwrap();
            self.spaces.change(&admin, change).unwrap();
        }
    }

    pub(crate) fn rejoin_reader(&mut self) {
        let space = self.connection.as_ref().unwrap().joined().unwrap().0;
        let admin = self
            .spaces
            .membership(space, &Address::person(self.author.person))
            .unwrap()
            .unwrap();
        self.spaces
            .change(
                &admin,
                Change::Join(&Address::person(self.reader.person), Role::Member),
            )
            .unwrap();
    }
    pub(crate) fn read(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        deliver: impl FnOnce(Vec<u8>),
    ) -> Result<()> {
        let selected = self.reader.session.clone();
        self.read_as(requests, client, &selected, deliver)
    }
    pub(crate) fn open_note(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        show: impl FnOnce(Vec<u8>, Vec<String>, &str, &str, &Descriptor),
    ) -> Result<()> {
        let (route, delivery) = self.route();
        delivery
            .as_mut()
            .ok_or(Error::Closed)?
            .open(requests, client, route, show)
    }

    pub(crate) fn check_expiry(&self) -> Option<u64> {
        self.delivery.as_ref()?.check_expiry()
    }

    pub(crate) fn revoke_check(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        ticket: &str,
    ) -> Result<()> {
        self.delivery
            .as_mut()
            .ok_or(Error::Closed)?
            .revoke_check(client, project, ticket)
    }

    pub(crate) async fn check_report(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        home: &Path,
        (delivery, open): (&str, &str),
        send: impl FnOnce(u64),
    ) -> Result<()> {
        use crate::host::extensions::package::report;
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
        let check = report::Check {
            home,
            gateway: identity(self.host.id()),
            subject: identity(self.reader.person.id()),
            owner: identity(self.author.person.id()),
            space: self.joined_space().into(),
            expires_at: self.check_expiry().ok_or(Error::Closed)?,
            member: authority
                .watch_member(target.human)
                .map_err(|_| Error::Closed)?,
        };
        let mut bytes = None;
        self.read(requests, caller(), |data| bytes = Some(data))?;
        let bytes = bytes.ok_or(Error::Closed)?;
        self.delivery
            .as_mut()
            .ok_or(Error::Closed)?
            .claim_check(&caller(), delivery, open)?;
        let count = report::run(check, &bytes)
            .await
            .map_err(|_| Error::Closed)?;
        let mut delivered = false;
        self.read(requests, caller(), |current| {
            if current == bytes {
                send(count);
                delivered = true;
            }
        })?;
        delivered.then_some(()).ok_or(Error::Closed)
    }

    pub(crate) async fn ask(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        input: (&str, &str, &str, &str),
        model: (
            &crate::client_proof::session::models::Access,
            &vis_gateway_core::store::ModelPin,
        ),
        send: impl FnOnce(String),
    ) -> Result<()> {
        let (route, delivery) = self.route();
        delivery
            .as_mut()
            .ok_or(Error::Closed)?
            .ask(requests, client, input, route, model, send)
            .await
    }

    pub(crate) fn read_as(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        selected: &str,
        deliver: impl FnOnce(Vec<u8>),
    ) -> Result<()> {
        let (route, delivery) = self.route();
        delivery
            .as_ref()
            .ok_or(Error::Closed)?
            .read(requests, client, selected, route, deliver)
    }

    fn route<'a>(
        &'a mut self,
    ) -> (
        Council<'a, impl Fn(&str) -> Option<Assigned<'a>>>,
        &'a mut Option<Delivery>,
    ) {
        let author = &self.author;
        let reader = &self.reader;
        let connection = self.connection.as_ref().unwrap();
        let projects = &self.projects;
        let council = Council {
            host: &self.host,
            spaces: &mut self.spaces,
            messages: &self.messages,
            assigned: move |id: &str| {
                if author.session == id {
                    Some(author.assigned())
                } else {
                    connection.destination(projects, reader.assigned(), id)
                }
            },
        };
        (council, &mut self.delivery)
    }
}
