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
use vis_store_sqlite::ownership::session::PersonalPin;

pub(crate) const PUBLICATION: &str = "77777777-2222-4333-8444-555555555555";

struct Member {
    person: HumanId,
    gateway: IdentityId,
    store: SqliteStore,
    owner: String,
    project: String,
    root: String,
    session: String,
    /// The gateway owner on the main store, without a Personal project.
    main: bool,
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
            project: (!self.main).then_some(CouncilProject::Personal(PersonalPin {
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
    host: Genesis,
    author: Member,
    reader: Member,
    spaces: Spaces,
    projects: Projects,
    connection: Option<Connection>,
}

impl Pair {
    pub(crate) fn new(
        home: &Path,
        person: HumanId,
        owner: String,
        project: String,
        session: String,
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
                main: false,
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
            host,
            author,
            reader,
            projects: Projects(
                [(
                    weekly,
                    invitation::Approval {
                        project: project.id,
                        root: root.into(),
                        main: false,
                        generation: std::num::NonZeroU64::MIN,
                    },
                )]
                .into(),
            ),
            connection: None,
            spaces,
        }
    }

    /// Make the reader the gateway owner on a main store. Every titled session
    /// is approved. Returns an audit session and one that nobody approved.
    fn use_main_store(&mut self, titles: &[&str]) -> [String; 2] {
        let store = SqliteStore::memory().unwrap();
        let root = "/growth";
        let project = store
            .project_create(&NewProject {
                name: "Growth".into(),
                root: Some(root.into()),
                ..Default::default()
            })
            .unwrap()
            .id;
        let session = |title: &str, external: Option<&str>| {
            let id = store
                .session_create(&NewSession {
                    root: root.into(),
                    title: Some(title.into()),
                    external_id: external.map(Into::into),
                    claimed: Some(true),
                    ..Default::default()
                })
                .unwrap();
            store.session_set_project(&id, Some(&project)).unwrap();
            id
        };
        let approval = || invitation::Approval {
            project: project.clone(),
            root: root.into(),
            main: true,
            generation: std::num::NonZeroU64::MIN,
        };
        self.projects = Projects(
            titles
                .iter()
                .map(|t| (session(t, None), approval()))
                .collect(),
        );
        let hidden = [
            session("Audit", Some("prompt-audit:1")),
            session("Not approved", None),
        ];
        self.reader = Member {
            person: self.reader.person,
            gateway: self.reader.gateway,
            store,
            owner: vis_store_sqlite::ownership::session::MAIN_OWNER.into(),
            project: String::new(),
            root: String::new(),
            session: String::new(),
            main: true,
        };
        hidden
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
            let link = self.connection.as_ref().unwrap();
            self.reader.session = link
                .destinations()
                .first()
                .map(|(id, _)| id.clone())
                .unwrap_or_default();
        }
        if matches!(result, Reply::Joined) {
            self.reader.session = self.connection.as_ref().unwrap().recipient()?.to_owned();
        }
        Ok(result)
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
        // On the main store the host approves every target.
        let base = if self.reader.main {
            &self.projects.0[selected].project
        } else {
            assert_ne!(project(second), self.reader.project);
            &self.reader.project
        };
        assert_eq!(&project(selected), base);
        assert_eq!(project(second), self.projects.0[second].project);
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
}

/// A person with an own store and a Personal project with these sessions.
fn personal(home: &Path, person: HumanId, titles: &[&str]) -> (Reader, Vec<String>) {
    use std::os::unix::fs::DirBuilderExt;
    let gateway = verified_genesis(Kind::Gateway, pair(1), pair(2)).id();
    let label = session::label(gateway, person.id());
    let base = home.join("projects").join(&label);
    for area in ["sessions", "files"] {
        std::fs::DirBuilder::new()
            .recursive(true)
            .mode(0o700)
            .create(base.join(area))
            .unwrap();
    }
    let store = SqliteStore::open(base.join("sessions")).unwrap();
    let files = base.join("files");
    let root = files.to_str().unwrap();
    let owner = vis_store_sqlite::ownership::session::provision(&store, &label).unwrap();
    let project = store
        .project_create(&NewProject {
            owner_id: Some(owner.clone()),
            name: "Personal".into(),
            root: Some(root.into()),
            ..Default::default()
        })
        .unwrap()
        .id;
    let binding = Binding {
        row: owner.clone(),
        subject: label,
    };
    let sessions = titles
        .iter()
        .map(|title| {
            let id = binding
                .create_personal(&store, &project, root, || true)
                .unwrap();
            assert!(store.session_update_title(&id, Some(title)).unwrap());
            id
        })
        .collect();
    let reader = Reader {
        person,
        owner,
        project,
    };
    (reader, sessions)
}

#[test]
fn only_the_invited_reader_decides_and_each_ticket_works_once() {
    invite_and_edit(false);
}

#[test]
fn the_gateway_owner_links_only_approved_sessions_of_the_main_store() {
    invite_and_edit(true);
}

fn invite_and_edit(main: bool) {
    use std::os::unix::fs::DirBuilderExt;
    council::with_people(|clients, [bob, alice]| {
        let (_, home) = crate::host::runtime::scratch::create("vis-invite-").unwrap();
        let home = home.canonicalize().unwrap();
        std::fs::DirBuilder::new()
            .recursive(true)
            .mode(0o700)
            .create(home.join("shared/council"))
            .unwrap();
        let (own, sessions) = personal(&home, bob, &["Activation notes"]);
        let titles = ["Report review", "Private plans", "Budget"];
        let (reads, _) = personal(&home, alice, &titles);
        let mut pair = Pair::new(
            &home,
            bob,
            own.owner,
            own.project,
            sessions[0].clone(),
            reads,
        );
        let hidden = main.then(|| {
            pair.use_main_store(&[
                "Report review",
                "Private plans",
                "Budget",
                "User activation analysis",
            ])
        });
        let (author, reader) = (clients.client(0), clients.client(1));
        assert!(pair.invitation(&reader, InviteAction::Invite).is_err());
        expire_once(&mut pair, &author, &reader);
        let declined = decide_once(&mut pair, &author, &reader, None);
        let (chosen, second, other) = decide_once(&mut pair, &author, &reader, Some(&declined.0));
        edit_links(&mut pair, &author, &reader, [&chosen, &second]);
        let space = pair.joined_space().to_owned();
        for id in hidden.iter().flatten() {
            let Ok(Reply::Editing { ticket, .. }) =
                pair.invitation(&reader, InviteAction::Manage(&space))
            else {
                panic!("missing editor");
            };
            let ids = [chosen.clone(), id.clone()];
            assert!(
                pair.invitation(&reader, InviteAction::Replace(&ticket, &ids))
                    .is_err()
            );
        }
        pair.assert_selected(&chosen, &second, &other);
        pair.check_archived(&reader, &second);
        pair.check_withdrawal(&reader, &second);
        drop(pair);
        std::fs::remove_dir_all(home).unwrap();
    });
}

/// An invitation lasts 10 minutes. After that its shown choice is void, and
/// the author learns that nobody answered.
fn expire_once(
    pair: &mut Pair,
    author: &Client<'_, impl Approved>,
    reader: &Client<'_, impl Approved>,
) {
    let age = |pair: &mut Pair, seconds| {
        let link = pair.connection.as_mut().unwrap();
        link.age_offer(std::time::Duration::from_secs(seconds));
    };
    pair.invitation(author, InviteAction::Invite).unwrap();
    age(pair, 590);
    assert!(matches!(
        pair.invitation(author, InviteAction::Status),
        Ok(Reply::Pending)
    ));
    let Ok(Reply::Ticket(ticket, choices)) = pair.invitation(reader, InviteAction::Check) else {
        panic!("missing invitation");
    };
    age(pair, 10);
    let ids = [choices[0].0.clone()];
    assert!(
        pair.invitation(reader, InviteAction::Decide(&ticket, Some(&ids)))
            .is_err()
    );
    for _ in 0..2 {
        assert!(matches!(
            pair.invitation(author, InviteAction::Status),
            Ok(Reply::Expired)
        ));
    }
    assert!(pair.invitation(reader, InviteAction::Check).is_err());
}

/// Without `declined` the reader declines; the first value is that used ticket.
/// With it the reader joins; returns the chosen, second and unselected session.
fn decide_once(
    pair: &mut Pair,
    author: &Client<'_, impl Approved>,
    reader: &Client<'_, impl Approved>,
    declined: Option<&str>,
) -> (String, String, String) {
    assert!(matches!(
        pair.invitation(author, InviteAction::Invite),
        Ok(Reply::Pending)
    ));
    assert!(pair.invitation(author, InviteAction::Invite).is_err());
    assert!(pair.invitation(author, InviteAction::Check).is_err());
    assert!(matches!(
        pair.invitation(author, InviteAction::Status),
        Ok(Reply::Pending)
    ));
    let mut check = || match pair.invitation(reader, InviteAction::Check).unwrap() {
        Reply::Ticket(ticket, choices) => (ticket, choices),
        _ => panic!("missing invitation"),
    };
    let (stale, _) = check();
    let (ticket, choices) = check();
    assert_eq!(choices.len(), 4);
    let id = |name: &str| choices.iter().find(|(_, t)| t == name).unwrap().0.clone();
    let (chosen, second) = (id("Report review"), id("User activation analysis"));
    let ids = [chosen.clone(), second.clone()];
    let mut decide = |client, ticket: &str, ids: Option<&[String]>| {
        pair.invitation(client, InviteAction::Decide(ticket, ids))
    };
    assert!(decide(reader, &stale, Some(&ids)).is_err());
    assert!(decide(reader, &ticket, Some(&["unknown".into()])).is_err());
    if let Some(old) = declined {
        assert!(decide(reader, old, Some(&ids)).is_err());
    }
    assert!(
        pair.invitation(author, InviteAction::Decide(&ticket, Some(&ids)))
            .is_err()
    );
    let selected = declined.is_some().then_some(ids.as_slice());
    let reply = pair
        .invitation(reader, InviteAction::Decide(&ticket, selected))
        .unwrap();
    assert!(
        pair.invitation(reader, InviteAction::Decide(&ticket, Some(&ids)))
            .is_err()
    );
    let status = pair.invitation(author, InviteAction::Status).unwrap();
    if declined.is_none() {
        assert!(matches!(
            (reply, status),
            (Reply::Declined, Reply::Declined)
        ));
        return (ticket, second, id("Private plans"));
    }
    assert!(matches!((reply, status), (Reply::Joined, Reply::Joined)));
    (chosen, second, id("Private plans"))
}

/// Unlink every session, then link both again. Each edit ticket works once.
fn edit_links(
    pair: &mut Pair,
    author: &Client<'_, impl Approved>,
    reader: &Client<'_, impl Approved>,
    both: [&String; 2],
) {
    let space = pair.joined_space().to_owned();
    assert!(
        pair.invitation(author, InviteAction::Manage(&space))
            .is_err()
    );
    assert!(
        pair.invitation(reader, InviteAction::Manage("unknown"))
            .is_err()
    );
    for after in [Vec::new(), both.map(String::clone).to_vec()] {
        let mut manage = || match pair
            .invitation(reader, InviteAction::Manage(&space))
            .unwrap()
        {
            Reply::Editing { ticket, .. } => ticket,
            _ => panic!("missing editor"),
        };
        let (stale, ticket) = (manage(), manage());
        let unknown = ["unknown".to_owned()];
        assert!(
            pair.invitation(reader, InviteAction::Replace(&stale, &after))
                .is_err()
        );
        assert!(
            pair.invitation(author, InviteAction::Replace(&ticket, &after))
                .is_err()
        );
        assert!(
            pair.invitation(reader, InviteAction::Replace(&ticket, &unknown))
                .is_err()
        );
        assert!(matches!(
            pair.invitation(reader, InviteAction::Replace(&ticket, &after)),
            Ok(Reply::Updated)
        ));
        assert!(
            pair.invitation(reader, InviteAction::Replace(&ticket, &after))
                .is_err()
        );
        if after.is_empty() {
            assert!(
                pair.invitation(reader, InviteAction::Visit(&space, both[0]))
                    .is_err()
            );
            assert!(pair.invitation(author, InviteAction::Status).is_err());
        }
    }
}

pub(crate) fn direct_chat(home: &Path) -> (desk::Desk, String) {
    use std::os::unix::fs::DirBuilderExt;
    std::fs::DirBuilder::new().mode(0o700).create(home).unwrap();
    let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
    let owner = verified_genesis(Kind::Human, pair(9), pair(10))
        .human_id()
        .unwrap();
    let main = SqliteStore::open(home.join("main")).unwrap();
    let local = main.space_create(None, "Shared", None).unwrap().id;
    let spaces = Spaces::open(home, &identity(host.id())).unwrap();
    let desk = desk::Desk::new(
        host,
        owner,
        (main, SqliteStore::open(home.join("messages")).unwrap()),
        spaces,
        |_| Ok(None),
    )
    .unwrap();
    assert_eq!(desk.links().count(), 0);
    (desk, local)
}

pub(crate) fn joined_chat<R: crate::client_proof::session::steering::Admissions>(
    home: &Path,
    author: &crate::client_proof::authority::Client<'_, R>,
    reader: &crate::client_proof::authority::Client<'_, R>,
) -> (desk::Desk, vis_codec::id::SharedSpaceId) {
    use super::desk::{Desk, Seat};
    use std::os::unix::fs::DirBuilderExt;
    let [member, owner] = [3, 9].map(|seed| {
        verified_genesis(Kind::Human, pair(seed), pair(seed + 1))
            .human_id()
            .unwrap()
    });
    std::fs::DirBuilder::new().mode(0o700).create(home).unwrap();
    for area in ["main", "council"] {
        std::fs::DirBuilder::new()
            .mode(0o700)
            .create(home.join(area))
            .unwrap();
    }
    let (own, sessions) = personal(&home, member, &["Activation notes"]);
    let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
    let base = home
        .join("projects")
        .join(session::label(host.id(), member.id()));
    let seat = |person| Seat {
        person,
        place: base.to_str().unwrap().into(),
        store: SqliteStore::open(base.join("sessions")).unwrap(),
        owner: own.owner.clone(),
        project: own.project.clone(),
        root: base.join("files").to_str().unwrap().into(),
        session: sessions[0].clone(),
    };
    let main = SqliteStore::open(home.join("main")).unwrap();
    let growth = main
        .project_create(&NewProject {
            name: "Growth".into(),
            root: Some("/growth".into()),
            ..Default::default()
        })
        .unwrap()
        .id;
    let review = main
        .session_create(&NewSession {
            root: "/growth".into(),
            title: Some("Review".into()),
            claimed: Some(true),
            ..Default::default()
        })
        .unwrap();
    main.session_set_project(&review, Some(&growth)).unwrap();
    let spaces = Spaces::open(&home.join("council"), &identity(host.id())).unwrap();
    let mut desk = Desk::new(
        host,
        owner,
        (
            SqliteStore::open(home.join("main")).unwrap(),
            SqliteStore::open(home.join("shared/council")).unwrap(),
        ),
        spaces,
        |_| Ok(None),
    )
    .unwrap();
    let link = &sessions[0];
    assert!(matches!(
        desk.author(author, seat(member), InviteAction::Invite),
        Ok(Reply::Pending)
    ));
    let Ok(Reply::Ticket(ticket, _)) = desk.reader(reader, link, InviteAction::Check) else {
        panic!("missing invitation")
    };
    assert!(matches!(
        desk.reader(reader, link, InviteAction::Decide(&ticket, Some(&[review]))),
        Ok(Reply::Joined)
    ));
    let space = vis_codec::id::SharedSpaceId::parse(&desk.space(link).unwrap()).unwrap();
    (desk, space)
}

#[test]
fn the_desk_links_a_member_session_only_to_ordinary_sessions_of_the_owner() {
    use super::desk::{Desk, Seat};
    use std::os::unix::fs::DirBuilderExt;
    council::with_people(|clients, [bob, alice]| {
        let (_, home) = crate::host::runtime::scratch::create("vis-desk-").unwrap();
        let home = home.canonicalize().unwrap();
        for area in ["main", "council"] {
            std::fs::DirBuilder::new()
                .mode(0o700)
                .create(home.join(area))
                .unwrap();
        }
        let (own, sessions) = personal(&home, bob, &["Activation notes"]);
        let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
        let base = home
            .join("projects")
            .join(session::label(host.id(), bob.id()));
        let seat = |person| Seat {
            person,
            place: base.to_str().unwrap().into(),
            store: SqliteStore::open(base.join("sessions")).unwrap(),
            owner: own.owner.clone(),
            project: own.project.clone(),
            root: base.join("files").to_str().unwrap().into(),
            session: sessions[0].clone(),
        };
        let main = SqliteStore::open(home.join("main")).unwrap();
        let growth = main
            .project_create(&NewProject {
                name: "Growth".into(),
                root: Some("/growth".into()),
                ..Default::default()
            })
            .unwrap()
            .id;
        let add = |title: &str, external: Option<&str>| {
            let id = main
                .session_create(&NewSession {
                    root: "/growth".into(),
                    title: Some(title.into()),
                    external_id: external.map(Into::into),
                    claimed: Some(true),
                    ..Default::default()
                })
                .unwrap();
            main.session_set_project(&id, Some(&growth)).unwrap();
            id
        };
        let review = add("Report review", None);
        let audit = add("Audit", Some("prompt-audit:1"));
        let spaces = Spaces::open(&home.join("council"), &identity(host.id())).unwrap();
        let mut desk = Desk::new(
            host,
            alice,
            (
                SqliteStore::open(home.join("main")).unwrap(),
                SqliteStore::open(home.join("shared/council")).unwrap(),
            ),
            spaces,
            |_| Ok(None),
        )
        .unwrap();
        let (author, reader) = (clients.client(0), clients.client(1));
        let link = sessions[0].as_str();

        // Each person has one role, and nobody can use the seat of another person.
        assert!(
            desk.author(&reader, seat(alice), InviteAction::Invite)
                .is_err()
        );
        assert!(
            desk.author(&reader, seat(bob), InviteAction::Invite)
                .is_err()
        );
        assert!(
            desk.author(&author, seat(bob), InviteAction::Check)
                .is_err()
        );
        assert!(
            desk.author(&author, seat(bob), InviteAction::Status)
                .is_err()
        );
        assert!(desk.reader(&reader, link, InviteAction::Check).is_err());
        assert_eq!(desk.links().count(), 0);

        assert!(matches!(
            desk.author(&author, seat(bob), InviteAction::Invite),
            Ok(Reply::Pending)
        ));
        assert_eq!(desk.links().collect::<Vec<_>>(), [(link, bob)]);
        assert!(desk.reader(&author, link, InviteAction::Check).is_err());
        assert!(
            desk.reader(&reader, "unknown", InviteAction::Check)
                .is_err()
        );
        let Ok(Reply::Ticket(ticket, choices)) = desk.reader(&reader, link, InviteAction::Check)
        else {
            panic!("missing invitation");
        };
        assert_eq!(choices, [(review.clone(), "Report review".to_owned())]);
        for hidden in [&audit, &sessions[0]] {
            let ids = [hidden.clone()];
            assert!(
                desk.reader(&reader, link, InviteAction::Decide(&ticket, Some(&ids)))
                    .is_err()
            );
        }
        // A session made after the check needs a new check only to be offered.
        add("Budget", None);
        let ids = [review.clone()];
        assert!(matches!(
            desk.reader(&reader, link, InviteAction::Decide(&ticket, Some(&ids))),
            Ok(Reply::Joined)
        ));
        assert!(matches!(
            desk.author(&author, seat(bob), InviteAction::Status),
            Ok(Reply::Joined)
        ));

        desk.forget(alice.id()).unwrap();
        assert_eq!(desk.links().count(), 1);
        desk.forget(bob.id()).unwrap();
        assert_eq!(desk.links().count(), 0);
        assert!(
            desk.author(&author, seat(bob), InviteAction::Status)
                .is_err()
        );
        drop(desk);
        std::fs::remove_dir_all(home).unwrap();
    });
}

/// Model an explicit send of the opened copy, not permission to reopen its source.
fn record_answer<'a>(
    store: &'a SqliteStore,
    sid: &'a str,
    opened: &desk::Opened,
) -> impl FnOnce() + 'a {
    use vis_contract::base64::base64_encode;
    use vis_store::{AttachmentOrigin, FinishTurn, NewAttachment, NewTurn, TurnStatus, TurnStore};
    let origin = AttachmentOrigin {
        author: "label".into(),
        delivery: opened.id.to_string(),
        version: 1,
    };
    let turn = store
        .turn_create(&NewTurn {
            session_id: sid.into(),
            user_request: Some("Summarize".into()),
            attachments: vec![NewAttachment {
                origin: Some(origin.clone()),
                filename: Some(opened.file.name.clone()),
                media_type: opened.file.media_type.clone(),
                base64: Some(base64_encode(opened.file.text.as_bytes())),
                ..Default::default()
            }],
            ..Default::default()
        })
        .unwrap();
    let content = vec![vis_contract::content::Block::Prose {
        id: "answer".into(),
        markdown: "Saved summary".into(),
    }];
    store
        .turn_finish(
            &turn,
            &FinishTurn {
                content: Some(content.clone()),
                status: Some(TurnStatus::Done),
                ..Default::default()
            },
        )
        .unwrap();
    let state = store.turn_states(&turn).unwrap().pop().unwrap().state_id;
    let sources = store.answer_sources(sid, &turn, &state).unwrap().unwrap();
    let file = &sources.messages[0].attachments[0];
    let label = file.reported_origin.as_ref().unwrap();
    assert_eq!(label.delivery, origin.delivery);
    assert_eq!(label.version, origin.version);
    assert_eq!(file.version, 1);
    move || {
        assert_eq!(
            store.session_turn(sid, &turn).unwrap().unwrap().content,
            content
        );
        assert_eq!(
            store.answer_sources(sid, &turn, &state).unwrap().unwrap(),
            sources
        );
    }
}

#[tokio::test]
async fn a_member_sends_one_reviewed_file_that_only_the_owner_opens() {
    use super::desk::{Desk, Seat};
    use crate::{
        client_proof::tests::enrollment::credentials::personal::LIVE,
        identity_files::bootstrap::personal::Personal,
        store::{
            backend::Backend,
            project_admin::{ProjectAdmin, Right, picker::TextFormat},
        },
    };
    use std::os::unix::fs::DirBuilderExt;

    let (_, home) = crate::host::runtime::scratch::create("vis-desk-send-").unwrap();
    let home = home.canonicalize().unwrap();
    let base = home.join("projects");
    for area in ["main", "council", "projects"] {
        std::fs::DirBuilder::new()
            .mode(0o700)
            .create(home.join(area))
            .unwrap();
    }
    let mut setup = None;
    council::with_people(|clients, people| {
        let c = clients.client(0);
        let files =
            Personal::enter_files(c.authority, c.credential, c.target, c.parties, &base, &LIVE)
                .unwrap();
        setup = Some((c.target.gateway, people, files));
    });
    let (gateway, [bob, alice], files) = setup.unwrap();
    let row = files.owner_pin();
    let label = session::label(gateway, bob.id());
    let place = base.join(&label);
    let root = place.join("files").to_str().unwrap().to_owned();
    let (store, mut admin, worker) =
        ProjectAdmin::fixture(Backend::SqliteMemory, home.clone(), gateway)
            .await
            .unwrap();
    admin
        .protect_personal(std::fs::File::open(&base).unwrap())
        .await
        .unwrap();
    let project = admin.bind_personal(files).await.unwrap();
    let own = admin
        .grant(
            bob,
            &project,
            vec![(Right::Read, u64::MAX), (Right::Write, u64::MAX)],
        )
        .await
        .unwrap();
    let publish = admin
        .grant(
            bob,
            PUBLICATION,
            vec![(Right::Read, u64::MAX), (Right::Share, u64::MAX)],
        )
        .await
        .unwrap();
    let area = home.clone();
    store
        .call(move |mut requests| {
            council::with_clients(|clients| {
                let (author, reader) = (|| clients.client(0), || clients.client(1));
                let sessions = || SqliteStore::open(place.join("sessions")).unwrap();
                let link = vis_store_sqlite::ownership::session::Binding {
                    row: row.clone(),
                    subject: label.clone(),
                }
                .create_personal(&sessions(), &project, &root, || true)
                .unwrap();
                let seat = || Seat {
                    person: bob,
                    place: place.to_str().unwrap().into(),
                    store: sessions(),
                    owner: row.clone(),
                    project: project.clone(),
                    root: root.clone(),
                    session: link.clone(),
                };
                let main = SqliteStore::open(area.join("main")).unwrap();
                let growth = main
                    .project_create(&NewProject {
                        name: "Growth".into(),
                        root: Some("/growth".into()),
                        ..Default::default()
                    })
                    .unwrap()
                    .id;
                let target = main
                    .session_create(&NewSession {
                        root: "/growth".into(),
                        title: Some("Report review".into()),
                        claimed: Some(true),
                        ..Default::default()
                    })
                    .unwrap();
                main.session_set_project(&target, Some(&growth)).unwrap();
                let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
                let spaces = Spaces::open(&area.join("council"), &identity(host.id())).unwrap();
                let messages = SqliteStore::open(area.join("council")).unwrap();
                let answers = main.share();
                let mut desk =
                    Desk::new(host, alice, (main, messages), spaces, |_| Ok(None)).unwrap();

                let text = "Account activations: 42";
                let path = requests
                    .save_attachment(TextFormat::Markdown, author(), &project, &own, text)
                    .unwrap();
                let source = (link.as_str(), path.as_str());
                let route = (PUBLICATION, &publish);
                // Nothing can be prepared before the owner joined.
                desk.author(&author(), seat(), InviteAction::Invite)
                    .unwrap();
                assert!(
                    desk.review(&mut requests, &author(), source, route, |_, _| panic!(
                        "not joined"
                    ))
                    .is_err()
                );
                let Ok(Reply::Ticket(ticket, _)) =
                    desk.reader(&reader(), &link, InviteAction::Check)
                else {
                    panic!("missing invitation");
                };
                let ids = [target.clone()];
                desk.reader(&reader(), &link, InviteAction::Decide(&ticket, Some(&ids)))
                    .unwrap();

                assert!(
                    desk.review(&mut requests, &reader(), source, route, |_, _| panic!(
                        "owner reviewed a member file"
                    ))
                    .is_err()
                );
                let review = |desk: &mut Desk, requests: &mut Requests<'_>| {
                    let mut ticket = None;
                    desk.review(requests, &author(), source, route, |id, _| {
                        ticket = Some(id.to_owned());
                    })
                    .unwrap();
                    ticket.unwrap()
                };
                let closed = |desk: &mut Desk| {
                    assert!(desk.open(&reader(), &link, None).is_err());
                };
                // A cancelled, wrong or foreign ticket sends nothing.
                let ticket = review(&mut desk, &mut requests);
                desk.cancel(&author(), &link, &ticket).unwrap();
                assert!(desk.send(&mut requests, &author(), &link, &ticket).is_err());
                review(&mut desk, &mut requests);
                assert!(desk.send(&mut requests, &author(), &link, "wrong").is_err());
                let ticket = review(&mut desk, &mut requests);
                desk.expire_review(&link);
                assert!(desk.send(&mut requests, &author(), &link, &ticket).is_err());
                let ticket = review(&mut desk, &mut requests);
                assert!(desk.send(&mut requests, &reader(), &link, &ticket).is_err());
                closed(&mut desk);

                desk.send(&mut requests, &author(), &link, &ticket).unwrap();
                assert!(desk.send(&mut requests, &author(), &link, &ticket).is_err());
                // The member reads the own copy, but has nothing from the owner.
                assert!(desk.open(&author(), &link, None).is_err());
                let seen = desk.open(&reader(), &link, None).unwrap();
                assert_eq!((seen.author, seen.file.text.as_str()), (bob, text));
                assert_eq!(seen.sessions, ids);
                let retained = record_answer(&answers, &target, &seen);
                let own = desk.open(&author(), &link, Some(seen.id)).unwrap();
                assert_eq!(own.file, seen.file);
                assert!(own.sessions.is_empty());

                let resend = |desk: &mut Desk, requests: &mut Requests<'_>| {
                    let ticket = review(desk, requests);
                    desk.send(requests, &author(), &link, &ticket).unwrap();
                    desk.open(&reader(), &link, None).unwrap();
                };
                // Without a linked session the history is closed. The link and
                // its history stay, so a new selection opens it again.
                let space = desk.space(&link).unwrap();
                for selected in [&[][..], &ids[..]] {
                    let Ok(Reply::Editing { ticket, .. }) =
                        desk.reader(&reader(), &link, InviteAction::Manage(&space))
                    else {
                        panic!("missing editor");
                    };
                    desk.reader(&reader(), &link, InviteAction::Replace(&ticket, selected))
                        .unwrap();
                    assert_eq!(
                        desk.open(&reader(), &link, None).is_err(),
                        selected.is_empty()
                    );
                }
                resend(&mut desk, &mut requests);

                // A removed person who joins again starts without the old file.
                desk.forget(bob.id()).unwrap();
                closed(&mut desk);
                assert!(desk.open(&reader(), &link, Some(seen.id)).is_err());
                retained();
                desk.author(&author(), seat(), InviteAction::Invite)
                    .unwrap();
                let Ok(Reply::Ticket(ticket, _)) =
                    desk.reader(&reader(), &link, InviteAction::Check)
                else {
                    panic!("missing second invitation");
                };
                desk.reader(&reader(), &link, InviteAction::Decide(&ticket, Some(&ids)))
                    .unwrap();
                closed(&mut desk);
                resend(&mut desk, &mut requests);

                // Two links of one member select the same session.
                let second = vis_store_sqlite::ownership::session::Binding {
                    row: row.clone(),
                    subject: label.clone(),
                }
                .create_personal(&sessions(), &project, &root, || true)
                .unwrap();
                let join = |desk: &mut Desk, id: &str| {
                    let seat = Seat {
                        session: id.to_owned(),
                        ..seat()
                    };
                    desk.author(&author(), seat, InviteAction::Invite).unwrap();
                    let Ok(Reply::Ticket(ticket, _)) =
                        desk.reader(&reader(), id, InviteAction::Check)
                    else {
                        panic!("missing invitation");
                    };
                    desk.reader(&reader(), id, InviteAction::Decide(&ticket, Some(&ids)))
                        .unwrap();
                };
                let select = |desk: &mut Desk, id: &str, selected: &[String]| {
                    let space = desk.space(id).unwrap();
                    let Ok(Reply::Editing { ticket, .. }) =
                        desk.reader(&reader(), id, InviteAction::Manage(&space))
                    else {
                        panic!("missing editor");
                    };
                    desk.reader(&reader(), id, InviteAction::Replace(&ticket, selected))
                        .unwrap();
                };
                let send = |desk: &mut Desk, requests: &mut Requests<'_>, id: &str| {
                    let mut ticket = String::new();
                    desk.review(requests, &author(), (id, &path), route, |new, _| {
                        ticket = new.to_owned();
                    })?;
                    desk.send(requests, &author(), id, &ticket)
                };
                let open = |desk: &mut Desk, id: &str| {
                    desk.open(&reader(), id, None).map(|opened| opened.sessions)
                };
                join(&mut desk, &second);
                for id in [link.as_str(), second.as_str()] {
                    send(&mut desk, &mut requests, id).unwrap();
                    assert_eq!(open(&mut desk, id).unwrap(), ids);
                }

                // The session moves to another project and only the second link
                // approves it again. That approval never opens the first file.
                let main = SqliteStore::open(area.join("main")).unwrap();
                let moved = main
                    .project_create(&NewProject {
                        name: "Moved".into(),
                        root: Some("/moved".into()),
                        ..Default::default()
                    })
                    .unwrap()
                    .id;
                main.session_set_project(&target, Some(&moved)).unwrap();
                assert!(open(&mut desk, &second).is_err());
                select(&mut desk, &second, &[]);
                select(&mut desk, &second, &ids);
                assert!(open(&mut desk, &link).is_err());
                assert!(send(&mut desk, &mut requests, &link).is_err());

                // The stale link does not block the other one, and the owner
                // can still repair it.
                send(&mut desk, &mut requests, &second).unwrap();
                assert_eq!(open(&mut desk, &second).unwrap(), ids);
                assert!(open(&mut desk, &link).is_err());
                select(&mut desk, &link, &ids);
                send(&mut desk, &mut requests, &link).unwrap();
                assert_eq!(open(&mut desk, &link).unwrap(), ids);

                // A deleted session cannot block the other links either.
                let gone = main
                    .session_create(&NewSession {
                        root: "/growth".into(),
                        claimed: Some(true),
                        ..Default::default()
                    })
                    .unwrap();
                main.session_set_project(&gone, Some(&growth)).unwrap();
                select(&mut desk, &second, &[]);
                select(&mut desk, &second, std::slice::from_ref(&gone));
                main.session_delete_tree(&gone).unwrap();
                send(&mut desk, &mut requests, &link).unwrap();
                select(&mut desk, &second, &ids);
                send(&mut desk, &mut requests, &second).unwrap();

                // The member can still prepare a file while one of the selected
                // sessions is gone. The other one stays selected.
                let extra = main
                    .session_create(&NewSession {
                        root: "/growth".into(),
                        claimed: Some(true),
                        ..Default::default()
                    })
                    .unwrap();
                main.session_set_project(&extra, Some(&growth)).unwrap();
                let both = [target.clone(), extra.clone()];
                select(&mut desk, &link, &both);
                main.session_delete_tree(&extra).unwrap();
                assert!(matches!(
                    desk.author(&author(), seat(), InviteAction::Status),
                    Ok(Reply::Joined)
                ));
                send(&mut desk, &mut requests, &link).unwrap();
                assert_eq!(open(&mut desk, &link).unwrap(), ids);

                // The owner sends exactly the text of the preview, once.
                let words = "Our report says 35.";
                assert!(desk.prepare(&author(), &link, words).is_err());
                assert!(desk.prepare(&reader(), &link, " ").is_err());
                let (ticket, shown) = desk.prepare(&reader(), &link, words).unwrap();
                assert_eq!(shown.text, words);
                assert!(desk.open(&author(), &link, None).is_err());
                assert!(desk.confirm(&author(), &link, &ticket, true).is_err());
                desk.confirm(&reader(), &link, &ticket, true).unwrap();
                assert!(desk.confirm(&reader(), &link, &ticket, true).is_err());
                for wrong in [true, false] {
                    let (ticket, _) = desk.prepare(&reader(), &link, "dropped").unwrap();
                    let ticket = if wrong { "wrong" } else { &ticket };
                    let ended = desk.confirm(&reader(), &link, ticket, wrong);
                    assert_eq!(ended.is_err(), wrong);
                }
                let got = desk.open(&author(), &link, None).unwrap();
                assert_eq!((got.author, got.file.text.as_str()), (alice, words));
                assert!(got.sessions.is_empty());
                // Another link of the same member does not show it.
                assert!(desk.open(&author(), &second, Some(got.id)).is_err());
                let rows = desk.history(&author(), &link).unwrap();
                assert_eq!(rows, desk.history(&reader(), &link).unwrap());
                assert_eq!(rows[0].id, got.id);
                assert_eq!(rows[0].author, *alice.id().as_bytes());

                // Both links and their files survive a restart without a new
                // invitation, also when the owner comes first.
                let restart = |known: Option<HumanId>| {
                    let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
                    let spaces = Spaces::open(&area.join("council"), &identity(host.id())).unwrap();
                    let messages = SqliteStore::open(area.join("council")).unwrap();
                    let main = SqliteStore::open(area.join("main")).unwrap();
                    let known = |id: &[u8; 32]| Ok(known.filter(|p| p.id().as_bytes() == id));
                    Desk::new(host, alice, (main, messages), spaces, known).unwrap()
                };
                drop(desk);
                let mut desk = restart(Some(bob));
                assert_eq!(desk.links().count(), 2);
                assert_eq!(desk.open(&reader(), &link, None).unwrap().file.text, text);
                assert_eq!(desk.open(&author(), &link, None).unwrap().file.text, words);
                assert_eq!(desk.history(&author(), &link).unwrap(), rows);
                assert!(matches!(
                    desk.author(&author(), seat(), InviteAction::Status),
                    Ok(Reply::Joined)
                ));
                send(&mut desk, &mut requests, &link).unwrap();
                assert_eq!(open(&mut desk, &link).unwrap(), ids);

                // A session that moved while the gateway was down leaves its link.
                drop(desk);
                main.session_set_project(&target, Some(&growth)).unwrap();
                let mut desk = restart(Some(bob));
                assert!(open(&mut desk, &link).is_err());
                select(&mut desk, &link, &ids);
                assert_eq!(open(&mut desk, &link).unwrap(), ids);

                // A stop after a new selection, but before its record, leaves an
                // old record. The link stays and the owner selects again.
                let next = main
                    .session_create(&NewSession {
                        root: "/growth".into(),
                        claimed: Some(true),
                        ..Default::default()
                    })
                    .unwrap();
                main.session_set_project(&next, Some(&growth)).unwrap();
                let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
                let mut saved = Spaces::open(&area.join("council"), &identity(host.id())).unwrap();
                let old = saved.saved_links().unwrap();
                select(&mut desk, &link, std::slice::from_ref(&next));
                drop(desk);
                for row in &old {
                    saved.save_link(row).unwrap();
                }
                let mut desk = restart(Some(bob));
                assert!(open(&mut desk, &link).is_err());
                select(&mut desk, &link, &ids);
                assert_eq!(open(&mut desk, &link).unwrap(), ids);

                // A failed read is not a removal. The links wait for the next try.
                drop(desk);
                let retry = |person: &dyn Fn() -> Result<Option<HumanId>, Invalid>| {
                    let host = verified_genesis(Kind::Gateway, pair(1), pair(2));
                    let spaces = Spaces::open(&area.join("council"), &identity(host.id())).unwrap();
                    let messages = SqliteStore::open(area.join("council")).unwrap();
                    let main = SqliteStore::open(area.join("main")).unwrap();
                    Desk::new(host, alice, (main, messages), spaces, |_| person()).is_ok()
                };
                assert!(!retry(&|| Err(Invalid)));
                let sessions = std::path::Path::new(&old[0].place).join("sessions");
                let away = sessions.with_extension("away");
                std::fs::rename(&sessions, &away).unwrap();
                assert!(!retry(&|| Ok(Some(bob))));
                assert!(!sessions.exists());
                std::fs::rename(&away, &sessions).unwrap();
                let mut desk = restart(Some(bob));
                assert_eq!(desk.links().count(), 2);
                assert_eq!(open(&mut desk, &link).unwrap(), ids);

                // A person who is no longer a member gets nothing back, also
                // not after a later admission.
                drop(desk);
                assert_eq!(restart(None).links().count(), 0);
                assert_eq!(restart(Some(bob)).links().count(), 0);
            });
            Ok(())
        })
        .await
        .unwrap();
    drop((store, admin));
    worker.join().unwrap();
    std::fs::remove_dir_all(home).unwrap();
}
