//! A test membership fixture, separate from the durable enrollment decision.
//! No project path, session owner row or credential leaves the host.
use super::*;
use crate::{
    client_proof::{
        authority::Client,
        credentials::{Approved, Credential},
        session::{self, Members, Sessions},
    },
    identity_files::bootstrap::{
        managed::{self, Managed},
        personal::{Membership, Personal, Policy},
    },
};
use std::os::unix::fs::DirBuilderExt;
use vis_store::NavigationStore;
use vis_store_sqlite::{
    SqliteStore,
    ownership::session::browse::{Query, View},
};

pub(super) struct Member {
    role: Role,
    target: Target,
    admission: Head,
    base: PathBuf,
    row: Option<String>,
}
impl Policy for Member {
    fn active(&self, gateway: IdentityId, human: IdentityId) -> Result<Membership, Invalid> {
        (gateway == self.target.gateway && human == self.target.human)
            .then_some(Membership {
                role: self.role,
                admission: self.admission,
            })
            .ok_or(Invalid)
    }
    fn reserve(
        &self,
        gateway: IdentityId,
        human: IdentityId,
        admission: Head,
    ) -> Result<(), Invalid> {
        (self.active(gateway, human)?.admission == admission)
            .then_some(())
            .ok_or(Invalid)
    }
    fn isolated(&self, gateway: IdentityId, human: IdentityId, root: &Path) -> Result<(), Invalid> {
        self.active(gateway, human)?;
        (root == self.base.join(session::label(gateway, human)))
            .then_some(())
            .ok_or(Invalid)
    }
}
impl Members for Member {
    fn owner(&self, gateway: IdentityId, human: IdentityId) -> Result<String, Invalid> {
        self.active(gateway, human)?;
        self.row.clone().ok_or(Invalid)
    }
}

struct ManagedPolicy<'a> {
    member: &'a Member,
    base: &'a Path,
}

impl Policy for ManagedPolicy<'_> {
    fn active(&self, gateway: IdentityId, human: IdentityId) -> Result<Membership, Invalid> {
        self.member.active(gateway, human)
    }

    fn reserve(
        &self,
        gateway: IdentityId,
        human: IdentityId,
        admission: Head,
    ) -> Result<(), Invalid> {
        self.member.reserve(gateway, human, admission)
    }

    fn isolated(&self, gateway: IdentityId, human: IdentityId, root: &Path) -> Result<(), Invalid> {
        self.active(gateway, human)?;
        let slot = root.file_name().and_then(|s| s.to_str()).ok_or(Invalid)?;
        (root.parent() == Some(self.base) && vis_codec::id::is_uuid(slot))
            .then_some(())
            .ok_or(Invalid)
    }
}

// This rehearsal grants no managed creation rights to ordinary members.
impl managed::Policy for ManagedPolicy<'_> {}

pub(super) fn managed_project(
    client: Client<'_, impl Approved>,
    member: &Member,
    base: &Path,
    body: &[u8],
) -> Result<serde_json::Value, Invalid> {
    if client.target != member.target
        || base != env::current_dir().map_err(|_| Invalid)?.join("managed")
    {
        return Err(Invalid);
    }
    let policy = ManagedPolicy { member, base };
    let Client {
        authority,
        credential,
        target,
        parties,
    } = client;
    let login = || Client {
        authority,
        credential,
        target,
        parties,
    };
    let project = Managed::create_requested(login(), base, &policy, body)?;
    let reopened = Managed::open(login(), base, &policy, &project.id)?;
    if reopened != project {
        return Err(Invalid);
    }
    Ok(json!({"id":reopened.id,"name":reopened.name}))
}

pub(super) fn read_history<Publish: FnOnce()>(
    client: Client<'_, impl Approved>,
    policy: &Member,
    body: &[u8],
    prepare: impl FnOnce(serde_json::Value) -> Publish,
) -> Result<(), Invalid> {
    #[derive(serde::Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Open {
        project: String,
        history: String,
    }
    let Open { project, history } = serde_json::from_slice(body).map_err(|_| Invalid)?;
    Personal::history(
        client,
        &policy.base,
        policy,
        &project,
        &history,
        |title, messages| {
            prepare(json!({"project":project,"session":history,"title":title,"messages":messages}))
        },
    )
}

pub(super) fn show_history(
    request: crate::server::test_login::Post,
    client: Client<'_, impl Approved>,
    policy: &Member,
    next: &str,
) {
    read_history(client, policy, &request.proof, |value| {
        let reply = serde_json::to_vec(&json!({"next":next,"value":value})).unwrap();
        move || request.accepted.send(reply).unwrap()
    })
    .unwrap();
}

pub(super) fn page(
    a: &Authority<Host>,
    c: &Credential,
    t: Target,
    p: &Parties<'_>,
    ledger: &Ledger,
    member: Head,
    next: Option<&str>,
) -> Result<Vec<u8>, Invalid> {
    let policy = member_policy(t, ledger, member)?;
    overview(a, c, t, p, policy, next)
}
pub(super) fn overview(
    a: &Authority<Host>,
    c: &Credential,
    t: Target,
    p: &Parties<'_>,
    mut policy: Member,
    next: Option<&str>,
) -> Result<Vec<u8>, Invalid> {
    let personal = Personal::enter(a, c, t, p, &policy.base, &policy)?;
    let root = policy.base.join(session::label(t.gateway, t.human));
    let store = SqliteStore::open(root.join("sessions")).unwrap();
    let project = store.project_get(&personal.id).unwrap().unwrap();
    policy.row = Some(project.owner_id);
    let sessions = Sessions {
        authority: a,
        store: &store,
        members: &policy,
    };
    let page = sessions.browse(
        c,
        t,
        p,
        Query {
            view: View::Sessions,
            project: Some(&personal.id),
            group: None,
            session: None,
            text: "",
            limit: 10,
            offset: 0,
        },
    )?;
    let ids: Vec<_> = page
        .items
        .into_iter()
        .map(|item| match item {
            vis_store_sqlite::ownership::session::browse::Item::Session { id, .. } => id,
            _ => panic!("expected a session"),
        })
        .collect();
    assert_eq!(page.total, ids.len() as u64);
    drop(store);
    let mut titles = std::collections::BTreeSet::new();
    let mut rows = Vec::with_capacity(ids.len());
    for id in &ids {
        let client = Client {
            authority: a,
            credential: c,
            target: t,
            parties: p,
        };
        let title = Personal::session_title(client, &policy.base, &policy, &personal.id, id)?;
        rows.push(json!({"id":id, "title":title}));
        if policy.role == Role::Owner {
            if let Some(title) = title {
                assert!(titles.insert(title));
            }
        } else {
            assert!(title.is_none());
        }
    }

    if policy.role == Role::Owner {
        assert_eq!(
            titles,
            ["Report review", "Private plans", "Budget"]
                .map(String::from)
                .into()
        );
    }
    Ok(
        serde_json::to_vec(&json!({"id":personal.id,"name":project.name,"count":page.total,"sessions":rows,"next":next}))
            .unwrap(),
    )
}

pub(super) fn create(
    a: &Authority<Host>,
    c: &Credential,
    t: Target,
    p: &Parties<'_>,
    ledger: &Ledger,
    body: &[u8],
) -> Result<String, Invalid> {
    #[derive(serde::Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Create {
        project: String,
    }
    let request: Create = serde_json::from_slice(body).map_err(|_| Invalid)?;
    let policy = member_policy(t, ledger, *t.human.as_bytes())?;
    create_owned(a, c, t, p, &policy, &request.project)
}

pub(super) fn create_owned(
    a: &Authority<Host>,
    c: &Credential,
    t: Target,
    p: &Parties<'_>,
    policy: &Member,
    project: &str,
) -> Result<String, Invalid> {
    Personal::create_session(
        Client {
            authority: a,
            credential: c,
            target: t,
            parties: p,
        },
        &policy.base,
        policy,
        project,
    )
}

pub(super) fn member_policy(t: Target, ledger: &Ledger, member: Head) -> Result<Member, Invalid> {
    let (decision, _) = ledger
        .registration(*t.client.as_bytes())
        .map_err(|_| Invalid)?
        .ok_or(Invalid)?;
    if decision.outcome != Outcome::Member
        || decision.human != member
        || member != *t.human.as_bytes()
        || decision.scope.gateway != *t.gateway.as_bytes()
    {
        return Err(Invalid);
    }
    let base = env::current_dir().unwrap().join("projects");
    if !base.exists() {
        std::fs::DirBuilder::new()
            .mode(0o700)
            .create(&base)
            .unwrap();
    }
    Ok(Member {
        role: Role::Member,
        target: t,
        admission: decision.invitation,
        base,
        row: None,
    })
}

pub(super) fn files(
    a: &Authority<Host>,
    c: &Credential,
    t: Target,
    p: &Parties<'_>,
    ledger: &Ledger,
    id: &str,
) -> Result<crate::identity_files::bootstrap::personal::Files, Invalid> {
    let policy = member_policy(t, ledger, *t.human.as_bytes())?;
    let personal = Personal::enter(a, c, t, p, &policy.base, &policy)?;
    Personal::session_title(
        Client {
            authority: a,
            credential: c,
            target: t,
            parties: p,
        },
        &policy.base,
        &policy,
        &personal.id,
        id,
    )?;
    Personal::enter_files(a, c, t, p, &policy.base, &policy)
}

pub(super) struct Owner {
    pub target: Target,
    pub(super) person: vis_crypto::genesis::HumanId,
    human: History,
    client: History,
}
impl Owner {
    pub fn restore(
        keys: &[String; 2],
        gateway: &History,
        db: &Credentials,
        live: &mut Host,
    ) -> Self {
        let genesis = verified(&keys[0], Kind::Human);
        let person = genesis.human_id().unwrap();
        let human = History::restore(genesis, [], live).unwrap();
        let client = History::restore(verified(&keys[1], Kind::Client), [], live).unwrap();
        let p = Parties {
            gateway,
            human: &human,
            client: &client,
        };
        let t = target(&p, Surface::Browser);
        let approval = crate::client_proof::credentials::restore_approval(db, t, &p, live).unwrap();
        live.insert(&approval).unwrap();
        Self {
            target: t,
            person,
            human,
            client,
        }
    }
    pub fn parties<'a>(&'a self, gateway: &'a History) -> Parties<'a> {
        Parties {
            gateway,
            human: &self.human,
            client: &self.client,
        }
    }
    pub(super) fn policy(&self) -> Member {
        let base = env::current_dir().unwrap().join("projects");
        if !base.exists() {
            std::fs::DirBuilder::new()
                .mode(0o700)
                .create(&base)
                .unwrap();
        }
        Member {
            role: Role::Owner,
            target: self.target,
            admission: *self.target.human.as_bytes(),
            base,
            row: None,
        }
    }
}

#[derive(Clone, Copy)]
pub(super) struct Applicant<'a> {
    pub person: vis_crypto::genesis::HumanId,
    pub name: Option<&'a str>,
}

impl Applicant<'_> {
    pub fn label(self) -> String {
        self.name.map(str::to_owned).unwrap_or_else(|| {
            use std::fmt::Write as _;
            let mut hex = String::with_capacity(64);
            for byte in self.person.id().as_bytes() {
                write!(hex, "{byte:02x}").unwrap();
            }
            hex
        })
    }
}

impl Owner {
    pub fn login(
        &self,
        operator: &folders::Operator,
        gateway: &History,
        pipe: &mut UnixStream,
        post: &std::sync::mpsc::Receiver<crate::server::test_login::Post>,
        key: &str,
        (next, seed, member): (&str, bool, Applicant<'_>),
    ) -> (Credential, Option<crate::client_proof::authority::Removal>) {
        let p = self.parties(gateway);
        let a = operator.authority();
        let login = a.issue(self.target, &p, None).unwrap();
        send(pipe, login.document().unwrap());
        send(pipe, key.as_bytes());
        let request = post.recv_timeout(WAIT).unwrap();
        let c = a.finish(login, self.target, &p, &request.proof).unwrap();
        let policy = self.policy();
        if seed {
            let home = Personal::enter(a, &c, self.target, &p, &policy.base, &policy).unwrap();
            use vis_store::SessionStore;
            let root = policy
                .base
                .join(session::label(self.target.gateway, self.target.human));
            for name in ["Report review", "Private plans", "Budget"] {
                let id = Personal::create_session(
                    Client {
                        authority: a,
                        credential: &c,
                        target: self.target,
                        parties: &p,
                    },
                    &policy.base,
                    &policy,
                    &home.id,
                )
                .unwrap();
                let db = SqliteStore::open(root.join("sessions")).unwrap();
                assert!(db.session_update_title(&id, Some(name)).unwrap());
                if name == "Report review" {
                    use vis_store::{FinishTurn, NewTurn, TurnStatus, TurnStore};
                    let turn = db
                        .turn_create(&NewTurn {
                            session_id: id,
                            user_request: Some("PRIVATE_RAW_CANARY".into()),
                            display_request: Some("Compare weekly activations".into()),
                            ..Default::default()
                        })
                        .unwrap();
                    assert!(db.turn_finish(&turn, &FinishTurn {
                        status: Some(TurnStatus::Done),
                        content: Some(json!([{"id":"answer","type":"prose","markdown":"Previous week: 35 activations."}])),
                        ..Default::default()
                    }).unwrap());
                }
            }
        }
        let create_managed = seed
            && a.interactive(&c, self.target, &p, |proof| {
                let target = proof.target();
                policy
                    .active(target.gateway, target.human)
                    .is_ok_and(|membership| membership.role == Role::Owner)
                    && proof.current()
            })
            .unwrap_or(false);
        let mut page: serde_json::Value =
            serde_json::from_slice(&overview(a, &c, self.target, &p, policy, Some(next)).unwrap())
                .unwrap();
        let admin = Client {
            authority: a,
            credential: &c,
            target: self.target,
            parties: &p,
        };
        let review = admin.review_removal(member.person).unwrap();
        let eligible = operator.picker().begin(admin).is_ok();
        assert!(eligible);
        page["hostFolders"] = json!(eligible);
        if seed {
            page["management"] = json!({
                "project":"Analytics",
                "person":member.label(),
                "createManaged":create_managed,
            });
        } else {
            page["member"] = json!({"person":member.name,"human":member.person.id().as_bytes(),"role":"Member","surface":"Browser"});
        }
        request
            .accepted
            .send(serde_json::to_vec(&page).unwrap())
            .unwrap();
        if seed {
            let mut ack = [0];
            pipe.read_exact(&mut ack).unwrap();
            assert_eq!(ack, [1]);
        }
        (c, (!seed).then_some(review))
    }
    pub fn reader(
        &self,
        a: &Authority<Host>,
        gateway: &History,
        c: &Credential,
    ) -> crate::store::project_admin::note_share::tests::Reader {
        let p = self.parties(gateway);
        let policy = self.policy();
        let files = Personal::enter_files(a, c, self.target, &p, &policy.base, &policy).unwrap();
        let page = overview(a, c, self.target, &p, policy, None).unwrap();
        let data: serde_json::Value = serde_json::from_slice(&page).unwrap();
        assert_eq!(data["count"], 3);
        crate::store::project_admin::note_share::tests::Reader {
            person: self.person,
            owner: files.owner_pin(),
            project: data["id"].as_str().unwrap().into(),
        }
    }
}
