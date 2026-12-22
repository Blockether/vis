//! A test membership fixture, separate from the durable enrollment decision.
//! No project path, session owner row or credential leaves the host.
use super::*;
use crate::{
    client_proof::{
        authority::Client,
        credentials::Credential,
        session::{self, Members, Sessions},
    },
    identity_files::bootstrap::personal::{Membership, Personal, Policy},
};
use std::os::unix::fs::DirBuilderExt;
use vis_store::NavigationStore;
use vis_store_sqlite::{
    SqliteStore,
    ownership::session::browse::{Query, View},
};

struct Member {
    target: Target,
    admission: Head,
    base: PathBuf,
    row: Option<String>,
}
impl Policy for Member {
    fn active(&self, gateway: IdentityId, human: IdentityId) -> Result<Membership, Invalid> {
        (gateway == self.target.gateway && human == self.target.human)
            .then_some(Membership {
                role: Role::Member,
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

pub(super) fn page(
    a: &Authority<Host>,
    c: &Credential,
    t: Target,
    p: &Parties<'_>,
    ledger: &Ledger,
    member: Head,
    next: Option<&str>,
) -> Result<Vec<u8>, Invalid> {
    let mut policy = member_policy(t, ledger, member)?;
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
    for id in &ids {
        let client = Client {
            authority: a,
            credential: c,
            target: t,
            parties: p,
        };
        assert_eq!(
            Personal::session_title(client, &policy.base, &policy, &personal.id, id)?,
            None
        );
    }

    Ok(
        serde_json::to_vec(&json!({"id":personal.id,"name":project.name,"count":page.total,"sessions":ids,"next":next}))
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
    Personal::create_session(
        Client {
            authority: a,
            credential: c,
            target: t,
            parties: p,
        },
        &policy.base,
        &policy,
        &request.project,
    )
}

fn member_policy(t: Target, ledger: &Ledger, member: Head) -> Result<Member, Invalid> {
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
