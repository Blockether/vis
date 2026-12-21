//! A test membership fixture, separate from the durable enrollment decision.
//! No project path, session owner row or credential leaves the host.
use super::*;
use crate::{
    client_proof::{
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
) -> Result<Vec<u8>, Invalid> {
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
    let mut policy = Member {
        target: t,
        admission: decision.invitation,
        base,
        row: None,
    };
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
    assert!(page.items.is_empty());
    assert_eq!(page.total, 0);
    Ok(
        serde_json::to_vec(&json!({"id":personal.id,"name":project.name,"count":page.total}))
            .unwrap(),
    )
}
