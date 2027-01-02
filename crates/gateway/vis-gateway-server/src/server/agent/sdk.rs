//! This unlocked agent owns grants independently of CLI login and SDK process lifetime.
use super::remote::{Reply, text};
use crate::local_agent::sdk::{Action, GrantId};
use hyper::{
    Request,
    body::{Body as _, Incoming},
    header,
};
use std::{collections::BTreeMap, sync::Mutex};
use tokio::sync::watch;

struct Grant {
    id: GrantId,
    alive: watch::Sender<()>,
}

/// The `None` key is LOCAL. REMOTE aliases are validated and serialized on use by the pool.
#[derive(Default)]
pub(super) struct Grants(Mutex<BTreeMap<Option<String>, Grant>>);

impl Grants {
    pub(super) fn grant(&self, alias: Option<String>) -> Option<GrantId> {
        let mut grants = self.0.lock().ok()?;
        if !grants.contains_key(&alias) && grants.len() >= 17 {
            return None;
        }
        let id = GrantId::new()?;
        grants.insert(
            alias,
            Grant {
                id,
                alive: watch::channel(()).0,
            },
        );
        Some(id)
    }

    pub(super) fn revoke(&self, alias: &Option<String>) -> Option<()> {
        let mut grants = self.0.lock().ok()?;
        grants.remove(alias);
        Some(())
    }

    pub(super) fn control(&self, alias: Option<String>, action: Action) -> Option<Reply> {
        let answer = match action {
            Action::Grant => {
                self.grant(alias)?;
                "SDK scope granted.\n".into()
            }
            Action::Revoke => {
                self.revoke(&alias)?;
                "SDK scope revoked.\n".into()
            }
            Action::Check => format!("{}\n", self.check(&alias)?.encode()),
            Action::ProjectsList(_) => return None,
        };
        Some(text(answer))
    }

    fn check(&self, alias: &Option<String>) -> Option<GrantId> {
        Some(self.0.lock().ok()?.get(alias)?.id)
    }

    pub(super) fn admit(&self, alias: &Option<String>, id: GrantId) -> Option<watch::Receiver<()>> {
        let grants = self.0.lock().ok()?;
        let grant = grants.get(alias)?;
        (grant.id == id).then(|| grant.alive.subscribe())
    }
}

pub(super) fn bodyless(req: &Request<Incoming>) -> bool {
    req.body().is_end_stream() && !req.headers().contains_key(header::TRANSFER_ENCODING)
}

#[tokio::test]
async fn sdk_grants_isolate_local_and_aliases_and_do_not_revive_stale_ids() {
    let grants = Grants::default();
    let office = Some("office".into());
    let home = Some("home".into());
    assert!(grants.check(&None).is_none());
    let local = grants.grant(None).unwrap();
    let remote = grants.grant(office.clone()).unwrap();
    assert!(grants.check(&home).is_none());
    assert!(grants.admit(&None, remote).is_none());
    assert!(grants.admit(&office, local).is_none());
    let mut admitted = grants.admit(&office, remote).unwrap();
    assert!(!admitted.has_changed().unwrap());
    grants.revoke(&office).unwrap();
    assert!(admitted.changed().await.is_err());
    assert!(grants.check(&office).is_none());
    assert!(grants.admit(&None, local).is_some());
    let replacement = grants.grant(office.clone()).unwrap();
    assert!(grants.admit(&office, remote).is_none());
    assert!(grants.admit(&office, replacement).is_some());
    assert!(Grants::default().admit(&office, replacement).is_none());
}
