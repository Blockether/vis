//! The row of each member in the main store. The row is pinned outside the
//! database, so nobody becomes its owner through a name in the database.
use super::{Invalid, projects::Projects};
use crate::{
    identity_files::bootstrap::personal::{MainPin, Membership},
    store::project_admin::ProjectStore,
};
use std::{
    collections::{HashMap, HashSet},
    path::PathBuf,
    sync::Arc,
};
use vis_codec::{future::BoxFuture, lock::Lock};
use vis_crypto::IdentityId;
use vis_gateway_core::membership::Role;
use vis_store_sqlite::SqliteStore;

pub(crate) type Taking = BoxFuture<'static, Result<String, Invalid>>;
/// Stops all work in the sessions of one owner row.
pub(crate) type Stopped = Box<dyn FnOnce() + Send>;
pub(crate) type EndWork =
    Arc<dyn Fn(String, Stopped) -> BoxFuture<'static, Result<(), Invalid>> + Send + Sync>;

pub(crate) struct Seats {
    store: ProjectStore,
    /// The directory of the main store.
    main: PathBuf,
    /// The checked row of each admission in this gateway run.
    held: Arc<Lock<HashMap<[u8; 32], String>>>,
    /// The admissions that ended in this gateway run.
    gone: Arc<Lock<HashSet<[u8; 32]>>>,
}

fn finish_seat(
    gone: &Lock<HashSet<[u8; 32]>>,
    held: &Lock<HashMap<[u8; 32], String>>,
    admission: [u8; 32],
    row: String,
    bind: impl FnOnce(&str) -> vis_store::Result<()>,
) -> vis_store::Result<String> {
    crate::host::hand_over(|| {
        if gone.lock().contains(&admission) {
            return Err(vis_store::Error::Closed);
        }
        bind(&row)?;
        held.lock().insert(admission, row.clone());
        Ok(row)
    })
}

#[cfg(test)]
#[test]
fn a_removal_before_the_final_binding_keeps_the_folder_closed() {
    let gone = Lock::new(HashSet::new());
    let held = Lock::new(HashMap::new());
    let admission = [7; 32];
    gone.lock().insert(admission);
    let mut bound = false;
    let result = finish_seat(&gone, &held, admission, "bob".into(), |_| {
        bound = true;
        Ok(())
    });
    assert!(result.is_err() && !bound && held.lock().is_empty());
}

impl Seats {
    pub(crate) fn new(projects: &Projects, main: PathBuf) -> Self {
        Self {
            store: projects.store.clone(),
            main,
            held: Arc::default(),
            gone: Arc::default(),
        }
    }

    /// Rebuild runtime folder ownership before the turn driver starts. This
    /// does not restore a login or populate the request cache. An absent or
    /// invalid pin leaves just that member unbound.
    pub(crate) fn restore(
        &self,
        base: &std::path::Path,
        gateway: IdentityId,
        people: Vec<(IdentityId, Membership)>,
    ) -> Result<(), Invalid> {
        if people.is_empty() {
            return Ok(());
        }
        let store = SqliteStore::open(&self.main).map_err(|_| Invalid)?;
        for (human, membership) in people {
            if let Ok((files, row)) = MainPin::existing(base, gateway, human, membership, &store) {
                crate::host::runtime::member::bind(&files, &row).map_err(|_| Invalid)?;
            }
        }
        Ok(())
    }

    pub(super) fn held(&self, admission: &[u8; 32]) -> Option<String> {
        self.held.lock().get(admission).cloned()
    }

    /// The store thread runs one job at a time, so two first requests of one
    /// person get the same row.
    pub(super) fn take(&self, pin: MainPin) -> Taking {
        let (store, main, held) = (self.store.clone(), self.main.clone(), self.held.clone());
        let gone = self.gone.clone();
        Box::pin(async move {
            let taken = store.call(move |requests| {
                if gone.lock().contains(&pin.admission()) {
                    return Err(vis_store::Error::Closed);
                }
                let closed = |_| vis_store::Error::Closed;
                let row = pin.row(&SqliteStore::open(&main)?).map_err(closed)?;
                let files = pin.files().map_err(closed)?;
                let root = files.to_str().ok_or(vis_store::Error::Closed)?;
                requests.personal(&row, root)?;
                finish_seat(&gone, &held, pin.admission(), row, |owner| {
                    crate::host::runtime::member::bind(&files, owner)?;
                    Ok(())
                })
            });
            taken.await.map_err(|_| Invalid)
        })
    }

    /// The portal excludes new requests. A pending binding is fenced by `revoke`.
    pub(in crate::client_proof) fn suspend(&self, admission: [u8; 32]) {
        self.gone.lock().insert(admission);
    }

    pub(in crate::client_proof) fn finish_removal(&self, admission: [u8; 32], removed: bool) {
        if removed {
            self.held.lock().remove(&admission);
        } else {
            self.gone.lock().remove(&admission);
        }
    }
}
impl<I: super::Installation> super::Site<I> {
    pub(super) fn seed_owner(&self, seats: &Seats) -> Result<(), Invalid> {
        self.installation.seed_owner(self.gateway(), &seats.main)
    }
    pub(crate) fn restore_seats(&self, seats: &Seats) -> Result<(), Invalid> {
        let Some(state) = &self.state else {
            return Ok(());
        };
        let people = state.authority.registry(|roster| {
            roster
                .people()
                .into_iter()
                .filter(|(_, role)| matches!(role, Role::Admin | Role::Member))
                .map(|(human, _)| Ok((human, super::personal::membership(roster, human)?)))
                .collect::<Result<Vec<_>, Invalid>>()
        })?;
        seats.restore(&state.personal, self.gateway(), people)?;
        if self.seed_owner(seats).is_err() {
            eprintln!(
                "Owner Personal setup skipped. Check owner_projects and existing projects and Spaces."
            );
        }
        Ok(())
    }
}
