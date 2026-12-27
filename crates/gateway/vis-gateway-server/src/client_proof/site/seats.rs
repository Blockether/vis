//! The row of each member in the main store. The row is pinned outside the
//! database, so nobody becomes its owner through a name in the database.
use super::{Invalid, projects::Projects};
use crate::{
    identity_files::bootstrap::personal::{MainPin, Membership},
    store::project_admin::ProjectStore,
};
use std::{collections::HashMap, path::PathBuf, sync::Arc};
use vis_codec::{future::BoxFuture, lock::Lock};
use vis_crypto::IdentityId;
use vis_gateway_core::membership::Role;
use vis_store_sqlite::SqliteStore;

pub(crate) type Taking = BoxFuture<'static, Result<String, Invalid>>;

pub(crate) struct Seats {
    store: ProjectStore,
    /// The directory of the main store.
    main: PathBuf,
    /// The checked row of each admission in this gateway run.
    held: Arc<Lock<HashMap<[u8; 32], String>>>,
}

impl Seats {
    pub(crate) fn new(projects: &Projects, main: PathBuf) -> Self {
        Self {
            store: projects.store.clone(),
            main,
            held: Arc::default(),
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
        Box::pin(async move {
            let taken = store.call(move |requests| {
                let closed = |_| vis_store::Error::Closed;
                let row = pin.row(&SqliteStore::open(&main)?).map_err(closed)?;
                let files = pin.files().map_err(closed)?;
                crate::host::runtime::member::bind(&files, &row)?;
                let root = files.to_str().ok_or(vis_store::Error::Closed)?;
                requests.personal(&row, root)?;
                held.lock().insert(pin.admission(), row.clone());
                Ok(row)
            });
            taken.await.map_err(|_| Invalid)
        })
    }
}
impl<I: super::Installation> super::Site<I> {
    pub(crate) fn restore_seats(&self, seats: &Seats) -> Result<(), Invalid> {
        let Some(state) = &self.state else {
            return Ok(());
        };
        let people = state.authority.registry(|roster| {
            roster
                .people()
                .into_iter()
                .filter(|(_, role)| matches!(role, Role::Admin | Role::Member))
                .map(|(human, role)| {
                    let admission = roster.person(human)?.admission;
                    Ok((human, Membership { role, admission }))
                })
                .collect::<Result<Vec<_>, Invalid>>()
        })?;
        seats.restore(&state.personal, self.gateway(), people)
    }
}
