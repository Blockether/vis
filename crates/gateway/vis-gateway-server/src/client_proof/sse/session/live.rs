//! One local registry per host. A restart loses all streams and starts closed.
use super::{Invalid, Target};
use crate::client_proof::{IdentityId, session::Members};
use crate::identity_files::bootstrap::SessionPins;
use std::{cell::RefCell, collections::HashMap, path::Path, rc::Rc};
use vis_store_sqlite::SqliteStore;

type Epochs = Rc<RefCell<HashMap<IdentityId, Rc<()>>>>;

/// Host-only mirror of committed admissions. Serialize changes with dispatch.
/// Invalidate before removal, session deletion, transfer or pin replacement.
/// Never accept membership updates from a stream or a client request.
pub struct Live {
    gateway: IdentityId,
    active: Epochs,
    pins: SessionPins<Box<dyn Fn(IdentityId) -> bool>>,
}
impl std::fmt::Debug for Live {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Live(..)")
    }
}
impl Live {
    pub fn open(path: &Path, gateway: IdentityId) -> Result<Self, Invalid> {
        let active = Epochs::default();
        let members = active.clone();
        let check: Box<dyn Fn(IdentityId) -> bool> =
            Box::new(move |human| members.borrow().contains_key(&human));
        Ok(Self {
            gateway,
            active,
            pins: SessionPins::open(path, gateway, check)?,
        })
    }

    /// First admission only. A missing pin on restart is not a new admission.
    pub fn provision(&self, store: &SqliteStore, human: IdentityId) -> Result<(), Invalid> {
        self.admit(human);
        if self.pins.provision(store, human).is_err() {
            self.revoke(human);
            return Err(Invalid);
        }
        Ok(())
    }

    /// Restore a verified active member. Fresh identity even for immediate re-entry.
    pub fn admit(&self, human: IdentityId) {
        self.active.borrow_mut().insert(human, Rc::new(()));
    }
    pub fn revoke(&self, human: IdentityId) {
        self.active.borrow_mut().remove(&human);
    }
    pub(super) fn epoch(&self, target: Target) -> Result<Rc<()>, Invalid> {
        if target.gateway != self.gateway {
            return Err(Invalid);
        }
        self.active
            .borrow()
            .get(&target.human)
            .cloned()
            .ok_or(Invalid)
    }
}
impl Members for Live {
    fn owner(&self, gateway: IdentityId, human: IdentityId) -> Result<String, Invalid> {
        self.pins.owner(gateway, human)
    }
}
