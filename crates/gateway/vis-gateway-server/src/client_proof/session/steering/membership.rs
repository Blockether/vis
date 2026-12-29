//! Live roster, store pins and runtime reservations must agree under both fences.
use super::{Access, IdentityId, Invalid, SeatPins, Sha256, Target};
use crate::client_proof::{
    credentials::Approved,
    enrollment::{ClientPurpose, Registry},
    roster::{Person, Roster},
    session::personal_label,
};
use crate::host::runtime::member;
use crate::identity_files::bootstrap::personal::{MainPin, Membership};
use vis_gateway_core::membership::Role;
use vis_store_sqlite::ownership::session::{Binding, MAIN_OWNER};

pub(crate) trait Admissions: Approved {
    fn verified_seat(
        &self,
        store: &vis_store_sqlite::SqliteStore,
        gateway: IdentityId,
        human: IdentityId,
        row: String,
    ) -> Result<Option<Seat>, Invalid> {
        let (person, returning) = self.admission(gateway, human)?;
        if person.role == Role::Guest
            || (person.role == Role::Owner) != (person.admission == [0; 32])
        {
            return Err(Invalid);
        }
        let binding = Binding {
            row,
            subject: personal_label(gateway, human, returning.then_some(person.admission)),
        };
        if member::is_ended(&binding.row) {
            return Err(Invalid);
        }
        let valid = if binding.row == MAIN_OWNER {
            person.role == Role::Owner && !returning
        } else {
            binding.bound(store).map_err(|_| Invalid)?
        };
        Ok(valid.then_some(Seat {
            binding,
            person,
            returning,
        }))
    }
    /// A complete snapshot only. Do not equate an unreadable roster with removal.
    fn active_people(&self) -> Result<Vec<(IdentityId, Role)>, Invalid>;
    fn admission(&self, gateway: IdentityId, human: IdentityId) -> Result<(Person, bool), Invalid>;
}
impl Admissions for Roster {
    fn active_people(&self) -> Result<Vec<(IdentityId, Role)>, Invalid> {
        Ok(self.people())
    }
    fn admission(&self, gateway: IdentityId, human: IdentityId) -> Result<(Person, bool), Invalid> {
        if self.gateway() != gateway {
            return Err(Invalid);
        }
        Ok((self.person(human)?, self.returning(human)))
    }
}

pub(crate) struct Seat {
    binding: Binding,
    person: Person,
    returning: bool,
}
impl Seat {
    fn stamp(&self) -> [u8; 32] {
        Sha256::new()
            .chain_update(b"vis:steering-seat\0")
            .chain_update(self.person.admission)
            .chain_update(self.binding.subject.as_bytes())
            .chain_update(self.binding.row.as_bytes())
            .finalize()
    }
}

pub(super) struct Root {
    project: Option<String>,
    path: std::path::PathBuf,
    file: std::fs::File,
    stamp: [u8; 32],
}
impl Root {
    fn open(path: &std::path::Path, project: Option<&str>) -> Result<Self, Invalid> {
        use std::os::unix::fs::{MetadataExt, OpenOptionsExt};
        let file = std::fs::File::options()
            .read(true)
            .custom_flags(libc::O_DIRECTORY | libc::O_NOFOLLOW)
            .open(path)
            .map_err(|_| Invalid)?;
        let meta = file.metadata().map_err(|_| Invalid)?;
        let mut hash = Sha256::new()
            .chain_update(b"vis:steering-root\0")
            .chain_update(meta.dev().to_be_bytes())
            .chain_update(meta.ino().to_be_bytes());
        if let Some(id) = project {
            hash.update(id.as_bytes());
        }
        let stamp = hash.finalize();
        Ok(Self {
            project: project.map(str::to_owned),
            path: path.to_owned(),
            file,
            stamp,
        })
    }
    fn current(&self) -> bool {
        self.path.canonicalize().is_ok_and(|path| path == self.path)
            && Self::open(&self.path, self.project.as_deref())
                .is_ok_and(|root| root.stamp == self.stamp)
    }
}

pub(super) struct Live<'s, 'a, R> {
    access: &'s Access<'a, R>,
    registry: &'s R,
    pub(super) assignment: u64,
    pub(super) pin: vis_store_sqlite::steering::SessionPin<'s>,
    leader: Seat,
    actor: IdentityId,
    participant: Option<Seat>,
}
impl<'a, R> std::ops::Deref for Live<'_, 'a, R> {
    type Target = Access<'a, R>;
    fn deref(&self) -> &Self::Target {
        self.access
    }
}
impl<R: Admissions> Access<'_, R> {
    fn seat(&self, registry: &R, human: IdentityId) -> Result<Seat, Invalid> {
        let gateway = self.owner.gateway;
        let row = self.sessions.members.owner(gateway, human)?;
        registry
            .verified_seat(self.sessions.store, gateway, human, row)?
            .ok_or(Invalid)
    }
    pub(super) fn root_current(&self) -> bool {
        self.personal.is_some() || self.root.get().is_some_and(Root::current)
    }
    fn leader(&self, registry: &R) -> Result<Seat, Invalid> {
        let leader = self.seat(registry, self.owner.human)?;
        let store = self.sessions.store;
        let binding = &leader.binding;
        let separate = |path: &std::path::Path| {
            if let Some(protected) = &self.protected {
                let root = std::fs::File::open(path).map_err(|_| Invalid)?;
                if !protected.separate(&root) {
                    return Err(Invalid);
                }
            }
            Ok(())
        };
        separate(self.host.base)?;
        if let Some(pin) = self.personal {
            let membership = Membership {
                role: leader.person.role,
                admission: leader.person.admission,
                returning: leader.returning,
            };
            let (files, row) = MainPin::existing(
                self.host.base,
                self.owner.gateway,
                self.owner.human,
                membership,
                store,
            )?;
            if row != binding.row
                || files.to_str() != Some(pin.root)
                || !member::belongs(pin.root, &binding.row)
            {
                return Err(Invalid);
            }
            binding
                .personal_title(store, pin.project, pin.root, &self.id)
                .map_err(|_| Invalid)?;
        } else {
            if leader.person.role != Role::Owner {
                return Err(Invalid);
            }
            let (root, project) = if binding.row == MAIN_OWNER {
                let active = binding
                    .steering_main_project(store, &self.id)
                    .map_err(|_| Invalid)?;
                (active.root, Some(active.id))
            } else {
                (
                    binding.private_root(store, &self.id).map_err(|_| Invalid)?,
                    None,
                )
            };
            let path = std::path::Path::new(&root);
            let pinned = if let Some(current) = self.root.get() {
                current
            } else {
                let candidate = Root::open(path, project.as_deref())?;
                self.root.get_or_init(|| candidate)
            };
            if pinned.project != project
                || pinned.path != path
                || !pinned.current()
                || member::owns(path)
                || !member::outside_private(&[], Some(&pinned.file))
                || self
                    .protected
                    .as_ref()
                    .is_some_and(|p| !p.separate(&pinned.file))
            {
                return Err(Invalid);
            }
        }
        Ok(leader)
    }
}
impl<'s, 'a, R: Admissions> Live<'s, 'a, R> {
    pub(super) fn new(
        access: &'s Access<'a, R>,
        registry: &'s R,
        target: Target,
    ) -> Result<Self, Invalid> {
        if target.client_purpose != ClientPurpose::Interactive
            || access.owner.client_purpose != ClientPurpose::Interactive
        {
            return Err(Invalid);
        }
        let pin = access
            .gate
            .pin(access.sessions.store)
            .map_err(|_| Invalid)?;
        let leader = access.leader(registry)?;
        let actor = target.human;
        let participant = (actor != access.owner.human)
            .then(|| access.seat(registry, actor))
            .transpose()?;
        Ok(Self {
            access,
            registry,
            assignment: access
                .sessions
                .store
                .steering_assignment(&access.id)
                .map_err(|_| Invalid)?,
            pin,
            leader,
            actor,
            participant,
        })
    }
    pub(super) fn owner_binding(&self) -> &Binding {
        &self.leader.binding
    }
    pub(super) fn pin_chat<'p>(
        &self,
        access: &'p crate::store::project_admin::note_share::desk::chat_steering::Access,
        sender: Option<&crate::client_proof::credentials::Credential>,
    ) -> Result<crate::store::project_admin::note_share::desk::chat_steering::Pin<'p>, Invalid>
    {
        let admissions = access
            .people()
            .iter()
            .map(|id| {
                let (person, _) = self.registry.admission(self.owner.gateway, *id)?;
                if person.role == Role::Guest {
                    return Err(Invalid);
                }
                Ok(person.admission)
            })
            .collect::<Result<Vec<_>, _>>()?;
        access.pin(&admissions, sender)
    }
    pub(super) fn author_row(&self) -> Result<&str, Invalid> {
        self.participant
            .as_ref()
            .map(|seat| seat.binding.row.as_str())
            .ok_or(Invalid)
    }
    pub(super) fn admissions(&self, human: IdentityId) -> Result<SeatPins, Invalid> {
        let resolved;
        let participant = if human == self.actor {
            self.participant.as_ref().ok_or(Invalid)?
        } else {
            resolved = self.seat(self.registry, human)?;
            &resolved
        };
        Ok(self.pins(participant))
    }
    /// Maintenance may discard a known invalid pin, not a failed lookup.
    pub(super) fn stale(&self, human: IdentityId, saved: SeatPins) -> Result<bool, Invalid> {
        let gateway = self.owner.gateway;
        let (person, _) = self.registry.admission(gateway, human)?;
        if person.admission != saved.participant {
            return Ok(true);
        }
        let row = self.sessions.members.owner(gateway, human)?;
        let seat = self
            .registry
            .verified_seat(self.sessions.store, gateway, human, row)?;
        Ok(seat.is_none_or(|seat| self.pins(&seat) != saved))
    }
    fn pins(&self, participant: &Seat) -> SeatPins {
        SeatPins {
            participant: participant.person.admission,
            bindings: Sha256::new()
                .chain_update(b"vis:steering-admissions\0")
                .chain_update(self.root.get().map_or([0; 32], |root| root.stamp))
                .chain_update(self.leader.stamp())
                .chain_update(participant.stamp())
                .finalize(),
        }
    }
}
