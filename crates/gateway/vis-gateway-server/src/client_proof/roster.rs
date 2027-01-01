//! Live host roster, rebuilt from the anchored ledgers on every start. The
//! ledgers decide. This index adds no person, device or role of its own.
//! Key rotation is not supported here and always denies.
use super::{
    History, IdentityId, Invalid, Journal, Kind,
    authority::Membership,
    credentials::{self, Approved},
    enrollment::{ClientPurpose, Enrollment, Parties, Registration, Registry, Surface, Target},
    invitation::{
        PairingRegistry,
        admission::{ApprovalKind, Choice, Policy, Review, restore_browser},
    },
};
use crate::identity_files::bootstrap::Evidence;
use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};
use vis_crypto::genesis::history::{Head, Record};
use vis_gateway_core::membership::Role;
use vis_store_sqlite::{
    admission::{Decision, Ledger, Outcome},
    credentials::Credentials,
};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Person {
    pub role: Role,
    /// Distinct for every admission. The owner has the empty one.
    pub admission: [u8; 32],
}

#[derive(Debug)]
pub struct Roster {
    gateway: IdentityId,
    owner: IdentityId,
    people: HashMap<IdentityId, Person>,
    clients: Vec<Registration>,
    /// Original admission pair, retained even after removal.
    admitted_pairs: HashMap<IdentityId, IdentityId>,
    returns: HashSet<IdentityId>,
    /// Never released, also after removal.
    keys: HashMap<[u8; 32], IdentityId>,
    /// Removed devices of the owner. Nobody can enroll one again.
    retired: HashSet<IdentityId>,
}

/// Verified histories for callers of the authority. Not a grant.
#[derive(Clone, Debug)]
pub struct Histories {
    gateway: Arc<History>,
    humans: HashMap<IdentityId, Arc<History>>,
    clients: HashMap<IdentityId, Arc<History>>,
}

impl Histories {
    pub fn parties(&self, target: Target) -> Result<Parties<'_>, Invalid> {
        Ok(Parties {
            gateway: &self.gateway,
            human: self.humans.get(&target.human).ok_or(Invalid)?,
            client: self.clients.get(&target.client).ok_or(Invalid)?,
        })
    }

    pub fn gateway(&self) -> &History {
        &self.gateway
    }

    pub fn human(&self, id: IdentityId) -> Option<&History> {
        self.humans.get(&id).map(Arc::as_ref)
    }

    pub fn client(&self, id: &[u8; 32]) -> Result<IdentityId, Invalid> {
        self.clients
            .keys()
            .find(|known| known.as_bytes() == id)
            .copied()
            .ok_or(Invalid)
    }

    pub fn insert(&mut self, human: History, client: History) {
        self.humans.insert(human.id(), Arc::new(human));
        self.clients.insert(client.id(), Arc::new(client));
    }
}

pub(super) fn browser(p: &Parties<'_>) -> Target {
    Target {
        gateway: p.gateway.id(),
        human: p.human.id(),
        client: p.client.id(),
        surface: Surface::Browser,
        client_purpose: ClientPurpose::Interactive,
    }
}

impl Roster {
    pub(super) fn new(gateway: &History, owner: &History) -> Result<Self, Invalid> {
        if gateway.kind() != Kind::Gateway || owner.kind() != Kind::Human {
            return Err(Invalid);
        }
        let mut roster = Self {
            gateway: gateway.id(),
            owner: owner.id(),
            people: HashMap::new(),
            clients: Vec::new(),
            admitted_pairs: HashMap::new(),
            returns: HashSet::new(),
            keys: HashMap::new(),
            retired: HashSet::new(),
        };
        roster.reserve(gateway)?;
        roster.reserve(owner)?;
        roster.people.insert(
            owner.id(),
            Person {
                role: Role::Owner,
                admission: [0; 32],
            },
        );
        Ok(roster)
    }

    /// Any missing or conflicting record closes the whole roster. A removed
    /// person keeps the keys reserved. A device without a live approval stays out.
    pub fn restore(
        gateway: History,
        owner: History,
        evidence: &Evidence,
        ledger: &Ledger,
        db: &Credentials,
    ) -> Result<(Self, Histories), Invalid> {
        let mut roster = Self::new(&gateway, &owner)?;
        let mut all = Histories {
            gateway: Arc::new(gateway),
            humans: HashMap::from([(owner.id(), Arc::new(owner))]),
            clients: HashMap::new(),
        };
        let decisions = ledger.registrations().map_err(|_| Invalid)?;
        let clients = db
            .clients(*roster.gateway.as_bytes())
            .map_err(|_| Invalid)?;
        for &saved in &clients {
            if decisions.iter().any(|(d, _)| d.client == saved.client) {
                continue;
            }
            // Only the owner has devices without an admission decision.
            let client = evidence
                .load(Kind::Client, &saved.client)
                .map_err(|_| Invalid)?;
            let client = History::restore(client, [], &roster)?;
            roster.reserve(&client)?;
            let id = client.id();
            all.clients.insert(id, Arc::new(client));
            let target = Target {
                gateway: roster.gateway,
                human: roster.owner,
                client: id,
                surface: Surface::Browser,
                client_purpose: ClientPurpose::Interactive,
            };
            // Match the exact anchored approval. Never infer the surface from a request.
            let target = [Surface::Browser, Surface::Native]
                .into_iter()
                .map(|surface| Target { surface, ..target })
                .find(|candidate| credentials::client(*candidate) == Ok(saved))
                .ok_or(Invalid)?;
            if db.generation(saved, None).is_err() {
                roster.retired.insert(id);
                continue;
            }
            let row = credentials::restore_approval(db, target, &all.parties(target)?, &roster)?;
            if db.client_head(saved).map_err(|_| Invalid)? != row.client_head {
                return Err(Invalid);
            }
            roster.insert(&row)?;
        }
        for (decision, pins) in &decisions {
            let load = |kind, id: &[u8; 32]| {
                let genesis = evidence.load(kind, id).map_err(|_| Invalid)?;
                History::restore(genesis, [], &roster)
            };
            let human = load(Kind::Human, &decision.human)?;
            let client = load(Kind::Client, &decision.client)?;
            roster.reserve(&human)?;
            roster.reserve(&client)?;
            for (key, id) in &pins.components {
                if roster.keys.get(key).map(IdentityId::as_bytes) != Some(id) {
                    return Err(Invalid);
                }
            }
            let id = human.id();
            let device = client.id();
            if *roster.admitted_pairs.entry(id).or_insert(device) != device {
                return Err(Invalid);
            }
            if db
                .removed(decision.scope.gateway, decision.human)
                .map_err(|_| Invalid)?
            {
                continue;
            }
            let p = Parties {
                gateway: &all.gateway,
                human: &human,
                client: &client,
            };
            let c = credentials::client(browser(&p))?;
            let Some(saved) = clients.iter().find(|saved| saved.client == c.client) else {
                // The approval never committed credentials. Keep reservations,
                // but require another owner approval before activating it.
                continue;
            };
            if *saved != c {
                return Err(Invalid);
            }
            let binding = db.readmission(c).map_err(|_| Invalid)?;
            let returning = decisions.iter().any(|(other, _)| {
                other.human == decision.human && other.invitation != decision.invitation
            });
            if (returning || binding.is_some()) && binding != Some(decision.invitation) {
                continue;
            }
            roster.enter(id, decision, returning)?;
            // A later device revocation closes the device, not the membership.
            if db.generation(c, None).is_ok() {
                let saved = restore_browser(decision, pins, db, &p, &roster)?;
                roster.insert_member_client(&saved)?;
            }
            all.insert(human, client);
        }
        Ok((roster, all))
    }

    fn reserve(&mut self, history: &History) -> Result<(), Invalid> {
        for key in history.key_fingerprints() {
            if *self.keys.entry(key).or_insert(history.id()) != history.id() {
                return Err(Invalid);
            }
        }
        Ok(())
    }

    fn enter(
        &mut self,
        human: IdentityId,
        decision: &Decision,
        returning: bool,
    ) -> Result<(), Invalid> {
        let role = match decision.outcome {
            Outcome::Member => Role::Member,
            Outcome::Guest => Role::Guest,
            Outcome::Declined => return Err(Invalid),
        };
        if *human.as_bytes() != decision.human || self.people.contains_key(&human) {
            return Err(Invalid);
        }
        self.people.insert(
            human,
            Person {
                role,
                admission: decision.invitation,
            },
        );
        if returning {
            self.returns.insert(human);
        }
        Ok(())
    }

    /// Index the pair as soon as the ledger commits, even if credentials never do.
    pub fn decide(
        &mut self,
        review: &Review,
        p: &Parties<'_>,
        ledger: &mut Ledger,
        choice: Choice,
    ) -> Result<(), Invalid> {
        review.decide(p, self, ledger, choice)?;
        if let Choice::Approve(prompt) = choice {
            self.reserve(p.human)?;
            self.reserve(p.client)?;
            self.admitted_pairs
                .insert(prompt.target.human, prompt.target.client);
        }
        Ok(())
    }

    /// Publish exactly this review. A repeat admission is not live until the
    /// credential transaction commits and clears the removal tombstone.
    pub fn accept(
        &mut self,
        review: &Review,
        p: &Parties<'_>,
        ledger: &Ledger,
        db: &mut Credentials,
    ) -> Result<Target, Invalid> {
        let target = browser(p);
        let (decision, record, kind) = review.provision_browser(ledger, db, p, self)?;
        self.insert(&record)?;
        self.enter(target.human, &decision, kind == ApprovalKind::Repeat)?;
        Ok(target)
    }

    /// The host has already bound this owner to the installation. Save the
    /// evidence of the device first. A failed commit leaves it without access.
    pub fn enroll_owner(
        &mut self,
        enrollment: Enrollment,
        p: &Parties<'_>,
        db: &mut Credentials,
        proofs: [&[u8]; 2],
    ) -> Result<Target, Invalid> {
        self.enroll_owner_on(Surface::Browser, enrollment, p, db, proofs)
    }

    pub(crate) fn enroll_owner_on(
        &mut self,
        surface: Surface,
        enrollment: Enrollment,
        p: &Parties<'_>,
        db: &mut Credentials,
        proofs: [&[u8]; 2],
    ) -> Result<Target, Invalid> {
        if !matches!(surface, Surface::Browser | Surface::Native) {
            return Err(Invalid);
        }
        let target = Target {
            surface,
            ..browser(p)
        };
        if target.human != self.owner {
            return Err(Invalid);
        }
        let [human, client] = proofs;
        enrollment.finish(target, p, self, human, client)?;
        let row = self.clients.last().ok_or(Invalid)?;
        if credentials::provision(db, row).is_err() {
            self.clients.pop();
            return Err(Invalid);
        }
        Ok(target)
    }

    /// The devices of the owner in a stable order.
    pub(super) fn devices(&self) -> Vec<Target> {
        let own = self.clients.iter().filter(|r| r.target.human == self.owner);
        let mut rows: Vec<_> = own.map(|r| r.target).collect();
        rows.sort_by_key(|target| *target.client.as_bytes());
        rows
    }

    /// End one device of the owner for good. Its keys stay reserved.
    pub(super) fn drop_device(
        &mut self,
        client: IdentityId,
        db: &mut Credentials,
    ) -> Result<(), Invalid> {
        let target = self.approved(client)?;
        if target.human != self.owner {
            return Err(Invalid);
        }
        db.revoke(credentials::client(target)?)
            .map_err(|_| Invalid)?;
        self.clients.retain(|r| r.target.client != client);
        self.retired.insert(client);
        Ok(())
    }

    /// Owner first, then a stable order.
    pub fn people(&self) -> Vec<(IdentityId, Role)> {
        let mut rows: Vec<_> = self.people.iter().map(|(id, p)| (*id, p.role)).collect();
        rows.sort_by_key(|(id, _)| (*id != self.owner, *id.as_bytes()));
        rows
    }

    #[cfg(test)]
    pub(crate) fn test_role(&mut self, id: IdentityId, role: Role) {
        self.people.get_mut(&id).unwrap().role = role;
    }

    /// Whether this admission followed a removal or an uncommitted approval.
    pub fn returning(&self, human: IdentityId) -> bool {
        self.returns.contains(&human)
    }

    pub fn person(&self, id: IdentityId) -> Result<Person, Invalid> {
        self.people.get(&id).copied().ok_or(Invalid)
    }
}

impl Journal for Roster {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        *id.as_bytes() == seal
    }
    fn append(&mut self, _: IdentityId, _: Head, _: Head, _: &Record) -> bool {
        false
    }
}

impl Registry for Roster {
    fn gateway(&self) -> IdentityId {
        self.gateway
    }
    fn registered(&self, client: IdentityId) -> Result<bool, Invalid> {
        Ok(
            self.retired.contains(&client)
                || self.clients.iter().any(|r| r.target.client == client),
        )
    }
    fn key_owner(&self, key: [u8; 32]) -> Result<Option<IdentityId>, Invalid> {
        Ok(self.keys.get(&key).copied())
    }
    fn insert(&mut self, r: &Registration) -> Result<(), Invalid> {
        let taken = |(key, id): (&[u8; 32], &IdentityId)| {
            self.keys.get(key).is_some_and(|prior| prior != id)
        };
        if self.registered(r.target.client)? || r.components.iter().any(taken) {
            return Err(Invalid);
        }
        self.keys.extend(&r.components);
        self.clients.push(Registration {
            components: r.components.clone(),
            ..*r
        });
        Ok(())
    }
}

impl PairingRegistry for Roster {
    fn require_member(&self, human: IdentityId) -> Result<(), Invalid> {
        self.person(human).map(|_| ())
    }
    fn insert_member_client(&mut self, record: &Registration) -> Result<(), Invalid> {
        self.require_member(record.target.human)?;
        self.insert(record)
    }
}

impl Policy for Roster {
    fn current_owner(&self) -> Result<IdentityId, Invalid> {
        Ok(self.owner)
    }
    fn active(&self, human: IdentityId) -> Result<bool, Invalid> {
        Ok(self.people.contains_key(&human))
    }
    fn may_return(&self, target: Target) -> bool {
        target.surface == Surface::Browser
            && !self.people.contains_key(&target.human)
            && self.admitted_pairs.get(&target.human) == Some(&target.client)
    }
}

impl Approved for Roster {
    fn approved(&self, client: IdentityId) -> Result<Target, Invalid> {
        let row = self
            .clients
            .iter()
            .find(|r| r.target.client == client)
            .ok_or(Invalid)?;
        self.require_member(row.target.human)?;
        Ok(row.target)
    }
}

impl Membership for Roster {
    fn forget(&mut self, person: IdentityId) {
        if person != self.owner {
            self.people.remove(&person);
            self.returns.remove(&person);
            self.clients.retain(|row| row.target.human != person);
        }
    }
    fn role(&self, person: IdentityId) -> Result<Role, Invalid> {
        self.person(person).map(|p| p.role)
    }
}
