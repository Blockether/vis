//! One activated gateway: its owner, people and devices. The host builds it from
//! protected state at startup. Nothing here runs in an ordinary installation.
pub(crate) mod council;
pub(crate) mod devices;
mod folders;
pub(crate) mod people;
pub(crate) mod personal;
pub(crate) mod projects;
pub(crate) mod seats;
use super::{
    History, IdentityId, Invalid, Journal, Kind,
    authority::Authority,
    credentials::{Credential, Exchange},
    enrollment::{Enrollment, Parties, Target},
    roster::{Histories, Roster, browser},
};
use crate::identity_files::bootstrap::{
    AdmissionAnchor, CredentialAnchor, Evidence, verify_genesis,
};
use std::{
    collections::VecDeque,
    fs,
    os::unix::fs::DirBuilderExt,
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_codec::etag::sha256_hex;
use vis_crypto::genesis::{
    Genesis,
    history::{Head, Record},
};
use vis_store_sqlite::{
    admission::{Ledger, Scope},
    credentials::Credentials,
};
use zeroize::Zeroizing;

/// The protected installation record. Every call reads the live state.
pub(crate) trait Installation {
    fn allows_native_device_offer(&self) -> bool {
        false
    }
    fn pinned_gateway(&self, _home: &Path) -> Result<IdentityId, Invalid> {
        Err(Invalid)
    }
    fn folders(
        &self,
        _target: Target,
    ) -> Result<
        (
            crate::client_proof::authority::picker::Access,
            std::fs::File,
        ),
        Invalid,
    > {
        Err(Invalid)
    }
    fn seed_owner(&self, _gateway: IdentityId, _main: &Path) -> Result<(), Invalid> {
        Ok(())
    }
    fn gateway(&self) -> Result<Genesis, Invalid>;
    fn owner(&self) -> Result<Option<[u8; 32]>, Invalid>;
    /// Only a comparison. It never consumes the invitation.
    fn invited(&self, secret: &[u8; 32]) -> Result<(), Invalid>;
    fn claim(
        &self,
        secret: &[u8; 32],
        human: &History,
        journal: &impl Journal,
        proof: &[u8],
    ) -> Result<(), Invalid>;
}

/// Accepts only identities that never rotated a key.
struct Original;
impl Journal for Original {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        *id.as_bytes() == seal
    }
    fn append(&mut self, _: IdentityId, _: Head, _: Head, _: &Record) -> bool {
        false
    }
}

fn original(genesis: Genesis) -> Result<History, Invalid> {
    History::restore(genesis, [], &Original)
}

pub(crate) struct State {
    /// Shared with the store thread, which checks every project request again.
    pub authority: Arc<Authority<Roster>>,
    pub people: Histories,
    pub ledger: Ledger,
    pub evidence: Evidence,
    /// Holds one private directory per person.
    personal: PathBuf,
}

impl State {
    fn target(&self, client: &[u8; 32]) -> Result<Target, Invalid> {
        self.authority.approved(self.people.client(client)?)
    }
}

impl<I: Installation> Site<I> {
    pub(super) fn drop_challenges(&mut self, human: IdentityId) {
        self.logins.retain(|login| login.target.human != human);
    }

    /// Drain earlier operations and prune saved rights while the person is absent.
    fn ready_to_admit(&self, human: IdentityId) -> Result<(), Invalid> {
        if self.removing.lock().contains(&human) || Arc::strong_count(&self.outstanding) != 1 {
            return Err(Invalid);
        }
        if let Some(projects) = &self.projects {
            self.open_shares()?;
            projects.clean_for_return()?;
            if projects.shares().iter().any(|(id, _)| *id == human) {
                return Err(Invalid);
            }
            self.council()?.cleared(human)?;
        }
        Ok(())
    }
}

struct Pending {
    /// Known only to the browser that proved the secret.
    attempt: [u8; 32],
    secret: Zeroizing<[u8; 32]>,
    enrollment: Enrollment,
    human: History,
    client: History,
    evidence: [Vec<u8>; 2],
}

pub(crate) struct Site<I> {
    pub(super) installation: I,
    /// Fixed for the installation. Anonymous calls must not open the vault.
    gateway: IdentityId,
    pub(super) root: PathBuf,
    pending: Option<Pending>,
    pub(super) state: Option<State>,
    logins: VecDeque<Login>,
    desk: Option<people::Desk>,
    device: Option<devices::Desk>,
    /// Present once the main store is open.
    pub(super) projects: Option<projects::Projects>,
    pub(super) council: Option<council::Council>,
    pub(super) seats: Option<seats::Seats>,
    /// Set by the host: stops the work of a removed person.
    pub(super) end_work: Option<seats::EndWork>,
    /// A return cannot race an operation admitted under the previous membership.
    pub(super) outstanding: Arc<()>,
    pub(super) removing: Arc<vis_codec::lock::Lock<std::collections::HashSet<IdentityId>>>,
    pub(super) addresses: Vec<String>,
}

/// One unfinished login. It grants nothing and expires with its challenge.
struct Login {
    id: [u8; 32],
    target: Target,
    exchange: Exchange,
}

/// Anyone can start a login, so the oldest attempts make room.
const LOGINS: usize = 64;

const LEDGER: &str = "admission";
const LOGIN: &str = "login";
const LEDGER_ANCHOR: &str = "admission-anchor";
const LOGIN_ANCHOR: &str = "login-anchor";
const PEOPLE: &str = "people";
const PERSONAL: &str = "personal";

fn directory(path: &Path) -> Result<(), Invalid> {
    fs::DirBuilder::new()
        .mode(0o700)
        .create(path)
        .map_err(|_| Invalid)
}

impl<I: Installation> Site<I> {
    /// `root` is private to the host and outside the gateway data home. An
    /// assigned owner without complete state is an error, never a new start.
    pub(crate) fn open(installation: I, root: &Path) -> Result<Self, Invalid> {
        let gateway = installation.gateway()?.id();
        let mut site = Self {
            installation,
            gateway,
            root: root.into(),
            pending: None,
            state: None,
            logins: VecDeque::new(),
            desk: None,
            device: None,
            projects: None,
            council: None,
            seats: None,
            end_work: None,
            outstanding: Arc::new(()),
            removing: Default::default(),
            addresses: Vec::new(),
        };
        if let Some(owner) = site.installation.owner()? {
            let (roster, people, ledger, db, evidence) = site.read(&owner)?;
            site.state = Some(State {
                authority: Arc::new(Authority::new(db, roster)),
                people,
                ledger,
                evidence,
                personal: site.personal_area(&owner)?,
            });
        }
        Ok(site)
    }

    #[cfg(test)]
    pub(crate) fn state(&mut self) -> Result<&mut State, Invalid> {
        self.state.as_mut().ok_or(Invalid)
    }

    pub(crate) fn require_device(&self, target: Target) -> Result<(), Invalid> {
        let current = self
            .state
            .as_ref()
            .ok_or(Invalid)?
            .target(target.client.as_bytes())?;
        (current == target).then_some(()).ok_or(Invalid)
    }

    pub(crate) fn gateway(&self) -> IdentityId {
        self.gateway
    }

    pub(crate) fn claimed(&self) -> bool {
        self.state.is_some()
    }

    /// Returns the attempt and the document that the approved device signs.
    pub(crate) fn begin_login(
        &mut self,
        client: &[u8; 32],
    ) -> Result<([u8; 32], Vec<u8>), Invalid> {
        self.login_challenge(client, None)
    }

    /// Renewal accepts a ticket past its access deadline without granting access.
    pub(crate) fn login_challenge(
        &mut self,
        client: &[u8; 32],
        ticket: Option<&[u8; 64]>,
    ) -> Result<([u8; 32], Vec<u8>), Invalid> {
        let state = self.state.as_ref().ok_or(Invalid)?;
        let target = state.target(client)?;
        let parties = state.people.parties(target)?;
        let previous = ticket
            .map(|key| state.authority.resume(target, &parties, key))
            .transpose()?;
        let exchange = state.authority.issue(target, &parties, previous.as_ref())?;
        let document = exchange.document()?.to_vec();
        let mut id = [0; 32];
        getrandom::fill(&mut id).map_err(|_| Invalid)?;
        if self.logins.len() == LOGINS {
            self.logins.pop_front();
        }
        self.logins.push_back(Login {
            id,
            target,
            exchange,
        });
        Ok((id, document))
    }

    /// Consumes the attempt on every path.
    pub(crate) fn finish_login(
        &mut self,
        id: &[u8; 32],
        proof: &[u8],
    ) -> Result<Credential, Invalid> {
        let at = self
            .logins
            .iter()
            .position(|l| l.id == *id)
            .ok_or(Invalid)?;
        let login = self.logins.remove(at).ok_or(Invalid)?;
        let state = self.state.as_ref().ok_or(Invalid)?;
        let parties = state.people.parties(login.target)?;
        state
            .authority
            .finish(login.exchange, login.target, &parties, proof)
    }

    /// Check one request. The ticket names no person: the device decides.
    pub(crate) fn resume(
        &self,
        client: &[u8; 32],
        ticket: &[u8; 64],
    ) -> Result<(&State, Target, Credential), Invalid> {
        let (state, target, credential) = self.resume_ticket(client, ticket)?;
        state
            .authority
            .interactive(&credential, target, &state.people.parties(target)?, |_| ())?;
        Ok((state, target, credential))
    }

    /// Check the current ticket through its renewal deadline, without granting access.
    pub(super) fn resume_ticket(
        &self,
        client: &[u8; 32],
        ticket: &[u8; 64],
    ) -> Result<(&State, Target, Credential), Invalid> {
        let state = self.state.as_ref().ok_or(Invalid)?;
        let target = state.target(client)?;
        let credential = state
            .authority
            .resume(target, &state.people.parties(target)?, ticket)?;
        Ok((state, target, credential))
    }

    // Named by the owner, so state prepared for a failed claim is never read.
    /// The projects of members. No agent starts there under the settings of the owner.
    fn personal_area(&self, owner: &[u8; 32]) -> Result<PathBuf, Invalid> {
        let area = self.directory(owner).join(PERSONAL);
        crate::host::runtime::member::reserve(&area).map_err(|_| Invalid)?;
        Ok(area)
    }

    fn directory(&self, owner: &[u8; 32]) -> PathBuf {
        self.root.join(format!("owner-{}", sha256_hex(owner)))
    }

    fn read(
        &self,
        owner: &[u8; 32],
    ) -> Result<(Roster, Histories, Ledger, Credentials, Evidence), Invalid> {
        let dir = self.directory(owner);
        let gateway = original(self.installation.gateway()?)?;
        let evidence = Evidence::open(&dir.join(PEOPLE)).map_err(|_| Invalid)?;
        let human = original(evidence.load(Kind::Human, owner).map_err(|_| Invalid)?)?;
        let id = gateway.id();
        let scope = Scope {
            gateway: *id.as_bytes(),
            owner: *owner,
        };
        let anchor = AdmissionAnchor::open(&dir.join(LEDGER_ANCHOR), id).map_err(|_| Invalid)?;
        let ledger = Ledger::open(&dir.join(LEDGER), scope, anchor).map_err(|_| Invalid)?;
        let anchor = CredentialAnchor::open(&dir.join(LOGIN_ANCHOR), id).map_err(|_| Invalid)?;
        let db = Credentials::open(&dir.join(LOGIN), anchor).map_err(|_| Invalid)?;
        let (roster, people) = Roster::restore(gateway, human, &evidence, &ledger, &db)?;
        Ok((roster, people, ledger, db, evidence))
    }

    /// Returns the document that both new keys sign. A wrong secret changes
    /// nothing, so it cannot displace the attempt of the invited person.
    pub(crate) fn begin_claim(
        &mut self,
        secret: Zeroizing<[u8; 32]>,
        evidence: [Vec<u8>; 2],
        nonce: [u8; 32],
    ) -> Result<([u8; 32], Vec<u8>), Invalid> {
        if self.state.is_some() || self.installation.owner()?.is_some() {
            return Err(Invalid);
        }
        self.installation.invited(&secret)?;
        let gateway = original(self.installation.gateway()?)?;
        let read = |kind, bytes: &[u8]| original(verify_genesis(kind, bytes).map_err(|_| Invalid)?);
        let human = read(Kind::Human, &evidence[0])?;
        let client = read(Kind::Client, &evidence[1])?;
        let p = Parties {
            gateway: &gateway,
            human: &human,
            client: &client,
        };
        let registry = Roster::new(&gateway, &human)?;
        let enrollment = Enrollment::issue(browser(&p), nonce, &p, &registry)?;
        let document = enrollment.document()?.to_vec();
        let mut attempt = [0; 32];
        getrandom::fill(&mut attempt).map_err(|_| Invalid)?;
        self.pending = Some(Pending {
            attempt,
            secret,
            enrollment,
            human,
            client,
            evidence,
        });
        Ok((attempt, document))
    }

    /// Prepare all state first. The installation record commits last, so a
    /// crash leaves either no owner or an owner with one working device.
    pub(crate) fn finish_claim(
        &mut self,
        attempt: &[u8; 32],
        owner: &[u8],
        human: &[u8],
        client: &[u8],
    ) -> Result<(), Invalid> {
        // A stranger can neither consume the claim nor make it touch the disk.
        if !self.pending.as_ref().is_some_and(|p| p.attempt == *attempt) {
            return Err(Invalid);
        }
        let pending = self.pending.take().ok_or(Invalid)?;
        if self.state.is_some() || self.installation.owner()?.is_some() {
            return Err(Invalid);
        }
        let id = pending.human.id();
        self.prepare(id, &pending.evidence)?;
        let gateway = original(self.installation.gateway()?)?;
        let (mut roster, mut people, ledger, mut db, evidence) = self.read(id.as_bytes())?;
        let p = Parties {
            gateway: &gateway,
            human: &pending.human,
            client: &pending.client,
        };
        roster.enroll_owner(pending.enrollment, &p, &mut db, [human, client])?;
        let personal = self.personal_area(id.as_bytes())?;
        self.installation
            .claim(&pending.secret, &pending.human, &Original, owner)?;
        people.insert(pending.human, pending.client);
        self.state = Some(State {
            authority: Arc::new(Authority::new(db, roster)),
            people,
            ledger,
            evidence,
            personal,
        });
        // The claim is already durable. A failed seed is retried at startup.
        if let Some(seats) = &self.seats
            && self.seed_owner(seats).is_err()
        {
            eprintln!("Owner Personal setup failed. Check owner_projects before restarting.");
        }
        Ok(())
    }

    // Only while the installation has no owner. Leftovers of a failed attempt
    // were never in use, so they can go.
    fn prepare(&self, owner: IdentityId, evidence: &[Vec<u8>; 2]) -> Result<(), Invalid> {
        let gateway = self.installation.gateway()?.id();
        let dir = self.directory(owner.as_bytes());
        match fs::remove_dir_all(&dir) {
            Ok(()) => (),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => (),
            Err(_) => return Err(Invalid),
        }
        directory(&dir)?;
        for name in [LEDGER, LOGIN, LEDGER_ANCHOR, LOGIN_ANCHOR, PEOPLE, PERSONAL] {
            directory(&dir.join(name))?;
        }
        AdmissionAnchor::provision(&dir.join(LEDGER_ANCHOR), gateway, owner)
            .map_err(|_| Invalid)?;
        CredentialAnchor::provision(&dir.join(LOGIN_ANCHOR), gateway).map_err(|_| Invalid)?;
        let people = Evidence::open(&dir.join(PEOPLE)).map_err(|_| Invalid)?;
        for (kind, bytes) in [Kind::Human, Kind::Client].into_iter().zip(evidence) {
            people.save(kind, bytes).map_err(|_| Invalid)?;
        }
        for path in [&dir, &self.root] {
            fs::File::open(path)
                .and_then(|dir| dir.sync_all())
                .map_err(|_| Invalid)?;
        }
        Ok(())
    }
}
