//! Offline, host-only owner device management for a committed LOCAL store.
//! No pairing request is a login, and nothing here can claim ownership.
use super::{
    ActivationHost, AdmissionAnchor, Conflict, Corrupt, Custodian, Evidence, Installation,
    LocalFiles, Locked, Slot, Startup, StoreError, pair, verify_genesis,
};
use crate::client_proof::{
    credentials::{self, Approved},
    enrollment::{ClientPurpose, Enrollment, Parties, Surface, Target},
    roster::{Histories, Roster},
    site::{self, Site},
};
use std::{
    fs::{DirBuilder, File},
    os::unix::fs::{DirBuilderExt, MetadataExt},
    path::{Path, PathBuf},
    time::{Duration, Instant},
};
use vis_codec::etag::sha256_hex;
use vis_crypto::{
    IdentityId,
    genesis::{
        Genesis, Kind,
        history::{Head, History, Journal, Record},
    },
    jws::{Context, Invalid, Purpose},
};
use vis_gateway_core::ports::identity::{IdentityFiles, IdentitySecrets};
use vis_store_sqlite::{
    admission::{Ledger, Scope},
    credentials::Credentials,
};

// The same owner directory and ledger layout as Site. The local host prepares
// it before activation, without Site's remote claim path or a browser login.
const ADMISSION: &str = "admission";
const LOGIN: &str = "login";
const ADMISSION_ANCHOR: &str = "admission-anchor";
const LOGIN_ANCHOR: &str = "login-anchor";
const PEOPLE: &str = "people";
const PERSONAL: &str = "personal";
const LEDGER_FILE: &str = "admission.sqlite";
const CREDENTIAL_FILE: &str = "client-credentials.sqlite";

fn owner_dir(root: &Path, owner: IdentityId) -> PathBuf {
    root.join(format!("owner-{}", sha256_hex(owner.as_bytes())))
}

fn sync(path: &Path) -> Result<(), StoreError> {
    File::open(path)
        .and_then(|dir| dir.sync_all())
        .map_err(|_| StoreError::Unreadable)
}

fn private_directory(path: &Path) -> Result<(), StoreError> {
    DirBuilder::new()
        .mode(0o700)
        .create(path)
        .map_err(|_| Conflict)
}

fn existing_database(path: &Path) -> Result<(), StoreError> {
    let info = path.symlink_metadata().map_err(|_| Corrupt)?;
    if !info.is_file() || info.nlink() != 1 || info.len() == 0 {
        return Err(Corrupt);
    }
    Ok(())
}

fn scope(installation: Installation) -> Result<Scope, StoreError> {
    Ok(Scope {
        gateway: *installation.gateway.as_bytes(),
        owner: *installation.owner.ok_or(Conflict)?.as_bytes(),
    })
}

// Bootstrap's original-format slot contains signing seeds plus public genesis
// evidence. Restore the human evidence without returning the seed or a signer.
fn authenticated_human<T>(
    slot: &Slot<'_>,
    installation: Installation,
    use_record: impl FnOnce(&[u8], IdentityId, &[u8]) -> Result<T, StoreError>,
) -> Result<T, StoreError> {
    slot.check(Custodian::Human)?;
    let pin = installation.protection.owner.ok_or(Conflict)?;
    let owner = installation.owner.ok_or(Conflict)?;
    let record = slot.files.load()?.ok_or(Corrupt)?;
    let handle = slot.secrets.lookup()?.ok_or(Locked)?;
    let clear = handle.unlock(&record)?;
    let content = clear
        .expose()
        .strip_prefix(handle.commitment(&pin).as_ref())
        .ok_or(Conflict)?;
    let (seed, public) = content.split_at_checked(64).ok_or(Corrupt)?;
    use_record(seed, owner, public)
}

fn human_evidence(slot: &Slot<'_>, installation: Installation) -> Result<Vec<u8>, StoreError> {
    authenticated_human(slot, installation, |seed, owner, public| {
        signed_evidence(Kind::Human, seed, owner, public)
    })
}

fn signed_evidence(
    kind: Kind,
    seed: &[u8],
    owner: IdentityId,
    public: &[u8],
) -> Result<Vec<u8>, StoreError> {
    let (body, recovery): (Vec<u8>, Vec<u8>) =
        serde_json::from_slice(public).map_err(|_| Corrupt)?;
    let proof = pair(seed)?
        .sign(
            Context {
                signer: owner,
                epoch: 0,
                purpose: Purpose::Genesis,
            },
            &body,
        )
        .map_err(|_| Corrupt)?;
    let text = |bytes| String::from_utf8(bytes).map_err(|_| Corrupt);
    let evidence = vis_codec::json::to_vec(&[text(body)?, text(proof)?, text(recovery)?])
        .map_err(|_| Corrupt)?;
    if verify_genesis(kind, &evidence)?.id() != owner {
        return Err(Conflict);
    }
    Ok(evidence)
}

/// A fresh installation's own interactive Native device. Not an enrollment input.
pub(in crate::identity_files) struct CliKey {
    pub(in crate::identity_files) target: Target,
    pub(in crate::identity_files) keys: vis_crypto::jws::SigningPair,
    pub(in crate::identity_files) evidence: Vec<u8>,
}

impl CliKey {
    pub(in crate::identity_files) fn generate() -> Result<zeroize::Zeroizing<Vec<u8>>, StoreError> {
        super::generate(Kind::Client, &[]).map(zeroize::Zeroizing::new)
    }

    pub(in crate::identity_files) fn load(
        installation: Installation,
        clear: &[u8],
    ) -> Result<Self, StoreError> {
        let client = super::verify(Kind::Client, clear)?.id();
        let (seed, public) = clear.split_at_checked(64).ok_or(Corrupt)?;
        let target = Target {
            gateway: installation.gateway,
            human: installation.owner.ok_or(Conflict)?,
            client,
            surface: Surface::Native,
            client_purpose: ClientPurpose::Interactive,
        };
        Ok(Self {
            target,
            keys: pair(seed)?,
            evidence: signed_evidence(Kind::Client, seed, client, public)?,
        })
    }

    fn enroll(self, devices: &mut LocalDevices<'_>) -> Result<(), StoreError> {
        let mut nonce = [0; 32];
        getrandom::fill(&mut nonce).map_err(|_| StoreError::EntropyUnavailable)?;
        let doc = devices.begin_on(self.evidence, nonce, Surface::Native)?;
        let proof = self
            .keys
            .sign(
                Context {
                    signer: self.target.client,
                    epoch: 0,
                    purpose: Purpose::ClientProof,
                },
                doc,
            )
            .map_err(|_| Conflict)?;
        // ACTIVATE authorized only this freshly generated device. External requests
        // still require an independent interactive digest confirmation.
        devices.finish_authorized(&proof, |target, _| {
            (target == self.target && target.surface == Surface::Native)
                .then_some(())
                .ok_or(Conflict)
        })?;
        Ok(())
    }
}

impl Startup<'_> {
    fn device_root(&self, root: &Path) -> Result<LocalFiles, StoreError> {
        let open = LocalFiles::open(root, Custodian::Gateway)?;
        let identity = |file: &File| {
            file.metadata()
                .map(|m| (m.dev(), m.ino()))
                .map_err(|_| StoreError::Unreadable)
        };
        if identity(&open.dir)? != identity(&self.gateway.files.dir)? {
            return Err(Conflict);
        }
        Ok(open)
    }

    /// Call only from Fresh staging, while holding the installation locks.
    /// A partial or pre-existing directory is never repaired or adopted.
    pub(in crate::identity_files) fn prepare_local_devices(
        &self,
        root: &Path,
        pair: Installation,
        cli: CliKey,
    ) -> Result<(), StoreError> {
        let root_dir = self.device_root(root)?;
        let owner = pair.owner.ok_or(Conflict)?;
        let evidence = human_evidence(self.local.as_ref().ok_or(Conflict)?, pair)?;
        let dir = owner_dir(root, owner);
        private_directory(&dir)?;
        for name in [
            ADMISSION,
            LOGIN,
            ADMISSION_ANCHOR,
            LOGIN_ANCHOR,
            PEOPLE,
            PERSONAL,
        ] {
            private_directory(&dir.join(name))?;
        }
        AdmissionAnchor::provision(&dir.join(ADMISSION_ANCHOR), pair.gateway, owner)?;
        super::CredentialAnchor::provision(&dir.join(LOGIN_ANCHOR), pair.gateway)?;
        Evidence::open(&dir.join(PEOPLE))?.save(Kind::Human, &evidence)?;
        self.device_registry(root, pair, &|| Ok(()), |devices| cli.enroll(devices))?;
        for name in [ADMISSION, LOGIN, PERSONAL] {
            sync(&dir.join(name))?;
        }
        sync(&dir)?;
        root_dir.sync_dir()
    }

    // Site and offline pairing must never recreate missing ledgers on restart.
    fn local_authority(
        &self,
        root: &Path,
        host: &impl ActivationHost,
    ) -> Result<(super::Activation, IdentityId), StoreError> {
        let _root = self.device_root(root)?;
        let activation = self.activated(self.home, host)?;
        let owner = activation.installation.owner.ok_or(Conflict)?;
        let dir = owner_dir(root, owner);
        LocalFiles::open(&dir, Custodian::Gateway)?;
        for name in [ADMISSION, LOGIN, PERSONAL] {
            LocalFiles::open(&dir.join(name), Custodian::Gateway)?;
        }
        existing_database(&dir.join(ADMISSION).join(LEDGER_FILE))?;
        existing_database(&dir.join(LOGIN).join(CREDENTIAL_FILE))?;
        Ok((activation, owner))
    }

    pub(crate) fn with_local_site<T>(
        &self,
        root: &Path,
        host: &impl ActivationHost,
        run: impl FnOnce(Site<LocalOwner<'_>>, &super::Activation) -> Result<T, StoreError>,
    ) -> Result<T, StoreError> {
        let (active, owner) = self.local_authority(root, host)?;
        let local = LocalOwner {
            home: self.home,
            slot: &self.gateway,
            human: self.local.as_ref().ok_or(Conflict)?,
            verify: &|| host.verify(&active),
            pair: active.installation,
            owner,
        };
        let site = Site::open(local, root).map_err(|_| Corrupt)?;
        if !site.claimed() || site.gateway() != active.installation.gateway {
            return Err(Conflict);
        }
        run(site, &active)
    }

    /// The caller holds the trusted Fresh home and host grant leases for the
    /// entire callback. `host` verifies the exact committed store and pins.
    pub(crate) fn with_local_devices<T>(
        &self,
        root: &Path,
        host: &impl ActivationHost,
        run: impl FnOnce(&mut LocalDevices<'_>) -> Result<T, StoreError>,
    ) -> Result<T, StoreError> {
        let (activation, _) = self.local_authority(root, host)?;
        self.device_registry(
            root,
            activation.installation,
            &|| host.verify(&activation),
            run,
        )
    }

    fn device_registry<T>(
        &self,
        root: &Path,
        installation: Installation,
        verify_store: &dyn Fn() -> Result<(), StoreError>,
        run: impl FnOnce(&mut LocalDevices<'_>) -> Result<T, StoreError>,
    ) -> Result<T, StoreError> {
        let owner = installation.owner.ok_or(Conflict)?;
        let slot = self.local.as_ref().ok_or(Conflict)?;
        let dir = owner_dir(root, owner);
        let gateway = self
            .gateway
            .genesis(Kind::Gateway, &installation.protection.gateway)?;
        if gateway.id() != installation.gateway {
            return Err(Conflict);
        }
        let evidence = Evidence::open(&dir.join(PEOPLE))?;
        let human = evidence.load(Kind::Human, owner.as_bytes())?;
        let admission = AdmissionAnchor::open(&dir.join(ADMISSION_ANCHOR), installation.gateway)?;
        let ledger = Ledger::open(&dir.join(ADMISSION), scope(installation)?, admission)
            .map_err(|_| Corrupt)?;
        let anchor = super::CredentialAnchor::open(&dir.join(LOGIN_ANCHOR), installation.gateway)?;
        let credentials = Credentials::open(&dir.join(LOGIN), anchor).map_err(|_| Corrupt)?;
        let (roster, histories) = Roster::restore(
            original(gateway)?,
            original(human)?,
            &evidence,
            &ledger,
            &credentials,
        )
        .map_err(|_| Corrupt)?;
        run(&mut LocalDevices {
            installation,
            slot,
            ledger,
            credentials,
            evidence,
            roster,
            histories,
            verify_store,
            pending: None,
            spent: false,
        })
    }
}

/// A committed LOCAL owner is fixed. No invitation or remote claim can set it.
pub(crate) struct LocalOwner<'a> {
    home: &'a Path,
    human: &'a Slot<'a>,
    verify: &'a dyn Fn() -> Result<(), StoreError>,
    slot: &'a Slot<'a>,
    pair: Installation,
    owner: IdentityId,
}

fn sign_device(
    slot: &Slot<'_>,
    installation: Installation,
    document: &[u8],
) -> Result<Vec<u8>, StoreError> {
    authenticated_human(slot, installation, |seed, owner, _| {
        pair(seed)?
            .sign(
                Context {
                    signer: owner,
                    epoch: 0,
                    purpose: Purpose::ClientEnrollment,
                },
                document,
            )
            .map_err(|_| Corrupt)
    })
}

impl LocalOwner<'_> {
    pub(crate) fn approve_browser(
        &self,
        target: Target,
        enrollment: &Enrollment,
    ) -> Result<Vec<u8>, Invalid> {
        if target.gateway != self.pair.gateway
            || target.human != self.owner
            || target.surface != Surface::Browser
            || target.client_purpose != ClientPurpose::Interactive
        {
            return Err(Invalid);
        }
        (self.verify)().map_err(|_| Invalid)?;
        sign_device(self.human, self.pair, enrollment.document()?).map_err(|_| Invalid)
    }
}

impl site::Installation for LocalOwner<'_> {
    fn pinned_gateway(&self, home: &Path) -> Result<IdentityId, Invalid> {
        if home != self.home {
            return Err(Invalid);
        }
        (self.verify)().map_err(|_| Invalid)?;
        Ok(self.pair.gateway)
    }

    fn gateway(&self) -> Result<Genesis, Invalid> {
        let genesis = self
            .slot
            .genesis(Kind::Gateway, &self.pair.protection.gateway)
            .map_err(|_| Invalid)?;
        if genesis.id() != self.pair.gateway {
            return Err(Invalid);
        }
        Ok(genesis)
    }

    fn owner(&self) -> Result<Option<[u8; 32]>, Invalid> {
        Ok(Some(*self.owner.as_bytes()))
    }

    fn invited(&self, _: &[u8; 32]) -> Result<(), Invalid> {
        Err(Invalid)
    }

    fn claim(&self, _: &[u8; 32], _: &History, _: &impl Journal, _: &[u8]) -> Result<(), Invalid> {
        Err(Invalid)
    }
}

struct Original;
impl Journal for Original {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        *id.as_bytes() == seal
    }
    fn append(&mut self, _: IdentityId, _: Head, _: Head, _: &Record) -> bool {
        false
    }
}

fn original(genesis: Genesis) -> Result<History, StoreError> {
    History::restore(genesis, [], &Original).map_err(|_| Corrupt)
}

struct Pending {
    enrollment: Enrollment,
    evidence: Vec<u8>,
    target: Target,
    client: History,
}

/// The host must display the action, the complete target, and the confirmation
/// on the controlling terminal and read an explicit operator response there.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DeviceAction {
    Enroll,
    Revoke,
}

#[derive(Debug)]
pub struct DeviceReview {
    pub action: DeviceAction,
    pub target: Target,
    /// For enrollment, SHA-256 of the exact signed document (hex). The new
    /// device can compute the same value independently. Never auto-echo this.
    pub confirmation: String,
}

/// Capability scoped to an authenticated Fresh store and exclusive anchored
/// authority. Make at most one durable change per call; reopen after failure.
pub struct LocalDevices<'a> {
    installation: Installation,
    slot: &'a Slot<'a>,
    ledger: Ledger,
    credentials: Credentials,
    evidence: Evidence,
    roster: Roster,
    histories: Histories,
    verify_store: &'a dyn Fn() -> Result<(), StoreError>,
    pending: Option<Pending>,
    spent: bool,
}

impl std::fmt::Debug for LocalDevices<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("LocalDevices(..)")
    }
}

impl LocalDevices<'_> {
    fn available(&self) -> Result<(), StoreError> {
        (!self.spent).then_some(()).ok_or(Conflict)
    }

    /// One in-memory attempt. The caller transports the exact document to
    /// the device for its existing ClientProof, not for human signing.
    pub fn begin(&mut self, evidence: Vec<u8>, nonce: [u8; 32]) -> Result<&[u8], StoreError> {
        self.begin_on(evidence, nonce, Surface::Browser)
    }

    pub(in crate::identity_files) fn begin_on(
        &mut self,
        evidence: Vec<u8>,
        nonce: [u8; 32],
        surface: Surface,
    ) -> Result<&[u8], StoreError> {
        self.available()?;
        self.pending = None;
        let client = original(verify_genesis(Kind::Client, &evidence)?)?;
        let target = Target {
            gateway: self.installation.gateway,
            human: self.installation.owner.ok_or(Conflict)?,
            client: client.id(),
            surface,
            client_purpose: ClientPurpose::Interactive,
        };
        if self
            .ledger
            .registrations()
            .map_err(|_| Corrupt)?
            .iter()
            .any(|(d, _)| d.client == *target.client.as_bytes())
        {
            return Err(Conflict);
        }
        let parties = Parties {
            gateway: self.histories.gateway(),
            human: self.histories.human(target.human).ok_or(Corrupt)?,
            client: &client,
        };
        let enrollment =
            Enrollment::issue(target, nonce, &parties, &self.roster).map_err(|_| Conflict)?;
        let pending = self.pending.insert(Pending {
            enrollment,
            evidence,
            target,
            client,
        });
        pending.enrollment.document().map_err(|_| Conflict)
    }

    /// Consume the attempt even on failure. Only the exact document shown to
    /// the operator is signed, and the proof is never returned to the caller.
    pub fn finish(&mut self, proof: &[u8]) -> Result<Target, StoreError> {
        self.finish_with(proof, DeviceReview::confirm)
    }

    #[cfg(test)]
    pub(in crate::identity_files) fn test_finish(
        &mut self,
        proof: &[u8],
        terminal: impl FnOnce(&DeviceReview) -> Result<String, StoreError>,
    ) -> Result<Target, StoreError> {
        self.finish_with(proof, terminal)
    }

    fn finish_with(
        &mut self,
        proof: &[u8],
        terminal: impl FnOnce(&DeviceReview) -> Result<String, StoreError>,
    ) -> Result<Target, StoreError> {
        self.finish_authorized(proof, |target, document| {
            confirm(
                terminal,
                DeviceReview {
                    action: DeviceAction::Enroll,
                    target,
                    confirmation: sha256_hex(document),
                },
            )
        })
    }

    fn finish_authorized(
        &mut self,
        proof: &[u8],
        authorize: impl FnOnce(Target, &[u8]) -> Result<(), StoreError>,
    ) -> Result<Target, StoreError> {
        self.available()?;
        let Pending {
            enrollment,
            evidence,
            target,
            client,
        } = self.pending.take().ok_or(Conflict)?;
        let document = enrollment.document().map_err(|_| Conflict)?;
        let (epoch, keys) = client.active(&self.roster).ok_or(Conflict)?;
        keys.verify(
            Context {
                signer: target.client,
                epoch,
                purpose: Purpose::ClientProof,
            },
            document,
            proof,
        )
        .map_err(|_| Conflict)?;
        authorize(target, document)?;
        (self.verify_store)()?;
        let human = self.histories.human(target.human).ok_or(Corrupt)?;
        let (epoch, _) = human.active(&self.roster).ok_or(Conflict)?;
        if epoch != 0 {
            return Err(Conflict);
        }
        let approval = sign_device(self.slot, self.installation, document)?;
        // Unreferenced evidence grants nothing, even on a failed credential
        // write. No retry through a possibly advanced in-memory authority.
        self.spent = true;
        self.evidence.save(Kind::Client, &evidence)?;
        let parties = Parties {
            gateway: self.histories.gateway(),
            human,
            client: &client,
        };
        self.roster
            .enroll_owner_on(
                target.surface,
                enrollment,
                &parties,
                &mut self.credentials,
                [&approval, proof],
            )
            .map_err(|_| Conflict)
    }

    /// Only live devices of this pinned owner, in the anchored store's order.
    pub fn owner_devices(&self) -> Result<Vec<IdentityId>, StoreError> {
        self.available()?;
        let owner = self.installation.owner.ok_or(Conflict)?;
        let devices = self
            .credentials
            .clients(*self.installation.gateway.as_bytes())
            .map_err(|_| Corrupt)?;
        Ok(devices
            .iter()
            .filter_map(|row| {
                let id = self.histories.client(&row.client).ok()?;
                let target = self.roster.approved(id).ok()?;
                (target.human == owner).then_some(id)
            })
            .collect())
    }

    /// Revoke exactly this live owner device through the anchored credential
    /// authority. The tombstone also reserves its keys across restarts.
    pub fn revoke(&mut self, client: IdentityId) -> Result<(), StoreError> {
        self.revoke_with(client, DeviceReview::confirm)
    }

    #[cfg(test)]
    pub(in crate::identity_files) fn test_revoke(
        &mut self,
        client: IdentityId,
        terminal: impl FnOnce(&DeviceReview) -> Result<String, StoreError>,
    ) -> Result<(), StoreError> {
        self.revoke_with(client, terminal)
    }

    fn revoke_with(
        &mut self,
        client: IdentityId,
        terminal: impl FnOnce(&DeviceReview) -> Result<String, StoreError>,
    ) -> Result<(), StoreError> {
        self.available()?;
        self.pending = None;
        let target = self.roster.approved(client).map_err(|_| Conflict)?;
        if target.gateway != self.installation.gateway
            || Some(target.human) != self.installation.owner
        {
            return Err(Conflict);
        }
        let commenced = Instant::now();
        let mut nonce = [0; 32];
        getrandom::fill(&mut nonce).map_err(|_| StoreError::EntropyUnavailable)?;
        let bytes = vis_codec::json::to_vec(&(
            "vis:local-device-revocation",
            target.gateway.as_bytes(),
            target.human.as_bytes(),
            target.client.as_bytes(),
            nonce,
        ))
        .map_err(|_| Corrupt)?;
        confirm(
            terminal,
            DeviceReview {
                action: DeviceAction::Revoke,
                target,
                confirmation: sha256_hex(&bytes),
            },
        )?;
        (self.verify_store)()?;
        if commenced.elapsed() >= Duration::from_secs(60) {
            return Err(Conflict);
        }
        self.spent = true;
        let record = credentials::client(target).map_err(|_| Conflict)?;
        self.credentials.revoke(record).map_err(|_| Conflict)
    }
}

fn confirm(
    terminal: impl FnOnce(&DeviceReview) -> Result<String, StoreError>,
    review: DeviceReview,
) -> Result<(), StoreError> {
    (terminal(&review)? == review.confirmation)
        .then_some(())
        .ok_or(Conflict)
}
