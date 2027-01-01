//! Isolated Fresh-store checks for host-only device recovery.
#![cfg(test)]

mod http;
mod native;

use super::{Conflict, GROUP, LocalPassphrase, StoreError, terminal::Input};
use crate::{
    client_proof::tests::pair,
    identity_files::bootstrap::{Activation, DeviceAction, LocalDevices},
};
use std::{
    fs::{self, DirBuilder, File},
    io::Write,
    os::unix::fs::{DirBuilderExt, OpenOptionsExt},
    path::{Path, PathBuf},
};
use vis_codec::etag::sha256_hex;
use vis_crypto::{
    IdentityId,
    genesis::{Kind, body},
    jws::{Context, Purpose},
};
use zeroize::Zeroizing;

const PASSWORD: &[u8] = b"device recovery fixture passphrase";

#[derive(serde::Serialize)]
struct GrantFile<'a> {
    home: &'a Path,
    group: &'static str,
    installation: &'static str,
    allow_first_use: bool,
    mode: &'static str,
    owner: &'a Path,
    owner_projects: Option<PathBuf>,
}

struct Host {
    base: PathBuf,
    root: PathBuf,
    home: PathBuf,
    database: PathBuf,
}

impl Host {
    fn new() -> Self {
        Self::fixture(false)
    }
    fn fixture(projects: bool) -> Self {
        let base = if projects {
            // Leave room for the agent socket even when TMPDIR exceeds sun_path.
            let name = format!("vis-local-{:016x}", getrandom::u64().unwrap());
            let base = Path::new("/tmp").canonicalize().unwrap().join(name);
            DirBuilder::new().mode(0o700).create(&base).unwrap();
            base
        } else {
            crate::host::runtime::scratch::create("vis-local-device-")
                .unwrap()
                .1
        };
        Self::at(base, projects)
    }

    fn at(base: PathBuf, projects: bool) -> Self {
        let root = base.join("gateway");
        let home = base.join("home");
        let owner = base.join("human");
        for path in [&root, &home, &owner] {
            DirBuilder::new().mode(0o700).create(path).unwrap();
        }
        let grant = GrantFile {
            home: &home,
            group: GROUP,
            installation: "device-recovery-test",
            allow_first_use: true,
            mode: "local",
            owner: &owner,
            owner_projects: projects.then(|| {
                let p = base.join("projects");
                DirBuilder::new().mode(0o700).create(&p).unwrap();
                p
            }),
        };
        File::options()
            .write(true)
            .create_new(true)
            .mode(0o600)
            .open(root.join("host.json"))
            .unwrap()
            .write_all(&vis_codec::json::to_vec(&grant).unwrap())
            .unwrap();
        let database = home.join("store");
        Self {
            base,
            root,
            home,
            database,
        }
    }

    fn initialize(&self) -> Activation {
        let read = |input| {
            assert!(matches!(input, Input::Setup));
            Ok(Zeroizing::new(PASSWORD.to_vec()))
        };
        LocalPassphrase::new(&self.root, &self.home)
            .reading(&read)
            .initialize_store(&self.database, |_, _| Ok(()))
            .unwrap()
    }

    fn enroll(&self, client: &Client) {
        self.unlocked(|devices| {
            let doc = devices.begin(client.genesis.clone(), [4; 32])?.to_vec();
            devices.test_finish(&client.proof(&doc), |_| Ok(sha256_hex(&doc)))?;
            Ok(())
        })
        .unwrap();
    }

    fn unlocked<T>(
        &self,
        action: impl FnOnce(&mut LocalDevices<'_>) -> Result<T, StoreError>,
    ) -> Result<T, StoreError> {
        self.with_password(PASSWORD, action)
    }

    fn with_password<T>(
        &self,
        password: &[u8],
        action: impl FnOnce(&mut LocalDevices<'_>) -> Result<T, StoreError>,
    ) -> Result<T, StoreError> {
        let read = |input| {
            assert!(matches!(input, Input::Unlock));
            Ok(Zeroizing::new(password.to_vec()))
        };
        LocalPassphrase::new(&self.root, &self.home)
            .reading(&read)
            .with_devices(&self.database, action)
    }
}

impl Drop for Host {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.base).unwrap();
    }
}

struct Client {
    id: IdentityId,
    seed: u8,
    genesis: Vec<u8>,
}

impl Client {
    fn new(seed: u8) -> Self {
        let (keys, spare) = (pair(seed), pair(seed + 1));
        let doc = body(
            Kind::Client,
            &keys.public_keys().unwrap(),
            &spare.public_keys().unwrap(),
        )
        .unwrap();
        let id = IdentityId::from_genesis(&doc).unwrap();
        let ctx = |purpose| Context {
            signer: id,
            epoch: 0,
            purpose,
        };
        let proof = keys.sign(ctx(Purpose::Genesis), &doc).unwrap();
        let recovery = spare.sign(ctx(Purpose::GenesisRecovery), &doc).unwrap();
        let genesis = vis_codec::json::to_vec(
            &[doc, proof, recovery].map(|bytes| String::from_utf8(bytes).unwrap()),
        )
        .unwrap();
        Self { id, seed, genesis }
    }

    fn proof(&self, document: &[u8]) -> Vec<u8> {
        pair(self.seed)
            .sign(
                Context {
                    signer: self.id,
                    epoch: 0,
                    purpose: Purpose::ClientProof,
                },
                document,
            )
            .unwrap()
    }
}

pub(in crate::identity_files::protection::host::password) fn terminal_devices() {
    let host = Host::new();
    host.initialize();
    let original = host.unlocked(|devices| devices.owner_devices()).unwrap();
    let client = Client::new(18);
    host.unlocked(|devices| {
        let doc = devices.begin(client.genesis.clone(), [4; 32])?.to_vec();
        let target = devices.finish(&client.proof(&doc))?;
        assert_eq!(target.client, client.id);
        Ok(())
    })
    .unwrap();
    host.unlocked(|devices| devices.revoke(client.id)).unwrap();
    host.unlocked(|devices| {
        assert_eq!(devices.owner_devices()?, original);
        Ok(())
    })
    .unwrap();
}

#[test]
fn local_model_choice_is_scoped_to_one_admission() {
    use crate::identity_files::protection::host::model_choice;
    let host = Host::new();
    host.initialize();
    let choice = |change| model_choice(&host.root, &[7; 32], change).unwrap();
    assert!(!choice(None));
    assert!(choice(Some(true)));
    assert!(choice(None));
    assert!(!model_choice(&host.root, &[8; 32], None).unwrap());
    assert!(model_choice(&host.root, &[0; 32], Some(true)).is_err());
    assert!(!choice(Some(false)));
    assert!(!choice(None));
}

#[test]
fn local_site_restores_only_approved_devices_and_honors_revocation() {
    let host = Host::new();
    let pair = host.initialize().installation;
    let client = Client::new(22);
    let other = Client::new(26);
    host.enroll(&client);
    let reads = std::cell::Cell::new(0);
    let read = |input| {
        assert!(matches!(input, Input::Unlock));
        reads.set(reads.get() + 1);
        Ok(Zeroizing::new(PASSWORD.to_vec()))
    };
    let launcher = LocalPassphrase::new(&host.root, &host.home).reading(&read);
    let ticket = launcher
        .with_site(&host.database, |site| {
            assert_eq!(site.gateway(), pair.gateway);
            assert!(
                site.begin_claim(Zeroizing::new([0; 32]), [vec![], vec![]], [1; 32])
                    .is_err()
            );
            use crate::identity_files::protection::host::tests::contract;
            contract::resources_and_expiry(
                site,
                contract::Device {
                    id: client.id,
                    sign: &|doc| client.proof(doc),
                },
                &host.root,
            );
            assert!(site.begin_login(other.id.as_bytes()).is_err());
            let (attempt, doc) = site.begin_login(client.id.as_bytes()).unwrap();
            assert!(site.finish_login(&attempt, &other.proof(&doc)).is_err());
            assert!(site.finish_login(&attempt, &client.proof(&doc)).is_err());
            let authority = site.state().unwrap().authority.clone();
            authority.test_busy_at(0);
            let (attempt, doc) = site.begin_login(client.id.as_bytes()).unwrap();
            assert!(authority.test_busy_at(-1));
            authority.test_busy_at(0);
            let proof = client.proof(&doc);
            let credential = site.finish_login(&attempt, &proof).unwrap();
            assert!(authority.test_busy_at(-1));
            assert!(site.finish_login(&attempt, &proof).is_err());
            Ok(Zeroizing::new(*credential.ticket()))
        })
        .unwrap();
    assert_eq!(reads.get(), 1);
    launcher
        .with_site(&host.database, |site| {
            let (_, target, _) = site.resume(client.id.as_bytes(), &ticket).unwrap();
            assert_eq!(Some(target.human), pair.owner);
            assert_eq!(target.gateway, pair.gateway);
            assert!(site.resume(other.id.as_bytes(), &ticket).is_err());
            Ok(())
        })
        .unwrap();
    host.unlocked(|devices| {
        devices.test_revoke(client.id, |review| Ok(review.confirmation.clone()))
    })
    .unwrap();
    launcher
        .with_site(&host.database, |site| {
            assert!(site.resume(client.id.as_bytes(), &ticket).is_err());
            assert!(site.begin_login(client.id.as_bytes()).is_err());
            Ok(())
        })
        .unwrap();
    assert_eq!(reads.get(), 3);
}

#[test]
fn lost_client_recovery_checks_exact_attempt_owner_and_device_and_persists_revocation() {
    let host = Host::new();
    let active = host.initialize().installation;
    let [cli] = host
        .unlocked(|devices| devices.owner_devices())
        .unwrap()
        .try_into()
        .unwrap();
    let approved = |device| {
        let mut ids = vec![cli, device];
        ids.sort_by_key(|id| *id.as_bytes());
        ids
    };
    let old = Client::new(4);
    let replacement = Client::new(12);
    host.unlocked(|devices| {
        assert_eq!(devices.owner_devices()?, [cli]);
        let first = devices.begin(old.genesis.clone(), [1; 32])?.to_vec();
        let second = devices.begin(old.genesis.clone(), [2; 32])?.to_vec();
        assert_ne!(first, second);
        assert!(
            devices
                .test_finish(&old.proof(&first), |_| panic!(
                    "wrong attempt prompted the operator"
                ))
                .is_err()
        );
        assert!(
            devices
                .test_finish(&old.proof(&second), |_| panic!(
                    "spent attempt was accepted"
                ))
                .is_err()
        );
        let doc = devices.begin(old.genesis.clone(), [3; 32])?.to_vec();
        assert!(
            devices
                .test_finish(&replacement.proof(&doc), |_| panic!(
                    "wrong device prompted the operator"
                ))
                .is_err()
        );
        let doc = devices.begin(old.genesis.clone(), [4; 32])?.to_vec();
        assert!(
            devices
                .test_finish(&old.proof(&doc), |_| Ok(sha256_hex(&first)))
                .is_err()
        );
        assert_eq!(devices.owner_devices()?, [cli]);
        let doc = devices.begin(old.genesis.clone(), [5; 32])?.to_vec();
        let target = devices.test_finish(&old.proof(&doc), |review| {
            assert_eq!(review.target.gateway, active.gateway);
            assert_eq!(Some(review.target.human), active.owner);
            assert_eq!(review.target.client, old.id);
            assert_eq!(review.action, DeviceAction::Enroll);
            let shown_on_client = sha256_hex(&doc);
            assert_eq!(review.confirmation, shown_on_client);
            Ok(shown_on_client)
        })?;
        assert_eq!(target.client, old.id);
        assert!(devices.owner_devices().is_err());
        Ok(())
    })
    .unwrap();

    host.unlocked(|devices| {
        assert_eq!(devices.owner_devices()?, approved(old.id));
        assert!(
            devices
                .test_revoke(replacement.id, |_| panic!(
                    "unknown client prompted the operator"
                ))
                .is_err()
        );
        let mut declined = String::new();
        assert!(
            devices
                .test_revoke(old.id, |review| {
                    declined.clone_from(&review.confirmation);
                    Err(Conflict)
                })
                .is_err()
        );
        assert!(devices.test_revoke(old.id, |_| Ok(declined)).is_err());
        assert_eq!(devices.owner_devices()?, approved(old.id));
        devices.test_revoke(old.id, |review| {
            assert_eq!(review.action, DeviceAction::Revoke);
            assert_eq!(review.target.client, old.id);
            assert_eq!(Some(review.target.human), active.owner);
            assert_eq!(review.target.gateway, active.gateway);
            Ok(review.confirmation.clone())
        })
    })
    .unwrap();

    host.unlocked(|devices| {
        assert_eq!(devices.owner_devices()?, [cli]);
        assert!(devices.begin(old.genesis.clone(), [6; 32]).is_err());
        let doc = devices
            .begin(replacement.genesis.clone(), [7; 32])?
            .to_vec();
        let target = devices.test_finish(&replacement.proof(&doc), |_| Ok(sha256_hex(&doc)))?;
        assert_eq!(Some(target.human), active.owner);
        assert_eq!(target.gateway, active.gateway);
        assert_eq!(target.client, replacement.id);
        Ok(())
    })
    .unwrap();
    assert_eq!(
        host.unlocked(|devices| devices.owner_devices()).unwrap(),
        approved(replacement.id)
    );
}

#[test]
fn lost_client_recovery_requires_unlock_committed_store_and_complete_authority() {
    let host = Host::new();
    let deny = || panic!("untrusted state reached recovery callback");
    assert!(host.unlocked::<()>(|_| deny()).is_err());
    let active = host.initialize();
    assert!(
        host.with_password::<()>(b"wrong passphrase", |_| deny())
            .is_err()
    );

    let pins = host.root.join("installation.pins");
    let saved = host.root.join("saved");
    fs::rename(&pins, &saved).unwrap();
    assert!(host.unlocked::<()>(|_| deny()).is_err());
    fs::rename(&saved, &pins).unwrap();

    let db = host.database.join("store.db");
    let main = host.database.join("saved.db");
    fs::rename(&db, &main).unwrap();
    fs::copy(&main, &db).unwrap();
    assert!(host.unlocked::<()>(|_| deny()).is_err());
    fs::rename(&main, &db).unwrap();

    let owner = active.installation.owner.unwrap();
    let dir = host
        .root
        .join(format!("owner-{}", sha256_hex(owner.as_bytes())));
    let log = dir.join("login").join("client-credentials.sqlite");
    fs::remove_file(&log).unwrap();
    assert!(host.unlocked::<()>(|_| deny()).is_err());
    assert!(!log.exists(), "lost credential database was recreated");
}
