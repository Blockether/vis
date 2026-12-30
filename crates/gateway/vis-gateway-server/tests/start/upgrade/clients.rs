//! Only the synthetic slots in this test's private temporary home are used.
use super::{Activation, Slot, Trial, with_startup};
use std::{
    fs,
    io::{Read, Write},
    os::{
        fd::{AsFd, OwnedFd},
        unix::{fs::DirBuilderExt, net::UnixStream},
    },
    path::Path,
    sync::atomic::Ordering,
};
use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed,
    genesis::{
        Genesis, Kind, body,
        history::{Head, History, Journal, Record},
    },
    jws::{Context, Invalid, Purpose, SigningPair},
};
use vis_gateway_core::ports::identity::{IdentityFiles, IdentitySecrets};
use vis_gateway_server::{
    client_proof::{
        authority::Authority,
        credentials::{Approved, provision, restore_approval},
        enrollment::{ClientPurpose, Enrollment, Parties, Registration, Registry, Surface, Target},
        session::{Members, Sessions},
    },
    identity_files::bootstrap::{CredentialAnchor, SessionPins},
};
use vis_store_sqlite::credentials::Credentials;

// Immutable genesis heads. This rehearsal has no key rotation.
struct Directory(IdentityId, Vec<Registration>);
impl Journal for Directory {
    fn current(&self, id: IdentityId, head: Head) -> bool {
        id.as_bytes() == &head
    }
    fn append(&mut self, _: IdentityId, _: Head, _: Head, _: &Record) -> bool {
        false
    }
}
impl Approved for Directory {
    fn approved(&self, id: IdentityId) -> Result<Target, Invalid> {
        self.1
            .iter()
            .find(|r| r.target.client == id)
            .map(|r| r.target)
            .ok_or(Invalid)
    }
}
impl Registry for Directory {
    fn gateway(&self) -> IdentityId {
        self.0
    }
    fn registered(&self, id: IdentityId) -> Result<bool, Invalid> {
        Ok(self.approved(id).is_ok())
    }
    fn key_owner(&self, key: Head) -> Result<Option<IdentityId>, Invalid> {
        Ok(self.1.iter().find_map(|r| r.components.get(&key).copied()))
    }
    fn insert(&mut self, r: &Registration) -> Result<(), Invalid> {
        if self.registered(r.target.client)?
            || r.components.iter().any(|(key, id)| {
                self.key_owner(*key)
                    .unwrap()
                    .is_some_and(|other| other != *id)
            })
        {
            return Err(Invalid);
        }
        self.1.push(Registration {
            components: r.components.clone(),
            ..*r
        });
        Ok(())
    }
}

struct Signer(History, SigningPair);
fn keys(ml: &[u8], ed: &[u8]) -> SigningPair {
    SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, ml.to_vec()).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, ed.to_vec()).unwrap(),
    }
}
fn sign(keys: &SigningPair, signer: IdentityId, purpose: Purpose, doc: &[u8]) -> Vec<u8> {
    keys.sign(
        Context {
            signer,
            epoch: 0,
            purpose,
        },
        doc,
    )
    .unwrap()
}
impl Signer {
    fn verified(kind: Kind, id: IdentityId, key: SigningPair, doc: &[u8], recovery: &[u8]) -> Self {
        let proof = sign(&key, id, Purpose::Genesis, doc);
        let genesis = Genesis::verify(kind, id, doc, &proof, recovery).unwrap();
        Self(
            History::restore(genesis, [], &Directory(id, vec![])).unwrap(),
            key,
        )
    }
    // Test custodian only, after Startup has authenticated the exact slot and pins.
    fn local(slot: &Slot<'_>, kind: Kind, id: IdentityId) -> Self {
        let handle = slot.secrets.lookup().unwrap().unwrap();
        let sealed = slot.files.load().unwrap().unwrap();
        let plain = handle.unlock(&sealed).unwrap();
        let (prefix, public) = plain.expose().split_at(96);
        let (doc, recovery): (Vec<u8>, Vec<u8>) = serde_json::from_slice(public).unwrap();
        Self::verified(
            kind,
            id,
            keys(&prefix[32..64], &prefix[64..]),
            &doc,
            &recovery,
        )
    }
    fn fixture(kind: Kind, n: u8) -> Self {
        let key = keys(&[n; 32], &[n + 1; 32]);
        let backup = keys(&[n + 2; 32], &[n + 3; 32]);
        let doc = body(
            kind,
            &key.public_keys().unwrap(),
            &backup.public_keys().unwrap(),
        )
        .unwrap();
        let id = IdentityId::from_genesis(&doc).unwrap();
        Self::verified(
            kind,
            id,
            key,
            &doc,
            &sign(&backup, id, Purpose::GenesisRecovery, &doc),
        )
    }
    fn proof(&self, purpose: Purpose, doc: &[u8]) -> Vec<u8> {
        sign(&self.1, self.0.id(), purpose, doc)
    }
}

pub(super) fn check(
    root: &Path,
    host: &Trial<'_>,
    activation: Activation,
    sid: &str,
    legacy: &[u8],
) {
    for name in ["anchor", "ledger", "pins"] {
        fs::DirBuilder::new()
            .mode(0o700)
            .create(root.join(name))
            .unwrap();
    }
    let pair = activation.installation;
    CredentialAnchor::provision(&root.join("anchor"), pair.gateway).unwrap();
    let mut tickets = zeroize::Zeroizing::new([[0; 64]; 2]);
    let mut created = [String::new(), String::new()];
    exercise(
        root,
        host,
        activation,
        Phase::Login {
            sid,
            legacy,
            tickets: &mut tickets,
            created: &mut created,
        },
    );
    // No listener or shared-token file on restart. Only the test client
    // retains the tickets and sends requests on the inherited socket.
    fs::remove_file(host.migration.home.join("gateway.token")).unwrap();
    use std::process::{Command, Stdio};
    let (mut client, server) = UnixStream::pair().unwrap();
    client
        .set_read_timeout(Some(std::time::Duration::from_secs(60)))
        .unwrap();
    let mut worker = Command::new(std::env::current_exe().unwrap())
        .args(["--exact", "upgrade::clients::restart", "--ignored"])
        .env_clear()
        .current_dir(root)
        .env("HOME", root)
        .env("VIS_HOME", host.migration.home)
        .stdin(Stdio::from(OwnedFd::from(server)))
        .stdout(Stdio::null())
        .spawn()
        .unwrap();
    for (index, ticket, id, expected) in [
        (0, legacy, sid, None),
        (1, legacy, sid, None),
        (1, &tickets[0], sid, None),
        (0, &tickets[1], sid, None),
        (1, &tickets[1], sid, None),
        (0, &tickets[0], "missing", None),
        (0, &tickets[0], sid, Some("Kept")),
        (0, &tickets[0], &created[0], Some("First")),
        (1, &tickets[1], &created[1], Some("Second")),
        (0, &tickets[0], &created[1], None),
        (1, &tickets[1], &created[0], None),
    ] {
        client
            .write_all(&[
                index,
                u8::from(created.iter().any(|session| session == id)),
                u8::try_from(ticket.len()).unwrap(),
                u8::try_from(id.len()).unwrap(),
            ])
            .unwrap();
        client.write_all(ticket).unwrap();
        client.write_all(id.as_bytes()).unwrap();
        let mut status = [0];
        client.read_exact(&mut status).unwrap();
        assert_eq!(status[0], u8::from(expected.is_some()));
        if let Some(title) = expected {
            let mut response = vec![0; title.len()];
            client.read_exact(&mut response).unwrap();
            assert_eq!(response, title.as_bytes());
        }
    }
    client.write_all(&[255, 0, 0, 0]).unwrap();
    assert!(worker.wait().unwrap().success());
    // Only the parent that created the isolated directory can alter the pins.
    let files: Vec<_> = fs::read_dir(root.join("pins"))
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .collect();
    assert_eq!(files.len(), 2);
    let saved = fs::read(&files[0]).unwrap();
    fs::write(&files[0], fs::read(&files[1]).unwrap()).unwrap();
    fs::write(&files[1], saved).unwrap();
    let pins = SessionPins::open(&root.join("pins"), pair.gateway, |_| true).unwrap();
    for id in [pair.owner.unwrap(), Signer::fixture(Kind::Human, 20).0.id()] {
        assert!(pins.owner(pair.gateway, id).is_err());
    }
}

#[test]
#[ignore = "child of the isolated upgrade test"]
fn restart() {
    use std::env;
    let root = env::current_dir().unwrap();
    assert!(
        root.file_name()
            .unwrap()
            .to_string_lossy()
            .starts_with("vis-upgrade-")
    );
    let home = root.join("vis-home");
    assert_eq!(env::var_os("VIS_HOME").unwrap(), home);
    let project = root.join("project");
    let file = fs::File::open(&project).unwrap();
    let approved = [(project.as_path(), &file)];
    let owner = root.join("owner");
    assert!(!home.join("gateway.token").exists());
    let socket = UnixStream::from(std::io::stdin().as_fd().try_clone_to_owned().unwrap());
    let mut host = Trial {
        migration: super::Migration::new(
            &home,
            &owner,
            &approved,
            home.join("vis.mdb").to_str().unwrap(),
        )
        .unwrap(),
        interrupt: false,
    };
    let activation = super::trial(&mut host, false).unwrap();
    exercise(&root, &host, activation, Phase::Restart(socket));
}

enum Phase<'a> {
    Login {
        sid: &'a str,
        legacy: &'a [u8],
        tickets: &'a mut [[u8; 64]; 2],
        created: &'a mut [String; 2],
    },
    Restart(UnixStream),
}

fn exercise(root: &Path, host: &Trial<'_>, activation: Activation, phase: Phase<'_>) {
    let pair = activation.installation;
    let source = &host.migration;
    with_startup(source.home, source.owner_slot, false, |startup| {
        assert_eq!(startup.activated(source.home, host).unwrap(), activation);
        let gateway = Signer::local(&startup.gateway, Kind::Gateway, pair.gateway);
        let owner = Signer::local(
            startup.local.as_ref().unwrap(),
            Kind::Human,
            pair.owner.unwrap(),
        );
        let member = Signer::fixture(Kind::Human, 20);
        let clients = [
            Signer::fixture(Kind::Client, 30),
            Signer::fixture(Kind::Client, 40),
        ];
        let mut registry = Directory(pair.gateway, vec![]);
        let anchor = CredentialAnchor::open(&root.join("anchor"), pair.gateway).unwrap();
        let mut db = Credentials::open(&root.join("ledger"), anchor).unwrap();
        let people = [&owner, &member];
        let accounts = [0, 1].map(|i| {
            let p = Parties {
                gateway: &gateway.0,
                human: &people[i].0,
                client: &clients[i].0,
            };
            let t = Target {
                gateway: pair.gateway,
                human: p.human.id(),
                client: p.client.id(),
                surface: Surface::Native,
                client_purpose: ClientPurpose::Interactive,
            };
            if let Phase::Login { legacy, .. } = &phase {
                assert!(restore_approval(&db, t, &p, &registry).is_err());
                for replace_consent in [true, false] {
                    let e = Enrollment::issue(t, [i as u8 + 10; 32], &p, &registry).unwrap();
                    let doc = e.document().unwrap();
                    let consent = people[i].proof(Purpose::ClientEnrollment, doc);
                    let proof = clients[i].proof(Purpose::ClientProof, doc);
                    let result = if replace_consent {
                        e.finish(t, &p, &mut registry, legacy, &proof)
                    } else {
                        e.finish(t, &p, &mut registry, &consent, legacy)
                    };
                    assert!(result.is_err());
                    assert!(!registry.registered(t.client).unwrap());
                }
                let e = Enrollment::issue(t, [i as u8; 32], &p, &registry).unwrap();
                let doc = e.document().unwrap();
                let consent = people[i].proof(Purpose::ClientEnrollment, doc);
                let proof = clients[i].proof(Purpose::ClientProof, doc);
                e.finish(t, &p, &mut registry, &consent, &proof).unwrap();
                provision(&mut db, registry.1.last().unwrap()).unwrap();
            } else {
                let record = restore_approval(&db, t, &p, &registry).unwrap();
                registry.insert(&record).unwrap();
            }
            (t, p)
        });
        let auth = Authority::new(db, registry);
        let store = vis_store_sqlite::SqliteStore::open(root.join("sessions")).unwrap();
        let active = std::sync::atomic::AtomicBool::new(true);
        let pins = SessionPins::open(&root.join("pins"), pair.gateway, |id| {
            active.load(Ordering::SeqCst) && people.iter().any(|person| person.0.id() == id)
        })
        .unwrap();
        let sessions = Sessions {
            authority: &auth,
            store: &store,
            members: &pins,
        };
        let mut resumed = [false; 2];
        let (sid, legacy, tickets, created) = match phase {
            Phase::Login {
                sid,
                legacy,
                tickets,
                created,
            } => (sid, legacy, tickets, created),
            Phase::Restart(mut socket) => loop {
                let mut header = [0; 4];
                socket.read_exact(&mut header).unwrap();
                let [index, fresh, n, m] = header;
                if index == 255 {
                    assert_eq!(resumed, [true, true]);

                    return;
                }
                let (t, p) = &accounts[usize::from(index)];
                let mut ticket = zeroize::Zeroizing::new(vec![0; usize::from(n)]);
                let mut id = vec![0; usize::from(m)];
                socket.read_exact(&mut ticket).unwrap();
                socket.read_exact(&mut id).unwrap();
                let sid = std::str::from_utf8(&id).unwrap();
                // A stale member ticket must not pass as an ownership denial.
                if let Ok(bytes) = ticket.as_slice().try_into() {
                    resumed[usize::from(index)] |= auth.resume(*t, p, bytes).is_ok();
                }
                let result = (|| {
                    let credential =
                        auth.resume(*t, p, ticket.as_slice().try_into().map_err(|_| Invalid)?)?;
                    if fresh == 1 {
                        return sessions
                            .resume(&credential, *t, p, sid)
                            .map(|saved| saved.title);
                    }
                    source
                        .resume_session(startup, &sessions, *t, p, &ticket, sid)
                        .map(|saved| saved.title)
                })();
                socket.write_all(&[u8::from(result.is_ok())]).unwrap();
                if let Ok(Some(title)) = result {
                    socket.write_all(title.as_bytes()).unwrap();
                }
            },
        };
        for (i, (t, p)) in accounts.iter().enumerate() {
            let challenge = auth.issue(*t, p, None).unwrap();
            assert!(auth.finish(challenge, *t, p, legacy).is_err());
            let e = auth.issue(*t, p, None).unwrap();
            let proof = clients[i].proof(Purpose::ClientProof, e.document().unwrap());
            tickets[i].copy_from_slice(auth.finish(e, *t, p, &proof).unwrap().ticket());
        }
        for (i, (t, p)) in accounts.iter().enumerate() {
            let credential = auth.resume(*t, p, &tickets[i]).unwrap();
            assert!(pins.owner(t.gateway, t.human).is_err());
            assert!(
                source
                    .resume_session(startup, &sessions, *t, p, &tickets[i], sid)
                    .is_err()
            );
            pins.provision(&store, t.human).unwrap();
            assert!(pins.provision(&store, t.human).is_err());
            created[i] = sessions
                .create(
                    &credential,
                    *t,
                    p,
                    &vis_store::NewSession {
                        root: root.join("project").to_str().unwrap().into(),
                        title: Some(["First", "Second"][i].into()),
                        ..Default::default()
                    },
                )
                .unwrap();
            let read =
                |ticket: &[u8], id| source.resume_session(startup, &sessions, *t, p, ticket, id);
            assert!(read(legacy, sid).is_err());
            assert!(read(&tickets[1 - i], sid).is_err());
            assert!(read(&tickets[i], "missing").is_err());
            active.store(false, Ordering::SeqCst);
            assert!(read(&tickets[i], sid).is_err());
            assert!(sessions.resume(&credential, *t, p, &created[i]).is_err());
            active.store(true, Ordering::SeqCst);
            let result = read(&tickets[i], sid);
            if i == 0 {
                let saved = result.unwrap();
                assert_eq!(saved.owner, t.human);
                assert!(saved.project.is_some() && saved.spaces.len() == 1);
                assert_eq!(saved.title.as_deref(), Some("Kept"));
            } else {
                assert!(result.is_err());
            }
        }
    });
}
