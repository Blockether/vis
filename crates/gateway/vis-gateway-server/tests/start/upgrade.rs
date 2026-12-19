use super::{TestHome, install_toy, send_json, start_ready};
use serde_json::{Value, json};
use std::{fs, os::unix::fs::DirBuilderExt, path::Path};
use vis_gateway_core::ports::identity::StoreError;
use vis_gateway_server::{
    KeyStore,
    identity_files::{
        Custodian::{Gateway, Human},
        LocalFiles, WrappingKey,
        bootstrap::{
            Activation, ActivationHost, Installation, Migration, Slot, Startup, StoragePlan,
        },
        protection::{Policy, Protection, Secrets},
    },
};

struct Trial<'a> {
    migration: Migration<'a>,
    interrupt: bool,
}
impl ActivationHost for Trial<'_> {
    fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError> {
        assert_eq!(plan.home, self.migration.home);
        assert_eq!(plan.store, KeyStore::External);
        Ok(())
    }
    fn stage(&mut self, pair: Installation) -> Result<[u8; 32], StoreError> {
        let digest = self.migration.stage(pair)?;
        if self.interrupt {
            return Err(StoreError::Locked);
        }
        Ok(digest)
    }
    fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        self.migration.verify(activation)
    }
}

fn trial(host: &mut Trial<'_>, activate: bool) -> Result<Activation, StoreError> {
    let home = host.migration.home;
    let owner = host.migration.owner_slot;
    let policy = Policy {
        ml_dsa65: Protection::Software,
        ed25519: Protection::Software,
    };
    let keys = [1, 2].map(|n| WrappingKey::import(vec![n; 32]).unwrap());
    let gateway = Secrets::headless(Gateway, [1; 32], policy, &keys[0]).unwrap();
    let human = Secrets::headless(Human, [2; 32], policy, &keys[1]).unwrap();
    let startup = Startup {
        home,
        gateway: Slot {
            files: &LocalFiles::open(home, Gateway).unwrap(),
            secrets: &gateway,
        },
        local: Some(Slot {
            files: &LocalFiles::open(owner, Human).unwrap(),
            secrets: &human,
        }),
        allow_first_use: activate,
    };
    if activate {
        startup.activate(home, KeyStore::External, host)
    } else {
        startup.activated(home, host)
    }
}

fn stop(test: &mut TestHome) {
    let child = test.daemon.as_mut().unwrap();
    assert!(
        std::process::Command::new("kill")
            .args(["-TERM", &child.id().to_string()])
            .status()
            .unwrap()
            .success()
    );
    assert!(child.wait().unwrap().success());
    test.daemon = None;
}

#[test]
fn existing_project_survives_restart_and_interrupted_activation() {
    let root = std::env::temp_dir()
        .canonicalize()
        .unwrap()
        .join(format!("vis-upgrade-{}", std::process::id()));
    let home = root.join("vis-home");
    let owner = root.join("owner");
    let project = root.join("project");
    for path in [&root, &home, &owner, &project] {
        fs::DirBuilder::new().mode(0o700).create(path).unwrap();
    }
    let mut test = TestHome { root, daemon: None };
    install_toy(&home);
    let ensure = |port| {
        send_json(
            port,
            "POST",
            "/v1/projects/actions/ensure",
            json!({"root":project,"name":"Existing"}),
            200,
        )
    };
    let (daemon, port) = start_ready(&test.root, &project);
    test.daemon = Some(daemon);
    let pid = ensure(port)["id"].as_str().unwrap().to_owned();
    let gid = send_json(
        port,
        "POST",
        "/v1/session-groups",
        json!({"project_id":pid,"name":"Original"}),
        201,
    )["id"]
        .as_str()
        .unwrap()
        .to_owned();
    let session = send_json(
        port,
        "POST",
        "/v1/sessions",
        json!({"root":project,"project_id":pid,"group_id":gid,"runtime_id":"toy","title":"Kept"}),
        201,
    );
    let sid = session["id"].as_str().unwrap();
    let check = |port| {
        let saved = send_json(
            port,
            "GET",
            &format!("/v1/sessions/{sid}"),
            Value::Null,
            200,
        );
        assert_eq!(saved["id"], sid);
        assert_eq!(saved["project_id"], pid);
        assert_eq!(saved["group_id"], gid);
        assert_eq!(saved["title"], "Kept");
        let groups = send_json(
            port,
            "GET",
            &format!("/v1/session-groups?project={pid}"),
            Value::Null,
            200,
        );
        assert_eq!(groups["groups"][0]["id"], gid);
        assert_eq!(groups["groups"][0]["session_count"], 1);
        assert_eq!(ensure(port)["id"], pid);
    };
    check(port);
    stop(&mut test);
    let pending = home.join("activation.pending");
    let keys = [home.join("identity.sealed"), owner.join("identity.sealed")];
    let pins = home.join("installation.pins");
    let file = fs::File::open(&project).unwrap();
    let mut host = Trial {
        migration: Migration {
            home: &home,
            owner_slot: &owner,
            approved: &[(&project, &file)],
        },
        interrupt: true,
    };
    let staged = || {
        fs::read_dir(&home)
            .unwrap()
            .filter_map(|entry| {
                let entry = entry.unwrap();
                entry
                    .file_name()
                    .to_str()
                    .unwrap()
                    .starts_with("ownership-")
                    .then(|| entry.path())
            })
            .collect::<Vec<_>>()
    };
    for interrupted in [false, true] {
        assert!(!pending.exists() && !pins.exists() && keys.iter().all(|p| !p.exists()));
        if interrupted {
            assert!(staged().is_empty());
            assert_eq!(trial(&mut host, true), Err(StoreError::Locked));
            assert_eq!(staged().len(), 1);
            assert!(trial(&mut host, false).is_err());
        }
        let snapshot = || {
            [&pending, &keys[0], &keys[1]].map(|p| vis_codec::etag::sha256(&fs::read(p).unwrap()))
        };
        let before = interrupted.then(snapshot);
        let (daemon, port) = start_ready(&test.root, &project);
        test.daemon = Some(daemon);
        check(port);
        stop(&mut test);
        assert!(!pins.exists());
        if let Some(before) = before {
            assert_eq!(snapshot(), before);
        }
    }
    host.interrupt = false;
    let saved_project = test.root.join("original");
    fs::rename(&project, &saved_project).unwrap();
    fs::create_dir(&project).unwrap();
    assert!(trial(&mut host, true).is_err());
    assert!(!pins.exists());
    fs::remove_dir(&project).unwrap();
    fs::rename(&saved_project, &project).unwrap();
    let committed = trial(&mut host, true).unwrap();
    assert_eq!(trial(&mut host, false), Ok(committed));
    assert_eq!(trial(&mut host, true), Ok(committed));
    assert_eq!(staged().len(), 1);
    let path = staged().pop().unwrap();
    let data = fs::read(&path).unwrap();
    let graph: Value = serde_json::from_slice(&data).unwrap();
    let inventory = graph.as_array().unwrap().last().unwrap();
    let session = inventory["sessions"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["id"] == sid)
        .unwrap();
    assert_eq!(session["group"], gid);
    assert_eq!(session["project"], pid);
    let owner_id = committed.installation.owner.unwrap();
    assert_eq!(session["owner"]["Installation"], json!(owner_id.as_bytes()));
    assert_ne!(
        session["owner"]["Installation"],
        json!(committed.installation.gateway.as_bytes())
    );
    let mut wrong = committed;
    wrong.installation.owner = Some(committed.installation.gateway);
    assert!(host.migration.verify(&wrong).is_err());
    fs::write(&path, b"tampered").unwrap();
    assert!(trial(&mut host, false).is_err());
    fs::remove_file(&path).unwrap();
    assert!(trial(&mut host, false).is_err());
    assert!(trial(&mut host, true).is_err());
    assert!(!path.exists());
}
