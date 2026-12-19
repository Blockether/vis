use super::{TestHome, install_toy, send_json, start_ready};
use serde_json::{Value, json};
use std::{fs, os::unix::fs::DirBuilderExt, path::Path};
use vis_gateway_core::ports::identity::StoreError;
use vis_gateway_server::{
    KeyStore,
    identity_files::{
        Custodian::{Gateway, Human},
        LocalFiles, WrappingKey,
        bootstrap::{Activation, ActivationHost, Installation, Slot, Startup, StoragePlan},
        protection::{Policy, Protection, Secrets},
    },
};

struct Interrupt<'a>(&'a Path);
impl ActivationHost for Interrupt<'_> {
    fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError> {
        assert_eq!(plan.home, self.0);
        assert_eq!(plan.store, KeyStore::External);
        Ok(())
    }
    fn stage(&mut self, pair: Installation) -> Result<[u8; 32], StoreError> {
        assert!(pair.owner.is_some());
        Err(StoreError::Locked)
    }
    fn verify(&self, _: &Activation) -> Result<(), StoreError> {
        panic!("stage was interrupted")
    }
}

fn interrupt(home: &Path, owner: &Path) {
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
        allow_first_use: true,
    };
    assert_eq!(
        startup.activate(home, KeyStore::External, &mut Interrupt(home)),
        Err(StoreError::Locked)
    );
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
    for interrupted in [false, true] {
        assert!(!pending.exists() && !pins.exists() && keys.iter().all(|p| !p.exists()));
        if interrupted {
            interrupt(&home, &owner);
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
}
