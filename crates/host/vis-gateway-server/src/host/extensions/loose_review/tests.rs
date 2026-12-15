use super::*;
use vis_gateway_core::ports::Random;

pub(super) struct World(pub(super) PathBuf);
impl Drop for World {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

pub(super) fn world() -> (World, PathBuf, Identity) {
    let dir = std::env::temp_dir()
        .canonical()
        .unwrap()
        .join(crate::server::NativeRandom.uuid().unwrap());
    fs::create_dir(&dir).unwrap();
    let home = dir.join("state");
    let source = dir.join("greeting");
    fs::create_dir(&home).unwrap();
    fs::create_dir(&source).unwrap();
    let path = source.join("greet.toy");
    fs::write(&path, "original").unwrap();
    (
        World(dir),
        home,
        Identity {
            path,
            source_digest: sha256_hex(b"original"),
            runtime_id: "toy".into(),
            runtime_digest: "original release".into(),
            python_abi: None,
            bb_version: None,
            extension: "greeter".into(),
        },
    )
}

#[test]
fn review_survives_restart_but_changed_inputs_need_a_new_review() {
    let (_world, home, identity) = world();
    let request = ("env".into(), "DEMO".into());
    let row = identity.record(&home, [request]).unwrap();
    assert!(row.pending());
    assert!(row.approve(&home, true, || true).is_err());
    assert!(row.approve(&home, false, || false).is_err());
    let approved = row.approve(&home, false, || true).unwrap();
    assert!(
        approved
            .approval
            .as_ref()
            .unwrap()
            .get("executables")
            .is_none()
    );
    assert_eq!(approved, reviews(&home).unwrap()[0]);
    let second = identity
        .record(&home, [("proxy".into(), "example.test:443".into())])
        .unwrap();
    assert_ne!(row.id, second.id);
    assert!(second.pending());
    assert!(row.approve(&home, false, || true).is_err());
    assert!(second.approve(&home, true, || true).is_err());
    second.approve(&home, false, || true).unwrap();
    let other_runtime = Identity {
        runtime_digest: "new release".into(),
        ..identity.clone()
    };
    assert!(other_runtime.receipt(&home).is_none());
    let new_python = Identity {
        python_abi: Some("3.13-gil-true".into()),
        bb_version: None,
        ..identity.clone()
    };
    assert!(new_python.receipt(&home).is_none());
    fs::write(&identity.path, "replacement").unwrap();
    assert!(!identity.source_current());
    assert!(identity.record(&home, []).is_err());
    let changed = Identity {
        source_digest: sha256_hex(b"replacement"),
        ..identity
    };
    assert!(changed.receipt(&home).is_none());
    assert!(changed.record(&home, []).unwrap().approval.is_none());
}

#[test]
fn a_bb_upgrade_requires_a_new_loose_extension_review() {
    let (_world, home, identity) = world();
    let installed = Identity {
        bb_version: Some("1.12.214".into()),
        ..identity
    };
    let requests = [("env".into(), "DEMO".into())];
    let old = installed.record(&home, requests.clone()).unwrap();
    old.approve(&home, false, || true).unwrap();
    assert!(installed.receipt(&home).is_some());

    let upgraded = Identity {
        bb_version: Some("1.12.215".into()),
        ..installed
    };
    assert!(upgraded.receipt(&home).is_none());
    let new = upgraded.record(&home, requests).unwrap();
    assert_ne!(old.id, new.id);
    assert!(new.pending());
}

#[test]
fn direct_confirmation_and_write_paths_are_exact() {
    let (world, home, identity) = world();
    let network = identity
        .checked(&world.0, &home, "network", "example.test:443")
        .unwrap();
    let row = identity.record(&home, [network]).unwrap();
    assert!(row.approve(&home, false, || true).is_err());
    assert_eq!(
        row.approve(&home, true, || true).unwrap().approval.unwrap()["direct_network"],
        true
    );
    let allowed = world.0.join("allowed");
    fs::write(&allowed, "note").unwrap();
    assert_eq!(
        identity
            .write_path(&world.0, &home, allowed.to_str().unwrap())
            .unwrap(),
        allowed
    );
    for path in [&world.0, &identity.path, &home] {
        assert!(
            identity
                .write_path(&world.0, &home, path.to_str().unwrap())
                .is_err()
        );
    }
    #[cfg(unix)]
    {
        let link = world.0.join("alias");
        std::os::unix::fs::symlink(allowed, &link).unwrap();
        assert!(
            identity
                .write_path(&world.0, &home, link.to_str().unwrap())
                .is_err()
        );
    }
    assert!(
        identity
            .checked(&world.0, &home, "exec", "/bin/sh")
            .is_err()
    );
    assert!(
        identity
            .checked(&world.0, &home, "env", "LD_PRELOAD")
            .is_err()
    );
    assert!(
        identity
            .checked(&world.0, &home, "proxy", "https://example.test:443")
            .is_err()
    );
}
