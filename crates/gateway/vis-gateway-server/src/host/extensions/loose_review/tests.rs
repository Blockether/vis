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
            runtime_digest: "original release".into(),
            extension: "greeter".into(),
        },
    )
}

#[test]
fn checks_write_paths_and_names() {
    let (world, home, identity) = world();
    assert!(identity.source_current());
    fs::write(&identity.path, "changed").unwrap();
    assert!(!identity.source_current());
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
