//! End the child without unwinding. Only the parent checks the durable state.
use super::{
    Activation, ActivationHost, Installation, KeyStore, Migration, StoragePlan, StoreError, Trial,
    with_startup,
};
use std::{
    env, fs,
    path::Path,
    process::{self, Command, Stdio},
};

#[derive(Clone, Copy, PartialEq)]
pub(super) enum After {
    Pending = 71,
    Verified = 72,
    Committed = 73,
}

impl After {
    pub(super) fn interrupt(self, root: &Path) {
        let status = Command::new(env::current_exe().unwrap())
            .args(["--exact", "upgrade::interruption::worker", "--ignored"])
            .env_clear()
            .current_dir(root)
            .env("HOME", root)
            .env("VIS_TEST_EXIT_AFTER", (self as i32).to_string())
            .stdin(Stdio::null())
            .status()
            .unwrap();
        assert_eq!(status.code(), Some(self as i32));
    }
}

struct Interrupted<'a> {
    host: Trial<'a>,
    after: After,
}

impl ActivationHost for Interrupted<'_> {
    fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError> {
        self.host.authorize(plan)
    }
    fn stage(&mut self, pair: Installation) -> Result<[u8; 32], StoreError> {
        if self.after == After::Pending {
            process::exit(After::Pending as i32);
        }
        self.host.stage(pair)
    }
    fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        self.host.verify(activation)?;
        if self.after == After::Verified {
            process::exit(After::Verified as i32);
        }
        Ok(())
    }
}

#[test]
#[ignore = "child of the isolated upgrade test"]
fn worker() {
    let root = env::current_dir().unwrap();
    assert!(
        root.file_name()
            .unwrap()
            .to_string_lossy()
            .starts_with("vis-upgrade-")
    );
    assert_eq!(env::var_os("HOME").unwrap(), root);
    let code: i32 = env::var("VIS_TEST_EXIT_AFTER").unwrap().parse().unwrap();
    let after = [After::Pending, After::Verified, After::Committed]
        .into_iter()
        .find(|p| *p as i32 == code)
        .unwrap();
    let home = root.join("vis-home");
    let owner = root.join("owner");
    let project = root.join("project");
    let file = fs::File::open(&project).unwrap();
    let approved = [(project.as_path(), &file)];
    assert!(!home.join("installation.pins").try_exists().unwrap());
    let mut host = Interrupted {
        host: Trial {
            migration: Migration::new(
                &home,
                &owner,
                &approved,
                home.join("vis.mdb").to_str().unwrap(),
            )
            .unwrap(),
            interrupt: false,
        },
        after,
    };
    with_startup(&home, &owner, true, |startup| {
        startup
            .activate(&home, KeyStore::External, &mut host)
            .unwrap();
        process::exit(After::Committed as i32);
    });
}
