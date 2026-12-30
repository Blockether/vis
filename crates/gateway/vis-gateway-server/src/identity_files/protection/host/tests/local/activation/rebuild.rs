//! Verify that a fresh process can reopen both local identities.
use super::*;
use std::io::Read;
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

const VERIFIED: &str = "verified-local-identities";

// Only public IDs, protection pins and the synthetic migration digest cross the pipe.
struct Evidence([[u8; 32]; 5]);

impl Evidence {
    fn capture(active: &Activation) -> Self {
        let pair = active.installation;
        Self([
            *pair.gateway.as_bytes(),
            *pair.owner.unwrap().as_bytes(),
            pair.protection.gateway,
            pair.protection.owner.unwrap(),
            active.migration,
        ])
    }
}

impl ActivationHost for Evidence {
    fn authorize(&mut self, _: &StoragePlan<'_>) -> Result<(), StoreError> {
        panic!("restart must not authorize setup")
    }
    fn stage(&mut self, _: Installation) -> Result<[u8; 32], StoreError> {
        panic!("restart must not stage a migration")
    }
    fn verify(&self, active: &Activation) -> Result<(), StoreError> {
        (self.0 == Self::capture(active).0)
            .then_some(())
            .ok_or(Conflict)
    }
}

#[test]
#[ignore = "Child process invoked by fresh_process_reopens_local_identity"]
fn reopen_child() {
    let dir = std::env::current_dir().unwrap();
    assert_eq!(
        dir.parent().unwrap(),
        std::env::temp_dir().canonicalize().unwrap()
    );
    assert!(
        dir.file_name()
            .unwrap()
            .as_encoded_bytes()
            .starts_with(b"vis-host-rebuild-")
    );
    let mut evidence = Evidence([[0; 32]; 5]);
    std::io::stdin()
        .read_exact(evidence.0.as_flattened_mut())
        .unwrap();
    let home = dir.join(".vis");
    let root = dir.join("gateway");
    let unlock = |secret: &[u8]| {
        let prompted = Cell::new(false);
        let reader = |mode: Input| {
            assert!(matches!(mode, Input::Unlock));
            assert!(!prompted.replace(true));
            Ok(Zeroizing::new(secret.to_vec()))
        };
        let result = LocalPassphrase::new(&root, &home).reading(&reader).start(
            &home,
            IdentityMode::Auto,
            KeyStore::Auto,
            &evidence,
        );
        assert!(prompted.get());
        result
    };
    assert!(unlock(b"incorrect").is_err());
    evidence.verify(&unlock(PASSWORD).unwrap()).unwrap();
    println!("\n{VERIFIED}");
}

struct Reopener(Child);

impl Drop for Reopener {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

#[test]
fn fresh_process_reopens_local_identity() {
    let host = fixture("rebuild", true);
    let active = attempt(&host, Some(Input::Setup), Some(PASSWORD), |launcher| {
        launcher.activate(&mut approved())
    })
    .unwrap();
    let (_, module) = module_path!().split_once("::").unwrap();
    let output = host.dir.join("test-output");
    let mut child = Reopener(
        Command::new(std::env::current_exe().unwrap())
            .current_dir(&host.dir)
            .env_remove(vis_contract::env::Var::VisHome.name())
            .args([
                "--ignored",
                "--exact",
                &format!("{module}::reopen_child"),
                "--nocapture",
            ])
            .stdin(Stdio::piped())
            .stdout(File::create_new(&output).unwrap())
            .spawn()
            .unwrap(),
    );
    child
        .0
        .stdin
        .take()
        .unwrap()
        .write_all(Evidence::capture(&active).0.as_flattened())
        .unwrap();
    let deadline = Instant::now() + Duration::from_secs(30);
    loop {
        if let Some(status) = child.0.try_wait().unwrap() {
            assert!(status.success(), "reopen child: {status}");
            break;
        }
        assert!(Instant::now() < deadline, "reopen child timed out");
        std::thread::sleep(Duration::from_millis(10));
    }
    assert!(
        fs::read_to_string(output)
            .unwrap()
            .lines()
            .any(|line| line == VERIFIED),
        "missing verification from the child process"
    );
}
