//! Same public identity records across two independently linked test executables.
use super::*;
use std::io::Read;
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

const REBUILT: &str = "VIS_TEST_REBUILT_GATEWAY_LIB";
const TURN_FIXTURE: bool = cfg!(feature = "turn-fixture");

fn receipt(turn_fixture: bool) -> String {
    format!("verified-local-rebuild:turn-fixture={turn_fixture}")
}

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
#[ignore = "Only run as a child of the local rebuild fixture"]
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
    println!("\n{}", receipt(TURN_FIXTURE));
}

struct Reopener(Child);

impl Drop for Reopener {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

fn exercise(exe: &Path, expect_turn_fixture: bool) {
    let host = fixture("rebuild", true);
    let active = attempt(&host, Some(Input::Setup), Some(PASSWORD), |launcher| {
        launcher.activate(&mut approved())
    })
    .unwrap();
    let (_, module) = module_path!().split_once("::").unwrap();
    let output = host.dir.join("test-output");
    let mut child = Reopener(
        Command::new(exe)
            .current_dir(&host.dir)
            .env_remove(REBUILT)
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
    let expected = receipt(expect_turn_fixture);
    assert!(
        fs::read_to_string(output)
            .unwrap()
            .lines()
            .any(|line| line == expected),
        "missing verification from the expected build"
    );
}

#[test]
fn fresh_process_reopens_local_identity() {
    exercise(&std::env::current_exe().unwrap(), TURN_FIXTURE);
}

// Use the workspace toolchain in docs/dev/RUST.md. Leave VIS_BUILD_IDENTITY_ROOT
// unset. Never export a passphrase. Build both test executables from the same checkout:
//
// cargo test --locked -p vis-gateway-server --features identity-bootstrap --lib --no-run
// cargo test --locked -p vis-gateway-server --features identity-bootstrap,turn-fixture --lib --no-run
//
// Set A and B to the distinct absolute executable paths printed above, in order.
// Use only trusted binaries you just built. Each invocation runs the other binary:
//
// VIS_TEST_REBUILT_GATEWAY_LIB="$B" "$A" --ignored rebuilt_process_reopens_local_identity
// VIS_TEST_REBUILT_GATEWAY_LIB="$A" "$B" --ignored rebuilt_process_reopens_local_identity
//
// Expect one pass per invocation. The child must use the opposite turn-fixture setting,
// reject a wrong passphrase and reopen both fixture identities without setup.
// This does not test older releases or require a running gateway or live database.
// Also run the ordinary and opt-in suites, including PTY and redirected input cases:
//
// cargo test --locked -p vis-gateway-server -- --test-threads=4
// cargo test --locked -p vis-gateway-server --features identity-bootstrap --lib -- --test-threads=4
#[test]
#[ignore = "Requires two trusted libtest builds; see instructions above"]
fn rebuilt_process_reopens_local_identity() {
    let exe = PathBuf::from(std::env::var_os(REBUILT).unwrap());
    assert!(exe.is_absolute());
    let exe = exe.canonicalize().unwrap();
    assert_ne!(
        exe,
        std::env::current_exe().unwrap().canonicalize().unwrap()
    );
    exercise(&exe, !TURN_FIXTURE);
}
