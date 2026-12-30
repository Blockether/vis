use super::*;
use std::{
    fs::File,
    os::unix::fs::{DirBuilderExt, OpenOptionsExt, PermissionsExt, symlink},
    path::PathBuf,
};

struct Scratch(PathBuf);

impl Scratch {
    fn new() -> Self {
        let (_, path) = crate::host::runtime::scratch::create("vis-pair-exchange-").unwrap();
        Self(path)
    }

    fn dir(&self, name: &str) -> PathBuf {
        let path = self.0.join(name);
        fs::DirBuilder::new().mode(0o700).create(&path).unwrap();
        path
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}

fn put(dir: &Path, name: &CStr, bytes: &[u8]) -> PathBuf {
    let path = dir.join(name.to_str().unwrap());
    File::options()
        .create_new(true)
        .mode(0o600)
        .write(true)
        .open(&path)
        .unwrap()
        .write_all(bytes)
        .unwrap();
    path
}

#[test]
fn exact_bytes_exclusive_challenge_and_bounded_proof() {
    let scratch = Scratch::new();
    let dir = scratch.dir("exchange");
    let genesis = put(&dir, GENESIS, b"public genesis");
    let exchange = Exchange::open(&dir).unwrap();
    assert_eq!(exchange.preflight().unwrap(), b"public genesis");

    let document = br#"{"challenge":42}"#;
    exchange.publish(document).unwrap();
    let challenge = dir.join(CHALLENGE.to_str().unwrap());
    assert_eq!(fs::read(&challenge).unwrap(), document);
    assert_eq!(challenge.metadata().unwrap().mode() & 0o777, 0o600);
    assert_eq!(exchange.publish(b"later challenge"), Err(Conflict));
    assert_eq!(exchange.preflight(), Err(Conflict));
    assert_eq!(fs::read(&challenge).unwrap(), document);
    assert_eq!(fs::read(&genesis).unwrap(), b"public genesis");
    assert_eq!(
        exchange.wait_proof(Duration::from_millis(10)),
        Err(Conflict)
    );

    let staged = put(&dir, c"proof-staging", b"public proof");
    let proof = dir.join(PROOF.to_str().unwrap());
    std::thread::scope(|scope| {
        scope.spawn(|| fs::rename(staged, &proof).unwrap());
        assert_eq!(
            exchange.wait_proof(Duration::from_secs(2)).unwrap(),
            b"public proof"
        );
    });
    drop(exchange);
    assert_eq!(fs::read(&proof).unwrap(), b"public proof");
}

#[test]
fn denies_stale_names_and_non_private_or_unbounded_inputs() {
    let scratch = Scratch::new();
    let dir = scratch.dir("exchange");
    let exchange = Exchange::open(&dir).unwrap();
    assert_eq!(exchange.preflight(), Err(Conflict));
    let genesis = put(&dir, GENESIS, b"valid length");
    let elsewhere = put(&scratch.0, c"unrelated", b"untouched");
    let proof = dir.join(PROOF.to_str().unwrap());
    symlink(&elsewhere, &proof).unwrap();
    assert_eq!(exchange.preflight(), Err(Conflict));
    assert_eq!(exchange.read(PROOF), Err(Conflict));
    assert_eq!(exchange.publish(b"new"), Err(Conflict));
    assert_eq!(fs::read(&elsewhere).unwrap(), b"untouched");
    fs::remove_file(&proof).unwrap();

    fs::hard_link(&elsewhere, &proof).unwrap();
    assert_eq!(exchange.read(PROOF), Err(Unreadable));
    fs::remove_file(&proof).unwrap();

    use std::os::unix::ffi::OsStrExt;
    let fifo = CString::new(proof.as_os_str().as_bytes()).unwrap();
    // SAFETY: fifo is a live NUL-terminated name in the isolated test directory.
    let made = unsafe { libc::mkfifo(fifo.as_ptr(), 0o600) };
    assert_eq!(made, 0);
    assert_eq!(exchange.read(PROOF), Err(Conflict));
    fs::remove_file(&proof).unwrap();

    fs::set_permissions(&genesis, fs::Permissions::from_mode(0o644)).unwrap();
    assert_eq!(exchange.preflight(), Err(Unreadable));
    fs::set_permissions(&genesis, fs::Permissions::from_mode(0o600)).unwrap();
    for (size, accepted) in [(0, false), (MAX_BYTES, true), (MAX_BYTES + 1, false)] {
        File::options()
            .write(true)
            .open(&genesis)
            .unwrap()
            .set_len(size)
            .unwrap();
        assert_eq!(exchange.preflight().is_ok(), accepted);
    }
}

#[test]
fn refuses_exchange_aliases_and_a_replaced_directory() {
    let scratch = Scratch::new();
    let dir = scratch.dir("exchange");
    let link = scratch.0.join("alias");
    symlink(&dir, &link).unwrap();
    assert!(Exchange::open(&link).is_err());
    assert!(Exchange::open(&scratch.0.join("./exchange")).is_err());
    assert!(Exchange::open(Path::new("exchange")).is_err());
    fs::set_permissions(&dir, fs::Permissions::from_mode(0o755)).unwrap();
    assert!(Exchange::open(&dir).is_err());
    fs::set_permissions(&dir, fs::Permissions::from_mode(0o700)).unwrap();
    let exchange = Exchange::open(&dir).unwrap();
    let old = scratch.0.join("old");
    fs::rename(&dir, &old).unwrap();
    scratch.dir("exchange");
    assert_eq!(exchange.publish(b"document"), Err(Conflict));
    assert_eq!(exchange.wait_proof(Duration::from_secs(1)), Err(Conflict));
    assert!(!dir.join(CHALLENGE.to_str().unwrap()).exists());
    assert!(!old.join(CHALLENGE.to_str().unwrap()).exists());
}
