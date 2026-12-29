use super::{Config, MAX_ASSIGNMENTS, MAX_BYTES, MAX_SEND, canonical_origin, disk::NAME};
use std::{
    fs::{self, OpenOptions},
    io::Write as _,
    os::unix::fs::{OpenOptionsExt as _, PermissionsExt as _, symlink},
    path::PathBuf,
};

const SPACE: &str = "space:00000000000000000000000000000001";
const HUMAN: &str = "abababababababababababababababababababababababababababababababab";
const ORIGIN: &str = "https://agents.example.test";

fn sender() -> String {
    format!(r#"{{"space":"{SPACE}","human":"{HUMAN}"}}"#)
}

fn assignment(session: &str, send: &str) -> String {
    format!(
        r#"{{"session":"{session}","alias":"review-agent","provider":"example","model":"test/model:1","send":[{send}]}}"#
    )
}

fn config(assignments: &str) -> String {
    format!(r#"{{"origin":"{ORIGIN}","assignments":[{assignments}]}}"#)
}

struct Scratch(PathBuf);

impl Scratch {
    fn new() -> Self {
        let (_, path) = crate::host::runtime::scratch::create("vis-operator-test-").unwrap();
        Self(path.canonicalize().unwrap())
    }

    fn file(&self) -> PathBuf {
        self.0.join(NAME.to_str().unwrap())
    }

    fn write(&self, bytes: &[u8]) {
        OpenOptions::new()
            .write(true)
            .create_new(true)
            .mode(0o600)
            .open(self.file())
            .unwrap()
            .write_all(bytes)
            .unwrap();
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}

#[test]
fn private_file_is_explicit_opt_in_and_decodes_exact_identifiers() {
    let root = Scratch::new();
    assert!(Config::load(&root.0).unwrap().is_none());
    root.write(config(&assignment("session-1", &sender())).as_bytes());
    let loaded = Config::load(&root.0).unwrap().unwrap();
    assert_eq!(loaded.origin, ORIGIN);
    let [assignment] = loaded.assignments.as_slice() else {
        panic!("one assignment")
    };
    assert_eq!(assignment.session, "session-1");
    assert_eq!(assignment.alias, "review-agent");
    assert_eq!(assignment.provider, "example");
    assert_eq!(assignment.model, "test/model:1");
    let [sender] = assignment.send.as_slice() else {
        panic!("one sender")
    };
    assert_eq!(sender.space.as_str(), SPACE);
    assert_eq!(sender.human, [0xab; 32]);
}

#[test]
fn rejects_unsafe_roots_and_entries() {
    let root = Scratch::new();
    let outside = Scratch::new();
    outside.write(config("").as_bytes());
    let file = root.file();
    let link = root.0.join("link");
    symlink(&outside.0, &link).unwrap();
    assert!(Config::load(&link).is_err());
    let nested = outside.0.join("nested");
    fs::create_dir(&nested).unwrap();
    fs::set_permissions(&nested, fs::Permissions::from_mode(0o700)).unwrap();
    assert!(Config::load(&nested).unwrap().is_none());
    assert!(Config::load(&link.join("nested")).is_err());
    assert!(Config::load(&root.0.join("missing")).is_err());

    symlink(outside.file(), &file).unwrap();
    assert!(Config::load(&root.0).is_err());
    fs::remove_file(&file).unwrap();
    symlink(outside.0.join("missing"), &file).unwrap();
    assert!(Config::load(&root.0).is_err());
    fs::remove_file(&file).unwrap();
    fs::hard_link(outside.file(), &file).unwrap();
    assert!(Config::load(&root.0).is_err());
    fs::remove_file(&file).unwrap();
    fs::create_dir(&file).unwrap();
    assert!(Config::load(&root.0).is_err());
    fs::remove_dir(&file).unwrap();

    root.write(config("").as_bytes());
    fs::set_permissions(&file, fs::Permissions::from_mode(0o640)).unwrap();
    assert!(Config::load(&root.0).is_err());
    fs::remove_file(&file).unwrap();
    fs::set_permissions(&root.0, fs::Permissions::from_mode(0o750)).unwrap();
    assert!(Config::load(&root.0).is_err());
}

#[test]
fn rejects_unknown_duplicate_missing_and_positional_fields() {
    let row = assignment("session-1", &sender());
    let valid = config(&row);
    for bad in [
        valid.replace(r#""origin":"#, r#""secret":"token","origin":"#),
        valid.replace(r#""provider":"#, r#""api_key":"token","provider":"#),
        valid.replace(r#""human":"#, r#""secret":"token","human":"#),
        valid.replace(r#""model":"#, r#""model":"second","model":"#),
        valid.replace(r#""send":["#, r#""unexpected":["#),
        valid.replace(&sender(), &format!(r#"["{SPACE}","{HUMAN}"]"#)),
        format!(r#"["{ORIGIN}",[]]"#),
        config(r#"["session-1","agent","provider","model",[]]"#),
        format!("{valid}{{}}"),
        "{}".into(),
    ] {
        assert!(Config::parse(bad.as_bytes()).is_err(), "{bad}");
    }
}

#[test]
fn rejects_ambiguous_assignments_and_invalid_ids() {
    let allowed = sender();
    for bad in [
        config(&format!("{0},{0}", assignment("session-1", &allowed))),
        config(&format!(
            "{},{}",
            assignment("session-1", &allowed),
            assignment("session-2", &allowed).replace("review-agent", "REVIEW-agent")
        )),
        config(&assignment("session-1", &format!("{allowed},{allowed}"))),
        config(&assignment("", &allowed)),
        config(&assignment(
            "session-1",
            &allowed.replace(HUMAN, &HUMAN.to_uppercase()),
        )),
        config(&assignment("session-1", &allowed.replace(HUMAN, "ab"))),
        config(&assignment(
            "session-1",
            &allowed.replace(SPACE, "local-space"),
        )),
        config(&assignment("session-1", &allowed)).replace("review-agent", "-agent"),
        config(&assignment("session-1", &allowed)).replace("test/model:1", "line\nfeed"),
    ] {
        assert!(Config::parse(bad.as_bytes()).is_err(), "{bad}");
    }
    assert!(Config::parse(config(&assignment("session-1", "")).as_bytes()).is_ok());
}

#[test]
fn rejects_oversized_files_and_lists() {
    let root = Scratch::new();
    let mut bytes = config("").into_bytes();
    bytes.resize(MAX_BYTES + 1, b' ');
    root.write(&bytes);
    assert!(Config::load(&root.0).is_err());

    let rows = (0..=MAX_ASSIGNMENTS)
        .map(|i| assignment(&format!("session-{i}"), ""))
        .collect::<Vec<_>>()
        .join(",");
    assert!(Config::parse(config(&rows).as_bytes()).is_err());
    let send = (0..=MAX_SEND)
        .map(|i| format!(r#"{{"space":"{SPACE}","human":"{i:064x}"}}"#))
        .collect::<Vec<_>>()
        .join(",");
    assert!(Config::parse(config(&assignment("session-1", &send)).as_bytes()).is_err());
}

#[test]
fn requires_canonical_https_origin() {
    for good in [
        ORIGIN,
        "https://agents.example.test:8443",
        "https://127.0.0.1:8443",
        "https://[::1]:8443",
        "https://[::ffff:c000:201]",
    ] {
        assert!(canonical_origin(good), "{good}");
    }
    for bad in [
        "http://agents.example.test",
        "HTTPS://agents.example.test",
        "https://AGENTS.example.test",
        "https://agents.example.test/",
        "https://agents.example.test/path",
        "https://agents.example.test?x=1",
        "https://agents.example.test#frag",
        "https://user@agents.example.test",
        "https://agents.example.test:443",
        "https://agents.example.test:0",
        "https://agents.example.test:08443",
        "https://agents.example.test:",
        "https://agents.example.test.",
        "https://agents.example.test\n",
        "https://127.1",
        "https://0x7f000001",
        "https://[0:0:0:0:0:0:0:1]",
    ] {
        assert!(!canonical_origin(bad), "{bad}");
    }
}
