use super::{Home, Installation, disk, fs};
use std::{
    collections::BTreeMap,
    io::{Read, Write},
    mem::ManuallyDrop,
    os::unix::fs::{OpenOptionsExt, PermissionsExt},
    path::PathBuf,
    process::{Command, Stdio},
};

fn ids(pair: Installation) -> Vec<u8> {
    let mut bytes = pair.gateway.as_bytes().to_vec();
    bytes.extend_from_slice(pair.owner.unwrap().as_bytes());
    bytes
}

struct Worker(std::process::Child);

impl Drop for Worker {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

fn run_worker(index: usize) {
    assert!(index < 4);
    let root = std::env::current_dir().unwrap();
    assert_eq!(
        root.parent().unwrap(),
        std::env::temp_dir().canonicalize().unwrap()
    );
    assert!(
        root.file_name()
            .unwrap()
            .to_str()
            .unwrap()
            .starts_with("vis-slot-processes-")
    );
    let _private = super::LocalFiles::open(&root, super::Gateway).unwrap();
    // An inherited environment variable alone cannot select a store.
    let mut challenge = [0; 32];
    std::io::stdin().read_exact(&mut challenge).unwrap();
    assert_eq!(fs::read(root.join("challenge")).unwrap(), challenge);
    fs::File::create_new(root.join(format!("ready-{index}"))).unwrap();
    let mut go = [0];
    std::io::stdin().read_exact(&mut go).unwrap();
    assert_eq!(go, [1]);
    // Only the parent owns the temporary trees.
    let g = ManuallyDrop::new(Home(root.join("gateway")));
    let h = ManuallyDrop::new(Home(root.join("human")));
    let pair = disk(&g, Some(&h), true).unwrap();
    fs::File::create_new(root.join(format!("result-{index}")))
        .unwrap()
        .write_all(&ids(pair))
        .unwrap();
}

#[test]
fn processes_publish_one_pair() {
    const CHILD: &str = "VIS_TEST_STORE_WORKER";
    if let Some(worker) = std::env::var_os(CHILD) {
        return run_worker(worker.to_str().unwrap().parse().unwrap());
    }
    let root = Home::new("processes");
    let g = Home(root.0.join("gateway"));
    let h = Home(root.0.join("human"));
    for dir in [&g, &h] {
        super::super::mkdir(&dir.0);
    }
    let mut challenge = [0; 32];
    getrandom::fill(&mut challenge).unwrap();
    fs::write(root.0.join("challenge"), challenge).unwrap();
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(60);
    let pause = || {
        assert!(std::time::Instant::now() < deadline, "worker timeout");
        std::thread::sleep(std::time::Duration::from_millis(10));
    };
    let mut workers = Vec::new();
    for index in 0..4 {
        let child = Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "bootstrap::restart::processes_publish_one_pair"])
            .current_dir(&root.0)
            .env_clear()
            .env("TMPDIR", root.0.parent().unwrap())
            .env(CHILD, index.to_string())
            .stdin(Stdio::piped())
            .spawn()
            .unwrap();
        let mut worker = Worker(child);
        worker
            .0
            .stdin
            .as_mut()
            .unwrap()
            .write_all(&challenge)
            .unwrap();
        workers.push(worker);
    }
    for (index, worker) in workers.iter_mut().enumerate() {
        while !root.0.join(format!("ready-{index}")).try_exists().unwrap() {
            assert!(worker.0.try_wait().unwrap().is_none());
            pause();
        }
    }
    for worker in &mut workers {
        worker.0.stdin.take().unwrap().write_all(&[1]).unwrap();
    }
    for worker in &mut workers {
        while worker.0.try_wait().unwrap().is_none() {
            pause();
        }
        assert!(worker.0.wait().unwrap().success());
    }
    let pair = disk(&g, Some(&h), false).unwrap();
    assert_ne!(pair.owner, Some(pair.gateway));
    for index in 0..workers.len() {
        let result = root.0.join(format!("result-{index}"));
        assert_eq!(fs::read(result).unwrap(), ids(pair));
    }
}

// Durable publication order, not the order of temporary file writes.
fn records(g: &Home, h: &Home) -> [PathBuf; 5] {
    [
        g.0.join("installation.intent"),
        h.0.join("installation.intent"),
        g.0.join("identity.sealed"),
        h.0.join("identity.sealed"),
        g.0.join("installation.pins"),
    ]
}

fn snapshot(g: &Home, h: &Home) -> BTreeMap<PathBuf, (u32, Vec<u8>)> {
    [g, h]
        .into_iter()
        .flat_map(|dir| fs::read_dir(&dir.0).unwrap())
        .map(|entry| {
            let path = entry.unwrap().path();
            let mode = path.metadata().unwrap().permissions().mode();
            let bytes = fs::read(&path).unwrap();
            (path, (mode, bytes))
        })
        .collect()
}

fn refuses_restart(g: &Home, h: &Home) {
    let before = snapshot(g, h);
    for first in [false, true, true] {
        assert!(disk(g, Some(h), first).is_err());
        assert_eq!(snapshot(g, h), before);
    }
}

#[test]
fn every_interrupted_publication_refuses_reenrollment() {
    let g = Home::new("prefix-g");
    let h = Home::new("prefix-h");
    let original = disk(&g, Some(&h), true).unwrap();
    let intact = snapshot(&g, &h);
    let backup = Home::new("saved");
    let files = records(&g, &h);
    // Leave each nonempty proper prefix and a torn temporary file for the next write.
    for index in (1..files.len()).rev() {
        let path = &files[index];
        let temp = path.with_file_name(".identity-00000000000000000000000000000000");
        fs::rename(path, backup.0.join(index.to_string())).unwrap();
        fs::File::options()
            .write(true)
            .create_new(true)
            .mode(0o600)
            .open(&temp)
            .unwrap()
            .write_all(b"partial")
            .unwrap();
        refuses_restart(&g, &h);
        fs::remove_file(temp).unwrap();
        refuses_restart(&g, &h);
    }
    // Only the trusted host restores the exact missing records.
    for (index, path) in files.iter().enumerate().skip(1) {
        fs::rename(backup.0.join(index.to_string()), path).unwrap();
    }
    assert_eq!(disk(&g, Some(&h), false).unwrap(), original);
    assert_eq!(snapshot(&g, &h), intact);
}

#[test]
fn missing_unreadable_or_corrupt_record_never_replaces_owner() {
    let g = Home::new("damaged-g");
    let h = Home::new("damaged-h");
    let original = disk(&g, Some(&h), true).unwrap();
    let intact = snapshot(&g, &h);
    let backup = Home::new("restore");
    let saved = backup.0.join("record");
    for path in records(&g, &h) {
        fs::rename(&path, &saved).unwrap();
        refuses_restart(&g, &h);
        fs::copy(&saved, &path).unwrap();
        super::super::mode(&path, 0o000);
        assert!(disk(&g, Some(&h), true).is_err());
        assert_eq!(path.metadata().unwrap().permissions().mode() & 0o777, 0);
        super::super::mode(&path, 0o600);
        assert_eq!(snapshot(&g, &h), intact);
        let mut bytes = fs::read(&path).unwrap();
        *bytes.last_mut().unwrap() ^= 1;
        fs::write(&path, &bytes).unwrap();
        refuses_restart(&g, &h);
        fs::write(&path, &bytes[..bytes.len() / 2]).unwrap();
        refuses_restart(&g, &h);
        fs::rename(&saved, &path).unwrap();
        assert_eq!(disk(&g, Some(&h), false).unwrap(), original);
        assert_eq!(snapshot(&g, &h), intact);
    }
}
