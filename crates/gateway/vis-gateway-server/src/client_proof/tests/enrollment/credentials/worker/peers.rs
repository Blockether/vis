//! Exercise the OS boundary independently of the caller/binding tests.
use super::{Command, Jail, Path, PathBuf, fs};
use std::{
    io::{Read, Write},
    os::unix::fs::DirBuilderExt,
    time::{Duration, Instant},
};
use vis_tools::worker::host::WorkerProcess;

fn compile(dir: &Path, runs: &[PathBuf; 2]) -> PathBuf {
    let source = dir.join("peers.c");
    let entry = dir.join("peers");
    fs::write(
        &source,
        r#"
#include <errno.h>
#include <fcntl.h>
#include <unistd.h>

static int denied(const char *path, int mode) {
    if (open(path, mode) >= 0) return 0;
#ifdef __linux__
    return errno == ENOENT;
#else
    return errno == EPERM || errno == EACCES;
#endif
}
// EOF detects leaked writers, not leaked readers. Inspect the descriptor
// table before opening any files of our own and again with both peers live.
static int private_stdio(void) {
    long limit = sysconf(_SC_OPEN_MAX);
    if (limit < 3 || limit > 1048576) return 0;
    for (int fd = 3; fd < limit; ++fd) {
        if (fcntl(fd, F_GETFD) != -1 || errno != EBADF) return 0;
    }
    return 1;
}
int main(void) {
    if (!private_stdio()) return 8;
    int reader = dup(0);
    if (reader < 3 || private_stdio() || close(reader)) return 10;
    char id, step, own;
    if (read(0, &id, 1) != 1 || (id != 'A' && id != 'B')) return 1;
#ifdef __linux__
    char ipc[64];
    ssize_t n = readlink("/proc/self/ns/ipc", ipc, sizeof ipc);
    int out = open("ipc", O_CREAT | O_EXCL | O_WRONLY, 0600);
    if (n <= 0 || n >= (ssize_t)sizeof ipc || out < 0 ||
        write(out, ipc, n) != n || close(out)) return 11;
#endif
    int fd = open("state", O_CREAT | O_EXCL | O_WRONLY, 0600);
    if (fd < 0 || write(fd, &id, 1) != 1 || close(fd)) return 2;
    // Both files exist and both processes are alive before either check.
    if (read(0, &step, 1) != 1 || step != '?') return 3;
    if (!private_stdio()) return 9;
    const char *peer = id == 'A' ? B_STATE : A_STATE;
    if (!denied(peer, O_RDONLY) || !denied(peer, O_WRONLY)) return 4;
    fd = open("state", O_RDONLY);
    if (fd < 0 || read(fd, &own, 1) != 1 || own != id || close(fd)) return 5;
    if (close(open("checked", O_CREAT | O_EXCL | O_WRONLY, 0600))) return 6;
    if (read(0, &step, 1) != 0) return 7;
    return write(1, &own, 1) != 1;
}
"#,
    )
    .unwrap();
    assert!(
        Command::new("/usr/bin/cc")
            .arg(source)
            .arg(format!("-DA_STATE={:?}", runs[0].join("state")))
            .arg(format!("-DB_STATE={:?}", runs[1].join("state")))
            .arg("-o")
            .arg(&entry)
            .status()
            .unwrap()
            .success()
    );
    entry
}

fn wait_for(mut ready: impl FnMut() -> bool) {
    let start = Instant::now();
    while !ready() {
        assert!(
            start.elapsed() < Duration::from_secs(5),
            "worker barrier timed out"
        );
        std::thread::sleep(Duration::from_millis(5));
    }
}

fn barrier(children: &mut [Box<dyn WorkerProcess>; 2], runs: &[PathBuf; 2], marker: &str) {
    wait_for(|| {
        for child in children.iter_mut() {
            assert_eq!(
                child.try_wait().unwrap(),
                None,
                "early exit before {marker}"
            );
        }
        runs.iter().all(|run| {
            run.join(marker).is_file()
                && fs::read(run.join("state")).is_ok_and(|bytes| bytes.len() == 1)
        })
    });
    assert_eq!(fs::read(runs[0].join("state")).unwrap(), b"A");
    assert_eq!(fs::read(runs[1].join("state")).unwrap(), b"B");
}

#[test]
#[ignore = "requires pinned VIS_JAIL_TEST_RESOURCES and cc (Linux requires user namespaces)"]
fn concurrent_leaves_keep_workspaces_and_control_pipes_private() {
    let (_, dir) = crate::host::runtime::scratch::create("vis-peers-").unwrap();
    let resources = PathBuf::from(std::env::var_os("VIS_JAIL_TEST_RESOURCES").unwrap());
    let jail = Jail::load(&resources, &dir).unwrap();
    let runs = ["alice", "bob"].map(|name| {
        let path = dir.join(name);
        fs::DirBuilder::new().mode(0o700).create(&path).unwrap();
        path
    });
    let entry = compile(&dir, &runs);
    // Hold the pre-CLOEXEC window open across both launches. The child probe
    // checks every descriptor at entry and again while both workers are live.
    let (ready, pending) = std::sync::mpsc::sync_channel(0);
    let (resume, paused) = std::sync::mpsc::sync_channel(0);
    let creator = std::thread::spawn(move || {
        let pair = crate::client_proof::native::agent::pending_pair();
        ready.send(()).unwrap();
        paused.recv().unwrap();
        pair
    });
    pending.recv_timeout(Duration::from_secs(5)).unwrap();
    let mut children = runs
        .each_ref()
        .map(|run| jail.spawn_leaf(&entry, run, || Ok(())).unwrap());
    assert_ne!(children[0].id(), children[1].id());
    let mut channels = children
        .each_mut()
        .map(|child| child.take_control().unwrap());
    for (channel, id) in channels.iter_mut().zip(b"AB") {
        channel.write.write_all(&[*id]).unwrap();
    }
    barrier(&mut children, &runs, "state");
    #[cfg(target_os = "linux")]
    {
        let host = fs::read_link("/proc/self/ns/ipc").unwrap();
        let peers = runs
            .each_ref()
            .map(|run| fs::read(run.join("ipc")).unwrap());
        assert_ne!(peers[0], peers[1]);
        for peer in peers {
            assert_ne!(peer, host.as_os_str().as_encoded_bytes());
        }
    }
    for channel in &mut channels {
        channel.write.write_all(b"?").unwrap();
    }
    barrier(&mut children, &runs, "checked");
    resume.send(()).unwrap();
    let [mut left, mut right] = creator.join().unwrap();
    left.write_all(b"!").unwrap();
    let mut byte = [0];
    right.read_exact(&mut byte).unwrap();
    assert_eq!(byte, *b"!");
    drop(left);
    assert_eq!(right.read(&mut byte).unwrap(), 0);
    // Finish Alice while Bob still has an open pipe. No inherited writer
    // may keep Alice alive and no peer may consume her output.
    for (index, (channel, id)) in channels.into_iter().zip(b"AB").enumerate() {
        drop(channel.write);
        wait_for(|| {
            children[index].try_wait().unwrap().is_some_and(|s| {
                assert!(s.success());
                true
            })
        });
        if index == 0 {
            assert_eq!(children[1].try_wait().unwrap(), None);
        }
        // Require EOF even while the other child is live. A leaked descriptor
        // must fail the test rather than leave a blocking read in the harness.
        let (send, receive) = std::sync::mpsc::channel();
        let reader = std::thread::spawn(move || {
            let mut output = Vec::new();
            channel.read.take(2).read_to_end(&mut output).unwrap();
            let _ = send.send(output);
        });
        assert_eq!(receive.recv_timeout(Duration::from_secs(5)).unwrap(), [*id]);
        reader.join().unwrap();
    }
    fs::remove_dir_all(dir).unwrap();
}
