use super::*;
use crate::client_proof::{authority::Client, tests::verified_genesis};
use std::time::{Duration, Instant};

pub(super) fn interrupt(
    owner: &Client<'_, Host>,
    worker: &mut Worker<'_, Host>,
    caller: &Caller<'_>,
    queued: &Call,
    dir: &Path,
    resources: Option<&Path>,
) {
    let member = verified_genesis(Kind::Human, pair(7), pair(8))
        .human_id()
        .unwrap();
    assert_eq!(member.id(), caller.target.human);
    let Some(resources) = resources else {
        owner.remove_member(member).unwrap();
        return;
    };
    let jail = Jail::load(resources, dir).unwrap();
    assert_eq!(&**worker.invoke(queued, caller, &jail).unwrap(), b"xx");
    let checkpoint = dir.join("right/worker.state");
    let saved = fs::read(&checkpoint).unwrap();
    // real_private_worker runs alone in a child. Only its two-byte probe
    // writes this marker after receiving the complete checkpoint.
    let prefix = format!("vis-turn-p{}-", std::process::id());
    let root = std::env::temp_dir();
    let (scratch, removed) = std::thread::scope(|scope| {
        let remover = scope.spawn(|| {
            let start = Instant::now();
            loop {
                assert!(
                    start.elapsed() < Duration::from_secs(5),
                    "worker never reached the checkpoint"
                );
                for entry in fs::read_dir(&root).unwrap().flatten() {
                    if !entry.file_name().to_string_lossy().starts_with(&prefix) {
                        continue;
                    }
                    let scratch = entry.path();
                    if scratch.join("sleeping").is_file() && owner.remove_member(member).is_ok() {
                        return (scratch, Instant::now());
                    }
                }
                std::thread::sleep(Duration::from_millis(1));
            }
        });
        assert!(worker.invoke(queued, caller, &jail).is_err());
        remover.join().unwrap()
    });
    assert!(
        removed.elapsed() < Duration::from_secs(1),
        "worker hit its normal timeout"
    );
    assert!(!scratch.exists());
    assert!(worker.invoke(queued, caller, &jail).is_err());
    assert_eq!(fs::read(checkpoint).unwrap(), saved);
}
