//! Real process observations are independent of the approval decisions.
use super::*;
use std::sync::atomic::{AtomicBool, Ordering};
use vis_testkit::schedules::{Outcome, REVOCATION, Step};

mod allowlist;
mod decisions;

fn target() -> dispatch::Target<'static> {
    dispatch::Target {
        caller: Actor::User {
            audience: "gateway",
            subject: "caller",
        },
        gateway: "gateway",
        owner: "provider",
        export: "sample",
    }
}

fn approved(snapshot: &Snapshot, boundary: Boundary) -> (Cache, Review) {
    let (cache, review, _, _) = controlled(snapshot, boundary, None);
    (cache, review)
}

fn controlled(
    snapshot: &Snapshot,
    boundary: Boundary,
    layer: Option<Layer>,
) -> (Cache, Review, Arc<AtomicBool>, Epoch) {
    let epoch = Epoch::new();
    let active = epoch.clone();
    let removed = Arc::new(AtomicBool::new(false));
    let denied = removed.clone();
    let tree = tree_digest(&snapshot.root).unwrap();
    let hash = vis_codec::etag::sha256(&fs::read(&snapshot.installed).unwrap());
    let review: Review = Arc::new(move || {
        let mut current = permit(
            Context {
                boundary,
                jail_configured: true,
                jail_available: true,
            },
            true,
            &[],
            hash,
            &tree,
        )?;
        let origin = if boundary == Boundary::Federated {
            "remote"
        } else {
            "gateway"
        };
        let subject = if boundary == Boundary::OtherUserLocal {
            "caller"
        } else {
            "provider"
        };
        // The probe writes markers. Do not rely on idempotence for cleanup.
        current.effects = Effects::MayWrite;
        current.repeats.deterministic = false;
        current.repeats.idempotent = false;
        let mut authority = approval::authority(&current, origin, subject);
        authority.epoch = active.clone();
        if let Some(layer) = layer
            && denied.load(Ordering::SeqCst)
        {
            authority.grants.remove(&layer);
        }
        Current::new(current, authority, 10)
    });
    let mut cache = Cache::isolated();
    cache.approve(review().unwrap(), 50, &review).unwrap();
    (cache, review, removed, epoch)
}

/// Change one key of the declaration, also in the installed file.
fn declare(frozen: &mut Snapshot, field: &str, value: Value) {
    let mut json = frozen.declaration.json.clone();
    json[field] = value;
    fs::write(&frozen.installed, json.to_string()).unwrap();
    frozen.declaration = manifest::declared(json);
}

fn reject_other_bindings(resources: &Path, probe: &Path, raw: &[u8]) {
    for (field, value) in [
        ("tools", json!([{"id":"echo"},{"id":"private-tool"}])),
        (
            "groups",
            json!([{"namespace":"private","methods":[{"id":"hidden"}]}]),
        ),
        (
            "hooks",
            json!([{"id":"private","phase":"before","handler":"hook","ops":["read"]}]),
        ),
        ("context", json!({"handler":"context"})),
        ("activation", json!({"handler":"activation"})),
        ("network_filters", json!([{"handler":"filter"}])),
        (
            "settings",
            json!([{"id":"secret","read":"read","write":"write"}]),
        ),
    ] {
        let mut frozen = snapshot(probe);
        declare(&mut frozen, field, value);
        let (cache, review) = approved(&frozen, Boundary::OtherUserLocal);
        assert!(
            dispatch::queue(target(), &cache, review, &frozen, resources, raw).is_err(),
            "{field}"
        );
        assert!(!frozen.scratch.0.join("direct").exists());
    }
}

async fn reject_extra_reply(resources: &Path, probe: &Path, raw: &[u8]) {
    let extra = probe.with_file_name("extra");
    assert!(
        Command::new("/usr/bin/cc")
            .arg("-pthread")
            .arg("-DEXTRA_BINDING")
            .arg(probe.with_extension("c"))
            .arg("-o")
            .arg(&extra)
            .status()
            .unwrap()
            .success()
    );
    let frozen = snapshot(&extra);
    let run = frozen.scratch.0.join("direct");
    let (cache, review) = approved(&frozen, Boundary::OtherUserLocal);
    let pending = dispatch::queue(target(), &cache, review, &frozen, resources, raw).unwrap();
    assert!(pending.dispatch().await.is_err());
    assert!(run.join("started").exists());
    assert!(!run.join("called").exists());
}

async fn revoke_completed(resources: &Path, probe: &Path, raw: &[u8]) {
    let frozen = snapshot(probe);
    let run = frozen.scratch.0.join("direct");
    let (mut cache, review) = approved(&frozen, Boundary::OtherUserLocal);
    let pending = dispatch::queue(target(), &cache, review, &frozen, resources, raw).unwrap();
    let id = pending.invocation_id().to_owned();
    let work = pending.dispatch();
    tokio::pin!(work);
    let done = tokio::select! {
        _ = &mut work => panic!("completed before release"),
        () = started(&run) => {
            fs::write(run.join("release"), []).unwrap();
            work.await.unwrap()
        }
    };
    cache.revoke();
    assert!(done.finish().is_err());
    audit::check(&id, audit::Outcome::Withheld);
}

async fn drained(cache: &Cache, spent: u64) {
    tokio::time::timeout(std::time::Duration::from_secs(2), async {
        while cache.counts().1 != 0 {
            tokio::task::yield_now().await;
        }
    })
    .await
    .expect("reservation leaked");
    assert_eq!(cache.counts(), (spent, 0));
}

async fn uncertain_effect(resources: &Path, probe: &Path, raw: &[u8]) {
    let frozen = snapshot(probe);
    let run = frozen.scratch.0.join("direct");
    let (mut cache, review) = approved(&frozen, Boundary::OtherUserLocal);
    let pending =
        dispatch::queue(target(), &cache, review.clone(), &frozen, resources, raw).unwrap();
    let work = pending.dispatch();
    tokio::pin!(work);
    tokio::select! {
        _ = &mut work => panic!("completed before release"),
        () = started(&run) => {
            assert_eq!(cache.counts(),(1,1));
            cache.revoke();
            // Hold the executor until the revoked worker completes its effect.
            fs::write(run.join("late"),[]).unwrap();
            fs::write(run.join("release"),[]).unwrap();
            tokio::time::timeout(std::time::Duration::from_secs(2), async {
                while !run.join("effect").exists() {tokio::task::yield_now().await;}
            }).await.unwrap();
            assert!(work.await.is_err());
        }
    }
    drained(&cache, 1).await;
    cache.approve(review().unwrap(), 50, &review).unwrap();
    assert!(dispatch::queue(target(), &cache, review, &frozen, resources, raw).is_err());
    assert!(run.join("effect").exists());
}

async fn cancellation(resources: &Path, probe: &Path, raw: &[u8]) {
    for timeout in [false, true] {
        let frozen = snapshot(probe);
        let run = frozen.scratch.0.join("direct");
        let (cache, review) = approved(&frozen, Boundary::OtherUserLocal);
        let mut queued = cache.queue(review).unwrap();
        if timeout {
            queued.deadline = std::time::Instant::now() + std::time::Duration::from_secs(1);
        }
        let pending = dispatch::Pending::prepare(
            audit::Attempt::begin(&target()).unwrap(),
            queued,
            &frozen,
            resources,
            raw,
        )
        .unwrap();
        let id = pending.invocation_id().to_owned();
        let mut work = Box::pin(pending.dispatch());
        tokio::select! {
            _ = &mut work => panic!("completed before release"),
            () = started(&run) => {
                if timeout { assert!(work.await.is_err()); } else { drop(work); }
            }
        }
        drained(&cache, 1).await;
        audit::check(
            &id,
            if timeout {
                audit::Outcome::TimedOut
            } else {
                audit::Outcome::Cancelled
            },
        );
        fs::File::open(run.join("running"))
            .unwrap()
            .try_lock()
            .unwrap();
    }
}

async fn started(run: &Path) {
    while !run.join("private").exists() {
        tokio::task::yield_now().await;
    }
}

pub(super) async fn exercise(resources: &Path, probe: &Path, pid: u32) {
    let raw = serde_json::to_vec(&json!({"pid":pid})).unwrap();
    for boundary in [Boundary::Federated, Boundary::OtherUserLocal] {
        let mut frozen = snapshot(probe);
        let (cache, review) = approved(&frozen, boundary);
        let rejects = |target| {
            dispatch::queue(target, &cache, review.clone(), &frozen, resources, &raw).is_err()
        };
        assert_eq!(rejects(target()), boundary == Boundary::Federated);
        assert!(rejects(dispatch::Target {
            caller: Actor::User {
                audience: "gateway",
                subject: "wrong-caller"
            },
            ..target()
        }));
        assert!(rejects(dispatch::Target {
            caller: Actor::Unidentified,
            ..target()
        }));
        assert!(rejects(dispatch::Target {
            gateway: "other",
            ..target()
        }));
        assert!(rejects(dispatch::Target {
            owner: "other",
            ..target()
        }));
        for export in ["shell", "mcp", "private-tool", "echo"] {
            assert!(rejects(dispatch::Target { export, ..target() }));
        }
        assert!(
            dispatch::queue(
                target(),
                &cache,
                review.clone(),
                &frozen,
                resources,
                br#"{"pid":1,"pid":2}"#
            )
            .is_err()
        );
        frozen.project = true;
        assert!(dispatch::queue(target(), &cache, review, &frozen, resources, &raw).is_err());
        assert!(!frozen.scratch.0.join("direct").exists());
    }
    {
        let frozen = snapshot(probe);
        let (cache, review) = approved(&frozen, Boundary::OtherUserLocal);
        let queue = || dispatch::queue(target(), &cache, review.clone(), &frozen, resources, &raw);
        let pending = queue().unwrap();
        assert!(queue().is_err(), "last slot admitted twice");
        drop(pending);
        assert!(queue().is_ok());
    }
    allowlist::exercise(resources, probe, &raw).await;
    decisions::exercise(resources, probe, pid).await;
    reject_other_bindings(resources, probe, &raw);
    reject_extra_reply(resources, probe, &raw).await;
    revoke_completed(resources, probe, &raw).await;
    uncertain_effect(resources, probe, &raw).await;
    cancellation(resources, probe, &raw).await;
    for layer in [None, Some(Layer::Council), Some(Layer::Export)] {
        for trace in REVOCATION {
            let mut frozen = snapshot(probe);
            declare(&mut frozen, "prompt", json!("canary"));
            frozen.prepared.insert("secret".into(), json!("canary"));
            let (mut cache, review, removed, epoch) =
                controlled(&frozen, Boundary::OtherUserLocal, layer);
            let withdraw = |cache: &mut Cache| {
                if layer.is_some() {
                    epoch.retire();
                    removed.store(true, Ordering::SeqCst);
                } else {
                    cache.revoke();
                }
            };
            let run = frozen.scratch.0.join("direct");
            let revoke = trace
                .iter()
                .position(|(step, _)| *step == Step::Revoke)
                .unwrap();
            if revoke == 0 {
                withdraw(&mut cache);
            }
            let pending = dispatch::queue(target(), &cache, review, &frozen, resources, &raw);
            assert_eq!(
                pending.is_ok(),
                trace.contains(&(Step::Queue, Outcome::Allow))
            );
            assert!(!run.exists());
            if revoke == 1 {
                withdraw(&mut cache);
            }
            let mut delivered = Vec::new();
            if let Ok(pending) = pending {
                let id = pending.invocation_id().to_owned();
                let work = pending.dispatch();
                tokio::pin!(work);
                let completion = tokio::select! {
                    result = &mut work => result,
                    () = started(&run) => {
                        if revoke == 2 {
                            let lock=fs::File::open(run.join("running")).unwrap();
                            assert!(matches!(lock.try_lock(),Err(fs::TryLockError::WouldBlock)));
                            withdraw(&mut cache);
                            // No reply or release: dispatch must cancel a blocked worker.
                            let result = tokio::time::timeout(std::time::Duration::from_secs(2),work)
                                .await.expect("revocation did not stop the call");
                            tokio::time::timeout(std::time::Duration::from_secs(2),async {
                                loop {
                                    match lock.try_lock() {
                                        Ok(()) => break,
                                        Err(fs::TryLockError::WouldBlock) => tokio::task::yield_now().await,
                                        Err(error) => panic!("worker lock: {error}"),
                                    }
                                }
                            }).await.expect("revoked worker survived");
                            result
                        } else {
                            fs::write(run.join("release"),[]).unwrap();
                            work.await
                        }
                    }
                };
                if let Ok(done) = completion {
                    delivered.push(done.finish().unwrap());
                    audit::check(&id, audit::Outcome::Delivered);
                } else {
                    audit::check(&id, audit::Outcome::Failed);
                }
            }
            if revoke == 3 {
                withdraw(&mut cache);
            }
            drained(&cache, u64::from(revoke >= 2)).await;
            for marker in ["started", "called"] {
                assert_eq!(
                    run.join(marker).exists(),
                    trace.contains(&(Step::Dispatch, Outcome::Allow)),
                    "{trace:?} {marker}"
                );
            }
            assert_eq!(
                delivered.len(),
                usize::from(trace.contains(&(Step::Finish, Outcome::Allow))),
                "{trace:?}"
            );
            if let Some(value) = delivered.first() {
                assert_eq!(value, "done");
            }
        }
    }
}
