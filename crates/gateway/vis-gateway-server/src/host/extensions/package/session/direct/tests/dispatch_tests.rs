//! Real process observations are independent of the approval decisions.
use super::*;
use std::sync::atomic::{AtomicBool, Ordering};
use vis_testkit::schedules::{Outcome, REVOCATION, Step};

fn target() -> dispatch::Target<'static> {
    dispatch::Target {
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
        let current = permit(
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
        let mut authority = approval::authority(&current, origin, subject);
        authority.epoch = active.clone();
        if let Some(layer) = layer
            && denied.load(Ordering::SeqCst)
        {
            authority.grants.remove(&layer);
        }
        Current::new(current, authority, 10)
    });
    let mut cache = Cache::default();
    cache.approve(review().unwrap(), 50, &review).unwrap();
    (cache, review, removed, epoch)
}

fn reject_other_bindings(resources: &Path, probe: &Path, raw: &[u8]) {
    for (field, value) in [
        ("tools", json!([{"id":"echo"},{"id":"private-tool"}])),
        ("groups", json!([{"namespace":"private"}])),
        ("hooks", json!([{"id":"private"}])),
        ("prompt", json!({"handler":"prompt"})),
    ] {
        let mut frozen = snapshot(probe);
        frozen.declaration[field] = value;
        fs::write(&frozen.installed, frozen.declaration.to_string()).unwrap();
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
    assert!(done.finish(|_| panic!("revoked result delivered")).is_err());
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
    reject_other_bindings(resources, probe, &raw);
    reject_extra_reply(resources, probe, &raw).await;
    revoke_completed(resources, probe, &raw).await;
    for layer in [None, Some(Layer::Council), Some(Layer::Export)] {
        for trace in REVOCATION {
            let mut frozen = snapshot(probe);
            frozen.declaration["prompt"] = json!("canary");
            frozen.prepared.insert("secret".into(), json!("canary"));
            fs::write(&frozen.installed, frozen.declaration.to_string()).unwrap();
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
                    done.finish(|value| {
                        delivered.push(value);
                        Ok(())
                    })
                    .unwrap();
                }
            }
            if revoke == 3 {
                withdraw(&mut cache);
            }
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
