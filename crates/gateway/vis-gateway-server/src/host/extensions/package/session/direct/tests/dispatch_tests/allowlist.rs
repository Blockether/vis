use super::*;
use crate::host::extensions::package::session::direct::allowlist::Allowlist;
use std::sync::atomic::AtomicU64;

#[tokio::test]
async fn unapproved_ids_are_neither_listed_nor_callable() {
    let list = Allowlist::new(PathBuf::new());
    let caller = target().caller;
    let resource = Resource::Session("one".into());
    assert!(list.discover(caller, &resource).unwrap().is_empty());
    assert!(
        list.call(caller, &resource, "private-tool", b"{}")
            .await
            .is_err()
    );
    assert!(list.revoke(caller, &resource, "private-tool").is_err());
}

fn reviewed(frozen: &Snapshot, owner: &'static str, clock: Arc<AtomicU64>) -> Review {
    let tree = tree_digest(&frozen.root).unwrap();
    let hash = vis_codec::etag::sha256(&fs::read(&frozen.installed).unwrap());
    Arc::new(move || {
        let current = permit_for(
            Context {
                boundary: Boundary::OtherUserLocal,
                jail_configured: true,
                jail_available: true,
            },
            true,
            &[],
            hash,
            &tree,
            owner,
            Argument::CallerScalar,
        )?;
        let authority = approval::authority(&current, "gateway", "caller");
        Current::new(current, authority, clock.load(Ordering::SeqCst))
    })
}

#[test]
#[cfg_attr(target_os = "linux", ignore = "requires user namespaces")]
fn a_revoked_consent_generation_cannot_publish_after_regrant() {
    use std::{
        sync::{Mutex, mpsc},
        time::Duration,
    };

    let list = Allowlist::new(PathBuf::new());
    let caller = target().caller;
    let provider = Actor::User {
        audience: "gateway",
        subject: "provider",
    };
    let resource = Resource::Session("one".into());
    let fixture = Scratch(crate::host::runtime::scratch::create("vis-ext-").unwrap().1);
    let probe = fixture.0.join("never-run");
    fs::write(&probe, b"not an executable").unwrap();
    let frozen = snapshot(&probe);
    let review = reviewed(&frozen, "provider", Arc::new(AtomicU64::new(10)));
    let draft = list.stage(review().unwrap(), 50).unwrap();
    let old = draft.offer().id.clone();
    assert!(list.discover(caller, &resource).unwrap().is_empty());
    assert!(list.stage(review().unwrap(), 50).is_err());
    let (reviewing, started) = mpsc::channel();
    let (resume, wait) = mpsc::channel();
    let wait = Mutex::new(wait);
    let current = review.clone();
    let blocked: Review = Arc::new(move || {
        let result = current();
        reviewing.send(()).unwrap();
        wait.lock()
            .unwrap()
            .recv_timeout(Duration::from_secs(5))
            .unwrap();
        result
    });
    let freeze = || Box::new(|| panic!("discovery and consent do not freeze a package"));
    std::thread::scope(|scope| {
        let publishing = scope.spawn(|| draft.approve(blocked, freeze()));
        started.recv_timeout(Duration::from_secs(5)).unwrap();
        list.revoke(provider, &resource, &old).unwrap();
        let fresh = list
            .stage(review().unwrap(), 50)
            .unwrap()
            .approve(review.clone(), freeze())
            .unwrap();
        assert_ne!(fresh.id, old);
        resume.send(()).unwrap();
        assert!(publishing.join().unwrap().is_err());
        let visible = list.discover(caller, &resource).unwrap();
        assert_eq!(visible.len(), 1);
        assert_eq!(visible[0].id, fresh.id);
    });
}

pub(super) async fn exercise(resources: &Path, probe: &Path, raw: &[u8]) {
    for withdraw in [false, true] {
        let owner = if withdraw {
            "allowlist-withdraw"
        } else {
            "allowlist-success"
        };
        let caller = target().caller;
        let provider = Actor::User {
            audience: "gateway",
            subject: owner,
        };
        let outsider = Actor::User {
            audience: "other-gateway",
            subject: "caller",
        };
        let resource = Resource::Session("one".into());
        let sibling = Resource::Session("two".into());
        let space = Resource::Space("one".into());
        let clock = Arc::new(AtomicU64::new(10));
        let review = reviewed(&snapshot(probe), owner, clock.clone());
        let list = Allowlist::new(resources.to_owned());
        let (frozen, mut runs) = tokio::sync::mpsc::unbounded_channel();
        let approve = || {
            let events = frozen.clone();
            let probe = probe.to_owned();
            list.stage(review().unwrap(), 50)?.approve(
                review.clone(),
                Box::new(move || {
                    let frozen = snapshot(&probe);
                    events.send(frozen.scratch.0.join("direct")).unwrap();
                    Ok(frozen)
                }),
            )
        };
        let old = approve().unwrap();
        assert!(approve().is_err(), "duplicate active approval");
        list.revoke(provider, &resource, &old.id).unwrap();
        let grant = approve().unwrap();
        assert_ne!(grant.id, old.id);
        assert_eq!(grant.provider, owner);
        assert_eq!(grant.export, "sample");
        assert_eq!(grant.expires_at, 50);
        let offers = list.discover(caller, &resource).unwrap();
        assert_eq!(offers.len(), 1);
        assert_eq!(offers[0].id, grant.id);
        for (actor, scope) in [
            (outsider, &resource),
            (provider, &resource),
            (caller, &sibling),
            (caller, &space),
        ] {
            assert!(list.discover(actor, scope).unwrap().is_empty());
            assert!(list.call(actor, scope, &grant.id, raw).await.is_err());
        }
        for id in [old.id.as_str(), "private-tool", "echo", "shell"] {
            assert!(list.call(caller, &resource, id, raw).await.is_err());
        }
        assert!(list.revoke(caller, &resource, &grant.id).is_err());
        assert!(list.revoke(provider, &sibling, &grant.id).is_err());
        assert!(
            list.call(caller, &resource, &grant.id, br#"{"pid":1,"pid":2}"#)
                .await
                .is_err()
        );
        assert!(runs.try_recv().is_err(), "denied paths froze a package");
        let work = list.call(caller, &resource, &grant.id, raw);
        tokio::pin!(work);
        tokio::select! {
            result = &mut work => panic!("completed before the leaf started: {result:?}"),
            run = runs.recv() => {
                let run = run.unwrap();
                tokio::select! {
                    result = &mut work => panic!("completed before the leaf became ready: {result:?}"),
                    () = started(&run) => {}
                }
                assert!(run.join("called").exists());
                if withdraw {
                    list.revoke(provider, &resource, &grant.id).unwrap();
                    assert!(tokio::time::timeout(std::time::Duration::from_secs(2), &mut work)
                        .await.unwrap().is_err());
                } else {
                    fs::write(run.join("release"), []).unwrap();
                    // The native probe is the only executor and waits on this marker.
                    assert_eq!(work.await.unwrap(), "done");
                    clock.store(50, Ordering::SeqCst);
                }
            }
        }
        assert!(list.discover(caller, &resource).unwrap().is_empty());
        assert!(list.call(caller, &resource, &grant.id, raw).await.is_err());
        assert!(
            runs.try_recv().is_err(),
            "expired or revoked path froze a package"
        );
    }
}
