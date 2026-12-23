//! Each positive control has fresh membership and an explicit export. Role
//! alone cannot supply either. The budget counts launches, not user billing.
use super::*;
use crate::policy_cases::{Case, cases};

fn request(case: Case) -> dispatch::Target<'static> {
    dispatch::Target {
        caller: Actor::User {
            audience: "gateway",
            subject: case.caller,
        },
        owner: case.peer,
        ..target()
    }
}

fn review(case: Case, frozen: &Snapshot, pid: u32, member: bool) -> Review {
    let tree = tree_digest(&frozen.root).unwrap();
    let hash = vis_codec::etag::sha256(&fs::read(&frozen.installed).unwrap());
    Arc::new(move || {
        let mut current = permit_for(
            Context {
                boundary: Boundary::OtherUserLocal,
                jail_configured: true,
                jail_available: true,
            },
            true,
            &[],
            hash,
            &tree,
            case.peer,
            Argument::Fixed(json!(pid)),
        )?;
        current.effects = Effects::MayWrite;
        current.repeats.deterministic = false;
        current.repeats.idempotent = false;
        let mut authority = approval::authority(&current, "gateway", case.caller);
        if !member {
            authority.grants.remove(&Layer::Council);
        }
        Current::new(current, authority, 10)
    })
}

pub(super) async fn exercise(resources: &Path, probe: &Path, pid: u32) {
    for case in cases() {
        let id = |probe: &str| format!("tools.{probe}.{}.{}", case.label, case.direction);
        let frozen = snapshot(probe);
        let run = frozen.scratch.0.join("direct");
        let mut cache = Cache::isolated();
        let initial = review(case, &frozen, pid, case.role.is_some());
        let fresh = review(case, &frozen, pid, true);
        let allowed = cache.approve(fresh().unwrap(), 50, &initial).is_ok();
        assert_eq!(allowed, case.active, "{}", id("export"));
        let submit = |cache: &Cache, target, raw: &[u8]| {
            dispatch::queue(target, cache, fresh.clone(), &frozen, resources, raw)
        };
        assert_eq!(
            submit(&cache, request(case), b"{}").is_ok(),
            case.active,
            "{}",
            id("export")
        );
        cache.approve(fresh().unwrap(), 50, &fresh).unwrap();
        for export in ["echo", "private-tool", "shell"] {
            assert!(
                submit(
                    &cache,
                    dispatch::Target {
                        export,
                        ..request(case)
                    },
                    b"{}"
                )
                .is_err(),
                "{}",
                id("export")
            );
        }
        for raw in [br#"{"pid":1}"#.as_slice(), br#"{"extra":1}"#] {
            assert!(
                submit(&cache, request(case), raw).is_err(),
                "{}",
                id("arguments")
            );
        }
        let queue = |cache: &Cache| submit(cache, request(case), b"{}");
        let old = queue(&cache).unwrap();
        cache.revoke();
        cache.approve(fresh().unwrap(), 50, &fresh).unwrap();
        assert!(old.dispatch().await.is_err(), "{}", id("queue"));
        drained(&cache, 0).await;
        assert!(!run.exists(), "{}", id("queue"));
        eprintln!("policy-case: {}", id("queue"));

        // Keep both results alive until the race is decided.
        let winner = {
            let start = std::sync::Barrier::new(2);
            let race = || {
                start.wait();
                queue(&cache)
            };
            std::thread::scope(|workers| {
                let a = workers.spawn(race);
                let b = race();
                let a = a.join().unwrap();
                assert_ne!(a.is_ok(), b.is_ok(), "{}", id("quota"));
                a.or(b).unwrap()
            })
        };
        let completion = winner.run(CallId("probe".into())).await.unwrap();
        assert_eq!(
            completion.finish().unwrap(),
            json!("done"),
            "{}",
            id("arguments")
        );
        eprintln!("policy-case: {}", id("arguments"));
        assert!(run.join("called").is_file(), "{}", id("export"));
        eprintln!("policy-case: {}", id("export"));
        drained(&cache, 1).await;
        assert!(queue(&cache).is_err(), "{}", id("quota"));
        eprintln!("policy-case: {}", id("quota"));
    }
}
