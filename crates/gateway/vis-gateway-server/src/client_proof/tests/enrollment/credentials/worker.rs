mod peers;
mod projects;
mod removal;
use super::*;
use crate::client_proof::{
    authority::Authority,
    session::{Members, Sessions, provision as owner_row},
    worker::{Caller, Grant, Permit, Policy, Source, Start, Worker},
};
use crate::store::project_admin::Right;
use projects::{LEFT, Projects, RIGHT};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    sync::atomic::{AtomicBool, AtomicU8, Ordering},
};
use vis_codec::lock::Lock;
use vis_guest::{
    CallId,
    jail::Jail,
    runtime::{Call, CallKind},
};
fn call(target: String) -> Call {
    Call {
        package: None,
        call: CallId("test".into()),
        target,
        kind: CallKind::Tool,
        arguments: Default::default(),
        context: Default::default(),
    }
}
use vis_store::NewSession;
use vis_store_sqlite::SqliteStore;
struct HostPolicy {
    gateway: IdentityId,
    owners: [(IdentityId, String); 2],
    entry: PathBuf,
    grants: Lock<[crate::store::project_admin::Execution; 3]>,
    agent: Lock<Option<Permit>>,
    direct_slot: Lock<&'static str>,
    agent_slot: Lock<&'static str>,
    active: AtomicBool,
    revoke_after: Lock<Option<u8>>,
    revision: AtomicU8,
    moved: AtomicBool,
    shared_project: bool,
}
impl Members for HostPolicy {
    fn owner(&self, gateway: IdentityId, human: IdentityId) -> Result<String, Invalid> {
        if gateway != self.gateway {
            return Err(Invalid);
        }
        self.owners
            .iter()
            .find(|(id, _)| *id == human)
            .map(|(_, row)| row.clone())
            .ok_or(Invalid)
    }
}
impl Policy for HostPolicy {
    fn delegation(&self) -> Result<Permit, Invalid> {
        self.agent.lock().clone().ok_or(Invalid)
    }
    fn execution(&self, t: Target, _: &str, source: Source) -> Result<Grant, Invalid> {
        if let Some(remaining) = self.revoke_after.get() {
            if remaining == 0 {
                self.active.store(false, Ordering::SeqCst);
                self.revoke_after.set(None);
            } else {
                self.revoke_after.set(Some(remaining - 1));
            }
        }
        if !self.active.load(Ordering::SeqCst) {
            return Err(Invalid);
        }
        let on_left = t.human == self.owners[0].0 || self.shared_project;
        let project = if on_left ^ self.moved.load(Ordering::SeqCst) {
            LEFT
        } else {
            RIGHT
        };
        let slot = match source {
            Source::Direct if self.moved.load(Ordering::SeqCst) && t.human == self.owners[0].0 => {
                "moved"
            }
            Source::Direct if t.human == self.owners[0].0 => self.direct_slot.get(),
            Source::Direct => "right",
            Source::Agent(_) => self.agent_slot.get(),
        };
        let ix = if t.human != self.owners[0].0 {
            1
        } else if self.moved.load(Ordering::SeqCst) {
            2
        } else {
            0
        };
        Ok(Grant {
            execution: self.grants.lock()[ix].clone(),
            checkpoint: self.entry.with_file_name(slot),
            project: project.into(),
            generation: [self.revision.load(Ordering::SeqCst); 32],
            entry: self.entry.clone(),
        })
    }
}
fn probe(dir: &Path, entry: &Path) {
    let source = dir.join("probe.c");
    let outside = dir.join("private");
    fs::write(&outside, b"PROVIDER_CONFIG_CANARY").unwrap();
    fs::write(
        &source,
        r#"
#include <fcntl.h>
#include <stdlib.h>
#include <unistd.h>
#include <errno.h>
static int denied(int mode) {
    if (open(PRIVATE_FILE, mode) >= 0) return 0;
#ifdef __linux__
    return errno == ENOENT;
#else
    return errno == EPERM || errno == EACCES;
#endif
}
int main(void) {
    if (getenv("HOME") || getenv("OPENAI_API_KEY") || getenv("VIS_HOME")) return 1;
    int file = open("workspace", O_CREAT | O_EXCL | O_WRONLY, 0600);
    if (file < 0 || write(file, "ok", 2)!=2 || close(file)) return 2;
    if (open("workspace", O_RDONLY)<0) return 3;
    if (!denied(O_RDONLY)) return 4;
    if (!denied(O_WRONLY)) return 5;
    if (fork()>=0 || (errno!=EPERM && errno!=EACCES)) return 6;
    char c; int n, count=0;
    while ((n=read(0,&c,1))>0) count++;
    if(count==2) {
        if (close(open("sleeping", O_CREAT | O_EXCL | O_WRONLY, 0600))) return 8;
        sleep(5);
        return 0;
    }
    while(count-->0) if(write(1,"x",1)!=1) return 7;
    return n!=0 || write(1,"x",1)!=1;
}
"#,
    )
    .unwrap();
    assert!(
        Command::new("/usr/bin/cc")
            .arg(source)
            .arg(format!("-DPRIVATE_FILE={:?}", outside))
            .arg("-o")
            .arg(entry)
            .status()
            .unwrap()
            .success()
    );
}
#[test]
fn requires_live_owner_and_project() {
    exercise(None);
}
#[test]
#[ignore = "requires pinned VIS_JAIL_TEST_RESOURCES and cc (Linux requires user namespaces)"]
fn real_private_worker() {
    // Set synthetic gateway secrets in a separate process, never in the test runner.
    const CHILD: &str = "VIS_TEST_PROVIDER_ENV";
    if std::env::var_os(CHILD).is_none() {
        let child = Command::new(std::env::current_exe().unwrap())
            .args([
                "--ignored",
                "--exact",
                std::thread::current().name().unwrap(),
            ])
            .env(CHILD, "1")
            .env("OPENAI_API_KEY", "GATEWAY_SECRET_CANARY")
            .env("VIS_HOME", "GATEWAY_HOME_CANARY")
            .output()
            .unwrap();
        assert!(
            child.status.success(),
            "{}",
            String::from_utf8_lossy(&child.stdout)
        );
        assert!(String::from_utf8_lossy(&child.stdout).contains("1 passed"));
        return;
    }
    assert!(std::env::var("OPENAI_API_KEY").is_ok_and(|value| value == "GATEWAY_SECRET_CANARY"));
    exercise(Some(
        std::env::var_os("VIS_JAIL_TEST_RESOURCES").unwrap().into(),
    ));
}
fn exercise(resources: Option<PathBuf>) {
    // The same directory is never a grant. Repeat with the same project ID too.
    for shared_project in [false, true] {
        exercise_pair(resources.as_deref(), shared_project);
    }
}
fn exercise_pair(resources: Option<&Path>, shared_project: bool) {
    let (_, dir) = crate::host::runtime::scratch::create("vis-worker-").unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let alice = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 3, 4),
        client: &history(Kind::Client, 5, 6),
    };
    let bob = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 7, 8),
        client: &history(Kind::Client, 9, 10),
    };
    fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&dir).unwrap();
    let mut registry = host(&gateway);
    let a = enroll(&mut db, &mut registry, &alice, 5);
    let b = target(&bob, Surface::Native);
    let e = Enrollment::issue(b, [9; 32], &bob, &registry).unwrap();
    let human = sign(&e, b.human, 7, Purpose::ClientEnrollment);
    let proof = sign(&e, b.client, 9, Purpose::ClientProof);
    e.finish(b, &bob, &mut registry, &human, &proof).unwrap();
    provision(&mut db, registry.rows.last().unwrap()).unwrap();
    registry.owner = Some(a.human);
    registry.member = Some(b.human);
    let auth = Authority::new(db, registry);
    let first = restart::login(&auth, &alice, 5, 0, None);
    let second = restart::login(&auth, &bob, 9, 0, None);
    let store = SqliteStore::open(dir.join("sessions")).unwrap();
    let mut projects = Projects::open(&dir, a.gateway);
    for right in [Right::Read, Right::Write, Right::Share] {
        assert!(projects.issue(0, LEFT, right).is_none());
    }
    let grants = [
        projects.issue(0, LEFT, Right::Execute).unwrap(),
        projects
            .issue(1, if shared_project { LEFT } else { RIGHT }, Right::Execute)
            .unwrap(),
        projects.issue(0, RIGHT, Right::Execute).unwrap(),
    ];
    let policy = HostPolicy {
        grants: Lock::new(grants),
        gateway: a.gateway,
        owners: [a, b].map(|t| (t.human, owner_row(&store, t.gateway, t.human).unwrap())),
        entry: dir.join("probe"),
        agent: Lock::new(None),
        direct_slot: Lock::new("left"),
        agent_slot: Lock::new("agent"),
        active: AtomicBool::new(false),
        revoke_after: Lock::new(None),
        revision: AtomicU8::new(1),
        moved: AtomicBool::new(false),
        shared_project,
    };
    let sessions = Sessions {
        authority: &auth,
        store: &store,
        members: &policy,
    };
    let input = NewSession {
        root: dir.to_str().unwrap().into(),
        ..Default::default()
    };
    let sid = sessions.create(&first, a, &alice, &input).unwrap();
    let other = sessions.create(&second, b, &bob, &input).unwrap();
    for slot in [
        "left",
        "right",
        "agent",
        "moved",
        "next",
        "queued",
        "renewed",
        "fresh-agent",
    ] {
        use std::os::unix::fs::DirBuilderExt;
        fs::DirBuilder::new()
            .mode(0o700)
            .create(dir.join(slot))
            .unwrap();
    }
    let left = Caller {
        source: Source::Direct,
        target: a,
        credential: &first,
        parties: &alice,
    };
    let right = Caller {
        source: Source::Direct,
        target: b,
        credential: &second,
        parties: &bob,
    };
    let bind = |who: &Caller<'_>, id: &str, mode| Worker::bind(&sessions, &policy, who, id, mode);
    assert!(bind(&left, &sid, Start::Create).is_err());
    policy.active.store(true, Ordering::SeqCst);
    assert!(bind(&right, &sid, Start::Create).is_err());
    assert!(bind(&left, &other, Start::Create).is_err());
    assert!(bind(&left, &sid, Start::Resume).is_err());
    let agent = Caller {
        source: Source::Agent([2; 32]),
        ..left
    };
    assert!(
        bind(
            &Caller {
                source: Source::Agent([3; 32]),
                ..left
            },
            &sid,
            Start::Create
        )
        .is_err()
    );
    assert!(bind(&agent, &sid, Start::Create).is_err());
    let authorize_agent = |execution, slot: &'static str| {
        policy.agent_slot.set(slot);
        let grant = Grant {
            execution,
            project: LEFT.into(),
            entry: policy.entry.clone(),
            checkpoint: dir.join(slot),
            generation: [1; 32],
        };
        policy
            .agent
            .replace(Some(Permit::issue(&agent, &sid, grant).unwrap()));
    };
    authorize_agent(policy.grants.lock()[0].clone(), "agent");
    assert!(
        bind(
            &Caller {
                source: Source::Agent([3; 32]),
                ..left
            },
            &sid,
            Start::Create
        )
        .is_err()
    );
    assert!(
        bind(
            &Caller {
                source: agent.source,
                ..right
            },
            &other,
            Start::Create
        )
        .is_err()
    );
    let same_owner = sessions.create(&first, a, &alice, &input).unwrap();
    assert!(bind(&agent, &same_owner, Start::Create).is_err());
    let mut child = bind(&agent, &sid, Start::Create).unwrap();
    let mut l = bind(&left, &sid, Start::Create).unwrap();
    let mut r = bind(&right, &other, Start::Create).unwrap();
    assert!(bind(&left, &sid, Start::Resume).is_err());
    assert!(l.binding(&agent).is_err());
    assert!(l.binding(&right).is_err());
    assert!(r.binding(&left).is_err());
    assert!(r.binding(&agent).is_err());
    assert!(child.binding(&right).is_err());
    assert!(bind(&right, &sid, Start::Resume).is_err());
    assert!(bind(&left, &other, Start::Resume).is_err());
    if shared_project {
        let alice_grant = policy.execution(a, &sid, Source::Direct).unwrap();
        let bob_grant = policy.execution(b, &other, Source::Direct).unwrap();
        assert_eq!(alice_grant.project, bob_grant.project);
        assert!(
            Permit::issue(
                &Caller {
                    source: agent.source,
                    ..right
                },
                &other,
                alice_grant
            )
            .is_err()
        );
        assert!(Permit::issue(&agent, &sid, bob_grant).is_err());
    }
    let ac = call(l.binding(&left).unwrap().tool);
    let bc = call(r.binding(&right).unwrap().tool);
    let cc = call(child.binding(&agent).unwrap().tool);
    assert_ne!(ac.target, bc.target);
    assert_ne!(ac.target, cc.target);
    // Existing handles, including the agent's, must recheck the grant
    // without an extension reload or a fresh client login.
    policy.active.store(false, Ordering::SeqCst);
    assert!(l.binding(&left).is_err());
    assert!(child.binding(&agent).is_err());
    policy.active.store(true, Ordering::SeqCst);
    policy.revision.store(2, Ordering::SeqCst);
    assert!(l.binding(&left).is_err());
    assert!(child.binding(&agent).is_err());
    // Restore the original fixture for the independent jail checks below.
    policy.revision.store(1, Ordering::SeqCst);
    assert!(Jail::load(&dir, &dir).is_err());
    if let Some(resources) = resources {
        use crate::client_proof::worker::leaf_spawns;

        probe(&dir, &policy.entry);
        let jail = Jail::load(resources, &dir).unwrap();
        let before = leaf_spawns();
        // A malformed or foreign call must stop before policy lookup, not just
        // return an error after starting a worker. The next lookup trips this latch.
        policy.revoke_after.set(Some(0));
        for name in [
            "shell",
            vis_guest::runtime::services::SHELL,
            vis_guest::runtime::services::SHELL_OPERATION,
            vis_guest::runtime::services::SHELL_WAIT,
            "task.operation",
            "session.pool",
            "council",
            "extension",
        ] {
            let foreign = call(name.into());
            assert!(l.invoke(&foreign, &left, &jail).is_err());
            assert!(r.invoke(&foreign, &right, &jail).is_err());
            assert!(child.invoke(&foreign, &agent, &jail).is_err());
        }
        assert!(r.invoke(&cc, &right, &jail).is_err());
        assert!(child.invoke(&bc, &agent, &jail).is_err());
        for bad in [
            Call {
                kind: CallKind::Callback,
                ..ac.clone()
            },
            Call {
                arguments: serde_json::Map::from_iter([("path".into(), "outside".into())]),
                ..ac.clone()
            },
            Call {
                context: serde_json::Map::from_iter([("session".into(), other.clone().into())]),
                ..ac.clone()
            },
            Call {
                package: Some("external".into()),
                ..ac.clone()
            },
        ] {
            assert!(l.invoke(&bad, &left, &jail).is_err());
        }
        assert!(l.invoke(&bc, &left, &jail).is_err());
        assert!(r.invoke(&ac, &right, &jail).is_err());
        assert!(child.invoke(&ac, &agent, &jail).is_err());
        assert_eq!(policy.revoke_after.take(), Some(0));
        assert_eq!(leaf_spawns(), before);
        // Revoke on the launch check after load and scratch creation.
        policy.revoke_after.set(Some(2));
        assert!(l.invoke(&ac, &left, &jail).is_err());
        assert!(!policy.active.load(Ordering::SeqCst));
        assert!(child.invoke(&cc, &agent, &jail).is_err());
        assert_eq!(leaf_spawns(), before);
        policy.active.store(true, Ordering::SeqCst);
        // Permit load, scratch, launch and input. Revoke before publish.
        // The next successful invocation must still see an empty checkpoint.
        policy.revoke_after.set(Some(4));
        assert!(l.invoke(&ac, &left, &jail).is_err());
        assert!(!policy.active.load(Ordering::SeqCst));
        assert_eq!(leaf_spawns(), (before.0 + 1, before.1 + 1));
        policy.active.store(true, Ordering::SeqCst);
        assert_eq!(&**l.invoke(&ac, &left, &jail).unwrap(), b"x");
        let direct = leaf_spawns();
        assert_eq!(direct, (before.0 + 2, before.1 + 2));
        assert!(l.invoke(&ac, &right, &jail).is_err());
        assert!(r.invoke(&bc, &left, &jail).is_err());
        assert!(r.invoke(&ac, &right, &jail).is_err());
        assert!(child.invoke(&ac, &agent, &jail).is_err());
        assert_eq!(leaf_spawns(), direct);
        assert_eq!(&**child.invoke(&cc, &agent, &jail).unwrap(), b"x");
        assert_eq!(leaf_spawns(), (direct.0 + 1, direct.1 + 1));
        drop(l);
        assert!(bind(&left, &sid, Start::Create).is_err());
        let mut l = bind(&left, &sid, Start::Resume).unwrap();
        let resumed = leaf_spawns();
        assert!(l.invoke(&ac, &left, &jail).is_err());
        assert_eq!(leaf_spawns(), resumed);
        let ac = call(l.binding(&left).unwrap().tool);
        assert_eq!(&**l.invoke(&ac, &left, &jail).unwrap(), b"xx");
        assert_eq!(&**r.invoke(&bc, &right, &jail).unwrap(), b"x");
        if shared_project {
            let alice_state = dir.join("left/worker.state");
            let bob_state = dir.join("right/worker.state");
            let saved = fs::read(&alice_state).unwrap();
            let other_state = fs::read(&bob_state).unwrap();
            fs::write(&alice_state, &other_state).unwrap();
            fs::write(&bob_state, &saved).unwrap();
            let swapped = leaf_spawns();
            assert!(l.invoke(&ac, &left, &jail).is_err());
            assert!(r.invoke(&bc, &right, &jail).is_err());
            assert_eq!(leaf_spawns(), swapped);
            assert_eq!(fs::read(&alice_state).unwrap(), other_state);
            assert_eq!(fs::read(&bob_state).unwrap(), saved);
            fs::write(&alice_state, saved).unwrap();
            fs::write(&bob_state, other_state).unwrap();
        }
        let start = std::time::Instant::now();
        assert!(l.invoke(&ac, &left, &jail).is_err());
        assert!(start.elapsed() < std::time::Duration::from_secs(4));
        // The two-byte checkpoint makes this leaf sleep past the timeout.
        policy.revoke_after.set(Some(4));
        assert!(l.invoke(&ac, &left, &jail).is_err());
        assert!(
            !policy.active.load(Ordering::SeqCst),
            "must recheck while child is running"
        );
        policy.active.store(true, Ordering::SeqCst);
        policy.moved.store(true, Ordering::SeqCst);
        let moved_before = leaf_spawns();
        assert!(l.invoke(&ac, &left, &jail).is_err());
        assert_eq!(leaf_spawns(), moved_before);
        let mut moved = bind(&left, &sid, Start::Create).unwrap();
        let mc = call(moved.binding(&left).unwrap().tool);
        assert_eq!(&**moved.invoke(&mc, &left, &jail).unwrap(), b"x");
        policy.revision.store(2, Ordering::SeqCst);
        let revised = leaf_spawns();
        assert!(moved.invoke(&mc, &left, &jail).is_err());
        assert_eq!(leaf_spawns(), revised);
        drop(moved);
        assert!(bind(&left, &sid, Start::Resume).is_err());
        policy.revision.store(1, Ordering::SeqCst);
        assert!(bind(&left, &sid, Start::Resume).is_ok());
        fs::copy(
            dir.join("left/worker.state"),
            dir.join("moved/worker.state"),
        )
        .unwrap();
        assert!(bind(&left, &sid, Start::Resume).is_err());
        policy.active.store(false, Ordering::SeqCst);
        assert!(r.invoke(&bc, &right, &jail).is_err());
        assert_eq!(leaf_spawns(), revised);
    } else {
        drop(l);
    }
    policy.active.store(true, Ordering::SeqCst);
    policy.moved.store(false, Ordering::SeqCst);
    policy.agent.take();
    assert!(bind(&left, &sid, Start::Resume).is_ok());
    assert!(child.binding(&agent).is_err());
    assert!(
        policy
            .execution(a, &sid, Source::Direct)
            .unwrap()
            .execution
            .guard(a, LEFT)
            .is_ok()
    );
    drop(child);
    authorize_agent(policy.grants.lock()[0].clone(), "agent");
    assert!(bind(&agent, &sid, Start::Resume).is_err());
    authorize_agent(policy.grants.lock()[0].clone(), "next");
    let child = bind(&agent, &sid, Start::Create).unwrap();
    projects.withdraw(0, LEFT);
    assert!(child.binding(&agent).is_err());
    assert!(r.binding(&right).is_ok());
    let replacement = projects.issue(0, LEFT, Right::Execute).unwrap();
    assert!(replacement.guard(a, LEFT).is_ok());
    assert!(child.binding(&agent).is_err());
    policy.grants.lock()[0] = replacement.clone();
    assert!(bind(&left, &sid, Start::Resume).is_err());
    drop(child);
    authorize_agent(replacement.clone(), "next");
    assert!(bind(&agent, &sid, Start::Resume).is_err());
    drop(r);
    policy.active.store(true, Ordering::SeqCst);
    policy.moved.store(false, Ordering::SeqCst);
    policy.revision.store(1, Ordering::SeqCst);
    // Bob keeps the same directory: only the project ID changes.
    policy.moved.store(true, Ordering::SeqCst);
    assert!(bind(&right, &other, Start::Resume).is_err());
    policy.moved.store(false, Ordering::SeqCst);
    assert!(bind(&right, &other, Start::Resume).is_ok());
    let original = fs::read(dir.join("right/worker.state")).unwrap();
    fs::copy(
        dir.join("left/worker.state"),
        dir.join("right/worker.state"),
    )
    .unwrap();
    assert!(bind(&right, &other, Start::Resume).is_err());
    fs::write(dir.join("right/worker.state"), original).unwrap();
    let mut pending = bind(&right, &other, Start::Resume).unwrap();
    let queued = call(pending.binding(&right).unwrap().tool);
    policy.direct_slot.set("renewed");
    let mut stale = bind(&left, &sid, Start::Create).unwrap();
    authorize_agent(replacement.clone(), "queued");
    let mut delegated = bind(&agent, &sid, Start::Create).unwrap();
    let direct_call = call(stale.binding(&left).unwrap().tool);
    let agent_call = call(delegated.binding(&agent).unwrap().tool);
    let cached = auth.resume(a, &alice, first.ticket()).unwrap();
    assert!(
        stale
            .binding(&Caller {
                credential: &cached,
                ..left
            })
            .is_ok()
    );
    assert!(
        delegated
            .binding(&Caller {
                credential: &cached,
                ..agent
            })
            .is_ok()
    );
    assert!(
        auth.dispatch_with_clock(
            &first,
            a,
            &alice,
            || Ok(|| Ok(())),
            || Ok((
                std::time::SystemTime::now() + std::time::Duration::from_secs(360),
                crate::client_proof::credentials::ticks()?,
            ))
        )
        .is_err()
    );
    let dispatch = |c: &Credential| auth.dispatch(c, a, &alice, || Ok(|| Ok(())));
    assert!(dispatch(&first).is_err());
    assert!(dispatch(&cached).is_err());
    let reopened = auth.resume(a, &alice, first.ticket()).unwrap();
    assert!(dispatch(&reopened).is_err());
    assert!(auth.dispatch(&second, b, &bob, || Ok(|| Ok(()))).is_ok());
    let renewed = restart::login(&auth, &alice, 5, 0, None);
    let fresh = Caller {
        credential: &renewed,
        ..left
    };
    let successor = Caller {
        credential: &renewed,
        ..agent
    };
    assert!(stale.binding(&fresh).is_err());
    if let Some(resources) = resources {
        use crate::client_proof::worker::leaf_spawns;
        let jail = Jail::load(resources, &dir).unwrap();
        let before = leaf_spawns();
        assert!(stale.invoke(&direct_call, &fresh, &jail).is_err());
        assert!(delegated.invoke(&agent_call, &successor, &jail).is_err());
        assert_eq!(leaf_spawns(), before);
    }
    drop(stale);
    assert!(bind(&fresh, &sid, Start::Resume).is_ok());
    assert!(delegated.binding(&successor).is_err());
    drop(delegated);
    assert!(bind(&successor, &sid, Start::Resume).is_err());
    policy.agent_slot.set("fresh-agent");
    let grant = policy.execution(a, &sid, successor.source).unwrap();
    policy
        .agent
        .replace(Some(Permit::issue(&successor, &sid, grant).unwrap()));
    assert!(bind(&successor, &sid, Start::Resume).is_err());
    assert!(bind(&successor, &sid, Start::Create).is_ok());
    assert!(pending.binding(&right).is_ok());
    let owner = crate::client_proof::authority::Client {
        authority: &auth,
        credential: &renewed,
        target: a,
        parties: &alice,
    };
    removal::interrupt(&owner, &mut pending, &right, &queued, &dir, resources);
    assert!(pending.binding(&right).is_err());
    drop(pending);
    assert!(bind(&right, &other, Start::Resume).is_err());
    assert!(sessions.create(&second, b, &bob, &input).is_err());
    assert!(sessions.create(&renewed, a, &alice, &input).is_ok());
    assert!(auth.dispatch(&second, b, &bob, || Ok(|| Ok(()))).is_err());
    projects.close(&replacement, a);
    assert!(replacement.guard(a, LEFT).is_err());
    drop(store);
    drop(auth);
    fs::remove_dir_all(dir).unwrap();
}
