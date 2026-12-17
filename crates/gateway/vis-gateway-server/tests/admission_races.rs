//! SIM-03 storage controls: single-use session claims and a one-slot local
//! agent budget. This does not test owner bootstrap, invite redemption or
//! delegated quota.

use std::env;
use std::fs;
use std::io::{self, BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::{Barrier, mpsc};
use std::thread;
use std::time::Duration;
use vis_store::{AgentCreate, AgentStore, NewSession, NewTurn, SessionStore, TurnStore};
use vis_store_sqlite::SqliteStore;
use vis_testkit::schedules::{ADMISSION, Outcome, Step, Trace};

const CHILD_CLAIM: &str = "VIS_TEST_ADMISSION_CLAIM";
const CHILD_ID: &str = "VIS_TEST_ADMISSION_ID";
const MESSAGE: &str = "admission: ";

struct Scratch(PathBuf);

impl Scratch {
    fn new() -> Self {
        let mut nonce = [0; 16];
        getrandom::fill(&mut nonce).unwrap();
        let path =
            env::temp_dir().join(format!("vis-admission-{:032x}", u128::from_ne_bytes(nonce)));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[derive(Clone, Copy, Debug)]
enum Claim {
    Session,
    Iteration,
}

impl Claim {
    fn create(self, store: &SqliteStore) -> String {
        let session = store
            .session_create(&NewSession {
                root: "/work".into(),
                claimed: Some(false),
                ..Default::default()
            })
            .unwrap();
        if matches!(self, Self::Session) {
            return session;
        }
        let turn = store
            .turn_create(&NewTurn {
                session_id: session.clone(),
                user_request: Some("Run one iteration".into()),
                ..Default::default()
            })
            .unwrap();
        store
            .agent_create(&AgentCreate {
                id: "00000000-0000-4000-8000-000000000001".into(),
                state_id: "00000000-0000-4000-8000-000000000002".into(),
                parent: session,
                turn,
                task: "Run one iteration".into(),
                session_title: "Agent".into(),
                title: None,
                role: "worker".into(),
                status: "queued".into(),
                model: "test-model".into(),
                provider: "test-provider".into(),
                budget: 1,
                inherited_turns: 0,
                files: None,
                key: "agent".into(),
                fingerprint: "agent".into(),
                checkpoint: serde_json::Value::Null,
                created_at: 1,
                after: None,
            })
            .unwrap()
            .session_id
    }

    fn read(self, store: &SqliteStore, id: &str) -> bool {
        match self {
            // Unclaimed root sessions do not appear in the production listing.
            Self::Session => !store
                .session_list(None)
                .unwrap()
                .iter()
                .any(|row| row.id == id),
            Self::Iteration => {
                let agent = store.agent_info(id).unwrap().unwrap();
                agent.iterations_used < agent.iteration_budget
            }
        }
    }

    fn commit(self, store: &SqliteStore, id: &str) -> bool {
        match self {
            Self::Session => store.session_claim(id).unwrap(),
            Self::Iteration => store.agent_claim_iteration(id).unwrap(),
        }
    }

    fn verify_reopen(self, path: &Path, id: &str) {
        let store = SqliteStore::open(path).unwrap();
        assert!(!self.read(&store, id), "{self:?} reopened with capacity");
        if matches!(self, Self::Iteration) {
            let agent = store.agent_info(id).unwrap().unwrap();
            assert_eq!((agent.iterations_used, agent.iteration_budget), (1, 1));
        }
        assert!(!self.commit(&store, id), "{self:?} accepted after reopen");
    }
}

#[test]
#[ignore = "subprocess entry point"]
fn admission_worker() {
    let Ok(kind) = env::var(CHILD_CLAIM) else {
        return;
    };
    let claim = match kind.as_str() {
        "session" => Claim::Session,
        "iteration" => Claim::Iteration,
        _ => panic!("unknown admission claim: {kind}"),
    };
    let id = env::var(CHILD_ID).unwrap();
    assert_eq!(fs::read_to_string("worker-id").unwrap(), id);
    assert!(Path::new("store.db").is_file());
    let store = SqliteStore::open(".").unwrap();
    let mut out = io::stdout().lock();
    // Start a new line after the test harness's status prefix.
    writeln!(out, "\n{MESSAGE}ready").unwrap();
    out.flush().unwrap();
    for input in io::stdin().lock().lines() {
        let allowed = match input.unwrap().as_str() {
            "read" => claim.read(&store, &id),
            "commit" => claim.commit(&store, &id),
            op => panic!("unknown admission operation: {op}"),
        };
        writeln!(out, "{MESSAGE}{allowed}").unwrap();
        out.flush().unwrap();
    }
}

struct Worker {
    child: Child,
    output: mpsc::Receiver<String>,
}

impl Worker {
    fn start(path: &Path, claim: Claim, id: &str) -> Self {
        // Same-process opens share a writer pool. Use a second process to get
        // an independent SQLite writer for the same database file.
        fs::write(path.join("worker-id"), id).unwrap();
        let mut child = Command::new(env::current_exe().unwrap())
            .args(["--exact", "admission_worker", "--ignored", "--nocapture"])
            .current_dir(path)
            .env(
                CHILD_CLAIM,
                match claim {
                    Claim::Session => "session",
                    Claim::Iteration => "iteration",
                },
            )
            .env(CHILD_ID, id)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let lines = BufReader::new(child.stdout.take().unwrap());
        let (send, output) = mpsc::channel();
        thread::spawn(move || {
            for line in lines.lines() {
                let Ok(line) = line else { break };
                if let Some(value) = line.strip_prefix(MESSAGE)
                    && send.send(value.to_owned()).is_err()
                {
                    break;
                }
            }
        });
        let worker = Self { child, output };
        assert_eq!(worker.message(), "ready");
        worker
    }

    fn message(&self) -> String {
        self.output
            .recv_timeout(Duration::from_secs(15))
            .expect("admission worker did not reply")
    }

    fn step(&mut self, op: &str) -> bool {
        let input = self.child.stdin.as_mut().unwrap();
        writeln!(input, "{op}").unwrap();
        self.message().parse().unwrap()
    }

    fn finish(mut self) {
        drop(self.child.stdin.take());
        let status = self.wait_for_exit().unwrap().expect("worker did not exit");
        assert!(status.success(), "admission worker exited: {status}");
    }

    // Bound shutdown, not the ordering of the admission operations.
    fn wait_for_exit(&mut self) -> io::Result<Option<std::process::ExitStatus>> {
        let start = std::time::Instant::now();
        loop {
            let status = self.child.try_wait()?;
            if status.is_some() || start.elapsed() >= Duration::from_secs(15) {
                return Ok(status);
            }
            thread::sleep(Duration::from_millis(5));
        }
    }
}

impl Drop for Worker {
    fn drop(&mut self) {
        drop(self.child.stdin.take());
        if matches!(self.child.try_wait(), Ok(Some(_))) {
            return;
        }
        let _ = self.child.kill();
        let _ = self.wait_for_exit();
    }
}

fn decision(allowed: bool) -> Outcome {
    if allowed {
        Outcome::Allow
    } else {
        Outcome::Deny
    }
}

fn replay(claim: Claim, trace: Trace) {
    let dir = Scratch::new();
    let store = SqliteStore::open(&dir.0).unwrap();
    let id = claim.create(&store);
    let mut worker = Worker::start(&dir.0, claim, &id);
    let mut read_a = None;
    let mut read_b = None;
    let mut stale = trace;
    for (step, expected) in &mut stale {
        let (actual, unchecked) = match *step {
            Step::ReadA => {
                let seen = decision(claim.read(&store, &id));
                read_a = Some(seen);
                (seen, seen)
            }
            Step::ReadB => {
                let seen = decision(worker.step("read"));
                read_b = Some(seen);
                (seen, seen)
            }
            Step::CommitA => (decision(claim.commit(&store, &id)), read_a.unwrap()),
            Step::CommitB => (decision(worker.step("commit")), read_b.unwrap()),
            step => panic!("unexpected admission step: {step:?}"),
        };
        assert_eq!(actual, *expected, "{claim:?} {trace:?}: {step:?}");
        // Negative control: admit from the real prior read, with no live check.
        *expected = unchecked;
    }
    let mismatch = stale
        .iter()
        .zip(trace)
        .position(|(actual, expected)| *actual != expected);
    let both_read_first = matches!(trace[1].0, Step::ReadA | Step::ReadB);
    assert_eq!(
        mismatch,
        both_read_first.then_some(3),
        "{claim:?} {trace:?}"
    );
    if both_read_first {
        assert_eq!(stale[3].1, Outcome::Allow);
    }
    worker.finish();
    drop(store);
    claim.verify_reopen(&dir.0, &id);
}

#[test]
fn sqlite_replays_all_admission_schedules() {
    for claim in [Claim::Session, Claim::Iteration] {
        for trace in ADMISSION {
            replay(claim, trace);
        }
    }
}

#[test]
fn sqlite_concurrent_claims_admit_exactly_one() {
    for claim in [Claim::Session, Claim::Iteration] {
        let dir = Scratch::new();
        let store = SqliteStore::open(&dir.0).unwrap();
        let id = claim.create(&store);
        let mut worker = Worker::start(&dir.0, claim, &id);
        assert!(claim.read(&store, &id));
        assert!(worker.step("read"));
        // Release both starts after both reads, without prescribing a winner.
        let start = Barrier::new(2);
        let (a, b) = thread::scope(|scope| {
            let remote = scope.spawn(|| {
                start.wait();
                worker.step("commit")
            });
            start.wait();
            (claim.commit(&store, &id), remote.join().unwrap())
        });
        assert_ne!(a, b, "{claim:?}: A={a}, B={b}");
        worker.finish();
        drop(store);
        claim.verify_reopen(&dir.0, &id);
    }
}
