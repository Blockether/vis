//! A supervisor keeps the browser origin, public evidence and test anchors.
//! The browser posts to each restarted gateway on the original port. The
//! inherited socket carries fixture control and previous credentials only.
mod folders;
mod personal;
mod projects;
use super::*;
use crate::client_proof::{authority::Authority, invitation::admission::restore_browser};
use std::{
    env,
    io::{self, Read},
    os::{
        fd::{AsFd, OwnedFd},
        unix::net::UnixStream,
    },
    path::{Path, PathBuf},
    time::Duration,
};
use vis_crypto::genesis::Genesis;
use vis_store_sqlite::credentials::Credentials;
use zeroize::Zeroizing;

const CHILD: &str = "VIS_TEST_BROWSER_RESTART";
const TEST: &str =
    "client_proof::tests::enrollment::invitation::admission::browser::process::gateway_child";
const WAIT: Duration = Duration::from_secs(60);

#[derive(serde::Serialize, serde::Deserialize)]
pub(super) struct Restart {
    pub admission: PathBuf,
    pub seal: Head,
    pub evidence: [String; 2],
    pub member: Head,
    pub display_name: Option<String>,
    pub signature: String,
    pub owner: [String; 2],
}

pub(super) struct Guard(pub std::process::Child);
impl Guard {
    pub(super) fn finish(mut self) {
        let deadline = std::time::Instant::now() + WAIT;
        loop {
            if let Some(status) = self.0.try_wait().unwrap() {
                assert!(status.success());
                return;
            }
            assert!(std::time::Instant::now() < deadline, "child exit timed out");
            std::thread::sleep(Duration::from_millis(10));
        }
    }
}
impl Drop for Guard {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

fn send(pipe: &mut UnixStream, bytes: &[u8]) {
    pipe.write_all(&u32::try_from(bytes.len()).unwrap().to_be_bytes())
        .unwrap();
    pipe.write_all(bytes).unwrap();
}
fn read(pipe: &mut UnixStream) -> Vec<u8> {
    let mut len = [0; 4];
    pipe.read_exact(&mut len).unwrap();
    let size = usize::try_from(u32::from_be_bytes(len)).unwrap();
    assert!(size <= 512 * 1024);
    let mut bytes = vec![0; size];
    pipe.read_exact(&mut bytes).unwrap();
    bytes
}

fn launch(home: &Path, port: u16, digest: &str) -> (Guard, UnixStream) {
    let (parent, child) = UnixStream::pair().unwrap();
    parent.set_read_timeout(Some(WAIT)).unwrap();
    parent.set_write_timeout(Some(WAIT)).unwrap();
    let mut gateway = Guard(
        Command::new(env::current_exe().unwrap())
            .args(["--exact", TEST, "--ignored", "--nocapture"])
            .env_clear()
            .env("VIS_REPORT_DIGEST", digest)
            .env(
                "VIS_JAIL_TEST_RESOURCES",
                env::var_os("VIS_JAIL_TEST_RESOURCES").unwrap(),
            )
            .current_dir(home)
            .env("HOME", home)
            .env("VIS_HOME", home)
            .env("TMPDIR", home)
            .env(CHILD, port.to_string())
            .stdin(Stdio::from(OwnedFd::from(child)))
            .stdout(Stdio::piped())
            .spawn()
            .unwrap(),
    );
    let stdout = gateway.0.stdout.take().unwrap();
    let (ready, wait) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        for line in BufReader::new(stdout).lines().map_while(Result::ok) {
            if line.contains("vis-agent gateway listening on ") {
                let _ = ready.send(());
            }
        }
    });
    wait.recv_timeout(WAIT).unwrap();
    (gateway, parent)
}

impl Restart {
    pub(super) fn run(
        self,
        dir: &Path,
        slot: &Slot,
        prior: &[u8; 64],
        mut proof: Vec<u8>,
        port: u16,
        exchange: &mut dyn FnMut(&[u8], &str, bool),
    ) {
        let (_, home) = crate::host::runtime::scratch::create("vis-login-home-").unwrap();
        let home = home.canonicalize().unwrap();
        let (_, workspace) = crate::host::runtime::scratch::create("vis-host-folders-").unwrap();
        for name in ["Reports", "Private", "Unlisted"] {
            std::fs::create_dir(workspace.join(name)).unwrap();
        }
        std::fs::write(workspace.join("Reports/proof.txt"), "Owner report").unwrap();
        let digest = crate::host::extensions::package::report::build(&home).unwrap();
        // One active membership fixture, not a grant derived from a login.
        std::fs::write(
            home.join("fixture.json"),
            serde_json::to_vec(&(self, dir.canonicalize().unwrap(), &workspace)).unwrap(),
        )
        .unwrap();
        // The supervisor retains the original directory and the inert project
        // record. It never forwards an access grant between child processes.
        let reports =
            crate::client_proof::authority::picker::Directory::pin(&workspace.join("Reports"))
                .unwrap();
        let mut saved = Vec::new();
        let mut ticket = Zeroizing::new(*prior);
        for phase in 0..3 {
            let (child, mut pipe) = launch(&home, port, &digest);
            let config = serde_json::to_vec(&(phase, *slot.0.lock().unwrap())).unwrap();
            send(&mut pipe, &config);
            if phase == 1 {
                reports.verify().unwrap();
                send(&mut pipe, &saved);
            }
            if phase < 2 {
                pipe.write_all(&*ticket).unwrap();
                send(&mut pipe, &proof);
                let mut login = |owner| {
                    let doc = read(&mut pipe);
                    let key = String::from_utf8(read(&mut pipe)).unwrap();
                    exchange(&doc, &key, owner);
                    pipe.write_all(&[1]).unwrap();
                };
                login(phase == 0);
                login(phase != 0);
                pipe.read_exact(&mut *ticket).unwrap();
                proof = read(&mut pipe);
                if phase == 0 {
                    saved = read(&mut pipe);
                }
            }
            let mut next = [0; 32];
            pipe.read_exact(&mut next).unwrap();
            child.finish();
            let mut anchor = slot.0.lock().unwrap();
            assert_eq!(next == *anchor, phase == 2);
            *anchor = next;
        }
        std::fs::remove_dir_all(home).unwrap();
        std::fs::remove_dir_all(workspace).unwrap();
    }
}

pub(super) fn verified(raw: &str, kind: Kind) -> Genesis {
    let [doc, proof, recovery]: [String; 3] = serde_json::from_str(raw).unwrap();
    let id = IdentityId::from_genesis(doc.as_bytes()).unwrap();
    Genesis::verify(
        kind,
        id,
        doc.as_bytes(),
        proof.as_bytes(),
        recovery.as_bytes(),
    )
    .unwrap()
}

fn serve_login(
    mut pipe: UnixStream,
    key: String,
    tickets: Vec<String>,
    post: std::sync::mpsc::Receiver<crate::server::test_login::Post>,
) {
    pipe.set_read_timeout(Some(WAIT)).unwrap();
    let (state, dir, workspace): (Restart, PathBuf, PathBuf) =
        serde_json::from_slice(&std::fs::read("fixture.json").unwrap()).unwrap();
    let (phase, anchor): (u8, Head) = serde_json::from_slice(&read(&mut pipe)).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let scope = Scope {
        gateway: *gateway.id().as_bytes(),
        owner: *verified(&state.owner[0], Kind::Human).id().as_bytes(),
    };
    let ledger = Ledger::open(
        &state.admission,
        scope,
        Slot(Arc::new(Mutex::new(state.seal))),
    )
    .unwrap();
    let slot = Slot(Arc::new(Mutex::new(anchor)));
    let db = Credentials::open(&dir, slot.clone()).unwrap();
    let mut live = host(&gateway);
    let genesis = verified(&state.evidence[0], Kind::Human);
    let person = genesis.human_id().unwrap();
    let human = History::restore(genesis, [], &live).unwrap();
    let client = History::restore(verified(&state.evidence[1], Kind::Client), [], &live).unwrap();
    assert_eq!(*human.id().as_bytes(), state.member);
    live.member = Some(human.id());
    let p = Parties {
        gateway: &gateway,
        human: &human,
        client: &client,
    };
    let restored = restore_browser(&ledger, &db, &p, &mut live);
    if phase == 2 {
        assert!(restored.is_err());
        assert!(live.rows.is_empty());
    } else {
        let target = restored.unwrap();
        let (decision, _) = ledger
            .registration(*target.client.as_bytes())
            .unwrap()
            .unwrap();
        assert_eq!(decision.outcome, Outcome::Member);
        assert_eq!(decision.human, state.member);
        assert_eq!(decision.scope, scope);
        assert_eq!(decision.client, *target.client.as_bytes());
        assert_eq!(target.surface, Surface::Browser);
        let name = state.display_name.as_deref();
        assert!(name.is_none_or(preview::display_allowed));
        let verify = |id, name| {
            vis_crypto::genesis::profile::View {
                id,
                revision: 1,
                name,
            }
            .verify(&human, &live, state.signature.as_bytes())
        };
        assert!(verify(decision.request, Some("Mallory")).is_err());
        let mut wrong = decision.request;
        wrong[0] ^= 1;
        assert!(verify(wrong, name).is_err());
        verify(decision.request, name).unwrap();
        let member = personal::Applicant { person, name };
        let label = member.label();
        let owner = personal::Owner::restore(&state.owner, &gateway, &db, &mut live);
        assert_eq!(*owner.target.human.as_bytes(), scope.owner);
        live.owner = Some(owner.target.human);
        let record = (phase == 1).then(|| serde_json::from_slice(&read(&mut pipe)).unwrap());
        let mut operator = folders::operator(db, live, owner.target, &workspace);
        // A separate host decision on each launch, including after withdrawal.
        operator
            .approve(
                owner.target,
                crate::client_proof::authority::picker::Scope::Scoped(workspace.clone()),
            )
            .unwrap();
        let a = operator.authority();
        let mut prior = Zeroizing::new([0; 64]);
        pipe.read_exact(&mut *prior).unwrap();
        assert!(a.resume(target, &p, &prior).is_ok());
        let replay = a.issue(target, &p, None).unwrap();
        assert!(a.finish(replay, target, &p, &read(&mut pipe)).is_err());
        let alice = if phase == 0 {
            let (credential, review) = owner.login(
                &operator,
                &gateway,
                &mut pipe,
                &post,
                &key,
                (&tickets[5], true, member),
            );
            assert!(review.is_none());
            Some(credential)
        } else {
            None
        };
        let key = if phase == 0 { &tickets[1] } else { &key };
        let login = a.issue(target, &p, None).unwrap();
        send(&mut pipe, login.document().unwrap());
        send(&mut pipe, key.as_bytes());
        let login_post = post.recv_timeout(WAIT).unwrap();
        let current = a.finish(login, target, &p, &login_post.proof).unwrap();
        assert!(a.resume(target, &p, &prior).is_err());
        assert!(a.resume(target, &p, current.ticket()).is_ok());
        let page = |token| personal::page(a, &current, target, &p, &ledger, state.member, token);
        assert!(personal::page(a, &current, target, &p, &ledger, scope.owner, None).is_err());
        login_post
            .accepted
            .send(page(Some(if phase == 0 { &tickets[2] } else { &tickets[3] })).unwrap())
            .unwrap();
        if phase == 0 {
            let create = post.recv_timeout(WAIT).unwrap();
            let id = personal::create(a, &current, target, &p, &ledger, &create.proof).unwrap();
            let response = page(Some(&tickets[65])).unwrap();
            assert_eq!(
                serde_json::from_slice::<serde_json::Value>(&response).unwrap()["sessions"],
                json!([{"id":id,"title":null}])
            );
            let files = personal::files(a, &current, target, &p, &ledger, &id).unwrap();
            let ticket = Zeroizing::new(*current.ticket());
            let browser = projects::Browser {
                member: personal::member_policy(target, &ledger, state.member).unwrap(),
                operator,
                workspace,
                label,
                current,
                target,
                gateway,
                human,
                client,
            };
            let selected = projects::exercise(
                (browser, owner, alice.unwrap()),
                person,
                files,
                create,
                response,
                &post,
                &tickets[3..],
            );
            let mut ack = [0];
            pipe.read_exact(&mut ack).unwrap();
            assert_eq!(ack, [1]);
            pipe.write_all(&*ticket).unwrap();
            send(&mut pipe, &login_post.proof);
            send(&mut pipe, &serde_json::to_vec(&selected).unwrap());
            pipe.write_all(&*slot.0.lock().unwrap()).unwrap();
            return;
        }
        let mut ack = [0];
        pipe.read_exact(&mut ack).unwrap();
        assert_eq!(ack, [1]);

        if phase == 1 {
            let (alice, review) = owner.login(
                &operator,
                &gateway,
                &mut pipe,
                &post,
                &tickets[1],
                (&tickets[2], false, member),
            );
            let (operator, owner, gateway, alice) = folders::resume(
                (operator, owner, gateway, alice),
                record.unwrap(),
                &workspace,
                &post,
                [&tickets[65], &tickets[4]],
            );
            let a = operator.authority();
            let p = Parties {
                gateway: &gateway,
                human: &human,
                client: &client,
            };
            let page =
                |token| personal::page(a, &current, target, &p, &ledger, state.member, token);
            let parties = owner.parties(&gateway);
            // Both logins are live. Bob cannot resolve a session title using
            // a valid ID copied from Alice's personal project.
            let bob: serde_json::Value = serde_json::from_slice(&page(None).unwrap()).unwrap();
            let alice_page: serde_json::Value = serde_json::from_slice(
                &personal::overview(a, &alice, owner.target, &parties, owner.policy(), None)
                    .unwrap(),
            )
            .unwrap();
            assert_eq!(bob["count"], 1);
            let bob_id = bob["sessions"][0]["id"].as_str().unwrap();
            assert_eq!(bob["sessions"], json!([{"id":bob_id,"title":null}]));
            assert!(personal::files(a, &current, target, &p, &ledger, bob_id).is_ok());
            let bob_client = || crate::client_proof::authority::Client {
                authority: a,
                credential: &current,
                target,
                parties: &p,
            };
            let bob_policy = personal::member_policy(target, &ledger, state.member).unwrap();
            let open = post.recv_timeout(WAIT).unwrap();
            let prior_open = open.proof.clone();
            personal::show_history(open, bob_client(), &bob_policy, &tickets[58]);
            let owner_sessions = alice_page["sessions"].as_array().unwrap();
            assert_eq!(owner_sessions.len(), 3);
            for row in owner_sessions {
                assert_eq!(row.as_object().unwrap().len(), 2);
                assert!(row["title"].is_string());
                let id = row["id"].as_str().unwrap();
                assert_ne!(id, bob_id);
                for project in [&bob["id"], &alice_page["id"]] {
                    let forged =
                        serde_json::to_vec(&json!({"project":project,"history":id})).unwrap();
                    assert!(
                        personal::read_history(bob_client(), &bob_policy, &forged, |_| || panic!(
                            "foreign history"
                        ))
                        .is_err()
                    );
                }
                assert!(personal::files(a, &current, target, &p, &ledger, id).is_err());
            }
            let request = post.recv_timeout(WAIT).unwrap();
            #[derive(serde::Deserialize)]
            #[serde(deny_unknown_fields)]
            struct Confirm {
                remove: Head,
            }
            let input: Confirm = serde_json::from_slice(&request.proof).unwrap();
            assert_eq!(input.remove, state.member);
            crate::client_proof::authority::Client {
                authority: a,
                credential: &alice,
                target: owner.target,
                parties: &parties,
            }
            .confirm_removal(review.unwrap(), &input.remove)
            .unwrap();
            request
                .accepted
                .send(serde_json::to_vec(&json!({"next":tickets[59],"value":true})).unwrap())
                .unwrap();
            let stale = post.recv_timeout(WAIT).unwrap();
            assert!(personal::create(a, &current, target, &p, &ledger, &stale.proof).is_err());
            stale.accepted.send(b"null".to_vec()).unwrap();
            assert!(
                personal::read_history(bob_client(), &bob_policy, &prior_open, |_| || panic!(
                    "removed member"
                ))
                .is_err()
            );
            personal::show_history(
                post.recv_timeout(WAIT).unwrap(),
                crate::client_proof::authority::Client {
                    authority: a,
                    credential: &alice,
                    target: owner.target,
                    parties: &parties,
                },
                &owner.policy(),
                &tickets[60],
            );
            assert!(page(None).is_err());
            assert!(a.resume(target, &p, current.ticket()).is_err());
            assert!(a.issue(target, &p, None).is_err());
            let retained =
                personal::overview(a, &alice, owner.target, &parties, owner.policy(), None)
                    .unwrap();
            assert_eq!(
                serde_json::from_slice::<serde_json::Value>(&retained).unwrap()["count"],
                3
            );
            let create = post.recv_timeout(WAIT).unwrap();
            let retained: serde_json::Value = serde_json::from_slice(&retained).unwrap();
            assert_eq!(
                serde_json::from_slice::<serde_json::Value>(&create.proof).unwrap(),
                json!({"project":retained["id"]})
            );
            let policy = owner.policy();
            let id = personal::create_owned(
                a,
                &alice,
                owner.target,
                &parties,
                &policy,
                retained["id"].as_str().unwrap(),
            )
            .unwrap();
            let updated: serde_json::Value = serde_json::from_slice(
                &personal::overview(a, &alice, owner.target, &parties, policy, None).unwrap(),
            )
            .unwrap();
            assert_eq!(updated["count"], 4);
            assert!(
                updated["sessions"]
                    .as_array()
                    .unwrap()
                    .contains(&json!({"id":id,"title":null}))
            );
            create
                .accepted
                .send(serde_json::to_vec(&json!({"value":updated})).unwrap())
                .unwrap();
            pipe.read_exact(&mut ack).unwrap();
            assert_eq!(ack, [1]);
            pipe.write_all(current.ticket()).unwrap();
            send(&mut pipe, &login_post.proof);
        }
    }
    pipe.write_all(&*slot.0.lock().unwrap()).unwrap();
}

#[test]
#[ignore = "spawned only by the private browser rehearsal"]
fn gateway_child() {
    if env::var_os(CHILD).is_none() {
        return;
    }
    let pipe = UnixStream::from(io::stdin().as_fd().try_clone_to_owned().unwrap());
    pipe.peer_addr().unwrap();
    let mut options = crate::Options::new(&Default::default(), &Default::default()).unwrap();
    assert_eq!(options.home, env::current_dir().unwrap());
    let port: u16 = env::var(CHILD).unwrap().parse().unwrap();
    assert_ne!(port, 0);
    options.port = port;
    options.force_token = true;
    options.host = "127.0.0.1".into();
    let rt = crate::gateway_runtime().unwrap();
    tokio::task::LocalSet::new().block_on(&rt, async move {
        let tickets:Vec<_>=(0..69).map(|_|transport::ticket()).collect();
        // Probe Personal after saving and Analytics after discovery.
        let order = [0..3, 65..66, 3..5, 58..62, 5..6, 62..65, 6..9, 53..58, 50..53, 9..37, 67..68, 37..38, 68..69, 38..39, 66..67, 39..50]
            .into_iter().flatten().map(|i| tickets[i].clone()).collect();
        let host=format!("127.0.0.1:{port}");
        let (ready,post)=crate::server::test_login::install(move |request,key|transport::accepts(request,&host,key),order);
        tokio::select! {
            result = crate::server::serve(options) => panic!("early shutdown: {result:?}"),
            result = async move {
                ready.await.unwrap();
                tokio::task::spawn_blocking(move || serve_login(pipe,tickets[0].clone(),tickets,post)).await
            } => result.unwrap(),
        }
    });
}
