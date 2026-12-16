use super::*;
use std::{
    fs::File,
    io::{self, BufRead, BufReader, Write},
    os::fd::FromRawFd,
    path::Path,
    process::{Child, Command, ExitStatus},
    time::Instant,
};
use vis_guest::native::{
    ControlPipes, LaunchPurpose, LaunchStdio, Launcher, StopScope, WorkerProcess,
    session_peer::{
        supervise::{InterruptReason, Launch, Offer, Session, SessionError},
        wire::{Codec, Limits},
    },
};

const FOREGROUND: Duration = Duration::from_secs(1);
const IO_LIMIT: Duration = Duration::from_secs(8);

struct TestLauncher;

impl Launcher for TestLauncher {
    fn spawn(
        &self,
        mut command: Command,
        purpose: LaunchPurpose,
        stdio: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        stdio.apply_for(&mut command, &purpose)?;
        Ok(Box::new(TestChild(command.spawn()?)))
    }
}

#[derive(Debug)]
struct TestChild(Child);

impl WorkerProcess for TestChild {
    fn take_control(&mut self) -> Option<ControlPipes> {
        Some(ControlPipes::new(
            self.0.stdin.take()?,
            self.0.stdout.take()?,
        ))
    }

    fn id(&self) -> u32 {
        self.0.id()
    }

    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        self.0.try_wait()
    }

    fn capture_descendants(&mut self, _: StopScope) -> io::Result<()> {
        // The fake is a single process.
        Ok(())
    }

    fn signal(&mut self, _: StopScope, _: bool) -> io::Result<()> {
        if self.try_wait()?.is_none() {
            self.0.kill()?;
        }
        Ok(())
    }

    fn wait(&mut self) -> io::Result<ExitStatus> {
        self.0.wait()
    }
}

struct Peer(BufReader<io::Stdin>, File);

impl Peer {
    fn send(&mut self, frame: Value) {
        writeln!(self.1, "{frame}").unwrap();
    }

    fn frame(&mut self) -> Value {
        let mut line = String::new();
        self.0.read_line(&mut line).unwrap();
        serde_json::from_str(&line).unwrap()
    }

    fn recv(&mut self, operation: &str) -> Value {
        let frame = self.frame();
        assert_eq!(frame["op"], operation, "{frame}");
        frame
    }

    fn ask(&mut self, eval: &Value, id: u64) {
        self.send(json!({"id":id,"op":"invoke","eval":eval,"revision":1,"tool":"session.ask_form","args":{
            "request":{"title":"Transport question","nodes":[{"id":"answer","type":"plaintext","label":"Answer"}],"timeout_ms":100}
        }}));
    }
}

#[test]
#[ignore = "started by the transport test"]
fn peer_process() {
    // SAFETY: the test launcher passes original stdout on descriptor 3 and
    // gives this fixture ownership. The libtest harness writes to stderr.
    let output = unsafe { File::from_raw_fd(3) };
    let mut peer = Peer(BufReader::new(io::stdin()), output);
    let hello = peer.recv("hello");
    peer.send(json!({"id":hello["id"],"value":{"protocol_version":2,"role":"session","limits":hello["limits"],"features":[],"codec":{"id":"fake","version":1}}}));
    let config = peer.recv("configure");
    peer.send(json!({"id":config["id"],"value":{}}));
    let eval = peer.recv("eval")["id"].clone();
    peer.ask(&eval, 1);
    peer.send(json!({"id":2,"op":"invoke","eval":eval,"revision":1,"tool":"session.show","args":{"path":"fast"}}));
    assert_eq!(peer.frame(), json!({"id":2,"value":"fast"}));
    peer.send(json!({"id":3,"op":"invoke","eval":eval,"revision":1,"tool":"unknown","args":{}}));
    let denial = peer.frame();
    assert_eq!(denial["id"], 3, "{denial}");
    assert_eq!(denial["error"]["code"], "permission-denied", "{denial}");
    let answer = peer.frame();
    assert_eq!(answer["id"], 1, "{answer}");
    assert_eq!(answer["value"]["reason"], "timeout", "{answer}");
    peer.ask(&eval, 4);
    let interrupt = peer.recv("interrupt");
    assert_eq!(interrupt["eval"], eval);
    let cancel = peer.frame();
    assert_eq!(cancel["id"], 4, "{cancel}");
    assert_eq!(cancel["error"]["code"], "cancelled", "{cancel}");
    peer.send(
        json!({"id":eval,"value":{"status":"ok","last_seq":0,"reusable":true,"truncated":false}}),
    );
    peer.send(json!({"id":interrupt["id"],"value":"already_done"}));
    let shutdown = peer.recv("shutdown");
    peer.send(json!({"id":shutdown["id"],"value":{}}));
}

fn connect(bridge: Bridge, tools: Value) -> Session {
    let session = Session::launch(
        Launch {
            generation: 1,
            launcher: Arc::new(TestLauncher),
            run_dir: Path::new("/tmp"),
            offer: Offer {
                codec: Codec {
                    id: "fake".into(),
                    version: 1,
                },
                limits: Limits::default(),
                features: vec![],
                required_features: vec![],
            },
            calls: Arc::new(bridge),
            retired: Arc::new(|_| {}),
        },
        || {
            let mut command = Command::new("/bin/sh");
            let (_, path) = module_path!().split_once("::").unwrap();
            command
                .args(["-c", r#"exec "$@" 3>&1 1>&2"#, "fixture"])
                .arg(std::env::current_exe()?)
                .args(["--ignored", "--exact", &format!("{path}::peer_process")]);
            Ok(command)
        },
    )
    .unwrap();
    session
        .configure(
            1,
            vis_testkit::load_fixture("session-context"),
            tools,
            Instant::now() + IO_LIMIT,
        )
        .unwrap();
    session
}

async fn wait_for_view(views: &Views, ready: impl Fn(&ViewLog) -> bool) {
    tokio::time::timeout(IO_LIMIT, async {
        while !ready(&views.1.borrow()) {
            tokio::time::sleep(Duration::from_millis(1)).await;
        }
    })
    .await
    .unwrap();
}

#[tokio::test]
async fn supervisor_routes_replies_and_cancels_a_parked_input() {
    tokio::task::LocalSet::new()
        .run_until(async {
            let (gw, clock, views) = gateway();
            let (_, held) = std::sync::mpsc::channel();
            let (started, _) = mpsc::unbounded_channel();
            let (bridge, scope, catalog) = setup(
                &gw,
                Arc::new(Echo {
                    release: SyncMutex::new(held),
                    started,
                }),
            );
            let tools = catalog.tools();
            let session = Arc::new(
                tokio::task::spawn_blocking(move || connect(bridge, tools))
                    .await
                    .unwrap(),
            );
            let (ticket, install) = tokio::sync::oneshot::channel();
            let (installed, ready) = std::sync::mpsc::channel();
            let worker = session.clone();
            let report = tokio::task::spawn_blocking(move || {
                worker
                    .eval_with("", None, FOREGROUND, |key| {
                        ticket
                            .send(key)
                            .map_err(|_| SessionError::Lost("scope receiver dropped".into()))?;
                        ready
                            .recv_timeout(IO_LIMIT)
                            .map_err(|error| SessionError::Lost(error.to_string()))
                    })
                    .unwrap()
            });
            scope.set(Some(EvalScope {
                ticket: install.await.unwrap().into(),
                block: CallId("block".into()),
                catalog: Rc::new(catalog),
                current: Rc::new(|| true),
            }));
            installed.send(()).unwrap();

            let opened = |log: &ViewLog, count| {
                log.iter()
                    .filter(|(_, kind, _, _)| *kind == vis_events::Kind::ViewOpen)
                    .count()
                    == count
            };
            wait_for_view(&views, |log| opened(log, 1)).await;
            // The form's manual clock remains stopped past the supervisor's foreground limit.
            tokio::time::sleep(FOREGROUND).await;
            clock.advance(100);
            wait_for_view(&views, |log| opened(log, 2)).await;
            assert!(session.interrupt(InterruptReason::User).unwrap());
            let report = report.await.unwrap();
            assert!(report.reusable && !report.incomplete, "{report:?}");
            assert_eq!(report.cancelled, Some(InterruptReason::User));
            wait_for_view(&views, |log| {
                log.iter().any(|(_, kind, fields, _)| {
                    *kind == vis_events::Kind::ViewClose
                        && fields["result"]["reason"] == "interrupted"
                })
            })
            .await;
            scope.set(None);
            tokio::task::spawn_blocking(move || session.shutdown(Instant::now() + IO_LIMIT))
                .await
                .unwrap()
                .unwrap();
        })
        .await;
}
