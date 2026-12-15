//! Test a staged interpreter package, using the release's real jail.

use super::super::super::{Package, Target, interpreter, launcher, prepare};
use serde_json::{Value, json};
use std::{
    io,
    path::PathBuf,
    sync::{Arc, Mutex, mpsc},
    thread,
    time::{Duration, Instant},
};
use vis_guest::native::{
    CommandKind, CommandPaths,
    session_peer::{
        supervise::{
            Call, CallHandler, CallReply, InterruptReason, Launch, Offer, Session, SessionError,
        },
        wire::{Codec, Limits},
    },
};

#[derive(Default)]
struct Calls {
    slow: Mutex<Option<CallReply>>,
    held: Mutex<Option<CallReply>>,
    ready: Mutex<Option<mpsc::Sender<()>>>,
}

impl CallHandler for Calls {
    fn invoke(&self, call: Call, reply: CallReply) {
        match call.args.get("name").and_then(Value::as_str) {
            Some("slow") => {
                reply.set_waiting(true);
                self.slow.lock().unwrap().replace(reply);
            }
            Some("fast") => {
                assert!(reply.finish(Ok(json!("fast"))));
                let slow = self.slow.lock().unwrap().take().unwrap();
                thread::spawn(move || {
                    thread::sleep(Duration::from_millis(450));
                    assert!(slow.finish(Ok(json!("slow"))));
                });
            }
            Some("held") => {
                reply.set_waiting(true);
                self.held.lock().unwrap().replace(reply);
                self.ready.lock().unwrap().take().unwrap().send(()).unwrap();
            }
            other => panic!("Unknown fixture call: {other:?}"),
        }
    }

    fn cancel(&self, _: &Call) {
        self.held.lock().unwrap().take();
    }
}

const FOREGROUND: Duration = Duration::from_millis(250);

fn path(name: &str) -> PathBuf {
    std::env::var_os(name).map(PathBuf::from).unwrap()
}

fn launch(
    calls: Arc<Calls>,
    generation: u64,
) -> (Session, Codec, Arc<super::super::super::WorkerAuthority>) {
    use vis_guest::runtime::package::State;

    let home = path("VIS_HOME");
    let (jail, scope, authority, scratch) = prepare(
        &home,
        None,
        "peer-conformance".into(),
        &path("VIS_GATEWAY_RESOURCES"),
        &json!({"jail":{"enabled":true}}),
        &json!({"jail":{"enabled":true}}),
    )
    .unwrap();
    let found =
        Package::read_at(&path("VIS_TEST_SESSION_PACKAGE"), Target::host().unwrap()).unwrap();
    let package = interpreter::bind(found, &json!({})).unwrap();
    let state = &package.descriptor().session.as_ref().unwrap().state;
    let State::Stored {
        format_id,
        format_version,
        ..
    } = state
    else {
        panic!("Expected a codec")
    };
    let codec = Codec {
        id: format_id.clone(),
        version: *format_version,
    };
    let authority = Arc::new(authority);
    let launcher = launcher(
        jail,
        scope.clone(),
        authority.clone(),
        scratch.clone(),
        package.boot_paths(),
    );
    let peer = Session::launch(
        Launch {
            generation,
            launcher: Arc::new(launcher),
            run_dir: &scratch,
            offer: Offer {
                codec: codec.clone(),
                features: vec![],
                required_features: vec![],
                limits: Limits::default(),
            },
            calls,
            retired: Arc::new(|_| {}),
        },
        || -> io::Result<_> {
            let mut command = package.command(
                CommandKind::Session,
                CommandPaths {
                    scratch_dir: Some(&scratch),
                    package_dir: Some(package.root()),
                },
            )?;
            command
                .current_dir(&scope.root)
                .env("HOME", &scope.home)
                .env("TMPDIR", &scratch);
            Ok(command)
        },
    )
    .unwrap();
    peer.configure(
        1,
        vis_testkit::load_fixture("session-context"),
        json!([{
            "id":"test.echo", "path":["test_echo"],
            "params":[{"name":"name","required":true,"kind":"positional_or_keyword"}]
        }]),
        Instant::now() + Duration::from_secs(8),
    )
    .unwrap();
    (peer, codec, authority)
}

#[test]
#[ignore = "needs a staged interpreter package and pinned jail"]
fn real_session_peer_parks_interrupts_and_round_trips_state() {
    let calls = Arc::new(Calls::default());
    let (peer, codec, _scratch) = launch(calls.clone(), 101);
    let start = Instant::now();
    let first = peer
        .eval(
            "persisted = 41\nprint(await gather(test_echo('slow'), test_echo('fast')))",
            None,
            FOREGROUND,
        )
        .unwrap();
    assert!(start.elapsed() > FOREGROUND);
    assert!(first.reusable && first.cancelled.is_none(), "{first:?}");
    let output: String = first.output.into_iter().map(|event| event.text).collect();
    assert!(output.contains("['slow', 'fast']"), "{output}");
    let (ready, waiting) = mpsc::channel();
    calls.ready.lock().unwrap().replace(ready);
    thread::scope(|scope| {
        let run = scope.spawn(|| {
            peer.eval("persisted += 1\nawait test_echo('held')", None, FOREGROUND)
                .unwrap()
        });
        waiting.recv_timeout(Duration::from_secs(4)).unwrap();
        assert!(peer.interrupt(InterruptReason::User).unwrap());
        let result = run.join().unwrap();
        assert!(
            result.reusable && matches!(result.cancelled, Some(InterruptReason::User)),
            "{result:?}"
        );
    });
    let deadline = || Instant::now() + Duration::from_secs(8);
    let mut bytes = Vec::new();
    let capture = peer.capture(&mut bytes, 4096, deadline()).unwrap();
    peer.shutdown(deadline()).unwrap();
    let (fresh, _, _new_scratch) = launch(calls, 102);
    fresh
        .restore(bytes.as_slice(), &capture.seal, codec, deadline())
        .unwrap();
    let report = fresh.eval("print(persisted)", None, FOREGROUND).unwrap();
    assert!(report.reusable, "{report:?}");
    let output: String = report.output.into_iter().map(|event| event.text).collect();
    assert_eq!(output.trim(), "42");
    fresh.shutdown(deadline()).unwrap();
}

#[test]
#[ignore = "needs a staged interpreter package and pinned jail"]
fn real_session_context_replaces_roots_and_grants_together() {
    let (peer, _, _guard) = launch(Arc::new(Calls::default()), 104);
    let deadline = || Instant::now() + Duration::from_secs(8);
    // CI runs the default package. Other packages supply their own expression.
    let probe = std::env::var("VIS_TEST_CONTEXT_PROBE").unwrap_or_else(|_| "print(ctx['session']['id'],ctx['filesystem'].get('lib',{}).get('path','absent'),ctx['access']['filesystem'].get('lib','absent'))".into());
    let check = |expected: &str| {
        let result = peer.eval(&probe, None, Duration::from_secs(4)).unwrap();
        assert!(result.reusable && result.cancelled.is_none(), "{result:?}");
        let output: String = result.output.into_iter().map(|event| event.text).collect();
        assert_eq!(output.trim(), expected);
    };
    check("example /lib read-only");
    let mut next = vis_testkit::load_fixture("session-context");
    next["filesystem"].as_object_mut().unwrap().remove("lib");
    next["access"]["filesystem"]
        .as_object_mut()
        .unwrap()
        .remove("lib");
    peer.configure(2, next, json!([]), deadline()).unwrap();
    check("example absent absent");
    peer.shutdown(deadline()).unwrap();
}

/// A timed-out block may keep its names only after it has stopped.
#[test]
#[ignore = "needs a staged interpreter package and pinned jail"]
fn released_session_block_past_its_deadline() {
    let (peer, _, _scratch) = launch(Arc::new(Calls::default()), 103);
    let late = peer
        .eval(
            "kept = 41\nprint('started')\nwhile True:\n    pass",
            None,
            Duration::from_secs(1),
        )
        .unwrap();
    assert!(
        late.reusable && late.cancelled == Some(InterruptReason::Deadline),
        "{late:?}"
    );
    assert!(
        late.output
            .iter()
            .any(|event| event.text.contains("started"))
    );
    let next = peer.eval("print(kept + 1)", None, FOREGROUND).unwrap();
    assert!(next.reusable && next.cancelled.is_none(), "{next:?}");
    let output: String = next.output.into_iter().map(|event| event.text).collect();
    assert_eq!(output.trim(), "42");

    let stuck = peer
        .eval("import time\ntime.sleep(30)", None, Duration::from_secs(1))
        .unwrap();
    assert_eq!(stuck.cancelled, Some(InterruptReason::Deadline));
    assert!(
        !stuck.reusable && matches!(stuck.result, Err(SessionError::Lost(_))),
        "{stuck:?}"
    );
    assert!(matches!(
        peer.eval("pass", None, FOREGROUND),
        Err(SessionError::Lost(_))
    ));
}
