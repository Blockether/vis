use super::super::{clock::FOREGROUND, tests::pipe::read_chunk};
use super::*;
use serde_json::json;
use std::io::{BufRead, BufReader, PipeReader, PipeWriter, pipe};
use std::sync::mpsc;
use vis_contract::{
    open::Object,
    services::Arguments,
    session_peer::{Invoke, InvokeArgs},
};

struct Fake {
    read: BufReader<PipeReader>,
    write: PipeWriter,
}
impl Fake {
    fn recv(&mut self, op: &str) -> Value {
        let frame = self.frame();
        assert_eq!(frame["op"], op, "{frame}");
        frame
    }
    fn frame(&mut self) -> Value {
        let mut line = String::new();
        self.read.read_line(&mut line).unwrap();
        serde_json::from_str(&line).unwrap()
    }
    fn send(&mut self, frame: Value) {
        writeln!(self.write, "{frame}").unwrap();
    }
    fn hello(&mut self, select: impl FnOnce(&mut Value)) {
        let hello = self.recv("hello");
        let mut limits = hello["limits"].clone();
        select(&mut limits);
        self.send(json!({"id":hello["id"],"value":{"protocol_version":2,"role":"session","limits":limits,"features":[],"codec":{"id":"fake","version":1}}}));
    }
    fn configure(&mut self) {
        let configure = self.recv("configure");
        self.send(json!({"id":configure["id"],"value":{}}));
    }
    fn blob(&mut self, expected: u64) -> Vec<u8> {
        let mut bytes = Vec::new();
        loop {
            let mut marker = [1];
            self.read.read_exact(&mut marker).unwrap();
            assert_eq!(marker, [0]);
            let (id, chunk) = read_chunk(&mut self.read).unwrap();
            assert_eq!(id, expected);
            if chunk.is_empty() {
                break;
            }
            bytes.extend(chunk);
        }
        bytes
    }
    fn terminal(&mut self, eval: &Value, seq: u64) {
        self.send(json!({"id":eval,"value":{"status":"ok","last_seq":seq,"reusable":true,"truncated":false}}));
    }
    fn output(&mut self, eval: &Value, seq: u64, text: &str) {
        self.send(json!({"event":"output","eval":eval,"seq":seq,"stream":"stdout","text":text}));
    }
    fn invoke(&mut self, eval: &Value, id: u64) {
        self.send(json!({"id":id,"op":"invoke","eval":eval,"revision":1,"tool":"echo","args":{}}));
    }
}

struct Calls(mpsc::Sender<(Call, CallReply)>);
impl CallHandler for Calls {
    fn invoke(&self, call: Call, reply: CallReply) {
        self.0.send((call, reply)).unwrap();
    }
}

/// A context that a block can get.
fn context() -> Context {
    serde_json::from_value(vis_testkit::load_fixture("session-context")).unwrap()
}

fn deadline() -> Instant {
    Instant::now() + Duration::from_secs(4)
}

fn offer() -> Offer {
    Offer {
        codec: Codec {
            id: "fake".into(),
            version: 1,
        },
        limits: Limits::MAX,
        features: vec![REUSE_TOOLS.into()],
        required_features: vec![],
    }
}

fn connect(
    offer: Offer,
    handler: Arc<dyn CallHandler>,
    body: impl FnOnce(Fake) + Send + 'static,
) -> (Result<Session>, thread::JoinHandle<()>) {
    static GENERATION: AtomicUsize = AtomicUsize::new(1);
    let (host_read, peer_write) = pipe().unwrap();
    let (peer_read, host_write) = pipe().unwrap();
    let fake = thread::spawn(move || {
        body(Fake {
            read: BufReader::new(peer_read),
            write: peer_write,
        })
    });
    let session = Session::connect(
        Connection {
            generation: GENERATION.fetch_add(1, Ordering::Relaxed) as u64,
            pipes: ControlPipes::new(host_write, host_read),
            process: None,
            offer,
            handler,
            retired: Arc::new(|_| {}),
            permit: Permit::reserve().unwrap(),
        },
        deadline(),
    );
    (session, fake)
}

fn make_session(
    handler: Arc<dyn CallHandler>,
    body: impl FnOnce(Fake) + Send + 'static,
) -> (Session, thread::JoinHandle<()>) {
    let (session, fake) = connect(offer(), handler, body);
    let session = session.unwrap();
    session
        .configure(1, &context(), Some(&[]), deadline())
        .unwrap();
    (session, fake)
}

/// Connect to a peer that takes the whole offer, with `change` in its answer.
fn hello_with(offer: Offer, change: impl FnOnce(&mut Value) + Send + 'static) -> Result<Limits> {
    let (tx, _) = mpsc::channel();
    let (session, fake) = connect(offer, Arc::new(Calls(tx)), |mut peer| {
        let hello = peer.recv("hello");
        let mut answer = json!({"id":hello["id"],"value":{
            "protocol_version":2,"role":"session","limits":hello["limits"],
            "features":hello["features"],"codec":{"id":"fake","version":1}
        }});
        change(&mut answer);
        peer.send(answer);
    });
    let limits = session.map(|session| session.limits());
    fake.join().unwrap();
    limits
}

#[test]
fn a_hello_must_fit_the_offer() {
    let strict = || Offer {
        limits: Limits {
            depth: 40,
            ..Limits::MAX
        },
        features: vec![REUSE_TOOLS.into(), "stacks".into()],
        required_features: vec!["stacks".into()],
        ..offer()
    };
    assert_eq!(hello_with(strict(), |_| {}).unwrap().depth, 40);
    let lower = |answer: &mut Value| answer["value"]["limits"]["depth"] = json!(39);
    assert_eq!(hello_with(strict(), lower).unwrap().depth, 39);
    for (at, wrong) in [
        ("/id", json!(2)),
        ("/value/protocol_version", json!(1)),
        ("/value/role", json!("extension")),
        ("/value/features", json!([])),
        ("/value/features", json!(["stacks", "not-offered"])),
        ("/value/codec/id", json!("other")),
        ("/value/codec/version", json!(2)),
        ("/value/limits/depth", json!(41)),
        ("/value/limits/depth", json!(41.0)),
        ("/value/limits/depth", Value::Null),
    ] {
        let case = format!("{at} {wrong}");
        let change = move |answer: &mut Value| *answer.pointer_mut(at).unwrap() = wrong;
        assert!(hello_with(strict(), change).is_err(), "{case}");
    }
    let refuse = |answer: &mut Value| {
        *answer =
            json!({"id":answer["id"],"error":{"code":"unsupported","message":"No common limits"}});
    };
    let refusal = hello_with(strict(), refuse).unwrap_err().to_string();
    assert!(refusal.contains("No common limits"), "{refusal}");
}

#[test]
fn expired_configuration_cannot_enqueue_after_another_attempt() {
    let (tx, _) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let next = peer.recv("configure");
        assert_eq!(next["revision"], 2);
        peer.send(json!({"id":next["id"],"value":{}}));
        let done = peer.recv("shutdown");
        peer.send(json!({"id":done["id"],"value":{}}));
    });
    let mut late = None;
    assert!(
        session
            .configure_via(2, Instant::now(), |send| late = Some(send))
            .is_err()
    );
    session
        .configure_via(2, deadline(), |send| send.enqueue(&context(), Some(&[])))
        .unwrap();
    late.unwrap().enqueue(&context(), Some(&[]));
    session.shutdown(deadline()).unwrap();
    fake.join().unwrap();
}

#[test]
fn configure_omits_tools_only_after_negotiation_and_ack() {
    for reuse in [true, false] {
        let (tx, _) = mpsc::channel();
        let (session, fake) = make_session(Arc::new(Calls(tx)), move |mut peer| {
            let hello = peer.recv("hello");
            let features = if reuse {
                hello["features"].clone()
            } else {
                json!([])
            };
            peer.send(
                json!({"id":hello["id"],"value":{"protocol_version":2,"role":"session",
                "limits":hello["limits"],"features":features,"codec":{"id":"fake","version":1}}}),
            );
            let first = peer.recv("configure");
            assert_eq!(first["tools"], json!([]));
            peer.send(json!({"id":first["id"],"value":{}}));
            let next = peer.recv("configure");
            assert_eq!(next.get("tools").is_none(), reuse);
            assert_eq!(next["revision"], 2);
            peer.send(json!({"id":next["id"],"value":{}}));
            let done = peer.recv("shutdown");
            peer.send(json!({"id":done["id"],"value":{}}));
        });
        assert_eq!(session.reuses_tools(), reuse);
        let context = context();
        if !reuse {
            assert!(session.configure(2, &context, None, deadline()).is_err());
        }
        session
            .configure(2, &context, (!reuse).then_some(&[][..]), deadline())
            .unwrap();
        session.shutdown(deadline()).unwrap();
        fake.join().unwrap();
    }
}

#[test]
fn dispatcher_moves_decoded_arguments_to_handler() {
    let (tx, rx) = mpsc::channel();
    let (ready, start) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), move |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        ready.send(eval.clone()).unwrap();
        assert_eq!(peer.frame(), json!({"id":1,"value":null}));
        peer.terminal(&eval, 0);
        let _ = peer.frame();
    });
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval("", None, FOREGROUND).unwrap());
        let id = start.recv_timeout(Duration::from_secs(1)).unwrap();
        let args = serde_json::from_value(json!({"data":"x".repeat(65536)})).unwrap();
        let args = Arguments {
            positional: Vec::new(),
            named: args,
        };
        let original = args.named["data"].as_str().unwrap().as_ptr();
        let invoke = Invoke {
            id: 1,
            eval: id.as_u64().unwrap(),
            revision: 1,
            tool: "echo".into(),
            args: InvokeArgs::Inline(args),
            fold_span: None,
        };
        calls::invoke(&session.core, invoke, 66000, 66000).unwrap();
        let (call, reply) = rx.recv_timeout(Duration::from_secs(1)).unwrap();
        let delivered = call.args.named["data"].as_str().unwrap().as_ptr();
        assert!(reply.finish(Ok(Value::Null)));
        assert!(eval.join().unwrap().reusable);
        assert_eq!(original, delivered);
    });
    session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}

#[test]
fn a_frame_whose_wait_ended_does_not_stop_the_writer() {
    let (tx, _calls) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        assert_eq!(peer.frame(), json!({"late":true}));
        let eval = peer.recv("eval")["id"].clone();
        peer.terminal(&eval, 0);
        let _ = peer.frame();
    });
    {
        let bytes = b"{\"late\":true}\n".to_vec();
        let mut state = session.core.state();
        state.urgent_bytes += bytes.capacity();
        state.urgent.push_back(Message {
            request: Some(u64::MAX),
            bytes,
        });
    }
    session.core.changed.notify_all();
    assert!(session.eval("", None, FOREGROUND).unwrap().reusable);
    session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}

#[test]
fn reader_admits_independent_invokes_and_fences_retained_output() {
    let (tx, rx) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|limits| limits["output_bytes"] = 4.into());
        peer.configure();
        let request = peer.recv("eval");
        let eval = &request["id"];
        peer.invoke(eval, 1);
        peer.invoke(eval, 2);
        assert_eq!(peer.frame(), json!({"id":2,"value":"second"}));
        assert_eq!(peer.frame(), json!({"id":1,"value":"first"}));
        peer.output(eval, 1, "abc");
        peer.output(eval, 2, "def");
        peer.output(eval, 3, "g");
        peer.terminal(eval, 3);
        let _ = peer.frame();
    });
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval("", None, FOREGROUND).unwrap());
        let mut calls: BTreeMap<_, _> = (0..2)
            .map(|_| {
                let (call, reply) = rx.recv_timeout(Duration::from_secs(1)).unwrap();
                (call.id, reply)
            })
            .collect();
        assert!(calls.remove(&2).unwrap().finish(Ok("second".into())));
        assert!(calls.remove(&1).unwrap().finish(Ok("first".into())));
        let report = eval.join().unwrap();
        assert!(report.reusable && report.truncated && !report.incomplete);
        assert_eq!(report.output.len(), 1);
        assert_eq!(report.output[0].text, "abc");
    });
    // Let the fake exit while retaining the main thread's report assertions.
    let _ = session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}

#[test]
fn prepared_reply_belongs_to_one_call() {
    let (tx, rx) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        peer.invoke(&eval, 1);
        peer.invoke(&eval, 2);
        let dropped = peer.frame();
        assert_eq!(dropped["id"], 2);
        assert!(dropped.get("error").is_some());
        assert_eq!(peer.frame(), json!({"id":1,"value":"allowed"}));
        peer.terminal(&eval, 0);
        let _ = peer.recv("shutdown");
    });
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval("", None, FOREGROUND).unwrap());
        let (_, first) = rx.recv_timeout(Duration::from_secs(2)).unwrap();
        let (_, second) = rx.recv_timeout(Duration::from_secs(2)).unwrap();
        let prepared = first.encoder().unwrap().encode(&"private").unwrap();
        assert!(!second.send(prepared));
        assert!(first.finish(Ok("allowed".into())));
        assert!(eval.join().unwrap().reusable);
    });
    session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}

#[test]
fn invalid_frame_keeps_output_prefix_and_retires() {
    let (tx, _) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        peer.output(&eval, 1, "prefix");
        peer.output(&eval, 3, "gap");
    });
    let report = session.eval("", None, FOREGROUND).unwrap();
    assert!(report.incomplete && !report.reusable);
    assert_eq!(report.output[0].text, "prefix");
    fake.join().unwrap();
}

#[test]
fn interrupt_ack_alone_cannot_reuse_generation() {
    let (tx, _) = mpsc::channel();
    let (started, ready) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), move |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        started.send(()).unwrap();
        let interrupt = peer.recv("interrupt");
        assert_eq!(interrupt["eval"], eval);
        peer.send(json!({"id":interrupt["id"],"value":"accepted"}));
        let mut rest = Vec::new();
        peer.read.read_to_end(&mut rest).unwrap();
        assert!(rest.is_empty());
    });
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval("", None, FOREGROUND).unwrap());
        ready.recv_timeout(Duration::from_secs(2)).unwrap();
        assert!(session.interrupt(InterruptReason::User).unwrap());
        assert!(!session.interrupt(InterruptReason::Stop).unwrap());
        let report = eval.join().unwrap();
        assert_eq!(report.cancelled, Some(InterruptReason::User));
        assert!(report.incomplete && !report.reusable);
    });
    fake.join().unwrap();
}

#[test]
fn cancel_during_wait_fences_old_reply_and_requires_interrupt_settlement() {
    let (tx, rx) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let id = peer.recv("eval")["id"].clone();
        peer.invoke(&id, 1);
        let interrupt = peer.recv("interrupt");
        assert_eq!(peer.frame()["error"]["code"], "cancelled");
        peer.terminal(&id, 0);
        peer.send(json!({"id":interrupt["id"],"value":"already_done"}));
        let id = peer.recv("eval")["id"].clone();
        peer.terminal(&id, 0);
        let _ = peer.recv("shutdown");
    });
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval("", None, FOREGROUND).unwrap());
        let (_, reply) = rx.recv_timeout(Duration::from_secs(2)).unwrap();
        assert!(reply.set_waiting(true));
        let prepared = reply.encoder().unwrap().encode(&"stale").unwrap();
        assert!(session.interrupt(InterruptReason::User).unwrap());
        let report = eval.join().unwrap();
        assert!(report.reusable && report.result.is_err());
        assert!(!reply.send(prepared));
    });
    assert!(session.eval("", None, FOREGROUND).unwrap().result.is_ok());
    let _ = session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}

#[test]
fn cancel_before_writer_commit_removes_eval_ticket() {
    let (tx, _) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let _ = peer.recv("shutdown");
    });
    let _op = session.operation().unwrap();
    let id = session.reserve_eval("", FOREGROUND).unwrap();
    assert!(session.interrupt(InterruptReason::User).unwrap());
    session.submit_eval(id, "", None).unwrap();
    let report = session.await_eval(id, deadline());
    assert!(report.reusable && report.result.is_err());
    let _ = session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}

#[test]
fn dispatcher_delivers_one_hundred_invokes_in_order() {
    let (tx, rx) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        for start in (1..=100).step_by(10) {
            for id in start..start + 10 {
                peer.invoke(&eval, id);
            }
            for id in start..start + 10 {
                assert_eq!(peer.frame()["id"], id);
            }
        }
        peer.terminal(&eval, 0);
        peer.recv("shutdown");
    });
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval("", None, FOREGROUND).unwrap());
        for id in 1..=100 {
            let (call, reply) = rx.recv_timeout(Duration::from_secs(2)).unwrap();
            assert_eq!(call.id, id);
            assert!(reply.finish(Ok(Value::Null)));
        }
        assert!(eval.join().unwrap().reusable);
    });
    let _ = session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}

#[test]
fn stalled_writer_does_not_block_cancel() {
    for size in [60 * 1024, 1024 * 1024] {
        cancel_stalled_eval(size);
    }
}

fn cancel_stalled_eval(size: usize) {
    let (tx, _) = mpsc::channel();
    let (sent, ready) = mpsc::channel();
    let (release, stalled) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), move |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        sent.send(()).unwrap();
        stalled.recv_timeout(Duration::from_secs(3)).unwrap();
    });
    ready.recv_timeout(Duration::from_secs(2)).unwrap();
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval(&"\n".repeat(size), None, FOREGROUND).unwrap());
        let deadline = Instant::now() + Duration::from_secs(2);
        while !session
            .core
            .state()
            .eval
            .as_ref()
            .is_some_and(|eval| eval.clock.is_some())
        {
            assert!(Instant::now() < deadline);
            thread::yield_now();
        }
        assert!(session.interrupt(InterruptReason::User).unwrap());
        let report = eval.join().unwrap();
        assert!(report.incomplete && !report.reusable);
    });
    release.send(()).unwrap();
    fake.join().unwrap();
}

#[cfg(any(target_os = "macos", target_os = "linux"))]
mod jailed;

#[test]
fn late_reply_cannot_reach_another_generation_with_same_call_ids() {
    let (tx, rx) = mpsc::channel();
    let (old, fake) = make_session(Arc::new(Calls(tx.clone())), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        peer.invoke(&eval, 1);
        let _ = peer.recv("interrupt");
    });
    let old_reply = thread::scope(|scope| {
        let eval = scope.spawn(|| old.eval("", None, FOREGROUND).unwrap());
        let (_, reply) = rx.recv_timeout(Duration::from_secs(2)).unwrap();
        old.interrupt(InterruptReason::User).unwrap();
        assert!(!eval.join().unwrap().reusable);
        reply
    });
    fake.join().unwrap();
    let (new, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        peer.invoke(&eval, 1);
        assert_eq!(peer.frame(), json!({"id":1,"value":"new"}));
        peer.terminal(&eval, 0);
        let shutdown = peer.recv("shutdown");
        peer.send(json!({"id":shutdown["id"],"value":{}}));
    });
    thread::scope(|scope| {
        let eval = scope.spawn(|| new.eval("", None, FOREGROUND).unwrap());
        let (_, reply) = rx.recv_timeout(Duration::from_secs(2)).unwrap();
        assert!(!old_reply.finish(Ok("old".into())));
        assert!(reply.finish(Ok("new".into())));
        assert!(eval.join().unwrap().reusable);
    });
    new.shutdown(deadline()).unwrap();
    fake.join().unwrap();
}

mod capture;
mod frames;

#[test]
fn large_eval_streams_exact_source_then_accepts_inline_eval() {
    let (tx, _) = mpsc::channel();
    let source = "λ🚀".repeat(180_000);
    let expected = bulk::seal(source.as_bytes());
    let (session, fake) = make_session(Arc::new(Calls(tx)), move |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let frame = peer.recv("eval");
        assert_eq!(frame["source"]["blob"], json!(expected));
        let bytes = peer.blob(frame["id"].as_u64().unwrap());
        assert_eq!(bulk::seal(&bytes), expected);
        peer.terminal(&frame["id"], 0);
        let frame = peer.recv("eval");
        assert_eq!(frame["source"]["text"], "ok");
        peer.terminal(&frame["id"], 0);
        let _ = peer.recv("shutdown");
    });
    assert!(session.eval(&source, None, FOREGROUND).unwrap().reusable);
    assert!(session.eval("ok", None, FOREGROUND).unwrap().reusable);
    session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}

#[test]
fn fold_spans_belong_to_one_invoke_and_match_eval_bytes() {
    let (tx, rx) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        for (id, start, end, args) in [
            (1, 3, 10, json!({"key":"t1","gist":"Łódź"})),
            (2, 4, 10, json!({"key":"t1","gist":"Łódź"})),
            (3, 3, 10, json!({"key":"t1","gist":"other"})),
            (4, 3, 99, json!({"key":"t1","gist":"Łódź"})),
            (5, 3, 10, json!(["t1", "Łódź"])),
            (6, 3, 10, json!(["Łódź"])),
        ] {
            peer.send(json!({"id":id,"op":"invoke","eval":eval,"revision":1,
                "tool":"fold_session","args":args,
                "fold_span":{"start":start,"end":end}}));
            assert_eq!(peer.frame()["id"], id);
        }
        peer.terminal(&eval, 0);
        let _ = peer.frame();
    });
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval("λ'Łódź'", None, FOREGROUND).unwrap());
        for expected in [Some(3..10), None, None, None, Some(3..10), None] {
            let (call, reply) = rx.recv_timeout(Duration::from_secs(2)).unwrap();
            assert_eq!(call.fold_span, expected);
            assert!(!call.args.named.contains_key("fold_span"));
            assert!(reply.finish(Ok("done".into())));
        }
        assert!(eval.join().unwrap().reusable);
    });
    session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}

#[test]
fn an_invoke_brings_its_arguments_by_name_by_place_or_both() {
    use vis_contract::services::Arguments;
    let (tx, rx) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        let invoke =
            |id: u64| json!({"id":id,"op":"invoke","eval":eval,"revision":1,"tool":"echo"});
        for (id, key, args, kwargs) in [
            (1, "args", json!({"a":1}), None),
            (2, "args", json!([1, null]), None),
            (3, "args", json!([1]), Some(json!({"b":2}))),
            (4, "args_blob", json!([1]), Some(json!({"b":2}))),
        ] {
            let bytes = args.to_string().into_bytes();
            let mut frame = invoke(id);
            frame[key] = if key == "args" {
                args
            } else {
                json!(bulk::seal(&bytes))
            };
            if let Some(kwargs) = kwargs {
                frame["kwargs"] = kwargs;
            }
            peer.send(frame);
            if key == "args_blob" {
                bulk::write_chunk(&mut peer.write, id, &bytes).unwrap();
                bulk::write_chunk(&mut peer.write, id, b"").unwrap();
            }
            assert_eq!(peer.frame()["value"], "done");
        }
        peer.terminal(&eval, 0);
        let _ = peer.frame();
    });
    let names = |key: &str, value: u64| Object::from_iter([(key.to_owned(), json!(value))]);
    let both = || Arguments {
        positional: vec![json!(1)],
        named: names("b", 2),
    };
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval("x", None, FOREGROUND).unwrap());
        for expected in [
            Arguments::from(names("a", 1)),
            Arguments::from(vec![json!(1), Value::Null]),
            both(),
            both(),
        ] {
            let (call, reply) = rx.recv_timeout(Duration::from_secs(2)).unwrap();
            assert_eq!(call.args, expected);
            assert!(reply.finish(Ok("done".into())));
        }
        assert!(eval.join().unwrap().reusable);
    });
    session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}

#[test]
fn a_reverse_invoke_stream_keeps_control_live_and_returns_a_blob() {
    let (tx, rx) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        let args = serde_json::to_vec(&json!({"key":"a".repeat(70_000),"gist":"fact"})).unwrap();
        peer.send(json!({"id":1,"op":"invoke","eval":eval,"revision":1,"tool":"fold_session","args_blob":bulk::seal(&args),"fold_span":{"start":1,"end":5}}));
        bulk::write_chunk(&mut peer.write, 1, &args[..bulk::CHUNK_BYTES]).unwrap();
        peer.output(&eval, 1, "routed between chunks");
        bulk::write_chunk(&mut peer.write, 1, &args[bulk::CHUNK_BYTES..]).unwrap();
        bulk::write_chunk(&mut peer.write, 1, b"").unwrap();
        let header = peer.frame();
        assert_eq!(header["id"], 1);
        let bytes = peer.blob(1);
        assert_eq!(header["value_blob"], json!(bulk::seal(&bytes)));
        assert_eq!(
            serde_json::from_slice::<Value>(&bytes).unwrap(),
            json!("b".repeat(70_000))
        );
        peer.terminal(&eval, 1);
        let stop = peer.recv("shutdown");
        peer.send(json!({"id":stop["id"],"value":{}}));
    });
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval("'fact'", None, FOREGROUND).unwrap());
        let (call, reply) = rx.recv_timeout(Duration::from_secs(2)).unwrap();
        assert_eq!(call.args.named["key"], "a".repeat(70_000));
        assert_eq!(call.fold_span, Some(1..5));
        let prepared = reply
            .encoder()
            .unwrap()
            .encode(&"b".repeat(70_000))
            .unwrap();
        assert!(reply.send(prepared));
        let report = eval.join().unwrap();
        assert!(report.reusable);
        assert_eq!(report.output[0].text, "routed between chunks");
    });
    session.shutdown(deadline()).unwrap();
    fake.join().unwrap();
}

#[test]
fn a_cold_worker_start_gets_more_than_ten_seconds() {
    assert!(LAUNCH_LIMIT >= Duration::from_secs(30));
}
