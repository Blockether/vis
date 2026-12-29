use super::*;

fn make_bulk_session(
    body: impl FnOnce(Fake) + Send + 'static,
) -> (Session, thread::JoinHandle<()>) {
    let (tx, _) = mpsc::channel();
    make_session(Arc::new(Calls(tx)), move |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        body(peer);
    })
}

fn capture_error(peer: &mut Fake, request: &Value) {
    peer.send(json!({"id":request["id"],"error":{
        "code":"blob","message":"State omissions exceed the metadata limit."
    }}));
}

fn send_bulk(peer: &mut Fake, request: &Value, bytes: &[u8]) {
    bulk::write_chunk(&mut peer.write, request["id"].as_u64().unwrap(), bytes).unwrap();
}

fn finish(peer: &mut Fake) {
    let request = peer.recv("shutdown");
    peer.send(json!({"id":request["id"],"value":{}}));
}

#[test]
fn capture_refusal_keeps_live_state_with_or_without_a_stream() {
    for stream in [false, true] {
        let (session, fake) = make_bulk_session(move |mut peer| {
            let set = peer.recv("eval");
            let state = set["source"]["text"].as_str().unwrap();
            peer.terminal(&set["id"], 0);
            let request = peer.recv("capture");
            if stream {
                send_bulk(&mut peer, &request, state.as_bytes());
            }
            capture_error(&mut peer, &request);
            let read = peer.recv("eval");
            peer.output(&read["id"], 1, state);
            peer.terminal(&read["id"], 1);
            finish(&mut peer);
        });
        assert!(session.eval("unsaved", None, FOREGROUND).unwrap().reusable);
        let result = session.capture(Vec::new(), 100, Instant::now() + Duration::from_secs(1));
        assert!(matches!(result, Err(SessionError::Peer(error)) if error.code == "blob"));
        assert!(session.is_active());
        let report = session.eval("read", None, FOREGROUND).unwrap();
        assert!(report.reusable);
        assert_eq!(report.output[0].text, "unsaved");
        session.shutdown(deadline()).unwrap();
        fake.join().unwrap();
    }
}

#[test]
fn a_success_without_an_end_retires_and_fresh_peer_restores() {
    let (session, fake) = make_bulk_session(|mut peer| {
        let saved = peer.recv("capture");
        send_bulk(&mut peer, &saved, b"saved head");
        send_bulk(&mut peer, &saved, b"");
        peer.send(json!({"id":saved["id"],"value":{"omissions":[]}}));
        let set = peer.recv("eval");
        peer.terminal(&set["id"], 0);
        let request = peer.recv("capture");
        send_bulk(&mut peer, &request, b"partial");
        peer.send(json!({"id":request["id"],"value":{"omissions":[]}}));
        let mut rest = Vec::new();
        peer.read.read_to_end(&mut rest).unwrap();
        assert!(rest.is_empty());
    });
    let mut head = Vec::new();
    let saved = session.capture(&mut head, 100, deadline()).unwrap();
    assert!(session.eval("unsaved", None, FOREGROUND).unwrap().reusable);
    let result = session.capture(Vec::new(), 100, Instant::now() + Duration::from_millis(250));
    assert!(matches!(result, Err(SessionError::Lost(_))));
    assert!(!session.is_active());
    fake.join().unwrap();

    let (fresh, fake) = make_bulk_session(|mut peer| {
        let request = peer.recv("restore");
        let mut state = Vec::new();
        loop {
            let mut marker = [0xff];
            peer.read.read_exact(&mut marker).unwrap();
            assert_eq!(marker, [0]);
            let (id, chunk) = bulk::read_chunk(&mut peer.read).unwrap();
            assert_eq!(request["id"], id);
            if chunk.is_empty() {
                break;
            }
            state.extend(chunk);
        }
        let state = String::from_utf8(state).unwrap();
        peer.send(json!({"id": request["id"], "value": {}}));
        let read = peer.recv("eval");
        peer.output(&read["id"], 1, &state);
        peer.terminal(&read["id"], 1);
        finish(&mut peer);
    });
    fresh
        .restore(
            head.as_slice(),
            &saved.seal,
            fresh.codec.clone(),
            deadline(),
        )
        .unwrap();
    let report = fresh.eval("read", None, FOREGROUND).unwrap();
    assert!(report.reusable);
    assert_eq!(report.output[0].text, "saved head");
    fresh.shutdown(deadline()).unwrap();
    fake.join().unwrap();
}

#[test]
fn a_failed_host_sink_still_drains_and_settles_capture() {
    struct FailedSink;
    impl Write for FailedSink {
        fn write(&mut self, _: &[u8]) -> io::Result<usize> {
            Err(io::Error::other("sink is full"))
        }
        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    let (session, fake) = make_bulk_session(|mut peer| {
        let request = peer.recv("capture");
        send_bulk(&mut peer, &request, b"saved state");
        send_bulk(&mut peer, &request, b"");
        peer.send(json!({"id":request["id"],"value":{"omissions":[]}}));
        let read = peer.recv("eval");
        peer.terminal(&read["id"], 0);
        finish(&mut peer);
    });
    let error = session.capture(FailedSink, 100, deadline()).unwrap_err();
    assert_eq!(error.to_string(), "sink is full");
    assert!(session.eval("read", None, FOREGROUND).unwrap().reusable);
    session.shutdown(deadline()).unwrap();
    fake.join().unwrap();
}

#[test]
fn failed_restore_keeps_the_cause_when_cleanup_is_denied() {
    let (session, fake) = make_bulk_session(|mut peer| {
        let mut rest = Vec::new();
        peer.read.read_to_end(&mut rest).unwrap();
    });
    lock(&session.core.retirement).result = Some(Err("EPERM".into()));
    let cause = io::Error::other("invalid state definition");
    let error = session
        .bulk_result::<()>(Err(cause.into()), false)
        .unwrap_err()
        .to_string();
    assert!(error.contains("invalid state definition"), "{error}");
    assert!(error.contains("EPERM"));
    assert!(error.contains("restore"));
    assert!(error.contains("cleanup"));
    drop(session);
    fake.join().unwrap();
}
