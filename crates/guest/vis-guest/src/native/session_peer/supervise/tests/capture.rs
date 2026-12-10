use super::*;

fn make_bulk_session(
    body: impl FnOnce(Fake, PathBuf) + Send + 'static,
) -> (Session, thread::JoinHandle<()>) {
    let root = PrivateDir::control_root(None).unwrap();
    let private = PrivateDir::make(&root).unwrap();
    let path = private.path().join("ctl");
    let listener = UnixListener::bind(&path).unwrap();
    listener.set_nonblocking(true).unwrap();
    let endpoint = Endpoint {
        listener,
        _socket: SocketPath(path.clone()),
        _private: private,
    };
    let (tx, _) = mpsc::channel();
    connect_fake(Arc::new(Calls(tx)), Some(endpoint), move |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        body(peer, path);
    })
}

fn capture_error(peer: &mut Fake, request: &Value) {
    peer.send(json!({"id":request["id"],"error":{
        "code":"blob","message":"State omissions exceed the metadata limit."
    }}));
}

fn open_bulk(path: &Path, token: &Value) -> UnixStream {
    let mut stream = UnixStream::connect(path).unwrap();
    writeln!(stream, "{}", token.as_str().unwrap()).unwrap();
    stream
}

fn finish(peer: &mut Fake) {
    let request = peer.recv("shutdown");
    peer.send(json!({"id":request["id"],"value":{}}));
}

#[test]
fn capture_refusal_keeps_live_state_with_or_without_a_stream() {
    for stream in [false, true] {
        let (session, fake) = make_bulk_session(move |mut peer, path| {
            let set = peer.recv("eval");
            let state = set["source"]["text"].as_str().unwrap();
            peer.terminal(&set["id"], 0);
            let request = peer.recv("capture");
            if stream {
                open_bulk(&path, &request["sink"]["token"])
                    .write_all(state.as_bytes())
                    .unwrap();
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
fn a_refusal_with_a_half_open_stream_retires_and_fresh_peer_restores() {
    let (session, fake) = make_bulk_session(|mut peer, path| {
        let saved = peer.recv("capture");
        open_bulk(&path, &saved["sink"]["token"])
            .write_all(b"saved head")
            .unwrap();
        peer.send(json!({"id":saved["id"],"value":{"omissions":[]}}));
        let set = peer.recv("eval");
        peer.terminal(&set["id"], 0);
        let request = peer.recv("capture");
        let _stream = open_bulk(&path, &request["sink"]["token"]);
        capture_error(&mut peer, &request);
        let mut rest = Vec::new();
        peer.read.read_to_end(&mut rest).unwrap();
        assert!(rest.is_empty());
    });
    let mut head = Vec::new();
    let saved = session.capture(&mut head, 100, deadline()).unwrap();
    assert!(session.eval("unsaved", None, FOREGROUND).unwrap().reusable);
    let result = session.capture(Vec::new(), 100, Instant::now() + Duration::from_millis(250));
    assert!(matches!(result, Err(SessionError::Io(_))));
    assert!(!session.is_active());
    fake.join().unwrap();

    let (fresh, fake) = make_bulk_session(|mut peer, path| {
        let request = peer.recv("restore");
        let source = &request["source"];
        let mut stream = open_bulk(&path, &source["token"]);
        let mut state = String::new();
        stream.read_to_string(&mut state).unwrap();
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

    let (session, fake) = make_bulk_session(|mut peer, path| {
        let request = peer.recv("capture");
        open_bulk(&path, &request["sink"]["token"])
            .write_all(b"saved state")
            .unwrap();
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
