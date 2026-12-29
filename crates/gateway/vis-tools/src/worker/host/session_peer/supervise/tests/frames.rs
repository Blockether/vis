//! What a session does with a frame of another shape.
use super::*;

const CONTRACT: &str = "session frame violates the wire contract";

/// Run one eval of `source` and send `send` as the answer of the peer.
fn run(
    source: &str,
    limits: impl FnOnce(&mut Value) + Send + 'static,
    send: impl FnOnce(&mut Fake, u64) + Send + 'static,
) -> EvalReport {
    let (tx, rx) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), move |mut peer| {
        peer.hello(limits);
        peer.configure();
        let eval = peer.recv("eval")["id"].as_u64().unwrap();
        send(&mut peer, eval);
        // Keep the pipe open until the host closes its end.
        drop(peer.read.read_to_end(&mut Vec::new()));
    });
    let report = session.eval(source, None, FOREGROUND).unwrap();
    drop(session);
    drop(rx);
    fake.join().unwrap();
    report
}

fn reason(report: EvalReport) -> String {
    match report.result {
        Err(SessionError::Lost(reason)) => reason,
        other => panic!("{other:?}"),
    }
}

/// Why the session ends when the peer sends `frame`. In a text, `EVAL` is the id of the eval.
fn refusal(frame: &str) -> String {
    let frame = frame.to_owned();
    reason(run(
        "",
        |_| {},
        move |peer, eval| {
            for line in frame.replace("EVAL", &eval.to_string()).lines() {
                writeln!(peer.write, "{line}").unwrap();
            }
        },
    ))
}

#[test]
fn a_frame_of_another_shape_ends_the_session_with_its_reason() {
    let seal = json!(bulk::seal(b"{}")).to_string();
    let stream = format!(
        r#"{{"id":1,"op":"invoke","eval":EVAL,"revision":1,"tool":"t","args_blob":{seal}}}"#
    );
    let done =
        r#"{"id":EVAL,"value":{"status":"ok","last_seq":0,"reusable":true,"truncated":false}}"#;
    for (frame, expected) in [
        ("5", "missing reply id"),
        ("[EVAL]", "missing reply id"),
        (r#"[EVAL,{"error":1}]"#, "missing reply id"),
        ("{}", "missing reply id"),
        (r#"{"id":null,"value":{}}"#, "missing reply id"),
        (r#"{"id":"EVAL","value":{}}"#, "missing reply id"),
        (r#"{"id":EVAL.0,"value":{}}"#, "missing reply id"),
        (r#"{"id":-1,"value":{}}"#, "missing reply id"),
        (r#"{"id":99,"value":{}}"#, "unmatched or duplicate reply"),
        (r#"{"id":99,"op":5}"#, "unmatched or duplicate reply"),
        (
            r#"{"id":99,"op":["invoke"]}"#,
            "unmatched or duplicate reply",
        ),
        (
            r#"{"id":99,"op":{"invoke":null}}"#,
            "unmatched or duplicate reply",
        ),
        (r#"{"id":99,"op":null}"#, "unmatched or duplicate reply"),
        (r#"{"id":EVAL}"#, CONTRACT),
        (r#"{"id":EVAL,"value":null}"#, CONTRACT),
        (r#"{"id":EVAL,"error":null}"#, CONTRACT),
        (r#"{"id":EVAL,"error":{"code":"a"}}"#, CONTRACT),
        (
            r#"{"id":EVAL,"error":{"code":"a","message":"b"},"value":1}"#,
            CONTRACT,
        ),
        (r#"{"id":1,"op":"park"}"#, "unexpected peer request"),
        (r#"{"id":1,"op":"output"}"#, "unexpected peer request"),
        (r#"{"id":1,"op":"invoke"}"#, CONTRACT),
        (r#"{"id":1,"op":"invoke_cancel","eval":EVAL}"#, CONTRACT),
        (
            r#"{"id":1,"op":"invoke_cancel","eval":EVAL,"call":1}"#,
            "invalid invoke cancel target",
        ),
        (r#"{"event":null}"#, CONTRACT),
        (r#"{"event":"output","op":"park"}"#, CONTRACT),
        (
            r#"{"event":"output","eval":EVAL,"seq":1,"stream":"stdin","text":""}"#,
            CONTRACT,
        ),
        (
            r#"{"event":"output","eval":99,"seq":1,"stream":"stdout","text":""}"#,
            "output after terminal or for another eval",
        ),
        (r#"{"id":1,"args_blob":null}"#, CONTRACT),
        (r#"{"event":"output","args_blob":null}"#, CONTRACT),
        (
            r#"{"id":1,"op":"invoke","eval":EVAL,"revision":1,"tool":"t"}"#,
            CONTRACT,
        ),
        (
            r#"{"id":1,"op":"invoke","eval":EVAL,"revision":1,"tool":"t","args":{},"kwargs":{}}"#,
            CONTRACT,
        ),
        (
            r#"{"id":1,"op":"invoke","eval":EVAL,"revision":1,"tool":"t","args":{},"fold_span":null}"#,
            CONTRACT,
        ),
        (
            r#"{"id":1,"op":"invoke","eval":EVAL,"revision":1,"tool":"t","args":{},"other":1}"#,
            CONTRACT,
        ),
        (
            r#"{"id":1,"op":"invoke","eval":EVAL,"revision":2,"tool":"t","args":{}}"#,
            "invoke has no matching eval and revision",
        ),
        (
            "{\"id\":2,\"op\":\"invoke\",\"eval\":EVAL,\"revision\":1,\"tool\":\"t\",\"args\":{}}\n\
             {\"id\":2,\"op\":\"invoke\",\"eval\":EVAL,\"revision\":1,\"tool\":\"t\",\"args\":{}}",
            "peer request id not increasing",
        ),
        (&stream.replace("}}", r#"},"args":{}}"#), CONTRACT),
        (
            &stream.replace(r#""revision":1"#, r#""revision":2"#),
            "invoke stream outside its eval",
        ),
        (&format!("{stream}\n{stream}"), "overlapping invoke streams"),
        (
            &format!("{stream}\n{done}"),
            "eval settled with unfinished invoke stream",
        ),
        (
            &format!(
                "{stream}\n{}",
                done.replace("\"value\"", "\"op\":5,\"value\"")
            ),
            CONTRACT,
        ),
        (
            &format!("{stream}\n{}", done.replace("\"id\":EVAL", "\"id\":99")),
            "unmatched or duplicate reply",
        ),
        (
            &done.replace("\"last_seq\":0", "\"last_seq\":1"),
            "eval terminal output fence mismatch",
        ),
    ] {
        assert_eq!(refusal(frame), expected, "{frame}");
    }
}

#[test]
fn streamed_arguments_are_a_list_or_an_object() {
    let report = run(
        "",
        |_| {},
        |peer, eval| {
            let seal = bulk::seal(b"1");
            peer.send(
                json!({"id":1,"op":"invoke","eval":eval,"revision":1,"tool":"t","args_blob":seal}),
            );
            bulk::write_chunk(&mut peer.write, 1, b"1").unwrap();
            bulk::write_chunk(&mut peer.write, 1, b"").unwrap();
        },
    );
    assert_eq!(
        reason(report),
        "invoke arguments are an object, or a list with kwargs"
    );
}

#[test]
fn an_eval_answer_has_bounds() {
    let shrink = |limits: &mut Value| {
        for (name, limit) in [
            ("display_bytes", 4),
            ("metadata_bytes", 80),
            ("tool_result_bytes", 8),
            ("source_bytes", 8),
        ] {
            limits[name] = limit.into();
        }
    };
    let span = |start, end| json!({"code":"a","message":"b","span":{"start":start,"end":end}});
    let fault = json!({"code":"a","message":"b".repeat(80)});
    let repair = |start, end, text: &str| json!({"start":start,"end":end,"text":text});
    for (fields, expected) in [
        (json!({"display":"four","value":"4+two."}), None),
        (json!({"value":null,"fault":span(3, 5)}), None),
        (
            json!({"display":"fives"}),
            Some("eval display exceeds limit"),
        ),
        (
            json!({"fault":fault}),
            Some("session metadata exceeds limit"),
        ),
        (
            json!({"value":"seven.."}),
            Some("eval result exceeds limit"),
        ),
        // The first bound that a full answer breaks gives the reason, in any order of the fields.
        (
            json!({"value":"seven..","fault":fault,"display":"fives"}),
            Some("eval display exceeds limit"),
        ),
        (
            json!({"value":"seven..","fault":fault}),
            Some("session metadata exceeds limit"),
        ),
        (
            json!({"fault":span(4, 5)}),
            Some("invalid UTF-8 source span"),
        ),
        (
            json!({"fault":span(1, 0)}),
            Some("invalid UTF-8 source span"),
        ),
        (
            json!({"repair":repair(0, 4, "")}),
            Some("invalid UTF-8 source span"),
        ),
        (
            json!({"repair":repair(0, 0, "more")}),
            Some("repaired source exceeds limit"),
        ),
        (
            json!({"repair":repair(0, 3, "cc"),"fault":span(1, 4)}),
            None,
        ),
        (json!({"display":null}), Some(CONTRACT)),
        (json!({"fault":null}), Some(CONTRACT)),
        (json!({"repair":null}), Some(CONTRACT)),
        (json!({"other":1}), Some(CONTRACT)),
    ] {
        let mut answer = json!({"status":"ok","last_seq":0,"reusable":true,"truncated":false});
        answer
            .as_object_mut()
            .unwrap()
            .extend(fields.as_object().unwrap().clone());
        let sent = answer.clone();
        let report = run("abcłą", shrink, move |peer, eval| {
            peer.send(json!({"id":eval,"value":sent}));
        });
        if let Some(expected) = expected {
            assert_eq!(reason(report), expected, "{fields}");
        } else {
            let read = Answer::Eval(Box::new(report.result.unwrap()));
            assert_eq!(Some(read), AnswerKind::Eval.read(answer), "{fields}");
        }
    }
}

#[test]
fn a_peer_fault_has_a_bound_and_keeps_its_data() {
    for (data, kept) in [
        (json!(null), None),
        (json!({"n":[1.5]}), Some(json!({"n":[1.5]}))),
    ] {
        let report = run(
            "",
            |_| {},
            move |peer, eval| {
                peer.send(json!({"id":eval,"error":{"code":"a","message":"b","data":data}}));
            },
        );
        let Err(SessionError::Peer(fault)) = report.result else {
            panic!("{report:?}");
        };
        assert_eq!((fault.code.as_str(), fault.message.as_str()), ("a", "b"));
        assert_eq!(fault.data, kept);
    }
    let report = run(
        "",
        |limits| limits["metadata_bytes"] = 40.into(),
        |peer, eval| {
            peer.send(json!({"id":eval,"error":{"code":"a","message":"b","data":"x".repeat(40)}}));
        },
    );
    assert_eq!(reason(report), "session metadata exceeds limit");
}

#[test]
fn a_literal_number_marker_reaches_the_host_as_a_map() {
    let marker = r#"{"$serde_json::private::Number":"1"}"#;
    let report = run(
        "",
        |_| {},
        move |peer, eval| {
            writeln!(
                peer.write,
                r#"{{"value":{{"status":"ok","last_seq":0,"reusable":true,"truncated":false,"value":{marker}}},"id":{eval}}}"#
            )
            .unwrap();
        },
    );
    assert!(report.result.unwrap().value.unwrap().is_object());

    let (tx, rx) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), move |mut peer| {
        peer.hello(|_| {});
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        writeln!(
            peer.write,
            r#"{{"args":{{"a":{marker}}},"id":1,"op":"invoke","eval":{eval},"revision":1,"tool":"t"}}"#
        )
        .unwrap();
        assert_eq!(peer.frame()["id"], 1);
        peer.terminal(&eval, 0);
        peer.recv("shutdown");
    });
    thread::scope(|scope| {
        let eval = scope.spawn(|| session.eval("", None, FOREGROUND).unwrap());
        let (call, reply) = rx.recv_timeout(Duration::from_secs(2)).unwrap();
        assert!(call.args.named["a"].is_object());
        assert!(reply.finish(Ok(Value::Null)));
        assert!(eval.join().unwrap().reusable);
    });
    session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}

#[test]
fn a_configure_request_has_its_own_byte_limit() {
    let (tx, _) = mpsc::channel();
    let (session, fake) = make_session(Arc::new(Calls(tx)), |mut peer| {
        peer.hello(|limits| limits["configure_bytes"] = 4096.into());
        peer.configure();
        let eval = peer.recv("eval")["id"].clone();
        peer.terminal(&eval, 0);
        peer.recv("shutdown");
    });
    let tools = |size: usize| {
        let tool = SessionTool::new("a".into(), vec!["a".into()], Vec::new(), false);
        [SessionTool {
            doc: Some("x".repeat(size)),
            ..tool
        }]
    };
    let error = session
        .configure(2, &json!({"cwd":"."}), Some(&tools(4096)), deadline())
        .unwrap_err();
    assert_eq!(error.to_string(), "session byte limit exceeded");
    // The limit is only for this request.
    let report = session.eval(&"x".repeat(8192), None, FOREGROUND).unwrap();
    assert!(report.reusable);
    session.core.enqueue(&Request::Shutdown {}).unwrap();
    fake.join().unwrap();
}
