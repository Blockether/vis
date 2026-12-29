use super::super::wire::{Limits, read};
use std::io::Cursor;

#[test]
fn rejects_ambiguous_frames_and_unterminated_eof() {
    for input in [
        &b"{\"id\":1,\"id\":2}\n"[..],
        b"{\"a\":[{\"x\":1,\"\\u0078\":2}]}\n",
        b"{}",
        b"{\"a\":\"\xff\"}\n",
        b"{} {}\n",
    ] {
        assert!(read(&mut Cursor::new(input), Limits::default()).is_err());
    }
}

#[test]
fn encoded_lf_and_decoded_depth_have_independent_limits() {
    let limits = Limits {
        frame_bytes: 9,
        depth: 2,
        ..Limits::default()
    };
    assert!(read(&mut Cursor::new(b"{\"a\":[]}\n"), limits).is_ok());
    assert!(read(&mut Cursor::new(b"{\"a\": []}\n"), limits).is_err());
    assert!(read(&mut Cursor::new(b"[[[]]]\n"), limits).is_err());
}

#[test]
fn contract_fixture_shapes_agree_with_native_admission() {
    use super::super::wire::{Definition, validate};
    use serde::{Deserialize, de::IntoDeserializer};
    use serde_json::Value;
    let fixtures = [
        (
            true,
            include_str!("../../../../../../../../contract/fixtures/runtime-session/valid.json"),
        ),
        (
            false,
            include_str!("../../../../../../../../contract/fixtures/runtime-session/invalid.json"),
        ),
    ];
    for (valid, json) in fixtures {
        let cases: serde_json::Map<String, Value> = serde_json::from_str(json).unwrap();
        for (name, case) in cases {
            let frame = &case["frame"];
            let definition = case["definition"]
                .as_str()
                .or(frame["op"].as_str())
                .or(frame["event"].as_str())
                .unwrap_or(if frame.get("error").is_some() {
                    "error_reply"
                } else {
                    "success_reply"
                });
            let definition: Result<_, serde::de::value::Error> =
                Definition::deserialize(definition.into_deserializer());
            let is_valid = definition.is_ok_and(|name| validate(name, frame).is_ok());
            assert_eq!(is_valid, valid, "{name}");
        }
    }
}

#[test]
fn fractional_wait_is_a_number_on_the_session_wire() {
    let (value, _) = read(
        &mut Cursor::new(b"{\"timeout\":0.125}\n"),
        Limits::default(),
    )
    .unwrap();
    assert_eq!(value["timeout"].as_f64(), Some(0.125), "{value:?}");
}

#[test]
fn literal_number_marker_stays_a_map() {
    let (value, _) = read(
        &mut Cursor::new(b"{\"$serde_json::private::Number\":\"0.125\"}\n"),
        Limits::default(),
    )
    .unwrap();
    assert!(value.is_object());
}

mod configure {
    use super::super::super::wire::{Definition, validate};
    use serde_json::{Value, json};
    use vis_testkit::{load_fixture, validate_schema};

    fn frame(context: Value) -> Value {
        json!({"op":"configure","id":1,"revision":1,"context":context,"tools":[]})
    }

    #[test]
    fn rejects_invalid_context_overlays() {
        for (name, overlay) in load_fixture("session-context-invalid").as_object().unwrap() {
            let mut context = load_fixture("session-context");
            context
                .as_object_mut()
                .unwrap()
                .extend(overlay.as_object().unwrap().clone());
            assert!(
                validate(Definition::Configure, &frame(context)).is_err(),
                "{name}"
            );
        }
    }

    #[test]
    fn requires_a_full_replacement_or_cwd_alone() {
        validate(Definition::Configure, &frame(json!({"cwd":"."}))).unwrap();
        for key in [
            "session",
            "filesystem",
            "access",
            "shells",
            "apps",
            "extensions",
        ] {
            let mut context = load_fixture("session-context");
            context.as_object_mut().unwrap().remove(key);
            assert!(
                validate(Definition::Configure, &frame(context)).is_err(),
                "{key}"
            );
        }
    }

    #[test]
    fn a_cwd_has_no_nul() {
        for (cwd, accepted) in [(".", true), ("a\0b", false)] {
            let request = frame(json!({"cwd":cwd}));
            validate_schema("runtime-session", "configure", &request).unwrap();
            assert_eq!(validate(Definition::Configure, &request).is_ok(), accepted);
            let context = json!({"cwd":cwd});
            assert_eq!(
                validate(Definition::SessionContext, &context).is_ok(),
                accepted
            );
        }
        let context = load_fixture("session-context");
        validate(Definition::SessionContext, &context).unwrap();
    }

    #[test]
    fn shells_have_no_overflow_or_a_full_one() {
        for (shells, accepted) in [
            (json!({}), true),
            (
                json!({"p1":{"command":"ls","new_bytes":18446744073709551615_u64}}),
                true,
            ),
            (json!({"_more":{"count":0,"items":[]}}), true),
            (
                json!({"_more":{"count":18446744073709551615_u64,"items":[]}}),
                false,
            ),
            (json!({"_more":{"count":1}}), false),
            (json!({"_more":null}), false),
        ] {
            let mut context = load_fixture("session-context");
            context["shells"] = shells;
            let request = frame(context);
            assert_eq!(
                validate(Definition::Configure, &request).is_ok(),
                accepted,
                "{request}"
            );
        }
    }

    #[test]
    fn overflow_ids_are_distinct_and_match_the_count() {
        for (count, ids, accepted) in [
            (1, vec!["p2"], true),
            (2, vec!["p2"], false),
            (2, vec!["p2", "p2"], false),
            (1, vec!["p1"], false),
        ] {
            let mut context = load_fixture("session-context");
            let items: Vec<_> = ids.iter().map(|id| json!({"id":id})).collect();
            context["shells"] = json!({"p1":{}, "_more":{"count":count,"items":items}});
            let request = frame(context);
            validate_schema("runtime-session", "configure", &request).unwrap();
            assert_eq!(validate(Definition::Configure, &request).is_ok(), accepted);
        }
    }

    #[test]
    fn checks_links_and_path_aliases_beyond_schema() {
        let base = load_fixture("session-context");
        for (left, right) in [
            ("/lib", "/lib/"),
            ("/lib/code", "/lib//./code"),
            ("/lib", "/tmp/../lib"),
            (r"C:\Lib", "c:/lib/"),
            (r"\\?\C:\Lib", "C:/lib"),
            (r"\\host\Share", r"\\HOST\share\"),
            (r"\\?\UNC\host\Share", r"\\host\share"),
        ] {
            let mut context = base.clone();
            context["filesystem"]["project"]["path"] = left.into();
            context["filesystem"]["lib"]["path"] = right.into();
            let request = frame(context);
            validate_schema("runtime-session", "configure", &request).unwrap();
            assert!(
                validate(Definition::Configure, &request).is_err(),
                "{left} and {right}"
            );
        }
        let mut missing = base.clone();
        missing["filesystem"] = json!({});
        missing["access"]["filesystem"] = json!({});
        let mut cache = base.clone();
        cache["filesystem"]["lib"]["source"] = json!("built-in");
        let mut dangling = base.clone();
        dangling["access"]["filesystem"]["unknown"] = json!("read-only");
        for context in [missing, cache.clone(), dangling] {
            let request = frame(context);
            validate_schema("runtime-session", "configure", &request).unwrap();
            assert!(validate(Definition::Configure, &request).is_err());
        }
        cache["access"]["filesystem"] = json!({"project":"read-write"});
        validate(Definition::Configure, &frame(cache)).unwrap();
        for path in ["/", "/Lib", "D:/", r"\\?\C:\code", r"\\host\share"] {
            let mut context = base.clone();
            context["filesystem"]["project"]["path"] = path.into();
            validate(Definition::Configure, &frame(context)).unwrap();
        }
        for path in [
            "relative",
            "/a\0b",
            "C:tmp",
            r"\tmp",
            r"\\host",
            r"\\.\pipe\foo",
        ] {
            let mut context = base.clone();
            context["filesystem"]["project"]["path"] = path.into();
            assert!(
                validate(Definition::Configure, &frame(context)).is_err(),
                "{path}"
            );
        }
    }

    #[test]
    fn configure_mutations_match_offline_schema() {
        let mut context = load_fixture("session-context");
        context["scope"] = json!({"turn":1,"iter":1,"form":1});
        context["budget"] = json!({"input":0,"limit":1,"compress_at":1});
        context["agent"] = json!({"role":"leader","interactive":true,"iterations_used":0});
        context["shells"] = json!({"p1":{"command":"ls","idle_ms":0,"is_tty":true},
            "_more":{"count":1,"items":[{"id":"p2"}]}});
        context["access"]["network"] = json!({"allow_private":false,"inbound_ports":[80]});
        let base = frame(context);
        validate_schema("runtime-session", "configure", &base).unwrap();
        validate(Definition::Configure, &base).unwrap();
        let mut count = 0;
        for path in [
            "/session",
            "/session/id",
            "/session/runtime",
            "/session/root",
            "/filesystem/lib",
            "/filesystem/lib/path",
            "/filesystem/lib/source",
            "/access",
            "/access/jailed",
            "/access/filesystem/lib",
            "/access/network",
            "/access/network/allow_private",
            "/access/network/inbound_ports/0",
            "/scope",
            "/scope/turn",
            "/scope/iter",
            "/scope/form",
            "/budget/input",
            "/budget/limit",
            "/budget/compress_at",
            "/agent",
            "/agent/interactive",
            "/agent/iterations_used",
            "/shells/p1",
            "/shells/p1/idle_ms",
            "/shells/p1/is_tty",
            "/shells/_more/items/0",
            "/shells/_more/items/0/id",
            "/apps",
            "/extensions",
        ] {
            for replacement in [
                json!(null),
                json!(false),
                json!(-1),
                json!(0),
                json!(1),
                json!(1.5),
                json!(""),
                json!("x"),
                json!([]),
                json!({"unexpected":1}),
            ] {
                let mut request = base.clone();
                *request["context"].pointer_mut(path).unwrap() = replacement.clone();
                let expected = validate_schema("runtime-session", "configure", &request).is_ok();
                assert_eq!(
                    validate(Definition::Configure, &request).is_ok(),
                    expected,
                    "{path} = {replacement}"
                );
                count += 1;
            }
        }
        assert!(count >= 300);
    }
}

#[test]
fn configure_byte_budget_includes_the_request_envelope() {
    use super::super::wire::{encode, encode_configure};
    let frame = serde_json::json!({"op":"configure","id":9,"revision":2,"tools":[],"context":{"value":"é"}});
    let size = vis_codec::json::to_vec(&frame).unwrap().len();
    let mut limits = Limits {
        configure_bytes: size,
        ..Limits::default()
    };
    assert_eq!(encode_configure(&frame, limits).unwrap().len(), size + 1);
    limits.configure_bytes -= 1;
    assert!(encode_configure(&frame, limits).is_err());
    assert_eq!(encode(&frame, limits).unwrap().len(), size + 1);
    limits.configure_bytes = usize::MAX;
    limits.frame_bytes = size;
    assert!(encode_configure(&frame, limits).is_err());
}
