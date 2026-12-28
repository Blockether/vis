use serde_json::{Value, json};
use vis_codec::{attachment, etag, sse, wire};
use wire::{EngineValue as E, Key};

fn map(entries: Vec<(Key, E)>) -> E {
    E::Map(entries)
}
fn k(s: &str) -> Key {
    Key::Named(s.into())
}
fn v(v: Value) -> E {
    E::Json(v)
}

#[test]
fn wire_exact_bytes() {
    let expected = include_str!("snapshots/wire-bytes.json").trim_end();
    let input = v(wire::parse_json(expected).unwrap());
    assert_eq!(wire::json_str(&input).unwrap(), expected);
    let floats = E::Array(vec![
        E::F32(f32::MIN_POSITIVE),
        E::F32(f32::from_bits(1)),
        E::F32(0.1),
        E::F64(-0.0),
        E::F64(f64::from_bits(1)),
        E::F64(f64::MAX),
    ]);
    assert_eq!(
        wire::json_str(&floats).unwrap(),
        "[1.1754944E-38,1.4E-45,0.1,-0.0,4.9E-324,1.7976931348623157E308]"
    );
    for (input, expected) in [
        ("  \r\n\t ", None),
        ("{\"a\":}", None),
        ("null", Some(Value::Null)),
    ] {
        assert_eq!(wire::parse_json(input), expected, "{input:?}");
    }
}

#[test]
fn wire_typed_and_literal_keys() {
    let input = map(vec![
        (k("vis/tool-name"), v(json!("rg"))),
        (k("duration-ms"), v(json!(5))),
        (k("llm-fallback?"), v(json!(true))),
        (k("is-done?"), v(json!(false))),
        (
            Key::String("a-b?".into()),
            E::Named("http/not-found".into()),
        ),
        (Key::Null, E::EpochMillis(1_700_000_000_000)),
        (Key::Other("1".into()), E::F64(f64::INFINITY)),
    ]);
    assert_eq!(
        wire::json_str(&input).unwrap(),
        r#"{"tool_name":"rg","duration_ms":5,"is_llm_fallback":true,"is_done":false,"a-b?":"http\/not-found","null":1700000000000,"1":null}"#
    );
    for (a, b, text) in [
        (Key::Other("1".into()), Key::String("1".into()), "1"),
        (k("tool-name"), Key::String("tool_name".into()), "tool_name"),
        (k("left/id"), k("right/id"), "id"),
        (k("foo?"), k("is-foo"), "is_foo"),
    ] {
        let input = E::Array(vec![map(vec![
            (a, E::F32(f32::INFINITY)),
            (b, E::F64(f64::NAN)),
        ])]);
        assert_eq!(
            wire::to_wire(&input),
            Err(wire::Error::KeyCollision(text.into()))
        );
    }
}

#[test]
fn ordered_and_aggregate_dialects() {
    let input = map(vec![
        (k("z"), E::Set(vec![v(json!(2)), v(json!(10)), v(json!(1))])),
        (k("event/type"), E::Named("visa/x".into())),
        (Key::String("x".into()), v(json!([3, 2, 1]))),
        (k("asked?"), v(json!("é/界"))),
    ]);
    assert_eq!(
        wire::json_str(&input).unwrap(),
        r#"{"z":[2,10,1],"type":"visa\/x","x":[3,2,1],"is_asked":"\u00e9\/\u754c"}"#
    );
    assert_eq!(
        wire::ordered_engine_json_str(&input).unwrap(),
        r#"{"is_asked":"\u00e9\/\u754c","type":"visa\/x","x":[3,2,1],"z":[1,10,2]}"#
    );
    assert_eq!(
        wire::aggregate_json_str(&input).unwrap(),
        r#"{"asked?":"é/界","event/type":"visa/x","x":[3,2,1],"z":[1,10,2]}"#
    );
    for (input, expected) in [
        (v(json!("py-state")), Ok("\"py-state\"".into())),
        (E::F64(f64::NAN), Err(wire::Error::AggregateValue)),
        (E::Approximate(1.0 / 3.0), Err(wire::Error::AggregateValue)),
        (v(json!([10000000.0])), Ok("[1.0E7]".into())),
        (E::Decimal("1.230".into()), Ok("1.230".into())),
    ] {
        assert_eq!(wire::aggregate_json_str(&input), expected, "{input:?}");
    }
    assert_eq!(wire::json_str(&E::Decimal("1.230".into())).unwrap(), "1.23");
    assert_eq!(
        wire::json_str(&E::Decimal("1E10000".into())).unwrap(),
        "null"
    );
    let clash = map(vec![
        (k("x"), v(json!(1))),
        (Key::String("x".into()), v(json!(2))),
    ]);
    assert_eq!(
        wire::aggregate_json_str(&clash),
        Err(wire::Error::AggregateKeyConflict("x".into()))
    );
    let input = json!({"\u{e000}":1,"😀":2}); // UTF-16 order: the surrogate pair sorts before U+E000.
    assert_eq!(
        wire::ordered_json_str(&input),
        r#"{"\ud83d\ude00":2,"\ue000":1}"#
    );
}

#[test]
fn etags_hash_the_exact_bytes() {
    assert_eq!(
        etag::sha256_hex(b"abc"),
        "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    );
    assert_eq!(
        etag::strong_etag(b"abc"),
        "\"ba7816bf8f01cfea414140de5dae2223\""
    );
    assert_eq!(
        etag::weak_etag(&v(json!("a/b"))).unwrap(),
        etag::weak_etag_bytes(br#""a\/b""#)
    );
    assert_eq!(etag::weak_file_etag(42, 900), "W/\"42-900\"");
}

#[test]
fn attachment_keeps_raw_or_round_trips_at_the_threshold() {
    let data = vec![b'x'; 1024];
    assert_eq!(attachment::pack(&data[..1023]).codec, attachment::RAW);
    let packed = attachment::pack(&data);
    assert_eq!(packed.codec, attachment::ZSTD);
    assert!(packed.bytes.len() * 100 <= data.len() * 90);
    assert_eq!(
        attachment::unpack(Some(&packed.bytes), Some(packed.codec), data.len())
            .unwrap()
            .unwrap(),
        data
    );
    assert_eq!(
        attachment::unpack(Some(&data), None, 0).unwrap().unwrap(),
        data
    );
    assert_eq!(attachment::unpack(None, Some("unknown"), 0).unwrap(), None);
    assert_eq!(
        attachment::unpack(Some(&data), Some("unknown"), 0),
        Err(attachment::Error::UnknownCodec("unknown".into()))
    );
    let mut counter = 0xa1271a45u32;
    let noise: Vec<u8> = (0..4096)
        .map(|_| {
            counter ^= counter << 13;
            counter ^= counter >> 17;
            counter ^= counter << 5;
            counter as u8
        })
        .collect();
    assert_eq!(attachment::pack(&noise).codec, attachment::RAW);
}

fn sse_event(bytes: &[u8]) -> sse::Event {
    let mut items = sse::Decoder::default().push(bytes).unwrap();
    let sse::Item::Event(event) = items.pop().unwrap() else {
        panic!("not an SSE event");
    };
    assert!(items.is_empty());
    event
}

#[test]
fn sse_frame_limit_matches_contract_and_multibyte_property() {
    let schema =
        wire::parse_json(include_str!("../../../../contract/schema/gateway.json")).unwrap();
    assert_eq!(schema["x-vis-sse-frame-max-bytes"], sse::MAX_FRAME_BYTES);
    for text in ["a", "é", "界", "😀", "\n\t\""] {
        for offset in [-1, 0, 1] {
            let mut event = json!({"schema":1,"seq":42,"ts":1,"type":"block.updated","session_id":"s1","turn_id":"t1","step_id":"t1:1","stdout":""});
            let base = sse::encode_frame(&event).unwrap().bytes.len();
            let available = (sse::MAX_FRAME_BYTES as isize + offset) as usize - base;
            event["stdout"] = json!(text);
            let unit = sse::encode_frame(&event).unwrap().bytes.len() - base;
            event["stdout"] = json!(text.repeat(available / unit) + &"x".repeat(available % unit));
            let frame = sse::encode_frame(&event).unwrap();
            assert!(frame.bytes.len() <= sse::MAX_FRAME_BYTES);
            assert_eq!(frame.elided, offset > 0);
            let frame_event = sse_event(&frame.bytes);
            assert_eq!(&*frame_event.id, "42");
            let body = wire::parse_json(&frame_event.data).unwrap();
            if offset <= 0 {
                assert_eq!(body, event);
                assert_eq!(
                    frame.bytes.len(),
                    (sse::MAX_FRAME_BYTES as isize + offset) as usize
                );
            } else {
                assert_eq!(
                    body,
                    json!({"schema":1,"seq":42,"ts":1,"type":"event.elided","session_id":"s1","turn_id":"t1","step_id":"t1:1","event_type":"block.updated","reason":"frame_size"})
                );
            }
        }
    }
}

#[test]
fn sse_repair_markers_keep_routing_identity() {
    let large = "界".repeat(sse::MAX_FRAME_BYTES / 3);
    let event = json!({"seq":43,"ts":1,"type":"view.patch","session_id":"s1","turn_id":large,"view_id":large});
    let repaired = sse::encode_frame(&event).unwrap();
    assert_eq!(
        wire::parse_json(&sse_event(&repaired.bytes).data).unwrap(),
        json!({"seq":43,"ts":1,"schema":1,"event_type":"view.patch","type":"event.elided","reason":"frame_size","session_id":"s1"})
    );
    let irreducible = json!({"seq":43,"type":"view.patch","session_id":large});
    assert_eq!(
        sse::encode_frame(&irreducible),
        Err(sse::Error::InvalidRepairMarker)
    );
    let fleet = sse::encode_frame(
        &json!({"cursor":7,"scope":"fleet","type":"subscription.ready","large":large}),
    )
    .unwrap();
    let event = sse_event(&fleet.bytes);
    assert_eq!(&*event.id, "");
    let body = wire::parse_json(&event.data).unwrap();
    assert_eq!(body["seq"], 7);
    assert!(body.get("cursor").is_none());
    for name in ["voice.job", "speech.job"] {
        let bytes = sse::encode_job_frame(name, &json!({"id":"job-1","is_done":true,"text":large}))
            .unwrap();
        assert_eq!(sse_event(&bytes).data, r#"{"id":"job-1","is_elided":true}"#);
        let bytes = sse::encode_job_frame(name, &json!({"id":large,"is_done":true})).unwrap();
        assert_eq!(sse_event(&bytes).data, r#"{"is_elided":true}"#);
        let bytes = sse::encode_job_frame(name, &json!({"id":"job-1","is_done":true})).unwrap();
        assert_eq!(sse_event(&bytes).data, r#"{"id":"job-1","is_done":true}"#);
        assert!(bytes.starts_with(format!("event: {name}\ndata: ").as_bytes()));
    }
}

#[test]
fn sse_events_share_the_committed_id() {
    let id = "a".repeat(2046);
    let stream = format!("id: {id}\n{}", "data:\n\n".repeat(292));
    assert_eq!(stream.len(), 4095);
    let mut decoder = sse::Decoder::default();
    let items = decoder.push(stream.as_bytes()).unwrap();
    assert_eq!(items.len(), 292);
    assert_eq!(decoder.last_id(), id);
    for item in items {
        let sse::Item::Event(event) = item else {
            panic!("expected an event");
        };
        assert!(std::ptr::eq::<str>(&*event.id, decoder.last_id()));
    }
}

#[test]
fn sse_decoder_handles_all_chunk_edges() {
    let encoded = sse::encode(
        Some("update"),
        Some("7"),
        Some("λ\r\n😀"),
        Some(120),
        &["ping"],
    )
    .unwrap();
    let mut stream = b"\xef\xbb\xbf".to_vec();
    stream.extend_from_slice(
        String::from_utf8(encoded)
            .unwrap()
            .replace('\n', "\r\n")
            .as_bytes(),
    );
    stream.extend_from_slice(b"id: ignored\0\rdata: later\r\rdata:\n\nid:\n\ndata: unfinished");
    let expected = vec![
        sse::Item::Retry(120),
        sse::Item::Comment("ping".into()),
        sse::Item::Event(sse::Event {
            event: "update".into(),
            id: "7".into(),
            data: "λ\n😀".into(),
        }),
        sse::Item::Event(sse::Event {
            event: "message".into(),
            id: "7".into(),
            data: "later".into(),
        }),
        sse::Item::Event(sse::Event {
            event: "message".into(),
            id: "7".into(),
            data: "".into(),
        }),
    ];
    for split in 0..=stream.len() {
        let mut decoder = sse::Decoder::default();
        let mut items = decoder.push(&stream[..split]).unwrap();
        items.extend(decoder.push(&stream[split..]).unwrap());
        assert_eq!(items, expected);
        assert_eq!(decoder.last_id(), "");
    }
    let mut paused = sse::Decoder::default();
    assert!(paused.push(b"id: 42\ndata: waiting\n").unwrap().is_empty());
    assert_eq!(paused.last_id(), "");
    assert_eq!(paused.push(b"\n").unwrap().len(), 1);
    assert_eq!(paused.last_id(), "42");
    let mut bounded = sse::Decoder::new(9);
    assert_eq!(bounded.push(b"data: x\r\r").unwrap().len(), 1);
    assert_eq!(bounded.push(b"data: y\r\r").unwrap().len(), 1);
    assert_eq!(
        bounded.push(b"data: xyz\n\n"),
        Err(sse::Error::FrameTooLarge)
    );
    assert_eq!(
        sse::encode(None, None, None, None, &["ping"]).unwrap(),
        sse::HEARTBEAT.as_bytes()
    );
}
