use serde_json::{Value, json};
use vis_codec::{attachment, etag, sse, wire};

#[test]
fn wire_exact_bytes() {
    let expected = include_str!("snapshots/wire-bytes.json").trim_end();
    let input = wire::parse_json(expected).unwrap();
    assert_eq!(wire::canonical_json_str(&input), expected);
    let narrow = [f32::MIN_POSITIVE, 0.1, f32::NAN];
    let wide = [-0.0, f64::from_bits(1), f64::MAX, 1e7, f64::INFINITY];
    assert_eq!(
        wire::canonical_json_str(&(narrow, wide)),
        "[[1.1754944E-38,0.1,null],[-0.0,4.9E-324,1.7976931348623157E308,1.0E7,null]]"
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
fn ordered_keys_follow_their_utf16_units() {
    // The surrogate pair of the emoji is below U+E000.
    let input = json!({"\u{e000}":1,"😀":{"b":[3, 1],"a":"é/界"}});
    assert_eq!(
        wire::ordered_json_str(&input),
        r#"{"\ud83d\ude00":{"a":"\u00e9\/\u754c","b":[3,1]},"\ue000":1}"#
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
        etag::weak_etag_bytes(b"abc"),
        "W/\"ba7816bf8f01cfea414140de5dae2223\""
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
fn an_sse_frame_ends_at_the_limit_of_the_contract() {
    let schema =
        wire::parse_json(include_str!("../../../../contract/schema/gateway.json")).unwrap();
    assert_eq!(schema["x-vis-sse-frame-max-bytes"], sse::MAX_FRAME_BYTES);
    let encode = |text: &str| sse::encode_json("block.updated", Some(42), &json!({"text":text}));
    let base = encode("").unwrap().len();
    for text in ["a", "é", "界", "😀", "\n\t\""] {
        let unit = encode(text).unwrap().len() - base;
        let room = sse::MAX_FRAME_BYTES - base;
        let full = text.repeat(room / unit) + &"x".repeat(room % unit);
        let frame = encode(&full).unwrap();
        assert_eq!(frame.len(), sse::MAX_FRAME_BYTES);
        let event = sse_event(&frame);
        assert_eq!((&*event.id, &*event.event), ("42", "block.updated"));
        assert_eq!(wire::parse_json(&event.data).unwrap()["text"], full);
        assert_eq!(encode(&(full + "x")), Err(sse::Error::FrameTooLarge));
    }
}

#[test]
fn a_large_job_frame_keeps_the_id_when_it_fits() {
    let large = "界".repeat(sse::MAX_FRAME_BYTES / 3);
    let encode = |id: &str, text: &str| {
        let job = json!({"id":id,"is_done":true,"text":text});
        sse::encode_job_frame("voice.job", Some(id), &job).unwrap()
    };
    for (id, text, data) in [
        ("job-1", "a", r#"{"id":"job-1","is_done":true,"text":"a"}"#),
        ("job-1", &*large, r#"{"id":"job-1","is_elided":true}"#),
        (&*large, "a", r#"{"is_elided":true}"#),
    ] {
        let bytes = encode(id, text);
        assert_eq!(sse_event(&bytes).data, data);
        assert!(bytes.starts_with(b"event: voice.job\ndata: "));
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
    let mut stream =
        "\u{feff}retry: 120\r\n: ping\r\nid: 7\r\nevent: update\r\ndata: λ\r\ndata: 😀\r\n\r\n"
            .as_bytes()
            .to_vec();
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
}
