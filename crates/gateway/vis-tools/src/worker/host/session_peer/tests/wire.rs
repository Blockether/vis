use super::super::wire::{decode, encode, encode_request, read};
use serde_json::{Value, json};
use std::io;
use vis_contract::session_peer::{InterruptReason, Limits, Numbered, Request, context::Context};

/// A context that a block can get, in the project `path`.
fn context(path: &str) -> Context {
    let mut context: Context =
        serde_json::from_value(vis_testkit::load_fixture("session-context")).unwrap();
    context.filesystem.get_mut("project").unwrap().path = path.into();
    context
}

fn tree(input: &[u8], limits: Limits) -> io::Result<(Value, usize)> {
    read(&mut &*input, limits, |line, budget| {
        decode(line, limits.depth, budget)
    })
}

#[test]
fn rejects_ambiguous_frames_and_unterminated_eof() {
    for input in [
        &b"{\"id\":1,\"id\":2}\n"[..],
        b"{\"a\":[{\"x\":1,\"\\u0078\":2}]}\n",
        b"{}",
        b"{\"a\":\"\xff\"}\n",
        b"{} {}\n",
    ] {
        assert!(tree(input, Limits::MAX).is_err());
    }
}

#[test]
fn encoded_lf_and_decoded_depth_have_independent_limits() {
    let limits = Limits {
        frame_bytes: 9,
        depth: 2,
        ..Limits::MAX
    };
    assert!(tree(b"{\"a\":[]}\n", limits).is_ok());
    assert!(tree(b"{\"a\": []}\n", limits).is_err());
    assert!(tree(b"[[[]]]\n", limits).is_err());
}

#[test]
fn fractional_wait_is_a_number_on_the_session_wire() {
    let (value, _) = tree(b"{\"timeout\":0.125}\n", Limits::MAX).unwrap();
    assert_eq!(value["timeout"].as_f64(), Some(0.125), "{value:?}");
}

#[test]
fn literal_number_marker_stays_a_map() {
    let (value, _) = tree(
        b"{\"$serde_json::private::Number\":\"0.125\"}\n",
        Limits::MAX,
    )
    .unwrap();
    assert!(value.is_object());
}

#[test]
fn configure_byte_budget_includes_the_request_envelope() {
    let context = context("/é");
    let request = Request::Configure {
        revision: 2,
        context: &context,
        tools: Some(&[]),
    };
    let frame = Numbered {
        id: 9,
        body: &request,
    };
    let size = json!(frame).to_string().len();
    let mut limits = Limits {
        configure_bytes: size,
        ..Limits::MAX
    };
    assert_eq!(encode_request(9, &request, limits).unwrap().len(), size + 1);
    limits.configure_bytes -= 1;
    assert!(encode_request(9, &request, limits).is_err());
    assert_eq!(encode(&frame, limits).unwrap().len(), size + 1);
    limits.configure_bytes = usize::MAX;
    limits.frame_bytes = size;
    assert!(encode_request(9, &request, limits).is_err());
}

#[test]
fn a_request_that_the_contract_forbids_is_not_written() {
    let interrupt = |eval| Request::Interrupt {
        eval,
        reason: InterruptReason::User,
    };
    for (id, eval, valid) in [(1, 1, true), (0, 1, false), (1, 0, false)] {
        let line = encode_request(id, &interrupt(eval), Limits::MAX);
        assert_eq!(line.is_ok(), valid, "{id} {eval}");
    }
    let limits = Limits {
        depth: 1,
        ..Limits::MAX
    };
    let context = context("/project");
    let configure = Request::Configure {
        revision: 1,
        context: &context,
        tools: None,
    };
    let error = encode_request(1, &configure, limits).unwrap_err();
    assert_eq!(error.to_string(), "session depth exceeded");
}
