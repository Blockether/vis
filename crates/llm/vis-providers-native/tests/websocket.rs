#![cfg(feature = "ws")]
use futures_util::{SinkExt, StreamExt};
use serde_json::{Value, json};
use std::{future::poll_fn, time::Duration};
use tokio::{net::TcpListener, time::timeout};
use tokio_tungstenite::{
    accept_hdr_async,
    tungstenite::{
        Message,
        handshake::server::{Request, Response},
    },
};
use vis_providers::{
    canonical::{CanonicalRequest, Content, Message as Transcript, Role, TerminalKind},
    codec::{
        StreamCodec,
        responses::{CodexSocketRequest, Stream, socket_event},
    },
    ports::{PortError, SocketLease, WebSocketPort},
    presets::{ApiStyle, preset},
};
use vis_providers_native::NativeWebSocket;

async fn event(lease: &mut SocketLease) -> Option<Result<Vec<u8>, PortError>> {
    timeout(
        Duration::from_secs(3),
        poll_fn(|cx| lease.frames.as_mut().poll_chunk(cx)),
    )
    .await
    .unwrap()
}

#[tokio::test]
async fn handshake_headers_frames_and_abort() {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let base = format!("http://{}", listener.local_addr().unwrap());
    let task = tokio::spawn(async move {
        let (tcp, _) = listener.accept().await.unwrap();
        let mut ws = accept_hdr_async(tcp, |req: &Request, response: Response| {
            assert_eq!(req.uri().path(), "/codex/responses");
            assert_eq!(req.headers()["authorization"], "Bearer offline");
            assert_eq!(req.headers()["chatgpt-account-id"], "fixture-account");
            assert_eq!(req.headers()["session-id"], "fixture-session");
            assert_eq!(
                req.headers()["openai-beta"],
                "responses_websockets=2026-02-06"
            );
            Ok(response)
        })
        .await
        .unwrap();
        for (resp_id, previous) in [("first", None), ("next", Some("first"))] {
            let wire = ws.next().await.unwrap().unwrap().into_text().unwrap();
            let frame: Value = serde_json::from_str(&wire).unwrap();
            assert_eq!(frame["type"], "response.create");
            assert_eq!(frame["input"].as_array().unwrap().len(), 1);
            assert_eq!(frame["previous_response_id"].as_str(), previous);
            if previous.is_some() {
                assert_eq!(frame["client_metadata"]["x-codex-turn-state"], "sticky");
            }
            for frame in [
                json!({"type":"codex.rate_limits","headers":{"X-Codex-Turn-State":["sticky"]}}),
                json!({"type":"response.output_text.delta","output_index":0,"content_index":0,"delta":"hi"}),
                json!({"type":"response.completed","response":{"id":resp_id,"status":"completed","output":[]}}),
            ] {
                ws.send(Message::Text(frame.to_string().into()))
                    .await
                    .unwrap();
            }
        }
        assert!(
            timeout(Duration::from_secs(3), ws.next())
                .await
                .unwrap()
                .is_none_or(|v| v.is_err())
        );
    });
    let facts = preset("openai-codex").unwrap().facts(
        Some(&base),
        ApiStyle::Responses,
        Some("offline"),
        Some("fixture-account"),
    );
    let msg =
        |text: &str| Transcript::new(Role::User, vec![Content::Text { text: text.into() }.into()]);
    let mut request = CanonicalRequest {
        model: "gpt-6.2-sol".into(),
        messages: vec![msg("initial")],
        cache_key: Some("fixture-session".into()),
        ..CanonicalRequest::default()
    };
    let transport = NativeWebSocket::default();
    assert!(transport.can_set_headers());
    let first = CodexSocketRequest::new(&request, &facts, 1).unwrap();
    let mut lease = transport
        .connect(first.url().into(), first.headers().clone())
        .await
        .unwrap();
    lease
        .sender
        .send(first.frame(None, None, false))
        .await
        .unwrap();
    let mut stream = Stream::new(&request, &facts);
    for _ in 0..3 {
        stream.feed(socket_event(&event(&mut lease).await.unwrap().unwrap()).unwrap());
    }
    let result = stream.response();
    assert_eq!(
        result.continuation.terminal_kind,
        Some(TerminalKind::Finished)
    );
    assert!(result.continuation.rate_limits.is_some());
    assert!(matches!(&result.parts[0].content, Content::Text { text } if text == "hi"));
    let cursor = first.cursor(&result).unwrap();
    request.messages.push(msg("next"));
    let next = CodexSocketRequest::new(&request, &facts, 1).unwrap();
    lease
        .sender
        .send(next.frame(
            Some((&cursor, 1)),
            result.continuation.turn_state.as_deref(),
            false,
        ))
        .await
        .unwrap();
    let mut stream = Stream::new(&request, &facts);
    for _ in 0..3 {
        stream.feed(socket_event(&event(&mut lease).await.unwrap().unwrap()).unwrap());
    }
    assert_eq!(
        stream.response().continuation.response_id.as_deref(),
        Some("next")
    );
    let replay = CodexSocketRequest::new(&request, &facts, 2).unwrap();
    let full: Value =
        serde_json::from_slice(&replay.frame(Some((&cursor, 1)), None, false)).unwrap();
    assert_eq!(full["input"].as_array().unwrap().len(), 2);
    assert!(full.get("previous_response_id").is_none());
    assert!(full.get("client_metadata").is_none());
    lease.abort.abort();
    assert_eq!(event(&mut lease).await, Some(Err(PortError::Cancelled)));
    assert_eq!(event(&mut lease).await, None);
    task.await.unwrap();
}
