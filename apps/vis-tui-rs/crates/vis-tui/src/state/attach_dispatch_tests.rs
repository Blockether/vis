use super::*;
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::{TcpListener, TcpStream},
    time::{Duration, timeout},
};
use vis_tui_wire::{
    Client, Target,
    model::{MIN_CLIENT_PROTOCOL, MIN_GATEWAY_PROTOCOL, PROTOCOL},
};

async fn recv(server: &TcpListener) -> (TcpStream, String) {
    let (mut socket, _) = server.accept().await.unwrap();
    let mut headers = Vec::new();
    while !headers.ends_with(b"\r\n\r\n") {
        headers.push(socket.read_u8().await.unwrap());
    }
    let headers = String::from_utf8(headers).unwrap();
    let len = headers
        .lines()
        .find_map(|s| {
            let (k, v) = s.split_once(':')?;
            k.eq_ignore_ascii_case("content-length")
                .then(|| v.trim().parse::<usize>().unwrap())
        })
        .unwrap_or(0);
    socket.read_exact(&mut vec![0; len]).await.unwrap();
    (socket, headers.lines().next().unwrap().into())
}
async fn reply_http(mut socket: TcpStream, body: Value) {
    let body = body.to_string();
    socket.write_all(format!("HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",body.len()).as_bytes()).await.unwrap();
}
#[tokio::test]
async fn queued_recovery_effect_rechecks_proof_before_http_dispatch() {
    let mut app = open();
    attached(&mut app);
    let mark = stub(&mut app, "turn.queued", "t", 6);
    let effect = mark
        .effects
        .into_iter()
        .find(|e| {
            matches!(
                e,
                Effect::Session {
                    request: SessionRequest::Repair(_),
                    ..
                }
            )
        })
        .unwrap();
    let proof = push(
        &mut app,
        json!({"type":"turn.queued","turn_id":"t","seq":7,"request":"complete row"}),
        700,
    );
    assert!(status(&proof, ResumeStatus::Ready));
    assert_no_dispatch(effect).await;
}

#[tokio::test]
async fn queued_view_effect_does_not_dispatch_after_live_close() {
    let mut app = open();
    attached(&mut app);
    let effect = view_mark(&mut app, 6)
        .effects
        .into_iter()
        .find(|e| {
            matches!(
                e,
                Effect::Session {
                    request: SessionRequest::RecoverView { .. },
                    ..
                }
            )
        })
        .unwrap();
    let proof = push(
        &mut app,
        json!({"type":"view.close","view_id":"v","seq":7}),
        701,
    );
    assert!(status(&proof, ResumeStatus::Ready));
    assert_no_dispatch(effect).await;
}

#[tokio::test]
async fn queued_view_effect_does_not_dispatch_after_tab_close() {
    let mut app = open();
    attached(&mut app);
    let effect = view_mark(&mut app, 6)
        .effects
        .into_iter()
        .find(|e| {
            matches!(
                e,
                Effect::Session {
                    request: SessionRequest::RecoverView { .. },
                    ..
                }
            )
        })
        .unwrap();
    let closed = app.reduce(Message::ClosedSession);
    assert!(
        closed
            .effects
            .iter()
            .any(|e| matches!(e, Effect::Subscribe(watches) if watches.is_empty()))
    );
    assert_no_dispatch(effect).await;
}

async fn assert_no_dispatch(effect: Effect) {
    let server = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let target = Target::resolve(
        Some(&server.local_addr().unwrap().to_string()),
        Some("local-probe"),
        None,
        std::path::PathBuf::new(),
    )
    .unwrap();
    let handshake = async {
        let (socket, req) = recv(&server).await;
        assert!(req.starts_with("GET /healthz "));
        reply_http(socket,json!({"status":"ok","id":"fixture","protocol":{"protocol":PROTOCOL,"min_client":MIN_CLIENT_PROTOCOL,"min_gateway":MIN_GATEWAY_PROTOCOL,"version":null,"build":null}})).await;
        let (socket, req) = recv(&server).await;
        assert!(req.starts_with("POST /v1/clients "));
        reply_http(
            socket,
            json!({"client_id":"fixture-client","status":{"status":"running"}}),
        )
        .await;
    };
    let (client, ()) = timeout(Duration::from_secs(8), async {
        tokio::join!(Client::connect(target, "attach-probe"), handshake)
    })
    .await
    .unwrap();
    let client = client.unwrap();
    let effect = crate::network::read_effect(&client, effect, None);
    tokio::pin!(effect);
    let request = tokio::select! {
        pre=&mut effect=> {assert!(pre.is_none()); None},
        request=recv(&server)=> Some(request.1),
        ()=tokio::time::sleep(Duration::from_secs(3))=>panic!("neither cancellation nor network dispatch"),
    };
    assert!(
        request.is_none(),
        "already proved recovery work still dispatched HTTP: {request:?}"
    );
}

#[tokio::test]
async fn queued_terminal_retry_does_not_dispatch_after_history_proof() {
    let mut app = open();
    let retry = queue_displaced_retry(&mut app).effects.into_iter().find(|e| {
        matches!(e, Effect::Session {request: SessionRequest::Turn {turn_id, purpose: TurnRead::Terminal {..}}, ..} if turn_id == "t")
    }).expect("queued terminal retry");
    settle_displaced_from_history(&mut app);
    assert_no_dispatch(retry).await;
}
