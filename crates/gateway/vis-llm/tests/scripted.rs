use std::{future::poll_fn, time::Duration};
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::{TcpListener, TcpStream},
    task::JoinHandle,
    time::timeout,
};
use vis_contract::failure::Category;
use vis_llm::native::NativeHttp;
use vis_llm_providers::{
    canonical::{CanonicalRequest, Content},
    codec::{ProviderFacts, StreamCodec, chat, cloud_code, gemini, messages, responses},
    error::{Evidence, classify},
    ports::{HttpPort, HttpRequest, HttpResponse, Method, PortError},
    sse::{Event, Reader},
};

async fn read_request(socket: &mut TcpStream) -> String {
    let mut request = Vec::new();
    let end = loop {
        request.push(socket.read_u8().await.unwrap());
        if request.ends_with(b"\r\n\r\n") {
            break request.len();
        }
        assert!(request.len() < 8192);
    };
    let head = String::from_utf8_lossy(&request);
    let len = head
        .lines()
        .find_map(|line| {
            let (key, value) = line.split_once(':')?;
            key.eq_ignore_ascii_case("content-length")
                .then(|| value.trim().parse::<usize>().unwrap())
        })
        .unwrap_or(0);
    request.resize(end + len, 0);
    socket.read_exact(&mut request[end..]).await.unwrap();
    String::from_utf8(request).unwrap()
}

async fn scripted(
    path: &'static str,
    json: bool,
    frames: &'static [&'static str],
) -> (String, JoinHandle<()>) {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let base = format!("http://{}", listener.local_addr().unwrap());
    let task = tokio::spawn(async move {
        let (mut socket, _) = listener.accept().await.unwrap();
        let request = read_request(&mut socket).await;
        assert!(
            request.starts_with(&format!("POST {path} HTTP/1.1\r\n")),
            "{request}"
        );
        assert!(request.contains("unit-model"), "{request}");
        let content_type = if json {
            "application/json"
        } else {
            "text/event-stream"
        };
        socket.write_all(format!("HTTP/1.1 200 OK\r\nContent-Type: {content_type}\r\nX-Request-ID: offline\r\nTransfer-Encoding: chunked\r\n\r\n").as_bytes()).await.unwrap();
        for frame in frames {
            for bytes in frame.as_bytes().chunks(17) {
                socket
                    .write_all(format!("{:x}\r\n", bytes.len()).as_bytes())
                    .await
                    .unwrap();
                socket.write_all(bytes).await.unwrap();
                socket.write_all(b"\r\n").await.unwrap();
            }
        }
        socket.write_all(b"0\r\n\r\n").await.unwrap();
    });
    (base, task)
}

async fn next(response: &mut HttpResponse) -> Option<Result<Vec<u8>, PortError>> {
    timeout(
        Duration::from_secs(3),
        poll_fn(|cx| response.chunks.as_mut().poll_chunk(cx)),
    )
    .await
    .unwrap()
}

async fn stream(
    client: &NativeHttp,
    path: &'static str,
    frames: &'static [&'static str],
    build: fn(&CanonicalRequest, &ProviderFacts) -> HttpRequest,
    codec: impl FnOnce(&CanonicalRequest, &ProviderFacts) -> Box<dyn StreamCodec>,
) {
    let (base_url, task) = scripted(path, false, frames).await;
    let facts = ProviderFacts {
        base_url,
        ..ProviderFacts::default()
    };
    let input = CanonicalRequest {
        model: "unit-model".into(),
        stream: true,
        ..CanonicalRequest::default()
    };
    let mut response = client.send(build(&input, &facts)).await.unwrap();
    assert_eq!(response.status, 200);
    let mut codec = codec(&input, &facts);
    codec.set_http_facts(response.status, &response.headers);
    let mut reader = Reader::default();
    while let Some(bytes) = next(&mut response).await {
        reader
            .feed(&bytes.unwrap(), |event| codec.feed(event).map(drop))
            .unwrap();
    }
    assert!(
        !codec
            .eof()
            .iter()
            .any(|e| matches!(e, vis_llm_providers::canonical::StreamEvent::Error { .. }))
    );
    let output = codec.response();
    assert_eq!(output.continuation.request_id.as_deref(), Some("offline"));
    assert!(
        output
            .parts
            .iter()
            .any(|p| matches!(&p.content, Content::Text { text } if text == "hi")),
        "{output:?}"
    );
    task.await.unwrap();
}

#[tokio::test]
async fn all_five_styles_over_local_http() {
    let client = NativeHttp::default();
    stream(&client, "/chat/completions", &[
        "data: {\"choices\":[{\"index\":0,\"delta\":{\"content\":\"hi\"},\"finish_reason\":\"stop\"}]}\n\n",
        "data: [DONE]\n\n",
    ], chat::build_request, |q, f| Box::new(chat::Stream::new(q, f))).await;
    stream(&client, "/messages", &[
        "event: content_block_start\ndata: {\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"hi\"}}\n\n",
        "event: message_delta\ndata: {\"delta\":{\"stop_reason\":\"end_turn\"}}\n\n",
        "event: message_stop\ndata: {}\n\n",
    ], messages::build_request, |q, f| Box::new(messages::Stream::new(q, f))).await;
    stream(&client, "/responses", &[
        "event: response.output_text.delta\ndata: {\"output_index\":0,\"content_index\":0,\"delta\":\"hi\"}\n\n",
        "event: response.completed\ndata: {\"response\":{\"status\":\"completed\",\"output\":[]}}\n\n",
    ], responses::build_request, |q, f| Box::new(responses::Stream::new(q, f))).await;
    const GEMINI: &str = "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"hi\"}]},\"finishReason\":\"STOP\"}]}";
    stream(
        &client,
        "/models/unit-model:streamGenerateContent?alt=sse",
        &["data: ", GEMINI, "\n\n"],
        gemini::build_request,
        |q, f| Box::new(gemini::Stream::new(q, f)),
    )
    .await;
    let (base_url, task) = scripted(
        "/v1internal:generateContent",
        true,
        &["{\"response\":", GEMINI, "}"],
    )
    .await;
    let facts = ProviderFacts {
        base_url,
        ..ProviderFacts::default()
    };
    let input = CanonicalRequest {
        model: "unit-model".into(),
        ..CanonicalRequest::default()
    };
    let request = cloud_code::build_request(&input, &facts, "project", "request-id");
    let mut response = client.send(request).await.unwrap();
    let mut bytes = Vec::new();
    while let Some(chunk) = next(&mut response).await {
        bytes.extend(chunk.unwrap());
    }
    let mut codec = gemini::Stream::new(&input, &facts);
    codec.set_http_facts(response.status, &response.headers);
    let data = str::from_utf8(&bytes).unwrap();
    codec.feed(Event::Json { name: None, data }).unwrap();
    codec.eof();
    let result = codec.response();
    assert!(matches!(&result.parts[0].content, Content::Text { text } if text == "hi"));
    task.await.unwrap();
}

async fn fixed_sse_connection_count(unread: usize) -> usize {
    const SSE: &[u8] = b"data: {\"text\":\"hi\"}\n\ndata: [DONE]\n\n";
    async fn respond(socket: &mut TcpStream, unread: usize) {
        assert!(read_request(socket).await.starts_with("POST /sse "));
        let head = format!(
            "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nContent-Length: {}\r\n\r\n",
            SSE.len() + unread,
        );
        socket.write_all(head.as_bytes()).await.unwrap();
        socket.write_all(SSE).await.unwrap();
    }

    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let url = format!("http://{}/sse", listener.local_addr().unwrap());
    let server = tokio::spawn(async move {
        let (mut socket, _) = listener.accept().await.unwrap();
        respond(&mut socket, unread).await;
        if socket.peek(&mut [0]).await.unwrap() == 0 {
            let (mut socket, _) = listener.accept().await.unwrap();
            respond(&mut socket, 0).await;
            2
        } else {
            respond(&mut socket, 0).await;
            1
        }
    });
    let client = NativeHttp::default();
    for _ in 0..2 {
        let mut response = client
            .send(HttpRequest {
                method: Method::Post,
                url: url.clone(),
                headers: Default::default(),
                body: Vec::new(),
            })
            .await
            .unwrap();
        assert_eq!(response.status, 200);
        let mut reader = Reader::default();
        let mut expected = [
            Event::Json {
                name: None,
                data: r#"{"text":"hi"}"#,
            },
            Event::Done,
        ]
        .into_iter();
        while !reader.saw_done() {
            let chunk = next(&mut response).await.unwrap().unwrap();
            let check = |event: Event<'_>| {
                assert_eq!(Some(event), expected.next());
                Ok(())
            };
            reader.feed(&chunk, check).unwrap();
        }
        assert_eq!(expected.next(), None);
        // The driver ends the response at the terminal event without polling for EOF.
        response.abort.abort();
    }
    server.await.unwrap()
}

#[tokio::test]
async fn terminal_fixed_sse_responses_reuse_the_connection() {
    for (unread_bytes, connections) in [(0, 1), (1, 2)] {
        assert_eq!(
            timeout(
                Duration::from_secs(3),
                fixed_sse_connection_count(unread_bytes)
            )
            .await
            .unwrap(),
            connections,
            "{unread_bytes} unread bytes"
        );
    }
}

#[tokio::test]
async fn headers_before_body_retry_hint_and_socket_cancel() {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let url = format!("http://{}/fail", listener.local_addr().unwrap());
    let task = tokio::spawn(async move {
        let (mut socket, _) = listener.accept().await.unwrap();
        assert!(read_request(&mut socket).await.starts_with("GET /fail "));
        socket.write_all(b"HTTP/1.1 429 Too Many Requests\r\nRetry-After: 2\r\nX-Request-ID: retry\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n").await.unwrap();
        let disconnected = timeout(Duration::from_secs(3), socket.read_u8())
            .await
            .unwrap()
            .unwrap_err();
        assert_eq!(disconnected.kind(), std::io::ErrorKind::UnexpectedEof);
    });
    let mut response = NativeHttp::default()
        .send(HttpRequest {
            method: Method::Get,
            url,
            headers: Default::default(),
            body: Vec::new(),
        })
        .await
        .unwrap();
    let failure = classify(
        &Evidence {
            status: Some(response.status),
            headers: Some(&response.headers),
            ..Evidence::default()
        },
        0,
    );
    assert_eq!(failure.category, Category::RateLimited);
    assert_eq!(failure.retry_after_ms, Some(2000));
    assert_eq!(next(&mut response).await, Some(Ok(b"abc".to_vec())));
    response.abort.abort();
    assert_eq!(next(&mut response).await, Some(Err(PortError::Cancelled)));
    assert_eq!(next(&mut response).await, None);
    task.await.unwrap();
}
