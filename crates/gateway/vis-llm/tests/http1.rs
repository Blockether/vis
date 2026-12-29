use std::{future::poll_fn, time::Duration};

use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::{TcpListener, TcpStream},
    sync::oneshot,
    time::timeout,
};
use vis_llm::native::NativeHttp;
use vis_llm_providers::ports::{HttpPort, HttpRequest, HttpResponse, Method, PortError};

async fn read_head(socket: &mut TcpStream) -> String {
    let mut head = Vec::new();
    while !head.ends_with(b"\r\n\r\n") {
        assert!(head.len() < 4_096);
        head.push(socket.read_u8().await.unwrap());
    }
    String::from_utf8(head).unwrap()
}

fn get(listener: &TcpListener, path: &str) -> HttpRequest {
    HttpRequest {
        method: Method::Get,
        url: format!("http://{}{path}", listener.local_addr().unwrap()),
        headers: Default::default(),
        body: vec![],
    }
}

async fn chunk(response: &mut HttpResponse) -> Option<Result<Vec<u8>, PortError>> {
    poll_fn(|cx| response.chunks.as_mut().poll_chunk(cx)).await
}

async fn drain(response: &mut HttpResponse) -> Result<Vec<u8>, PortError> {
    let mut all = Vec::new();
    while let Some(data) = chunk(response).await {
        all.extend(data?);
    }
    Ok(all)
}

#[tokio::test]
async fn streams_chunk_data_and_reuses_one_connection_after_eof() {
    timeout(Duration::from_secs(8), async {
        let client = NativeHttp::default();
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let first = get(&listener, "/one?q=keep%20this");
        let second = get(&listener, "/two");
        let (unblock, wait) = oneshot::channel();
        let server = tokio::spawn(async move {
            let (mut socket, _) = listener.accept().await.unwrap();
            assert!(read_head(&mut socket).await.starts_with("GET /one?q=keep%20this HTTP/1.1\r\n"));
            socket.write_all(b"HTTP/1.1 103 Early Hints\r\nLink: <none>\r\n\r\nHTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nContent-Type: text/event-stream\r\nX-Test: one\r\nX-Test: two\r\n\r\n6;a=b\r\ndata: ").await.unwrap();
            wait.await.unwrap();
            socket.write_all(b"\r\n4\r\nhi\n\n\r\n0\r\nX-Trace: end\r\n\r\n").await.unwrap();
            assert!(read_head(&mut socket).await.starts_with("GET /two HTTP/1.1\r\n"));
            socket.write_all(b"HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Length: 2\r\n\r\nok").await.unwrap();
        });
        let mut response = client.send(first).await.unwrap();
        assert_eq!(response.headers.get_named("x-test").unwrap(), "one, two");
        let mut prefix = Vec::new();
        while prefix.len() < 6 {
            prefix.extend(chunk(&mut response).await.unwrap().unwrap());
        }
        assert_eq!(prefix, b"data: ");
        unblock.send(()).unwrap();
        assert_eq!(drain(&mut response).await.unwrap(), b"hi\n\n");
        assert_eq!(drain(&mut client.send(second).await.unwrap()).await.unwrap(), b"ok");
        server.await.unwrap();
    }).await.unwrap();
}

async fn response(raw: &'static [u8]) -> Result<HttpResponse, PortError> {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let request = get(&listener, "/test");
    tokio::spawn(async move {
        let (mut socket, _) = listener.accept().await.unwrap();
        read_head(&mut socket).await;
        socket.write_all(raw).await.unwrap();
    });
    NativeHttp::default().send(request).await
}

#[tokio::test]
async fn rejects_ambiguous_and_incomplete_body_framing() {
    timeout(Duration::from_secs(8), async {
        for raw in [
            b"HTTP/1.1 200 OK\r\nContent-Length: 1\r\nContent-Length: 2\r\n\r\n".as_slice(),
            b"HTTP/1.1 200 OK\r\nContent-Length: 1\r\nTransfer-Encoding: chunked\r\n\r\n",
        ] {
            assert!(matches!(response(raw).await, Err(PortError::Transport)));
        }
        for raw in [
            b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nx".as_slice(),
            b"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n1\r\nx\r\n",
        ] {
            let mut response = response(raw).await.unwrap();
            assert_eq!(drain(&mut response).await, Err(PortError::Transport));
        }
        let mut response =
            response(b"HTTP/1.0 200 OK\r\nContent-Type: text/plain\r\n\r\nclose-delimited")
                .await
                .unwrap();
        assert_eq!(drain(&mut response).await.unwrap(), b"close-delimited");
    })
    .await
    .unwrap();
}

#[tokio::test]
async fn retries_a_read_when_a_reused_connection_closes_without_a_response() {
    timeout(Duration::from_secs(8), async {
        let client = NativeHttp::default();
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let first = get(&listener, "/one");
        let second = get(&listener, "/two");
        let server = tokio::spawn(async move {
            let (mut socket, _) = listener.accept().await.unwrap();
            read_head(&mut socket).await;
            socket
                .write_all(b"HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n")
                .await
                .unwrap();
            // Close after the idle probe, with no response to the second request.
            assert!(
                read_head(&mut socket)
                    .await
                    .starts_with("GET /two HTTP/1.1\r\n")
            );
            socket.shutdown().await.unwrap();
            drop(socket);
            let (mut socket, _) = listener.accept().await.unwrap();
            assert!(
                read_head(&mut socket)
                    .await
                    .starts_with("GET /two HTTP/1.1\r\n")
            );
            socket
                .write_all(b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok")
                .await
                .unwrap();
        });
        assert!(
            drain(&mut client.send(first).await.unwrap())
                .await
                .unwrap()
                .is_empty()
        );
        assert_eq!(
            drain(&mut client.send(second).await.unwrap())
                .await
                .unwrap(),
            b"ok"
        );
        server.await.unwrap();
    })
    .await
    .unwrap();
}

#[tokio::test]
async fn does_not_retry_writes_or_reads_with_an_incomplete_head() {
    timeout(Duration::from_secs(8), async {
        for (method, prefix) in [(Method::Post, ""), (Method::Get, "HTTP/1.1 200 OK\r\n")] {
            let client = NativeHttp::default();
            let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
            let first = get(&listener, "/one");
            let mut second = get(&listener, "/two");
            second.method = method;
            let server = async {
                let (mut socket, _) = listener.accept().await.unwrap();
                read_head(&mut socket).await;
                socket
                    .write_all(b"HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n")
                    .await
                    .unwrap();
                read_head(&mut socket).await;
                socket.write_all(prefix.as_bytes()).await.unwrap();
            };
            let calls = async {
                drain(&mut client.send(first).await.unwrap()).await.unwrap();
                assert!(matches!(
                    client.send(second).await,
                    Err(PortError::Transport)
                ));
            };
            tokio::join!(server, calls);
        }
    })
    .await
    .unwrap();
}

/// Send one streamed reply whose last chunk comes in a later write, then a second request.
/// Return the number of connections that the server saw.
async fn connections_of_two_replies(finish: bool, tail: &'static [u8]) -> usize {
    let client = NativeHttp::default();
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let mut request = get(&listener, "/reply");
    request.method = Method::Post;
    request.body = b"{}".to_vec();
    let (sent, tail_sent) = oneshot::channel();
    let (dropped, wait) = oneshot::channel::<()>();
    let server = tokio::spawn(async move {
        let mut sent = Some(sent);
        let mut wait = Some(wait);
        for connections in 1.. {
            let (mut socket, _) = listener.accept().await.unwrap();
            let mut byte = [0];
            while socket.peek(&mut byte).await.unwrap_or_default() != 0 {
                read_head(&mut socket).await;
                socket.read_exact(&mut [0; 2]).await.unwrap();
                let Some(wait) = wait.take() else {
                    let end = b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok";
                    socket.write_all(end).await.unwrap();
                    return connections;
                };
                let start = b"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n6\r\n[DONE]";
                socket.write_all(start).await.unwrap();
                wait.await.unwrap();
                let _ = socket.write_all(tail).await;
                sent.take().unwrap().send(()).unwrap();
            }
        }
        0
    });
    let mut first = client.send(request.clone()).await.unwrap();
    let mut text = Vec::new();
    while text.len() < 6 {
        text.extend(chunk(&mut first).await.unwrap().unwrap());
    }
    if finish {
        first.chunks.as_mut().finish();
    }
    drop(first);
    dropped.send(()).unwrap();
    tail_sent.await.unwrap();
    tokio::time::sleep(Duration::from_millis(50)).await;
    let mut second = client.send(request).await.unwrap();
    assert_eq!(drain(&mut second).await.unwrap(), b"ok");
    server.await.unwrap()
}

#[tokio::test]
async fn a_finished_stream_keeps_its_connection_and_a_dropped_one_does_not() {
    timeout(Duration::from_secs(8), async {
        let end = b"\r\n0\r\n\r\n";
        assert_eq!(connections_of_two_replies(true, end).await, 1);
        // Nobody read this reply to its end, so its provider must stop.
        assert_eq!(connections_of_two_replies(false, end).await, 2);
        // The end did not come. More data would mix with the next reply.
        assert_eq!(connections_of_two_replies(true, b"\r\n4\r\nmo").await, 2);
        assert_eq!(
            connections_of_two_replies(true, b"\r\n0\r\n\r\nHTTP/1.1").await,
            2
        );
    })
    .await
    .unwrap();
}
