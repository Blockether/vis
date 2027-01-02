//! Exercise real streaming routes behind a non-buffering TLS terminator.
use std::{sync::Arc, time::Duration};
use tokio::{
    io::{AsyncBufReadExt, AsyncReadExt, AsyncWriteExt, BufReader},
    net::{TcpListener, TcpStream},
    time::timeout,
};
use tokio_rustls::{
    TlsAcceptor,
    client::TlsStream,
    rustls::{ClientConfig, RootCertStore, ServerConfig, pki_types::PrivatePkcs8KeyDer},
};
use vis_contract::voice::DictationStart;
use vis_transport::tls::{Connector, Protocol};

struct Proxy {
    listener: TcpListener,
    backend: u16,
    tls: TlsAcceptor,
    client: Connector,
}

impl Proxy {
    async fn new(backend: u16) -> Self {
        let pair = rcgen::generate_simple_self_signed(vec!["localhost".into()]).unwrap();
        let cert = pair.cert.der().clone();
        #[expect(deprecated, reason = "match the native transport ring provider")]
        let provider = Arc::new(tokio_rustls::rustls::crypto::ring::default_provider());
        let server = ServerConfig::builder_with_provider(provider.clone())
            .with_safe_default_protocol_versions()
            .unwrap()
            .with_no_client_auth()
            .with_single_cert(
                vec![cert.clone()],
                PrivatePkcs8KeyDer::from(pair.signing_key.serialize_der()).into(),
            )
            .unwrap();
        let mut roots = RootCertStore::empty();
        roots.add(cert).unwrap();
        let client = ClientConfig::builder_with_provider(provider)
            .with_safe_default_protocol_versions()
            .unwrap()
            .with_root_certificates(roots)
            .with_no_client_auth();
        Self {
            listener: TcpListener::bind("127.0.0.1:0").await.unwrap(),
            backend,
            tls: TlsAcceptor::from(Arc::new(server)),
            client: Connector::new(client),
        }
    }

    async fn open(
        &self,
        target: &str,
        headers: &str,
        status: u16,
    ) -> (BufReader<TlsStream<TcpStream>>, tokio::task::JoinHandle<()>) {
        let client = TcpStream::connect(self.listener.local_addr().unwrap())
            .await
            .unwrap();
        let (socket, _) = self.listener.accept().await.unwrap();
        let tls = self.tls.clone();
        let port = self.backend;
        let pump = tokio::spawn(async move {
            let mut front = tls.accept(socket).await.unwrap();
            let mut back = TcpStream::connect(("127.0.0.1", port)).await.unwrap();
            // A cancelled reader must release the upstream socket too.
            let _ = tokio::io::copy_bidirectional(&mut front, &mut back).await;
        });
        let mut socket = self
            .client
            .connect("localhost", client, Protocol::Http1)
            .await
            .unwrap();
        let request = format!(
            "{target} HTTP/1.1\r\nhost: localhost\r\norigin: https://localhost\r\nx-vis-protocol: 26\r\n{headers}\r\n"
        );
        socket.write_all(request.as_bytes()).await.unwrap();
        let mut body = BufReader::new(socket);
        let mut head = String::new();
        while !head.ends_with("\r\n\r\n") {
            assert_ne!(body.read_line(&mut head).await.unwrap(), 0);
        }
        assert!(
            head.starts_with(&format!("HTTP/1.1 {status} ")),
            "unexpected response status: {:?}",
            head.lines().next()
        );
        if status == 200 && headers.contains("accept: text/event-stream") {
            assert!(head.contains("text/event-stream"));
            // Demand a complete SSE frame before cancellation or expiry.
            let mut frame = Vec::new();
            while !frame.windows(2).any(|pair| pair == b"\n\n") {
                let mut size = String::new();
                body.read_line(&mut size).await.unwrap();
                let length = usize::from_str_radix(size.trim(), 16).unwrap();
                assert!((1..=65536).contains(&length) && frame.len() < 65536);
                let mut chunk = vec![0; length];
                body.read_exact(&mut chunk).await.unwrap();
                frame.extend(chunk);
                let mut end = [0; 2];
                body.read_exact(&mut end).await.unwrap();
                assert_eq!(&end, b"\r\n");
            }
            let event = std::str::from_utf8(&frame)
                .unwrap()
                .split("\n\n")
                .next()
                .unwrap();
            assert!(event.starts_with("id: ") && event.contains("\ndata:"));
        }
        if status == 101 {
            assert!(head.contains("sec-websocket-protocol: vis-voice.v1\r\n"));
            assert!(head.contains("sec-websocket-accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=\r\n"));
        }
        (body, pump)
    }

    async fn start_dictation(&self, sid: &str, login: &str) -> DictationStart {
        let target = format!("POST /v1/sessions/{sid}/voice/dictation");
        let (mut body, pump) = self.open(&target, login, 201).await;
        let mut bytes = Vec::new();
        body.read_to_end(&mut bytes).await.unwrap();
        drop(body);
        pump.await.unwrap();
        serde_json::from_slice(&bytes).unwrap()
    }
}

#[tokio::test]
async fn tls_event_stream_cancels_reconnects_and_ends_with_login() {
    let (child, mut lines) = super::fixture("proxy");
    let ready = tokio::task::spawn_blocking(move || {
        lines.any(|line| line.unwrap().contains("listening on https://localhost"))
    });
    assert!(
        timeout(Duration::from_secs(30), ready)
            .await
            .unwrap()
            .unwrap()
    );
    let read = |file| std::fs::read_to_string(child.1.join(file)).unwrap();
    let path = format!("GET /v1/events?sids={}:0", read("session"));
    let headers = format!(
        "accept: text/event-stream\r\nconnection: close\r\nauthorization: Vis-Identity {}.{}\r\n",
        "1".repeat(64),
        "2".repeat(128)
    );
    timeout(Duration::from_secs(20), async {
        let proxy = Proxy::new(read("backend").parse().unwrap()).await;
        let media = format!("GET /v1/sessions/{}/voice/live/1/media", read("session"));
        let upgrade = "connection: upgrade\r\nupgrade: websocket\r\nsec-websocket-protocol: vis-voice.v1\r\nsec-websocket-version: 13\r\nsec-websocket-key: dGhlIHNhbXBsZSBub25jZQ==\r\n";
        let (refused, pump) = proxy.open(&media, upgrade, 401).await;
        drop(refused);
        pump.await.unwrap();
        let (first, pump) = proxy.open(&path, &headers, 200).await;
        drop(first);
        pump.await.unwrap();
        let (mut second, pump) = proxy.open(&path, &headers, 200).await;
        std::fs::write(child.1.join("ended"), "").unwrap();
        let mut tail = Vec::new();
        second.read_to_end(&mut tail).await.unwrap();
        assert!(tail.ends_with(b"0\r\n\r\n"));
        drop(second);
        pump.await.unwrap();
        let (denied, pump) = proxy.open(&path, &headers, 401).await;
        drop(denied);
        pump.await.unwrap();
    })
    .await
    .unwrap();
}

#[tokio::test]
async fn tls_voice_uses_a_one_use_ticket_and_closes_with_its_login() {
    let (child, mut lines) = super::fixture("proxy");
    let ready = tokio::task::spawn_blocking(move || {
        lines.any(|line| line.unwrap().contains("listening on https://localhost"))
    });
    assert!(
        timeout(Duration::from_secs(30), ready)
            .await
            .unwrap()
            .unwrap()
    );
    let read = |file| std::fs::read_to_string(child.1.join(file)).unwrap();
    let sid = read("session");
    let login = format!(
        "content-length: 0\r\nconnection: close\r\nauthorization: Vis-Identity {}.{}\r\n",
        "1".repeat(64),
        "2".repeat(128),
    );
    timeout(Duration::from_secs(12), async {
        let proxy = Proxy::new(read("backend").parse().unwrap()).await;
        let opened = proxy.start_dictation(&sid, &login).await;
        let pending = proxy.start_dictation(&sid, &login).await;
        let media = format!("GET {}", opened.media_path);
        let upgrade = |ticket| format!("connection: upgrade\r\nupgrade: websocket\r\nsec-websocket-protocol: vis-voice.v1, vis-ticket.{ticket}\r\nsec-websocket-version: 13\r\nsec-websocket-key: dGhlIHNhbXBsZSBub25jZQ==\r\n");
        let refused = [
            (media.as_str(), upgrade("invalid")),
            (&format!("{media}?ignored=1"), upgrade(&opened.ticket)),
            (&media.replace(&sid, &read("parent")), upgrade(&opened.ticket)),
            (&format!("GET {}", pending.media_path), upgrade(&opened.ticket)),
        ];
        for (target, headers) in refused {
            let (denied, pump) = proxy.open(target, &headers, 401).await;
            drop(denied);
            pump.await.unwrap();
        }
        let headers = upgrade(&opened.ticket);
        let (mut ws, pump) = proxy.open(&media, &headers, 101).await;
        // A masked empty ping must reach the media worker and produce a pong.
        ws.write_all(&[0x89, 0x80, 1, 2, 3, 4]).await.unwrap();
        let mut frame = [0; 2];
        ws.read_exact(&mut frame).await.unwrap();
        assert_eq!(frame, [0x8a, 0]);
        let (duplicate, replay) = proxy.open(&media, &headers, 401).await;
        drop(duplicate);
        replay.await.unwrap();
        std::fs::write(child.1.join("ended"), "").unwrap();
        let (stale, unused) = proxy.open(
            &format!("GET {}", pending.media_path), &upgrade(&pending.ticket), 401,
        ).await;
        drop(stale);
        unused.await.unwrap();
        let mut tail = Vec::new();
        ws.read_to_end(&mut tail).await.unwrap();
        assert!(tail.is_empty(), "media resumed after revocation");
        drop(ws);
        pump.await.unwrap();
    }).await.unwrap();
}
