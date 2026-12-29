#![allow(deprecated)] // Use the same crypto provider as the client.

use super::*;
use crate::native::NativeHttp;
use rustls::{
    RootCertStore, ServerConfig, crypto::ring::default_provider, pki_types::PrivatePkcs8KeyDer,
};
use std::future::poll_fn;
use tokio::{
    io::{AsyncRead, AsyncReadExt, copy_bidirectional},
    net::TcpListener,
    time::timeout,
};
use tokio_rustls::TlsAcceptor;
use vis_llm_providers::ports::Header;
use vis_llm_providers::ports::HttpPort;

async fn read_head(socket: &mut (impl AsyncRead + Unpin)) -> String {
    let mut head = Vec::new();
    while !head.ends_with(b"\r\n\r\n") {
        assert!(head.len() < 4_096);
        head.push(socket.read_u8().await.unwrap());
    }
    String::from_utf8(head).unwrap()
}

fn tls() -> (ServerConfig, rustls::ClientConfig) {
    let pair = rcgen::generate_simple_self_signed(vec!["localhost".into()]).unwrap();
    let certificate = pair.cert.der().clone();
    let provider = Arc::new(default_provider());
    let server = ServerConfig::builder_with_provider(provider.clone())
        .with_safe_default_protocol_versions()
        .unwrap()
        .with_no_client_auth()
        .with_single_cert(
            vec![certificate.clone()],
            PrivatePkcs8KeyDer::from(pair.signing_key.serialize_der()).into(),
        )
        .unwrap();
    let mut roots = RootCertStore::empty();
    roots.add(certificate).unwrap();
    let client = rustls::ClientConfig::builder_with_provider(provider)
        .with_safe_default_protocol_versions()
        .unwrap()
        .with_root_certificates(roots)
        .with_no_client_auth();
    (server, client)
}

#[tokio::test]
async fn connect_auth_stays_at_the_proxy_and_tls_reaches_the_origin() {
    timeout(Duration::from_secs(8), async {
        let origin = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let proxy = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let origin_addr = origin.local_addr().unwrap();
        let port = origin_addr.port();
        let (server_config, tls) = tls();
        let matcher = Matcher::builder()
            .https(format!(
                "http://local:fixture@{}",
                proxy.local_addr().unwrap()
            ))
            .build();
        let client = NativeHttp(Arc::new(Client::new(tls, matcher)));
        let tunnel = tokio::spawn(async move {
            let (mut client, _) = proxy.accept().await.unwrap();
            let head = read_head(&mut client).await;
            assert!(head.starts_with(&format!("CONNECT localhost:{port} HTTP/1.1\r\n")));
            assert!(head.contains("Proxy-Authorization: Basic bG9jYWw6Zml4dHVyZQ==\r\n"));
            assert!(!head.to_ascii_lowercase().contains("\r\nauthorization:"));
            let mut up = TcpStream::connect(origin_addr).await.unwrap();
            client
                .write_all(b"HTTP/1.1 200 Connection established\r\n\r\n")
                .await
                .unwrap();
            copy_bidirectional(&mut client, &mut up).await.unwrap();
        });
        let peer = tokio::spawn(async move {
            let (socket, _) = origin.accept().await.unwrap();
            let mut stream = TlsAcceptor::from(Arc::new(server_config))
                .accept(socket)
                .await
                .unwrap();
            let head = read_head(&mut stream).await.to_ascii_lowercase();
            assert!(head.starts_with("get /target http/1.1\r\n"));
            assert!(head.contains("\r\nauthorization: bearer fixture\r\n"));
            assert!(!head.contains("proxy-authorization:"));
            stream
                .write_all(b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok")
                .await
                .unwrap();
            stream.shutdown().await.unwrap();
        });
        let mut response = client
            .send(HttpRequest {
                url: format!("https://localhost:{port}/target"),
                method: Method::Get,
                headers: [
                    (Header::Authorization, "Bearer fixture".into()),
                    (Header::ProxyAuthorization, "injected".into()),
                ]
                .into(),
                body: vec![],
            })
            .await
            .unwrap();
        assert_eq!(response.status, 200);
        let mut bytes = Vec::new();
        while let Some(chunk) = poll_fn(|cx| response.chunks.as_mut().poll_chunk(cx)).await {
            bytes.extend(chunk.unwrap());
        }
        assert_eq!(bytes, b"ok");
        peer.await.unwrap();
        tunnel.await.unwrap();
    })
    .await
    .unwrap();
}

#[test]
fn public_push_rejects_addresses_that_do_not_stay_on_the_public_network() {
    for ip in [
        "0.0.0.0",
        "10.1.2.3",
        "100.100.100.200",
        "127.0.0.1",
        "169.254.169.254",
        "172.16.0.1",
        "192.168.10.1",
        "198.19.0.1",
        "224.0.0.1",
        "255.255.255.255",
        "::",
        "::1",
        "::ffff:127.0.0.1",
        "64:ff9b::a9fe:a9fe",
        "fc00::1",
        "fe80::1",
        "ff01::1",
        "2001::1",
        "2001:db8::1",
        "2002:7f00:1::1",
    ] {
        assert!(!public_address(ip.parse().unwrap()), "{ip}");
    }
    for ip in ["1.1.1.1", "8.8.8.8", "2606:4700:4700::1111"] {
        assert!(public_address(ip.parse().unwrap()), "{ip}");
    }
}
