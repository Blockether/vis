#![allow(deprecated)] // Test the same ring provider as the native adapter.

use http_body_util::Full;
use hyper::{
    Request, Response, Version,
    body::{Bytes, Incoming},
    service::service_fn,
};
use hyper_util::rt::TokioIo;
use rustls::{
    ClientConfig, RootCertStore, ServerConfig, SupportedProtocolVersion,
    crypto::ring::default_provider, pki_types::PrivatePkcs8KeyDer,
};
use std::{future::poll_fn, sync::Arc, time::Duration};
use tokio::{net::TcpListener, time::timeout};
use tokio_rustls::TlsAcceptor;
use vis_llm::native::NativeHttp;
use vis_llm_providers::ports::{HttpPort, HttpRequest, Method, PortError};

fn tls(
    alpn: &[u8],
    trust: bool,
    versions: &[&'static SupportedProtocolVersion],
) -> (ServerConfig, ClientConfig) {
    let pair = rcgen::generate_simple_self_signed(vec!["localhost".into()]).unwrap();
    let cert = pair.cert.der().clone();
    let provider = Arc::new(default_provider());
    let mut server = ServerConfig::builder_with_provider(provider.clone())
        .with_protocol_versions(versions)
        .unwrap()
        .with_no_client_auth()
        .with_single_cert(
            vec![cert.clone()],
            PrivatePkcs8KeyDer::from(pair.signing_key.serialize_der()).into(),
        )
        .unwrap();
    if !alpn.is_empty() {
        server.alpn_protocols = vec![alpn.to_vec()];
    }
    let mut roots = RootCertStore::empty();
    if trust {
        roots.add(cert).unwrap();
    }
    let client = ClientConfig::builder_with_provider(provider)
        .with_safe_default_protocol_versions()
        .unwrap()
        .with_root_certificates(roots)
        .with_no_client_auth();
    (server, client)
}

async fn call(version: &'static SupportedProtocolVersion) {
    let alpn = b"http/1.1";
    let (server, client) = tls(alpn, true, &[version]);
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let url = format!(
        "https://localhost:{}/probe",
        listener.local_addr().unwrap().port()
    );
    let task = tokio::spawn(async move {
        let (socket, _) = listener.accept().await.unwrap();
        let conn = TlsAcceptor::from(Arc::new(server))
            .accept(socket)
            .await
            .unwrap();
        assert_eq!(conn.get_ref().1.alpn_protocol(), Some(&alpn[..]));
        let service = service_fn(move |request: Request<Incoming>| async move {
            assert_eq!(request.version(), Version::HTTP_11);
            assert_eq!(request.uri().path(), "/probe");
            let mut response = Response::new(Full::new(Bytes::from_static(b"verified TLS")));
            response
                .headers_mut()
                .insert("x-test", "stream".parse().unwrap());
            Ok::<_, core::convert::Infallible>(response)
        });
        hyper::server::conn::http1::Builder::new()
            .serve_connection(TokioIo::new(conn), service)
            .await
            .unwrap();
    });
    let client = NativeHttp::with_tls_config(client);
    let mut response = timeout(
        Duration::from_secs(3),
        client.send(HttpRequest {
            method: Method::Get,
            url,
            headers: Default::default(),
            body: vec![],
        }),
    )
    .await
    .unwrap()
    .unwrap();
    assert_eq!(response.headers.get_named("x-test").unwrap(), "stream");
    let mut body = Vec::new();
    while let Some(chunk) = timeout(
        Duration::from_secs(3),
        poll_fn(|cx| response.chunks.as_mut().poll_chunk(cx)),
    )
    .await
    .unwrap()
    {
        body.extend(chunk.unwrap());
    }
    assert_eq!(body, b"verified TLS");
    drop(client);
    timeout(Duration::from_secs(3), task)
        .await
        .unwrap()
        .unwrap();
}

#[tokio::test]
async fn shared_connector_requires_h2_only_for_http2() {
    use vis_transport::tls::{Connector, Protocol};

    for (protocol, alpn, accepted) in [
        (Protocol::Http1, &b""[..], true),
        (Protocol::Http2, b"", false),
        (Protocol::Http2, b"h2", true),
    ] {
        let (server, client) = tls(alpn, true, rustls::ALL_VERSIONS);
        let connector = Connector::new(client);
        let acceptor = TlsAcceptor::from(Arc::new(server));
        // Keep the socket open for TLS 1.3 tickets even if the client rejects ALPN.
        let (mut front, back) = tokio::io::duplex(8192);
        let (result, peer) = tokio::join!(
            connector.connect("localhost", &mut front, protocol),
            acceptor.accept(back),
        );
        peer.unwrap();
        if !accepted {
            assert_eq!(
                result.as_ref().err().unwrap().to_string(),
                "Server did not negotiate HTTP/2"
            );
        }
        assert_eq!(result.is_ok(), accepted, "{protocol:?} {alpn:?}");
    }
}

#[tokio::test]
async fn validates_certificates_and_negotiates_tls_12_and_13() {
    call(&rustls::version::TLS12).await;
    call(&rustls::version::TLS13).await;
    let (server, client) = tls(b"http/1.1", false, rustls::ALL_VERSIONS);
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let url = format!(
        "https://localhost:{}/probe",
        listener.local_addr().unwrap().port()
    );
    let task = tokio::spawn(async move {
        let (socket, _) = listener.accept().await.unwrap();
        assert!(
            TlsAcceptor::from(Arc::new(server))
                .accept(socket)
                .await
                .is_err()
        );
    });
    let request = HttpRequest {
        method: Method::Get,
        url,
        headers: Default::default(),
        body: vec![],
    };
    assert!(matches!(
        timeout(
            Duration::from_secs(3),
            NativeHttp::with_tls_config(client).send(request)
        )
        .await
        .unwrap(),
        Err(PortError::Transport)
    ));
    task.await.unwrap();
}

#[tokio::test]
async fn a_custom_pem_root_must_validate_the_origin_name() {
    use rcgen::{BasicConstraints, CertificateParams, DnType, IsCa, Issuer, KeyPair};
    use std::io::Write;
    use tokio::io::{AsyncReadExt, AsyncWriteExt};

    let mut ca_params = CertificateParams::new(Vec::new()).unwrap();
    ca_params.is_ca = IsCa::Ca(BasicConstraints::Unconstrained);
    ca_params
        .distinguished_name
        .push(DnType::CommonName, "Loopback root");
    let ca_key = KeyPair::generate().unwrap();
    let ca = ca_params.self_signed(&ca_key).unwrap();
    let issuer = Issuer::new(ca_params, ca_key);
    let mut leaf_params = CertificateParams::new(vec!["localhost".into()]).unwrap();
    leaf_params
        .distinguished_name
        .push(DnType::CommonName, "localhost");
    let leaf_key = KeyPair::generate().unwrap();
    let leaf = leaf_params.signed_by(&leaf_key, &issuer).unwrap();
    let mut pem = tempfile::NamedTempFile::new().unwrap();
    assert!(NativeHttp::with_ca_bundle(pem.path()).is_err());
    pem.write_all(ca.pem().as_bytes()).unwrap();
    pem.flush().unwrap();
    let client = NativeHttp::with_ca_bundle(pem.path()).unwrap();
    let server = ServerConfig::builder_with_provider(default_provider().into())
        .with_protocol_versions(&[&rustls::version::TLS13])
        .unwrap()
        .with_no_client_auth()
        .with_single_cert(
            vec![leaf.der().clone()],
            PrivatePkcs8KeyDer::from(leaf_key.serialize_der()).into(),
        )
        .unwrap();
    timeout(Duration::from_secs(8), async {
        let server = TlsAcceptor::from(Arc::new(server));
        for (host, trust) in [("localhost", true), ("127.0.0.1", false)] {
            let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
            let port = listener.local_addr().unwrap().port();
            let server = server.clone();
            let peer = tokio::spawn(async move {
                let (socket, _) = listener.accept().await.unwrap();
                let tls = server.accept(socket).await;
                if trust {
                    let mut tls = tls.unwrap();
                    let mut head = Vec::new();
                    while !head.ends_with(b"\r\n\r\n") {
                        assert!(head.len() < 4_096);
                        head.push(tls.read_u8().await.unwrap());
                    }
                    tls.write_all(b"HTTP/1.1 204 No Content\r\nConnection: close\r\n\r\n")
                        .await
                        .unwrap();
                    tls.shutdown().await.unwrap();
                } else {
                    assert!(tls.is_err());
                }
            });
            let response = client
                .send(HttpRequest {
                    url: format!("https://{host}:{port}/"),
                    method: Method::Get,
                    headers: Default::default(),
                    body: vec![],
                })
                .await;
            if trust {
                assert_eq!(response.unwrap().status, 204);
            } else {
                assert!(matches!(response, Err(PortError::Transport)));
            }
            peer.await.unwrap();
        }
    })
    .await
    .unwrap();
}

#[cfg(feature = "native-websocket")]
#[tokio::test]
async fn websocket_over_tls_uses_the_configured_trust() {
    use vis_llm::native::NativeWebSocket;
    use vis_llm_providers::ports::WebSocketPort;
    for trust in [true, false] {
        let (server, client) = tls(b"", trust, rustls::ALL_VERSIONS);
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let url = format!(
            "wss://localhost:{}/probe",
            listener.local_addr().unwrap().port()
        );
        let task = tokio::spawn(async move {
            let (socket, _) = listener.accept().await.unwrap();
            let conn = TlsAcceptor::from(Arc::new(server)).accept(socket).await;
            if trust {
                assert!(tokio_tungstenite::accept_async(conn.unwrap()).await.is_ok());
            } else {
                assert!(conn.is_err());
            }
        });
        let client = NativeWebSocket::with_tls_config(client);
        let result = timeout(
            Duration::from_secs(3),
            client.connect(url, Default::default()),
        )
        .await
        .unwrap();
        assert_eq!(result.is_ok(), trust);
        timeout(Duration::from_secs(3), task)
            .await
            .unwrap()
            .unwrap();
    }
}
