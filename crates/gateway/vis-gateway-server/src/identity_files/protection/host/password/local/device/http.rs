//! Exercise the real HTTP/1 handler without a listening socket or global portal.
use super::*;
use crate::{client_proof::portal::hex, server::identity::local::LocalHttp};
use http_body_util::{BodyExt, Full};
use hyper::{Request, StatusCode, body::Bytes, client::conn::http1};
use hyper_util::rt::TokioIo;
use vis_gateway_core::Header;

#[derive(serde::Serialize)]
struct Begin<'a> {
    client: &'a [u8; 32],
}
#[derive(serde::Deserialize)]
struct Challenge {
    attempt: [u8; 32],
    document: String,
}
#[derive(serde::Serialize)]
struct Finish {
    attempt: [u8; 32],
    proof: String,
}
#[derive(serde::Deserialize)]
struct Login {
    ticket: String,
}
#[derive(serde::Deserialize)]
struct Session {
    human: [u8; 32],
    role: String,
}

async fn post(
    http: &LocalHttp<'_, '_>,
    path: &str,
    headers: &[(Header, &str)],
    body: &[u8],
    expected: StatusCode,
) -> Bytes {
    let (client, server) = tokio::io::duplex(8192);
    let request = async {
        let (mut sender, connection) = http1::handshake(TokioIo::new(client)).await.unwrap();
        let mut builder = Request::post(path)
            .header(Header::Host.name(), "localhost")
            .header(Header::ContentType.name(), "application/json");
        for (name, value) in headers {
            builder = builder.header(name.name(), *value);
        }
        let send = async {
            let response = sender
                .send_request(
                    builder
                        .body(Full::new(Bytes::copy_from_slice(body)))
                        .unwrap(),
                )
                .await
                .unwrap();
            assert_eq!(response.status(), expected, "{path}");
            let bytes = response.into_body().collect().await.unwrap().to_bytes();
            if expected == StatusCode::FORBIDDEN {
                assert!(bytes.is_empty());
            }
            bytes
        };
        let (result, bytes) = tokio::join!(connection, send);
        result.unwrap();
        bytes
    };
    let (_idle, first) = tokio::io::duplex(128);
    let mut sockets = [first, server].into_iter();
    let serve = http.serve(async || match sockets.next() {
        Some(stream) => Ok(stream),
        None => std::future::pending().await,
    });
    tokio::select! {
        result = serve => panic!("LOCAL stopped: {result:?}"),
        result = tokio::time::timeout(std::time::Duration::from_secs(5), request) =>
            result.expect("idle peer blocked HTTP"),
    }
}

async fn login(http: &LocalHttp<'_, '_>, client: &Client) -> String {
    let begin = vis_codec::json::to_vec(&Begin {
        client: client.id.as_bytes(),
    })
    .unwrap();
    let body = post(
        http,
        "/v1/identity/login/begin",
        &[],
        &begin,
        StatusCode::OK,
    )
    .await;
    let challenge: Challenge = serde_json::from_slice(&body).unwrap();
    let finish = vis_codec::json::to_vec(&Finish {
        attempt: challenge.attempt,
        proof: String::from_utf8(client.proof(challenge.document.as_bytes())).unwrap(),
    })
    .unwrap();
    let path = "/v1/identity/login/finish";
    let body = post(http, path, &[], &finish, StatusCode::OK).await;
    let login: Login = serde_json::from_slice(&body).unwrap();
    post(http, path, &[], &finish, StatusCode::FORBIDDEN).await;
    format!(
        "Vis-Identity {}.{}",
        hex(client.id.as_bytes()),
        login.ticket
    )
}

async fn rejected(http: &LocalHttp<'_, '_>, ticket: &str) {
    let legacy = (Header::Authorization, "Bearer legacy");
    for path in [
        "/",
        "/v1/sessions",
        "/v1/gateway",
        "/v1/identity/claim/begin",
        "/v1/identity/device/begin",
        "/v1/identity/status",
        "/v1/identity/signer",
        "/v1/identity/login/begin",
        "/v1/identity/session",
    ] {
        post(http, path, &[legacy], b"{}", StatusCode::FORBIDDEN).await;
    }
    let valid = (Header::Authorization, ticket);
    for extra in [
        legacy,
        (Header::GatewaySecret, "legacy"),
        (Header::ClientId, "legacy"),
        (Header::Origin, "https://elsewhere"),
    ] {
        post(
            http,
            "/v1/identity/session",
            &[valid, extra],
            b"{}",
            StatusCode::FORBIDDEN,
        )
        .await;
    }
    for path in [
        "/v1/sessions",
        "/v1/identity/session?token=legacy",
        "/v1/identity/people",
    ] {
        post(http, path, &[valid], b"{}", StatusCode::FORBIDDEN).await;
    }
}

#[test]
fn local_http_authenticates_the_device_across_restart_without_legacy_routing() {
    let host = Host::new();
    let pair = host.initialize().installation;
    let client = Client::new(54);
    host.unlocked(|devices| {
        let doc = devices.begin(client.genesis.clone(), [4; 32])?.to_vec();
        devices.test_finish(&client.proof(&doc), |_| Ok(sha256_hex(&doc)))?;
        Ok(())
    })
    .unwrap();
    let read = |_| Ok(Zeroizing::new(PASSWORD.to_vec()));
    let launcher = LocalPassphrase::new(&host.root, &host.home).reading(&read);
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .unwrap();
    let mut saved: Option<String> = None;
    for step in 0..3 {
        launcher
            .with_site(&host.database, |site| {
                let http = LocalHttp::new(site);
                runtime.block_on(async {
                    let session = "/v1/identity/session";
                    if let Some(ticket) = saved.as_deref() {
                        let headers = [(Header::Authorization, ticket)];
                        if step == 2 {
                            post(&http, session, &headers, b"{}", StatusCode::FORBIDDEN).await;
                            return;
                        }
                        let body = post(&http, session, &headers, b"{}", StatusCode::OK).await;
                        let result: Session = serde_json::from_slice(&body).unwrap();
                        assert_eq!(&result.human, pair.owner.unwrap().as_bytes());
                        assert_eq!(result.role, "Owner");
                        post(
                            &http,
                            "/v1/identity/logout",
                            &headers,
                            b"{}",
                            StatusCode::OK,
                        )
                        .await;
                        post(&http, session, &headers, b"{}", StatusCode::FORBIDDEN).await;
                    }
                    let ticket = login(&http, &client).await;
                    rejected(&http, &ticket).await;
                    saved = Some(ticket);
                });
                Ok(())
            })
            .unwrap();
        if step == 1 {
            host.unlocked(|devices| {
                devices.test_revoke(client.id, |review| Ok(review.confirmation.clone()))
            })
            .unwrap();
        }
    }
    assert!(!host.home.join("gateway.token").exists());
    assert!(!host.home.join("gateway/registry").exists());
}
