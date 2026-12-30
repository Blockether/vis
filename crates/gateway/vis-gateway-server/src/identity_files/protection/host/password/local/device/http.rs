//! LOCAL adapter and mode-specific Web pairing checks.
use super::*;
use crate::identity_files::protection::host::tests::contract::{
    self, Begin, Challenge, Device, Finish, Fixture, Http, login, post,
};
use crate::{client_proof::portal::hex, server::identity::local::LocalHttp};
use hyper::StatusCode;
use vis_gateway_core::Header;

struct Local<'a> {
    host: &'a Host,
    runtime: tokio::runtime::Runtime,
}
impl Local<'_> {
    fn unlocked<T>(
        &self,
        run: impl FnOnce(
            &mut crate::client_proof::site::Site<crate::identity_files::bootstrap::LocalOwner<'_>>,
        ) -> T,
    ) -> T {
        let read = |input| {
            assert!(matches!(input, Input::Unlock));
            Ok(Zeroizing::new(PASSWORD.to_vec()))
        };
        LocalPassphrase::new(&self.host.root, &self.host.home)
            .reading(&read)
            .with_site(&self.host.database, |site| Ok(run(site)))
            .unwrap()
    }
}
impl Fixture for Local<'_> {
    fn visit<T>(&self, run: impl AsyncFnOnce(&Http<'_, '_>) -> T) -> T {
        self.unlocked(|site| {
            let http = LocalHttp::new(site).test_origin("127.0.0.1:80".parse().unwrap());
            self.runtime.block_on(run(&Http::Local(http)))
        })
    }
    fn expire(&self, phone: &Device<'_>, period: contract::Period) -> String {
        self.unlocked(|site| contract::expired_ticket(site, phone, period))
    }
    fn revoke(&self, device: IdentityId) {
        self.host
            .unlocked(|devices| {
                devices.test_revoke(device, |review| Ok(review.confirmation.clone()))
            })
            .unwrap();
    }
}

async fn rejected(http: &Http<'_, '_>, ticket: &str) {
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
        "/v1/identity/device/offer",
    ] {
        post(http, path, &[valid], b"{}", StatusCode::FORBIDDEN).await;
    }
}

#[test]
fn owner_contract_local() {
    let host = Host::new();
    let pair = host.initialize().installation;
    let client = Client::new(54);
    host.enroll(&client);
    let other = Client::new(58);
    let fixture = Local {
        host: &host,
        runtime: tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap(),
    };
    contract::lifecycle(
        &fixture,
        pair.gateway,
        pair.owner.unwrap(),
        Device {
            id: client.id,
            sign: &|doc| client.proof(doc),
        },
        Device {
            id: other.id,
            sign: &|doc| other.proof(doc),
        },
    );
    assert!(!host.home.join("gateway.token").exists());
    assert!(!host.home.join("gateway/registry").exists());
}

#[derive(serde::Serialize)]
struct DeviceBegin<'a> {
    secret: String,
    client: &'a str,
    nonce: [u8; 32],
}

#[derive(serde::Deserialize)]
struct Number {
    number: String,
}

#[test]
fn local_web_pair_requires_a_live_exact_terminal_approval() {
    let host = Host::new();
    let installation = host.initialize().installation;
    let client = Client::new(72);
    let other = Client::new(76);
    let read = |_| Ok(Zeroizing::new(PASSWORD.to_vec()));
    let launcher = LocalPassphrase::new(&host.root, &host.home).reading(&read);
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .unwrap();
    let begin = "/v1/identity/device/begin";
    let finish = "/v1/identity/device/finish";
    let login_request = vis_codec::json::to_vec(&Begin {
        client: *client.id.as_bytes(),
    })
    .unwrap();
    launcher
        .with_site(&host.database, |site| {
            runtime.block_on(async {
                for round in 0..3 {
                    let code = site.offer_browser().unwrap();
                    let ask = |key: &[u8]| {
                        vis_codec::json::to_vec(&DeviceBegin {
                            secret: hex(key),
                            client: std::str::from_utf8(&client.genesis).unwrap(),
                            nonce: [round; 32],
                        })
                        .unwrap()
                    };
                    let http = Http::Local(
                        LocalHttp::new(site).test_origin("127.0.0.1:80".parse().unwrap()),
                    );
                    for origin in ["https://127.0.0.1", "http://127.0.0.1:8080"] {
                        post(
                            &http,
                            begin,
                            &[(Header::Origin, origin)],
                            &ask(&code),
                            StatusCode::FORBIDDEN,
                        )
                        .await;
                    }
                    post(&http, begin, &[], &ask(&[0; 32]), StatusCode::FORBIDDEN).await;
                    let challenge: Challenge = serde_json::from_slice(
                        &post(
                            &http,
                            begin,
                            &[(Header::Origin, "http://127.0.0.1")],
                            &ask(&code),
                            StatusCode::OK,
                        )
                        .await,
                    )
                    .unwrap();
                    post(&http, begin, &[], &ask(&code), StatusCode::FORBIDDEN).await;
                    let signed = |signer: &Client| {
                        vis_codec::json::to_vec(&Finish {
                            attempt: challenge.attempt,
                            proof: String::from_utf8(signer.proof(challenge.document.as_bytes()))
                                .unwrap(),
                        })
                        .unwrap()
                    };
                    post(&http, finish, &[], &signed(&other), StatusCode::FORBIDDEN).await;
                    let proof = signed(&client);
                    let shown: Number = serde_json::from_slice(
                        &post(&http, finish, &[], &proof, StatusCode::OK).await,
                    )
                    .unwrap();
                    post(&http, finish, &[], &proof, StatusCode::FORBIDDEN).await;
                    post(
                        &http,
                        "/v1/identity/login/begin",
                        &[],
                        &login_request,
                        StatusCode::FORBIDDEN,
                    )
                    .await;
                    if round == 0 {
                        site.expire_browser();
                    }
                    let result = site.confirm_browser(|target, number, deadline| {
                        assert_ne!(round, 0);
                        assert!(
                            deadline.saturating_duration_since(std::time::Instant::now())
                                <= std::time::Duration::from_secs(60)
                        );
                        assert_eq!(target.gateway, installation.gateway);
                        assert_eq!(Some(target.human), installation.owner);
                        assert_eq!(target.client, client.id);
                        assert_eq!(number, shown.number);
                        if round == 1 {
                            return Err(vis_crypto::jws::Invalid);
                        }
                        Ok(())
                    });
                    assert_eq!(matches!(result, Ok(true)), round == 2);
                    assert!(site.confirm_browser(|_, _, _| panic!("replay")).is_err());
                }
            });
            Ok(())
        })
        .unwrap();
    launcher
        .with_site(&host.database, |site| {
            runtime.block_on(async {
                let http = Http::Local(LocalHttp::new(site));
                let ticket = login(
                    &http,
                    &Device {
                        id: client.id,
                        sign: &|doc| client.proof(doc),
                    },
                )
                .await;
                rejected(&http, &ticket).await;
                post(
                    &http,
                    "/v1/identity/people",
                    &[(Header::Authorization, &ticket)],
                    b"{}",
                    StatusCode::OK,
                )
                .await;
            });
            Ok(())
        })
        .unwrap();
}
