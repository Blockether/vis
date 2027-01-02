//! LOCAL adapter and mode-specific Web pairing checks.
use super::*;
use crate::client_proof::portal::hex;
use crate::identity_files::protection::host::tests::contract::{
    self, Begin, Challenge, Device, Finish, Fixture, Http, login, post,
};
use hyper::StatusCode;
use std::cell::RefCell;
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
        self.unlocked(|site| self.runtime.block_on(run(&Http::Local(RefCell::new(site)))))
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
    post(
        http,
        "/v1/identity/device/offer",
        &[valid],
        br#"{"native":true}"#,
        StatusCode::FORBIDDEN,
    )
    .await;
}

#[cfg(debug_assertions)]
#[test]
fn fresh_local_uses_gateway_data_routes() {
    gateway_commands(Scenario::Restart);
}

#[cfg(debug_assertions)]
#[test]
#[ignore = "waits for the real LOCAL CLI batch deadline"]
fn local_cli_drains_before_session_rotation() {
    gateway_commands(Scenario::Rotation);
}

#[cfg(debug_assertions)]
mod sdk;

/// Drive the real CLI and Companion from tools/testenv/identity-e2e.
/// The test harness owns a new, private installation until the final shutdown.
#[cfg(all(debug_assertions, target_os = "linux"))]
#[test]
#[ignore = "requires the isolated Identity E2E runner"]
fn identity_e2e_fixture() {
    let root = Path::new(option_env!("VIS_BUILD_IDENTITY_ROOT").expect("missing E2E root"));
    let base = root.parent().unwrap();
    assert!(root.is_absolute() && root.ends_with("fed/gateway"));
    assert_eq!(
        base.parent().unwrap().canonicalize().unwrap(),
        base.parent().unwrap()
    );
    DirBuilder::new().mode(0o700).create(base).unwrap();
    let host = Host::at(base.to_owned(), true);
    host.initialize();
    let device = Client::new(97);
    let target = super::native::enroll(&host, &device);
    println!("IDENTITY_READY");
    let mut checks = 0;
    loop {
        let mut line = String::new();
        std::io::stdin().read_line(&mut line).unwrap();
        if line.trim() == "done" {
            assert!(checks >= 2);
            break;
        }
        let addr: std::net::SocketAddr = line.trim().parse().unwrap();
        assert!(addr.ip().is_loopback());
        crate::gateway_runtime()
            .unwrap()
            .block_on(sdk::exercise(addr, &device, &target));
        if checks == 0 {
            crate::gateway_runtime().unwrap().block_on(sdk::exercise_at(
                "https://localhost:8446",
                &device,
                &target,
            ));
        }
        println!("SDK_OK");
        checks += 1;
    }
}

#[cfg(debug_assertions)]
#[test]
#[ignore = "requires the workspace SDK virtual environment"]
fn local_sdk_native_over_http() {
    gateway_commands(Scenario::Sdk);
}

#[cfg(debug_assertions)]
enum Scenario {
    Restart,
    Rotation,
    Sdk,
}

#[cfg(debug_assertions)]
fn gateway_commands(scenario: Scenario) {
    let hold_open = matches!(scenario, Scenario::Rotation);
    use std::{
        io::BufRead,
        process::{Command, Stdio},
        time::Duration,
    };
    use vis_contract::env::Var;
    const CHILD: &str = "VIS_TEST_FRESH_LOCAL_HTTP";
    let client = Client::new(54);
    if std::env::var_os(CHILD).is_some() {
        let base = std::env::current_dir().unwrap();
        let root = base.join("gateway");
        let home = base.join("home");
        let database = home.join("store");
        let mut options = crate::Options::new(&Default::default(), &Default::default()).unwrap();
        options.home = home.clone();
        options.db = database.to_str().unwrap().into();
        options.token_file = home.join("gateway.token");
        options.host = "127.0.0.1".into();
        options.port = std::net::TcpListener::bind("127.0.0.1:0")
            .unwrap()
            .local_addr()
            .unwrap()
            .port();
        let read = |input| {
            assert!(matches!(input, Input::Unlock));
            Ok(Zeroizing::new(PASSWORD.to_vec()))
        };
        let launcher = LocalPassphrase::new(&root, &home).reading(&read);
        launcher.start_local(options, false).unwrap().unwrap();
        assert!(base.join("projects/Personal").is_dir());
        assert!(!home.join("gateway.token").exists());
        assert!(!home.join("gateway/registry").exists());
        assert!(crate::store::backend::require_ordinary(&home).is_err());
        launcher.with_site(&database, |_| Ok(())).unwrap();
        return;
    }
    let host = Host::fixture(true);
    host.initialize();
    let [cli] = host
        .unlocked(|devices| devices.owner_devices())
        .unwrap()
        .try_into()
        .unwrap();
    host.enroll(&client);
    let socket = host.root.join("cli.sock");
    let status = || {
        Command::new(std::env::current_exe().unwrap())
            .args(["local_agent_status_process", "--nocapture"])
            .env_clear()
            .env("VIS_TEST_LOCAL_STATUS_PROCESS", "1")
            .env(Var::Home.name(), &host.base)
            .env(Var::LoginEnv.name(), "0")
            .current_dir(&host.root)
            .output()
            .unwrap()
    };
    let sdk = matches!(scenario, Scenario::Sdk).then(|| {
        let device = Client::new(97);
        let target = super::native::enroll(&host, &device);
        (device, target)
    });
    for attempt in 0..if matches!(scenario, Scenario::Restart) {
        3
    } else {
        1
    } {
        let revoked = attempt == 2;
        if revoked {
            host.unlocked(|devices| {
                devices.test_revoke(cli, |review| Ok(review.confirmation.clone()))
            })
            .unwrap();
        }
        struct Process(std::process::Child);
        impl Drop for Process {
            fn drop(&mut self) {
                let _ = self.0.kill();
                let _ = self.0.wait();
            }
        }
        let mut child = Process(
            Command::new(std::env::current_exe().unwrap())
                .args(["fresh_local_uses_gateway_data_routes", "--nocapture"])
                .env_clear()
                .env(CHILD, "1")
                .env(Var::Home.name(), &host.base)
                .env(Var::VisHome.name(), &host.home)
                .env(Var::TmpDir.name(), "/tmp")
                .env(Var::LoginEnv.name(), "0")
                .current_dir(&host.base)
                .stdin(Stdio::null())
                .stdout(Stdio::piped())
                .spawn()
                .unwrap(),
        );
        let (tx, rx) = std::sync::mpsc::channel();
        let (admit, admissions) = std::sync::mpsc::channel();
        let pipe = child.0.stdout.take().unwrap();
        let reader = std::thread::spawn(move || {
            for line in std::io::BufReader::new(pipe).lines().map_while(Result::ok) {
                if let Some(n) = line.strip_prefix("LOCAL test admission generation ") {
                    admit.send(n.parse::<u64>().unwrap()).unwrap();
                }
                if let Some((_, address)) = line.split_once("listening on http://") {
                    tx.send(address.parse::<std::net::SocketAddr>().unwrap())
                        .unwrap();
                }
            }
        });
        let address = rx.recv_timeout(Duration::from_secs(30)).unwrap();
        assert!(address.ip().is_loopback());
        let result = status();
        if revoked {
            assert!(!socket.try_exists().unwrap());
            assert!(!result.status.success());
        } else {
            assert!(
                result.status.success(),
                "{}",
                String::from_utf8_lossy(&result.stderr)
            );
            let report = String::from_utf8_lossy(&result.stdout);
            assert!(report.contains("1 passed") && report.contains("auth=local-identity"));
        }
        let runtime = crate::gateway_runtime().unwrap();
        runtime.block_on(async {
            let limit = Duration::from_secs(if hold_open { 60 } else { 20 });
            tokio::time::timeout(limit, async {
                if !revoked {
                    let socket = &socket;
                    let exchange = |legacy: bool| async move {
                        let stream = crate::local_agent::connect(socket.parent().unwrap())
                            .await
                            .unwrap();
                        let (mut client, connection) = hyper::client::conn::http1::handshake(
                            hyper_util::rt::TokioIo::new(stream),
                        )
                        .await
                        .unwrap();
                        tokio::spawn(connection);
                        let mut request = hyper::Request::get("/v1/settings")
                            .header(Header::Protocol.name(), "26")
                            .header(Header::Host.name(), "localhost");
                        if legacy {
                            request = request.header(Header::Authorization.name(), "Bearer legacy");
                        }
                        let response = client
                            .send_request(
                                request
                                    .body(http_body_util::Full::new(hyper::body::Bytes::new()))
                                    .unwrap(),
                            )
                            .await
                            .unwrap();
                        assert!(
                            !response
                                .headers()
                                .contains_key(Header::Authorization.name())
                        );
                        response.status()
                    };
                    assert_eq!(
                        tokio::join!(exchange(false), exchange(false)),
                        (StatusCode::OK, StatusCode::OK)
                    );
                    assert_ne!(exchange(true).await, StatusCode::OK);
                    if hold_open {
                        use tokio::io::{AsyncReadExt, AsyncWriteExt};
                        // Hold the final header terminator. The next successful command
                        // confirms that the listener has admitted this socket first.
                        let mut slow = crate::local_agent::connect(socket.parent().unwrap())
                            .await
                            .unwrap();
                        let start = format!(
                            "GET /v1/settings HTTP/1.1\r\nHost: localhost\r\n{}: 26\r\n",
                            Header::Protocol.name()
                        );
                        slow.write_all(start.as_bytes()).await.unwrap();
                        assert_eq!(exchange(false).await, StatusCode::OK);
                        let generation =
                            || admissions.recv_timeout(Duration::from_secs(3)).unwrap();
                        // Status, two concurrent reads and the rejected legacy request.
                        for _ in 0..4 {
                            generation();
                        }
                        let slow_generation = generation();
                        assert_eq!(generation(), slow_generation);
                        tokio::time::sleep(Duration::from_secs(31)).await;
                        let waiting = exchange(false);
                        tokio::pin!(waiting);
                        assert!(
                            tokio::time::timeout(Duration::from_millis(250), &mut waiting)
                                .await
                                .is_err()
                        );
                        assert!(matches!(
                            admissions.try_recv(),
                            Err(std::sync::mpsc::TryRecvError::Empty)
                        ));
                        // One slow command and one queued read occupy two slots.
                        // Fill all normal slots without completing the headers.
                        let mut held = Vec::new();
                        for _ in 2..16 {
                            let mut stream = crate::local_agent::connect(socket.parent().unwrap()).await.unwrap();
                            stream.write_all(start.as_bytes()).await.unwrap();
                            held.push(stream);
                        }
                        let mut control = crate::local_agent::connect(socket.parent().unwrap()).await.unwrap();
                        let forget = format!("POST /remote/office/forget HTTP/1.1\r\nHost: localhost\r\n{}: 26\r\nContent-Length: 0\r\n\r\n", Header::Protocol.name());
                        control.write_all(forget.as_bytes()).await.unwrap();
                        let mut receipt = Vec::new();
                        tokio::time::timeout(Duration::from_secs(3), control.read_to_end(&mut receipt)).await.unwrap().unwrap();
                        assert!(receipt.starts_with(b"HTTP/1.1 200 "));
                        drop(held);
                        slow.write_all(b"\r\n").await.unwrap();
                        let mut response = Vec::new();
                        slow.read_to_end(&mut response).await.unwrap();
                        assert!(response.starts_with(b"HTTP/1.1 200 "));
                        assert_eq!(waiting.await, StatusCode::OK);
                        assert_eq!(generation(), slow_generation + 1);
                    }
                }
                if let Some((device, target)) = &sdk {
                    sdk::exercise(address, device, target).await;
                }
                let health = hyper::Request::get("/healthz")
                    .body(http_body_util::Full::new(hyper::body::Bytes::new()))
                    .unwrap();
                assert_eq!(contract::exchange(address, health).await.0, 200);
                let http = Http::Gateway(crate::endpoint::RemoteEndpoint::Loopback(address));
                let login = login(
                    &http,
                    &Device {
                        id: client.id,
                        sign: &|doc| client.proof(doc),
                    },
                )
                .await;
                let settings = |ticket: &str| {
                    hyper::Request::get("/v1/settings")
                        .header(Header::Authorization.name(), ticket)
                        .header(Header::Protocol.name(), "26")
                        .body(http_body_util::Full::new(hyper::body::Bytes::new()))
                        .unwrap()
                };
                assert_eq!(
                    contract::exchange(address, settings("Bearer legacy"))
                        .await
                        .0,
                    401
                );
                assert_eq!(contract::exchange(address, settings(&login)).await.0, 200);
                post(
                    &http,
                    "/v1/identity/logout",
                    &[(Header::Authorization, &login)],
                    b"{}",
                    StatusCode::OK,
                )
                .await;
                assert_eq!(contract::exchange(address, settings(&login)).await.0, 401);
            })
            .await
            .unwrap();
        });
        // SAFETY: the PID is the still-unreaped child of this test.
        assert_eq!(
            unsafe { libc::kill(child.0.id().try_into().unwrap(), libc::SIGTERM) },
            0
        );
        let deadline = std::time::Instant::now() + Duration::from_secs(15);
        loop {
            if let Some(exit) = child.0.try_wait().unwrap() {
                reader.join().unwrap();
                assert!(exit.success());
                assert!(!socket.try_exists().unwrap());
                assert!(!status().status.success());
                break;
            }
            assert!(
                std::time::Instant::now() < deadline,
                "LOCAL failed to release the store worker"
            );
            std::thread::sleep(Duration::from_millis(50));
        }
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
                    let http = Http::Local(RefCell::new(site));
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
                let http = Http::Local(RefCell::new(site));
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
