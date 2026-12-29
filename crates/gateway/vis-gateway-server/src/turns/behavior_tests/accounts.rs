//! Provider accounts end to end: the HTTP routes, the turn owner and the real model driver
//! against a fake provider with two accounts.
use super::*;
use std::collections::BTreeSet;
use std::sync::atomic::{AtomicU64, Ordering};
use vis_contract::provider::{
    AuthState, AuthStatus, ProviderAccount, RouterProvider, SignInAnswer, SignInFlow, SignInKind,
    SignInStatus,
};
use vis_gateway_core::{
    services::{ProviderAnswer, ProviderOp, ProviderRoutes, ProviderTarget, SignInStep},
    testing::provider_row,
};
use vis_llm::{
    Account, Configured, CredentialError, Credentials, Definition, ModelDriver, Resolved,
};
use vis_llm_providers::ports::{
    Abort, ByteStream, ClockPort, Header, Headers, HttpPort, HttpRequest, HttpResponse, PortError,
    TimerPort,
};

const A: &str = "00000000-0000-4000-8000-00000000000a";
const B: &str = "00000000-0000-4000-8000-00000000000b";

/// The fake provider `test`: account A, and B once added. A spent account refuses with
/// a quota error and a one-minute reset. `sent` lists the account of each request.
#[derive(Default)]
struct Fake {
    added: Lock<Option<String>>,
    signed_in: Lock<Vec<String>>,
    spent: Lock<BTreeSet<String>>,
    sent: Lock<Vec<String>>,
    now: AtomicU64,
}

impl Fake {
    fn order(&self) -> Vec<String> {
        let mut order = vec![A.to_owned()];
        order.extend(self.added.lock().iter().map(|_| B.to_owned()));
        order
    }
    fn sent(&self) -> Vec<String> {
        core::mem::take(&mut *self.sent.lock())
    }
}

struct Chunks(Option<Vec<u8>>);
impl ByteStream for Chunks {
    fn poll_chunk(
        mut self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        Poll::Ready(self.0.take().map(Ok))
    }
}
struct NoAbort;
impl Abort for NoAbort {
    fn abort(&self) {}
}

impl HttpPort for Fake {
    fn send(&self, request: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        let token = request
            .headers
            .get(Header::Authorization)
            .unwrap_or_default()
            .trim_start_matches("Bearer ")
            .to_owned();
        let account = if token == "B" { B } else { A }.to_owned();
        self.sent.lock().push(account.clone());
        let (status, body) = if self.spent.lock().contains(&account) {
            (
                429,
                br#"{"error":{"type":"insufficient_quota","code":"insufficient_quota","message":"You exceeded your current quota."}}"#.to_vec(),
            )
        } else {
            (
                200,
                br#"{"choices":[{"index":0,"message":{"role":"assistant","content":"hi"},"finish_reason":"stop"}]}"#.to_vec(),
            )
        };
        Box::pin(async move {
            Ok(HttpResponse {
                status,
                headers: Headers::from([
                    (Header::ContentType, "application/json".into()),
                    (Header::RetryAfter, "60".into()),
                ]),
                chunks: Box::pin(Chunks(Some(body))),
                abort: Box::new(NoAbort),
            })
        })
    }
}

impl ClockPort for Fake {
    fn wall_ms(&self) -> i64 {
        i64::try_from(self.now.load(Ordering::SeqCst)).unwrap_or(i64::MAX)
    }
    fn monotonic_ms(&self) -> u64 {
        self.now.load(Ordering::SeqCst)
    }
}
impl TimerPort for Fake {
    fn sleep_ms(&self, _: u64) -> BoxFuture<'_, ()> {
        Box::pin(async {})
    }
}

impl Credentials for Fake {
    fn resolve<'a>(
        &'a self,
        id: &'a str,
        rejected: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        self.resolve_account(id, None, rejected)
    }
    fn accounts(&self, provider: &str) -> Vec<Account> {
        self.order()
            .into_iter()
            .enumerate()
            .map(|(at, id)| Account {
                label: if at == 0 {
                    "main".into()
                } else {
                    "work".into()
                },
                id,
                provider: provider.into(),
                provider_account: None,
                is_primary: at == 0,
            })
            .collect()
    }
    fn resolve_account<'a>(
        &'a self,
        _: &'a str,
        account: Option<&'a str>,
        _: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        let credential = if account == Some(B) { "B" } else { "A" };
        Box::pin(async move {
            Ok(Resolved {
                credential: Some(credential.into()),
                ..Resolved::default()
            })
        })
    }
}

/// Builds each turn on the one driver, as the host does.
struct Driven(Arc<ModelDriver>);
impl Factories for Driven {
    fn build<'a>(
        &'a self,
        _: &'a SessionFacts,
        turn: &'a Turn,
        _: CacheWarmer,
    ) -> ApiFuture<'a, Execution> {
        Box::pin(async move {
            let route = turn.input.provider.clone().zip(turn.input.model.clone());
            let (provider, model) = route.unwrap_or_else(|| ("test".into(), "first".into()));
            Ok(Execution {
                extension_command: None,
                accepts_audio: Box::new(|_| false),
                provider: self.0.clone(),
                tools: Arc::new(ScriptTools(None)),
                request: CanonicalRequest {
                    model: model.clone(),
                    stream: false,
                    ..Default::default()
                },
                route: Some(Route { provider, model }),
                source_key: "code".into(),
                language: None,
                runtime_prompt: None,
            })
        })
    }
}

/// Router and provider routes of the host, read from the same driver and fake.
struct Host(Arc<ModelDriver>, Arc<Fake>, Arc<NativeStore>);
impl Routing for Host {
    fn validate_pin(&self, pin: ModelPin) -> ApiFuture<'_, ModelPin> {
        Box::pin(async move { Ok(pin) })
    }
    fn snapshot(&self, _: vis_gateway_core::services::Probe) -> ApiFuture<'_, RouterFleet> {
        let accounts = self.1.accounts("test").into_iter();
        let accounts = accounts.map(|a| {
            let status = AuthStatus::new(AuthState::Verified, true);
            ProviderAccount::new(a.id, a.label, None, a.is_primary, status)
        });
        let row = RouterProvider {
            accounts: Some(accounts.collect()),
            ..provider_row("test", &["first", "second"])
        };
        Box::pin(async move { Ok(RouterFleet::new(vec![row])) })
    }
    fn route_available(&self, provider: &str) -> bool {
        self.0.route_available(provider)
    }
    fn account_available(&self, provider: &str, account: &str) -> bool {
        self.0.account_available(provider, Some(account))
    }
    fn default_model(&self) -> ApiFuture<'_, ModelPin> {
        Box::pin(async {
            Ok(ModelPin {
                provider: "test".into(),
                model: "first".into(),
            })
        })
    }
}
impl ProviderRoutes for Host {
    fn provider(&self, op: ProviderOp, target: ProviderTarget) -> ApiFuture<'_, ProviderAnswer> {
        Box::pin(async move {
            match op {
                ProviderOp::AddAccount { label } => {
                    *self.1.added.lock() = Some(label.clone());
                    let status = AuthStatus::new(AuthState::SignedOut, false);
                    Ok(ProviderAccount::new(B.into(), label, None, false, status).into())
                }
                ProviderOp::AuthStart(_) => {
                    Ok(SignInFlow::new("flow".into(), "test".into(), SignInKind::Pkce, 1).into())
                }
                ProviderOp::AuthStep {
                    step: SignInStep::Complete { .. },
                    ..
                } => {
                    let account = target.account.unwrap_or_default();
                    self.1.signed_in.lock().push(account);
                    Ok(SignInAnswer::new(SignInStatus::Ok).into())
                }
                _ => Err(ApiError::new(404, "unsupported", "Not in this fake.")),
            }
        })
    }
    fn session_pin(&self, id: String, pin: Option<ModelPref>) -> ApiFuture<'_, ()> {
        Box::pin(async move { Ok(self.2.set_model_pin(id, pin).await?) })
    }
}

/// Run one turn to its end and return the accounts it sent to.
async fn turn(h: &Harness, fake: &Fake, sid: &str, text: &str) -> Vec<String> {
    let turn = h.submit(sid, json!({"request":text})).await;
    let tid = turn["turn_id"].as_str().unwrap().to_owned();
    h.until(async || matches!(status(h, sid, &tid).await.as_str(), "completed" | "failed"))
        .await;
    assert_eq!(
        status(h, sid, &tid).await,
        "completed",
        "{:?}",
        fake.sent.lock()
    );
    fake.sent()
}

/// A gateway with the models `first` and `second` of the fake provider.
async fn start(home: &Home, fake: &Arc<Fake>, settings: &str) -> (Harness, Arc<ModelDriver>) {
    let config = Configured {
        providers: vec![Definition {
            id: "test".into(),
            base_url: Some("https://fake.invalid/v1".into()),
            models: vec![
                vis_llm_providers::catalog::Model::from_name("first"),
                vis_llm_providers::catalog::Model::from_name("second"),
            ],
            ..Definition::default()
        }],
        ..Configured::default()
    };
    let port = || fake.clone();
    let driver = ModelDriver::builder(config, port(), port(), port(), port()).build();
    let driver = Arc::new(driver);
    let h = Harness::start_with(home, Driven(driver.clone()), settings, |store| {
        let host = Arc::new(Host(driver.clone(), fake.clone(), store));
        (host.clone(), host)
    })
    .await;
    (h, driver)
}

async fn last_route(h: &Harness, sid: &str) -> (String, Option<String>) {
    let route = h.store.session_last_route(sid.into()).await;
    let route = route.unwrap().unwrap();
    (route.model, route.account)
}

/// An entry of a models setting that names an account runs on no other one. When its quota is
/// gone, the next entry takes the turn, not the same model on another account.
#[test]
fn a_models_entry_with_an_account_runs_only_on_that_account() {
    for (named, other, kept) in [(B, A, Some(B)), (A, B, None)] {
        run(async {
            let home = Home::new();
            let fake = Arc::new(Fake::default());
            *fake.added.lock() = Some("work".into());
            let settings = format!(
                "toggles:\n  model_routing: {{mode: custom, preset: balanced, custom: [{{provider: test, model: first, account: {named}}}, {{provider: test, model: second}}]}}\n"
            );
            let (h, _) = start(&home, &fake, &settings).await;
            let sid = h.session(Some("Limited")).await;
            assert_eq!(turn(&h, &fake, &sid, "one").await, [named]);
            let kept = kept.map(str::to_owned);
            assert_eq!(last_route(&h, &sid).await, ("first".into(), kept));
            let path = format!("/v1/sessions/{sid}?include=model");
            let (_, row) = h.call("GET", &path, json!(null)).await;
            assert_eq!(
                row["model_settings"]["default"],
                json!({"provider":"test","model":"first","account":named})
            );

            fake.spent.lock().insert(named.into());
            assert_eq!(turn(&h, &fake, &sid, "two").await, [named, other]);
            assert_eq!(last_route(&h, &sid).await.0, "second");
            h.stop().await;
        });
    }
}

/// Rules 2, 3 and 5 over HTTP: A refuses with quota -> the same model on B; the session
/// stays on B, also after A resets; a pin on A runs on A; Auto goes back to the top.
#[test]
fn a_second_account_takes_over_and_the_session_stays_on_it() {
    run(async {
        let home = Home::new();
        let fake = Arc::new(Fake::default());
        let settings = "toggles:\n  model_routing: {mode: custom, preset: balanced, custom: [{provider: test, model: first}, {provider: test, model: second}]}\n";
        let (h, driver) = start(&home, &fake, settings).await;

        // Add account B with a label and sign in to it on its own path.
        let (code, added) = h
            .call(
                "POST",
                "/v1/providers/test/accounts",
                json!({"label":"work"}),
            )
            .await;
        assert_eq!((code, added["account"].as_str()), (200, Some(B)), "{added}");
        let path = format!("/v1/providers/test/accounts/{B}/auth");
        let (code, flow) = h.call("POST", &format!("{path}/start"), json!({})).await;
        assert_eq!(code, 200, "{flow}");
        let (code, done) = h
            .call(
                "POST",
                &format!("{path}/complete"),
                json!({"flow_id":"flow","code":"123"}),
            )
            .await;
        assert_eq!(code, 200, "{done}");
        assert_eq!(*fake.signed_in.lock(), [B]);

        let sid = h.session(Some("Accounts")).await;
        // Rule 2: A refuses with quota, the same model runs on B.
        fake.spent.lock().insert(A.into());
        assert_eq!(turn(&h, &fake, &sid, "one").await, [A, B]);
        assert_eq!(last_route(&h, &sid).await, ("first".into(), Some(B.into())));
        // Rule 3: the next turn stays on B.
        assert_eq!(turn(&h, &fake, &sid, "two").await, [B]);
        // Clients show the account the session runs on: the default names B.
        let (code, row) = h
            .call(
                "GET",
                &format!("/v1/sessions/{sid}?include=model"),
                json!(null),
            )
            .await;
        assert_eq!(code, 200, "{row}");
        assert_eq!(
            row["model_settings"]["default"],
            json!({"provider":"test","model":"first","account":B})
        );
        // A resets; the session still stays on B.
        fake.spent.lock().clear();
        fake.now.fetch_add(120_000, Ordering::SeqCst);
        assert!(driver.account_available("test", Some(A)));
        assert_eq!(turn(&h, &fake, &sid, "three").await, [B]);

        // Rule 5: the person pins A.
        let (code, pinned) = h
            .call(
                "PATCH",
                &format!("/v1/sessions/{sid}/model"),
                json!({"provider":"test","model":"first","account":A}),
            )
            .await;
        assert_eq!(code, 200, "{pinned}");
        assert_eq!(turn(&h, &fake, &sid, "four").await, [A]);

        // Back to Auto: the top of the order, the primary.
        let (code, auto) = h
            .call("PATCH", &format!("/v1/sessions/{sid}/model"), json!({}))
            .await;
        assert_eq!(code, 200, "{auto}");
        assert_eq!(turn(&h, &fake, &sid, "five").await, [A]);
        h.stop().await;
    });
}
