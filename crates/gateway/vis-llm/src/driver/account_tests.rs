//! Account routing: rule 2 across the accounts of one provider.
use super::*;
use crate::Resolved;
use std::cell::Cell;
use std::collections::VecDeque;
use vis_engine::transcript::text_message;
use vis_llm_providers::{
    canonical::Role,
    ports::{Abort, ByteStream, HttpResponse, PortError},
};

#[derive(Default)]
struct Time(Cell<u64>);
impl ClockPort for Time {
    fn wall_ms(&self) -> i64 {
        0
    }
    fn monotonic_ms(&self) -> u64 {
        self.0.get()
    }
}
impl TimerPort for Time {
    fn sleep_ms(&self, _: u64) -> LocalFuture<'_, ()> {
        Box::pin(async {})
    }
}
struct Chunks(VecDeque<Vec<u8>>);
impl ByteStream for Chunks {
    fn poll_chunk(
        mut self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        Poll::Ready(self.0.pop_front().map(Ok))
    }
}
struct NoAbort;
impl Abort for NoAbort {
    fn abort(&self) {}
}

/// Two accounts of provider `p`: account `a` signs with `A`, account `b` with `B`.
/// `order` lists the account ids, primary first. `spent` lists the `credential/model`
/// pairs whose quota is gone.
struct Accounts {
    order: RefCell<Vec<&'static str>>,
    spent: RefCell<BTreeSet<String>>,
    missing: RefCell<BTreeSet<String>>,
    /// `credential/model` pairs refused with a quota error that names the model.
    model_spent: RefCell<BTreeSet<String>>,
    sent: RefCell<Vec<String>>,
    sessions: RefCell<Vec<String>>,
}
impl Default for Accounts {
    fn default() -> Self {
        Self {
            order: RefCell::new(vec!["a", "b"]),
            spent: RefCell::default(),
            missing: RefCell::default(),
            model_spent: RefCell::default(),
            sent: RefCell::default(),
            sessions: RefCell::default(),
        }
    }
}
impl HttpPort for Accounts {
    fn send(&self, request: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        let token = vis_llm_providers::ports::header(&request.headers, "authorization")
            .map(|v| v.trim_start_matches("Bearer ").to_owned())
            .unwrap_or_default();
        let body: Value = serde_json::from_slice(&request.body).unwrap_or_default();
        let route = format!("{token}/{}", body["model"].as_str().unwrap_or_default());
        self.sent.borrow_mut().push(route.clone());
        if let Some(session) = request.headers.get("x-opencode-session") {
            self.sessions.borrow_mut().push(session.clone());
        }
        let (status, body) = if self.spent.borrow().contains(&route) {
            (
                402,
                br#"{"error":{"code":"insufficient_quota","message":"insufficient_quota"}}"#
                    .to_vec(),
            )
        } else if self.model_spent.borrow().contains(&route) {
            (
                402,
                br#"{"error":{"code":"insufficient_quota","message":"Quota exceeded for model astra."}}"#
                    .to_vec(),
            )
        } else if self.missing.borrow().contains(&route) {
            (
                404,
                br#"{"error":{"code":"model_not_found","message":"The model does not exist."}}"#
                    .to_vec(),
            )
        } else {
            (
                200,
                br#"{"choices":[{"index":0,"message":{"role":"assistant","content":"hi"},"finish_reason":"stop"}]}"#
                    .to_vec(),
            )
        };
        Box::pin(async move {
            Ok(HttpResponse {
                status,
                headers: Headers::from([("content-type".into(), "application/json".into())]),
                chunks: Box::pin(Chunks(VecDeque::from([body]))),
                abort: Box::new(NoAbort),
            })
        })
    }
}
impl Credentials for Accounts {
    fn permits_private_provider(&self, provider: &Definition) -> bool {
        provider.id == "p"
    }

    fn resolve<'a>(
        &'a self,
        id: &'a str,
        rejected: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>> {
        self.resolve_account(id, None, rejected)
    }
    fn accounts(&self, provider: &str) -> Vec<Account> {
        self.order
            .borrow()
            .iter()
            .enumerate()
            .map(|(at, id)| Account {
                id: (*id).into(),
                provider: provider.into(),
                label: (*id).into(),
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
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>> {
        let primary = self.order.borrow()[0];
        let credential = account.unwrap_or(primary).to_uppercase();
        Box::pin(async move {
            Ok(Resolved {
                credential: Some(credential),
                ..Resolved::default()
            })
        })
    }
}

fn ready<T>(work: impl Future<Output = T>) -> T {
    let mut work = std::pin::pin!(work);
    match work
        .as_mut()
        .poll(&mut Context::from_waker(std::task::Waker::noop()))
    {
        Poll::Ready(result) => result,
        Poll::Pending => panic!("expected a scripted result"),
    }
}

fn call() -> CallRequest {
    CallRequest {
        run: Run {
            run_id: "run".into(),
            session_id: "session".into(),
            turn_id: "turn".into(),
        },
        iteration: 0,
        route: None,
        attempt: 0,
        request: CanonicalRequest {
            model: "astra".into(),
            messages: vec![text_message(Role::User, "hi")],
            stream: false,
            ..CanonicalRequest::default()
        }
        .into(),
        extra_body: None,
        reasoning_default: Value::Null,
        standing_context: None,
        turn_features: None,
        cache: None,
        history: None,
    }
}

/// `astra@A -> astra@B -> opus@A`, and the next turn stays on `astra@B`.
#[test]
fn a_spent_account_moves_to_the_same_model_on_the_next_account() {
    let accounts = Rc::new(Accounts::default());
    accounts.spent.borrow_mut().insert("A/astra".into());
    let time = Rc::new(Time::default());
    let config = Configured {
        providers: vec![Definition {
            id: "p".into(),
            base_url: Some("http://p.test/v1".into()),
            models: vec![Model::from_name("astra"), Model::from_name("opus")],
            ..Definition::default()
        }],
        ..Configured::default()
    };
    let driver = ModelDriver::builder(
        config,
        accounts.clone(),
        time.clone(),
        time,
        accounts.clone(),
    )
    .build();
    assert_eq!(driver.fleet()[0].accounts, ["b"]);

    let slot = Slot::silent();
    let reply = ready(driver.run(&call(), &slot));
    assert_eq!(*accounts.sent.borrow(), ["A/astra", "B/astra"]);
    // The reply names the account it ran on, so the turn row keeps it.
    let Ok(reply) = reply else {
        panic!("account b serves astra");
    };
    assert_eq!(reply.continuation.account.as_deref(), Some("b"));

    // The primary's quota is spent; the next turn goes straight to account b.
    accounts.sent.borrow_mut().clear();
    assert!(
        ready(driver.run(&call(), &slot)).is_ok(),
        "account b serves astra again: {:?}",
        accounts.sent
    );
    assert_eq!(*accounts.sent.borrow(), ["B/astra"]);

    // Quota blocks a whole account until its reset; with both spent, nothing is sent again.
    accounts.sent.borrow_mut().clear();
    accounts.spent.borrow_mut().insert("B/astra".into());
    assert!(ready(driver.run(&call(), &slot)).is_err());
    assert_eq!(*accounts.sent.borrow(), ["B/astra"]);
}

/// Rule 2 with a refusal of one model: `astra@A -> astra@B -> opus@A`.
#[test]
fn a_refused_model_is_tried_on_every_account_before_the_next_model() {
    let accounts = Rc::new(Accounts::default());
    accounts
        .missing
        .borrow_mut()
        .extend(["A/astra".into(), "B/astra".into()]);
    let time = Rc::new(Time::default());
    let config = Configured {
        providers: vec![Definition {
            id: "p".into(),
            base_url: Some("http://p.test/v1".into()),
            models: vec![Model::from_name("astra"), Model::from_name("opus")],
            ..Definition::default()
        }],
        ..Configured::default()
    };
    let driver = ModelDriver::builder(
        config,
        accounts.clone(),
        time.clone(),
        time,
        accounts.clone(),
    )
    .build();
    let slot = Slot::silent();
    assert!(
        ready(driver.run(&call(), &slot)).is_ok(),
        "{:?}",
        accounts.sent
    );
    assert_eq!(*accounts.sent.borrow(), ["A/astra", "B/astra", "A/opus"]);
}

/// A project overlay keeps the machine accounts of the providers it does not define.
#[test]
fn a_scoped_driver_keeps_the_machine_accounts() {
    let accounts = Rc::new(Accounts::default());
    accounts.spent.borrow_mut().insert("A/astra".into());
    let time = Rc::new(Time::default());
    let config = Configured {
        providers: vec![Definition {
            id: "p".into(),
            base_url: Some("http://p.test/v1".into()),
            models: vec![Model::from_name("astra")],
            ..Definition::default()
        }],
        ..Configured::default()
    };
    let driver = ModelDriver::builder(
        config,
        accounts.clone(),
        time.clone(),
        time,
        accounts.clone(),
    )
    .build()
    .scoped("project", Vec::new(), Rc::new(Accounts::default()));
    assert_eq!(driver.fleet()[0].accounts, ["b"]);
    assert!(ready(driver.run(&call(), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.borrow(), ["A/astra", "B/astra"]);
}

#[test]
fn thread_state_of_a_fallback_account_has_its_own_key() {
    assert_eq!(thread_key("s", None), "s");
    assert_eq!(thread_key("s", Some("b")), "s@b");
    assert_eq!(thread_key("", Some("b")), "");
    let accounts = Rc::new(Accounts::default());
    let time = Rc::new(Time::default());
    let driver = ModelDriver::builder(
        Configured::default(),
        accounts.clone(),
        time.clone(),
        time,
        accounts,
    )
    .build();
    // The primary is keyed on its account id, so a new order cannot move its state.
    assert_eq!(driver.account_id("p", None).as_deref(), Some("a"));
    assert_eq!(driver.account_id("p", Some("b")).as_deref(), Some("b"));
}

fn driver_for(accounts: &Rc<Accounts>, id: &str) -> ModelDriver {
    let time = Rc::new(Time::default());
    let config = Configured {
        providers: vec![Definition {
            id: id.into(),
            base_url: Some("http://p.test/v1".into()),
            models: vec![Model::from_name("astra"), Model::from_name("opus")],
            ..Definition::default()
        }],
        ..Configured::default()
    };
    ModelDriver::builder(
        config,
        accounts.clone(),
        time.clone(),
        time,
        accounts.clone(),
    )
    .build()
}

/// The kept provider rows follow each change of the configuration and the live models.
#[test]
fn fleet_rows_follow_configuration_and_live_models() {
    let accounts = Rc::new(Accounts::default());
    let driver = driver_for(&accounts, "p");
    let read = || {
        let models = driver.fleet().remove(0).models.into_iter();
        models.map(|model| model.name).collect::<Vec<_>>()
    };
    let names = || {
        let first = read();
        assert_eq!(first, read(), "the kept rows differ from the new ones");
        first
    };
    assert_eq!(names(), ["astra", "opus"]);
    driver.live_models("p", vec![Model::from_name("live")]);
    assert_eq!(names(), ["astra", "opus", "live"]);
    driver.invalidate("p");
    assert_eq!(names(), ["astra", "opus"]);
    let mut config = driver.config();
    config.providers[0].models.truncate(1);
    driver.configure(config);
    assert_eq!(names(), ["astra"]);
}

/// A new account order does not hand the old primary's quota block to the new primary.
#[test]
fn health_follows_the_account_when_the_order_changes() {
    let accounts = Rc::new(Accounts::default());
    accounts.spent.borrow_mut().insert("A/astra".into());
    let driver = driver_for(&accounts, "p");
    assert!(ready(driver.run(&call(), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.borrow(), ["A/astra", "B/astra"]);

    // The person makes b the primary; a keeps its block.
    *accounts.order.borrow_mut() = vec!["b", "a"];
    accounts.sent.borrow_mut().clear();
    assert!(ready(driver.run(&call(), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.borrow(), ["B/astra"]);

    // A usage report for the provider blocks its current primary, b.
    #[cfg(feature = "native")]
    {
        driver.report_quota("p", u64::MAX);
        assert!(!driver.route_available("p"), "a and b are both blocked");
    }
}

/// A pin that names an account runs there first; the primary's id means the primary.
#[test]
fn a_pinned_account_goes_first() {
    let accounts = Rc::new(Accounts::default());
    let driver = driver_for(&accounts, "p");
    let pinned = |account: &str| CallRequest {
        route: Some(Route {
            provider: "p".into(),
            model: "astra".into(),
        }),
        turn_features: serde_json::from_value(serde_json::json!({"pin_account": account})).ok(),
        ..call()
    };
    assert!(ready(driver.run(&pinned("b"), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.borrow(), ["B/astra"]);
    accounts.sent.borrow_mut().clear();
    let primary = driver.account_id("p", None).unwrap();
    let reply = ready(driver.run(&pinned(&primary), &Slot::silent()));
    assert_eq!(*accounts.sent.borrow(), ["A/astra"]);
    assert!(reply.is_ok_and(|reply| reply.continuation.account.is_none()));
}

/// OpenCode keys its cache session per account, as Vis keys thread state.
#[test]
fn the_opencode_session_names_the_account() {
    let accounts = Rc::new(Accounts::default());
    accounts.spent.borrow_mut().insert("A/astra".into());
    let driver = driver_for(&accounts, "opencode-go");
    let _ = ready(driver.run(&call(), &Slot::silent()));
    assert_eq!(
        *accounts.sessions.borrow(),
        ["session@a", "session@b"],
        "{:?}",
        accounts.sent
    );
}

/// Step 5: a quota refusal that names the model blocks that model on the account, not the
/// account. The other models of the account still run, and the next turn sends nothing to
/// the blocked model.
#[test]
fn a_model_quota_blocks_only_that_model_of_the_account() {
    let accounts = Rc::new(Accounts::default());
    accounts
        .model_spent
        .borrow_mut()
        .extend(["A/astra".into(), "B/astra".into()]);
    let driver = driver_for(&accounts, "p");
    assert!(
        ready(driver.run(&call(), &Slot::silent())).is_ok(),
        "{:?}",
        accounts.sent
    );
    assert_eq!(*accounts.sent.borrow(), ["A/astra", "B/astra", "A/opus"]);
    assert!(driver.account_available("p", None));
    accounts.sent.borrow_mut().clear();
    assert!(ready(driver.run(&call(), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.borrow(), ["A/opus"]);
}

/// Project credentials with one primary account and no ids.
struct Project;
impl Credentials for Project {
    fn resolve<'a>(
        &'a self,
        _: &'a str,
        _: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>> {
        Box::pin(async {
            Ok(Resolved {
                credential: Some("A".into()),
                ..Resolved::default()
            })
        })
    }
}

/// Rule 6: one health map per project. A refusal that one turn's driver sees is seen by the
/// next turn's driver and by route choice, and not by another project.
#[test]
fn a_project_provider_shares_its_health_across_turns_of_the_project() {
    let accounts = Rc::new(Accounts::default());
    accounts.spent.borrow_mut().insert("A/astra".into());
    let time = Rc::new(Time::default());
    let base = ModelDriver::builder(
        Configured::default(),
        accounts.clone(),
        time.clone(),
        time,
        accounts.clone(),
    )
    .build();
    let defined = || {
        vec![Definition {
            id: "x".into(),
            project: true,
            base_url: Some("http://x.test/v1".into()),
            models: vec![Model::from_name("astra")],
            ..Definition::default()
        }]
    };
    let on_x = CallRequest {
        route: Some(Route {
            provider: "x".into(),
            model: "astra".into(),
        }),
        ..call()
    };
    let first = base.scoped("/work/one", defined(), Rc::new(Project));
    assert!(ready(first.run(&on_x, &Slot::silent())).is_err());
    assert_eq!(*accounts.sent.borrow(), ["A/astra"]);
    let next = base.scoped("/work/one", defined(), Rc::new(Project));
    assert!(!next.route_available("x"));
    assert_eq!(base.project_blocked("/work/one"), ["x"]);
    assert!(base.project_blocked("/work/two").is_empty());
    assert!(
        base.scoped("/work/two", defined(), Rc::new(Project))
            .route_available("x")
    );
}

struct NoTimeout;
impl TimerPort for NoTimeout {
    fn sleep_ms(&self, _: u64) -> LocalFuture<'_, ()> {
        Box::pin(std::future::pending())
    }
}

fn private_driver(accounts: &Rc<Accounts>) -> ModelDriver {
    ModelDriver::builder(
        driver_for(accounts, "p").config(),
        accounts.clone(),
        Rc::new(Time::default()),
        Rc::new(NoTimeout),
        accounts.clone(),
    )
    .build()
}

fn finish_private<T>(work: impl Future<Output = T>) -> T {
    let mut work = std::pin::pin!(work);
    for _ in 0..8 {
        if let Poll::Ready(result) = work
            .as_mut()
            .poll(&mut Context::from_waker(std::task::Waker::noop()))
        {
            return result;
        }
    }
    panic!("private call did not finish")
}

#[test]
fn private_request_never_delegates_images() {
    let accounts = Rc::new(Accounts::default());
    let driver = private_driver(&accounts);
    let mut config = driver.config();
    config.providers[0].models[0].vision = Some(false);
    config.providers[0].models[1].vision = Some(true);
    driver.configure(config);
    let mut request = call();
    request.route = Some(Route {
        provider: "p".into(),
        model: "astra".into(),
    });
    request
        .request_mut()
        .messages
        .push(vis_llm_providers::canonical::Message::new(
            Role::User,
            vec![
                Content::Image {
                    url: "data:image/png;base64,AA==".into(),
                    detail: None,
                }
                .into(),
            ],
        ));
    let revision = driver.fleet_revision();
    assert!(finish_private(driver.private_request(request.clone(), &revision)).is_none());
    assert!(accounts.sent.borrow().is_empty());
    request.route.as_mut().unwrap().model = "opus".into();
    assert!(finish_private(driver.private_request(request, &revision)).is_some());
    assert_eq!(*accounts.sent.borrow(), ["A/opus"]);
}

#[test]
fn private_request_never_uses_an_ungranted_model_or_caller_account() {
    let accounts = Rc::new(Accounts::default());
    let driver = private_driver(&accounts);
    let mut request = call();
    request.route = Some(Route {
        provider: "p".into(),
        model: "astra".into(),
    });
    request.turn_features = Some(
        serde_json::from_value(serde_json::json!({
            "pin_account":"b", "provider_fallback":true,
            "model_priority":[{"provider":"p","model":"opus"}]
        }))
        .unwrap(),
    );
    accounts
        .missing
        .borrow_mut()
        .extend(["A/astra".into(), "B/astra".into()]);
    let revision = driver.fleet_revision();
    let result = finish_private(driver.private_request(request.clone(), &revision));
    assert_eq!(*accounts.sent.borrow(), ["A/astra"]);
    assert!(result.is_none());
    accounts.missing.borrow_mut().clear();
    let reply = finish_private(driver.private_request(request.clone(), &revision)).unwrap();
    assert_eq!(reply.continuation, Default::default());
    assert_eq!(*accounts.sent.borrow(), ["A/astra", "A/astra"]);
    driver.configure(driver.config());
    assert!(finish_private(driver.private_request(request.clone(), &revision)).is_none());
    request.route.as_mut().unwrap().model = "unlisted".into();
    assert!(finish_private(driver.private_request(request, &driver.fleet_revision())).is_none());
    assert_eq!(accounts.sent.borrow().len(), 2);
}
