//! Account routing: rule 2 across the accounts of one provider.
use super::*;
use crate::Resolved;
use std::collections::VecDeque;
use std::sync::atomic::{AtomicU64, Ordering};
use vis_codec::lock::Lock;
use vis_engine::transcript::text_message;
use vis_llm_providers::{
    canonical::{Role, ToolDefinition},
    ports::{Abort, ByteStream, Header, HttpResponse, PortError},
};

#[derive(Default)]
struct Time(AtomicU64);
impl ClockPort for Time {
    fn wall_ms(&self) -> i64 {
        0
    }
    fn monotonic_ms(&self) -> u64 {
        self.0.load(Ordering::SeqCst)
    }
}
impl TimerPort for Time {
    fn sleep_ms(&self, _: u64) -> BoxFuture<'_, ()> {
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
    order: Lock<Vec<&'static str>>,
    spent: Lock<BTreeSet<String>>,
    missing: Lock<BTreeSet<String>>,
    /// `credential/model` pairs refused with a quota error that names the model.
    model_spent: Lock<BTreeSet<String>>,
    /// `credential/model` pairs whose connection drops before any answer.
    offline: Lock<BTreeSet<String>>,
    sent: Lock<Vec<String>>,
    sessions: Lock<Vec<String>>,
}
impl Default for Accounts {
    fn default() -> Self {
        Self {
            order: Lock::new(vec!["a", "b"]),
            spent: Lock::default(),
            missing: Lock::default(),
            model_spent: Lock::default(),
            offline: Lock::default(),
            sent: Lock::default(),
            sessions: Lock::default(),
        }
    }
}
impl HttpPort for Accounts {
    fn send(&self, request: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
        let token = request
            .headers
            .get(Header::Authorization)
            .map(|v| v.trim_start_matches("Bearer ").to_owned())
            .unwrap_or_default();
        let body: Value = serde_json::from_slice(&request.body).unwrap_or_default();
        let route = format!("{token}/{}", body["model"].as_str().unwrap_or_default());
        self.sent.lock().push(route.clone());
        if let Some(session) = request.headers.get(Header::OpencodeSession) {
            self.sessions.lock().push(session.to_owned());
        }
        if self.offline.lock().contains(&route) {
            return Box::pin(async { Err(PortError::Transport) });
        }
        let (status, body) = if self.spent.lock().contains(&route) {
            (
                402,
                br#"{"error":{"code":"insufficient_quota","message":"insufficient_quota"}}"#
                    .to_vec(),
            )
        } else if self.model_spent.lock().contains(&route) {
            (
                402,
                br#"{"error":{"code":"insufficient_quota","message":"Quota exceeded for model astra."}}"#
                    .to_vec(),
            )
        } else if self.missing.lock().contains(&route) {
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
                headers: Headers::from([(Header::ContentType, "application/json".into())]),
                chunks: Box::pin(Chunks(VecDeque::from([body]))),
                abort: Box::new(NoAbort),
            })
        })
    }
}
impl Credentials for Accounts {
    fn resolve<'a>(
        &'a self,
        id: &'a str,
        rejected: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        self.resolve_account(id, None, rejected)
    }
    fn accounts(&self, provider: &str) -> Vec<Account> {
        self.order
            .lock()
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
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        let primary = self.order.lock()[0];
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
    let accounts = Arc::new(Accounts::default());
    accounts.spent.lock().insert("A/astra".into());
    let time = Arc::new(Time::default());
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
    assert_eq!(*accounts.sent.lock(), ["A/astra", "B/astra"]);
    // The reply names the account it ran on, so the turn row keeps it.
    let Ok(reply) = reply else {
        panic!("account b serves astra");
    };
    assert_eq!(reply.continuation.account.as_deref(), Some("b"));

    // The primary's quota is spent; the next turn goes straight to account b.
    accounts.sent.lock().clear();
    assert!(
        ready(driver.run(&call(), &slot)).is_ok(),
        "account b serves astra again: {:?}",
        accounts.sent
    );
    assert_eq!(*accounts.sent.lock(), ["B/astra"]);

    // Quota blocks a whole account until its reset; with both spent, nothing is sent again.
    accounts.sent.lock().clear();
    accounts.spent.lock().insert("B/astra".into());
    assert!(ready(driver.run(&call(), &slot)).is_err());
    assert_eq!(*accounts.sent.lock(), ["B/astra"]);
}

/// Rule 2 with a refusal of one model: `astra@A -> astra@B -> opus@A`.
#[test]
fn a_refused_model_is_tried_on_every_account_before_the_next_model() {
    let accounts = Arc::new(Accounts::default());
    accounts
        .missing
        .lock()
        .extend(["A/astra".into(), "B/astra".into()]);
    let time = Arc::new(Time::default());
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
    assert_eq!(*accounts.sent.lock(), ["A/astra", "B/astra", "A/opus"]);
}

/// A project overlay keeps the machine accounts of the providers it does not define.
#[test]
fn a_scoped_driver_keeps_the_machine_accounts() {
    let accounts = Arc::new(Accounts::default());
    accounts.spent.lock().insert("A/astra".into());
    let time = Arc::new(Time::default());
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
    .scoped("project", Vec::new(), Arc::new(Accounts::default()));
    assert_eq!(driver.fleet()[0].accounts, ["b"]);
    assert!(ready(driver.run(&call(), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.lock(), ["A/astra", "B/astra"]);
}

#[test]
fn thread_state_of_a_fallback_account_has_its_own_key() {
    assert_eq!(thread_key("s", None), "s");
    assert_eq!(thread_key("s", Some("b")), "s@b");
    assert_eq!(thread_key("", Some("b")), "");
    let accounts = Arc::new(Accounts::default());
    let time = Arc::new(Time::default());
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

fn driver_for(accounts: &Arc<Accounts>, id: &str) -> ModelDriver {
    let time = Arc::new(Time::default());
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
    let accounts = Arc::new(Accounts::default());
    let driver = driver_for(&accounts, "p");
    let read = || {
        let models = driver.fleet().remove(0).models;
        let names = models.iter().map(|model| model.name.clone());
        names.collect::<Vec<_>>()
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
    let mut config = Arc::unwrap_or_clone(driver.config());
    config.providers[0].models.truncate(1);
    driver.configure(config);
    assert_eq!(names(), ["astra"]);
}

/// A new account order does not hand the old primary's quota block to the new primary.
#[test]
fn health_follows_the_account_when_the_order_changes() {
    let accounts = Arc::new(Accounts::default());
    accounts.spent.lock().insert("A/astra".into());
    let driver = driver_for(&accounts, "p");
    assert!(ready(driver.run(&call(), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.lock(), ["A/astra", "B/astra"]);

    // The person makes b the primary; a keeps its block.
    *accounts.order.lock() = vec!["b", "a"];
    accounts.sent.lock().clear();
    assert!(ready(driver.run(&call(), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.lock(), ["B/astra"]);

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
    let accounts = Arc::new(Accounts::default());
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
    assert_eq!(*accounts.sent.lock(), ["B/astra"]);
    accounts.sent.lock().clear();
    let primary = driver.account_id("p", None).unwrap();
    let reply = ready(driver.run(&pinned(&primary), &Slot::silent()));
    assert_eq!(*accounts.sent.lock(), ["A/astra"]);
    assert!(reply.is_ok_and(|reply| reply.continuation.account.is_none()));
}

/// An entry of the priority list that names an account runs on no other one; the primary's id
/// means the primary. An entry without an account runs on each account of the provider.
#[test]
fn a_priority_entry_with_an_account_never_runs_on_another() {
    let entry = |model: &str, account: Option<&str>| {
        let mut entry = serde_json::json!({"provider":"p","model":model});
        if let Some(account) = account {
            entry["account"] = account.into();
        }
        entry
    };
    for (account, sent) in [
        (Some("b"), vec!["B/astra", "A/opus"]),
        (Some("a"), vec!["A/astra", "B/opus"]),
        (None, vec!["A/astra", "B/astra"]),
    ] {
        let accounts = Arc::new(Accounts::default());
        let spent = sent[0].to_owned();
        accounts.spent.lock().insert(spent);
        let driver = driver_for(&accounts, "p");
        let list = serde_json::json!([entry("astra", account), entry("opus", None)]);
        let call = CallRequest {
            route: Some(Route {
                provider: "p".into(),
                model: "astra".into(),
            }),
            turn_features: serde_json::from_value(serde_json::json!({"model_priority": list})).ok(),
            ..call()
        };
        assert!(ready(driver.run(&call, &Slot::silent())).is_ok());
        assert_eq!(*accounts.sent.lock(), sent, "{account:?}");
    }
}

/// A call that the person's chosen model answers, with a tool as each turn has.
fn chosen(provider: &str, model: &str) -> CallRequest {
    let mut call = CallRequest {
        route: Some(Route {
            provider: provider.into(),
            model: model.into(),
        }),
        turn_features: serde_json::from_value(serde_json::json!({"is_model_chosen": true})).ok(),
        ..call()
    };
    call.request_mut().tools = vec![ToolDefinition {
        name: "py3".into(),
        description: None,
        schema: serde_json::json!({"type":"object"}),
    }]
    .into();
    call
}

/// A chosen model that no turn can run gives an error that names it. No other model answers.
#[test]
fn a_chosen_model_that_does_not_exist_is_refused_before_a_request() {
    let accounts = Arc::new(Accounts::default());
    let driver = driver_for(&accounts, "p");
    let mut config = Arc::unwrap_or_clone(driver.config());
    config.providers.extend(
        ["anthropic-coding-plan", "opencode-go"].map(|id| Definition {
            id: id.into(),
            ..Definition::default()
        }),
    );
    driver.configure(config);
    driver.live_models("opencode-go", vec![Model::from_name("new-model")]);
    for (provider, model, why) in [
        (
            "anthropic-coding-plan",
            "no-such-model",
            "anthropic-coding-plan does not offer the model no-such-model.",
        ),
        (
            "opencode-go",
            "no-such-model",
            "opencode-go does not offer the model no-such-model.",
        ),
        (
            "removed",
            "astra",
            "The provider removed is not configured on this gateway.",
        ),
    ] {
        let Err(failed) = ready(driver.run(&chosen(provider, model), &Slot::silent())) else {
            panic!(
                "another model answered for {provider}/{model}: {:?}",
                accounts.sent
            );
        };
        assert_eq!(failed.failure.message, why);
        assert_eq!(failed.class.category, Category::ModelUnavailable);
    }
    assert!(accounts.sent.lock().is_empty(), "{:?}", accounts.sent);
}

/// The provider lists the model but says nothing about its tools: the model itself answers.
#[test]
fn a_chosen_model_with_unknown_abilities_runs() {
    let accounts = Arc::new(Accounts::default());
    let driver = driver_for(&accounts, "opencode-go");
    driver.live_models("opencode-go", vec![Model::from_name("new-model")]);
    let reply = ready(driver.run(&chosen("opencode-go", "new-model"), &Slot::silent()));
    assert!(reply.is_ok());
    assert_eq!(*accounts.sent.lock(), ["A/new-model"]);
}

/// "This model does not exist" is an answer, not an outage. Quota is an outage.
#[test]
fn a_chosen_model_gives_way_to_another_model_only_in_an_outage() {
    let accounts = Arc::new(Accounts::default());
    let gone = ["A/astra".to_owned(), "B/astra".to_owned()];
    accounts.missing.lock().extend(gone.clone());
    let driver = driver_for(&accounts, "p");
    let Err(failed) = ready(driver.run(&chosen("p", "astra"), &Slot::silent())) else {
        panic!("another model answered: {:?}", accounts.sent);
    };
    assert_eq!(failed.class.category, Category::ModelUnavailable);
    assert_eq!(*accounts.sent.lock(), gone);

    accounts.missing.lock().clear();
    accounts.sent.lock().clear();
    accounts.model_spent.lock().extend(gone);
    assert!(ready(driver.run(&chosen("p", "astra"), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.lock(), ["A/astra", "B/astra", "A/opus"]);
}

/// A lost network says nothing about the model: the same route retries, then the call fails
/// with the network error. It does not cool the route, so later calls do not switch either.
#[test]
fn a_lost_network_never_moves_to_another_route() {
    let accounts = Arc::new(Accounts::default());
    accounts.offline.lock().insert("A/astra".into());
    let driver = driver_for(&accounts, "p");
    for _ in 0..8 {
        let Err(failed) = ready(driver.run(&chosen("p", "astra"), &Slot::silent())) else {
            panic!("another route answered: {:?}", accounts.sent);
        };
        assert_eq!(failed.class.category, Category::TransportDrop);
    }
    let sent = core::mem::take(&mut *accounts.sent.lock());
    assert!(sent.len() > 8, "each call retries: {sent:?}");
    assert!(sent.iter().all(|route| route == "A/astra"), "{sent:?}");

    accounts.offline.lock().clear();
    assert!(ready(driver.run(&chosen("p", "astra"), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.lock(), ["A/astra"]);
}

/// The error of a fallback does not hide why the call left the chosen model.
#[test]
fn a_failed_fallback_keeps_the_first_error_and_its_route() {
    for fallback in ["missing", "offline"] {
        let accounts = Arc::new(Accounts::default());
        accounts
            .model_spent
            .lock()
            .extend(["A/astra".into(), "B/astra".into()]);
        let refused = if fallback == "missing" {
            &accounts.missing
        } else {
            &accounts.offline
        };
        refused.lock().extend(["A/opus".into(), "B/opus".into()]);
        let driver = driver_for(&accounts, "p");
        let Err(failed) = ready(driver.run(&chosen("p", "astra"), &Slot::silent())) else {
            panic!("no route can answer: {:?}", accounts.sent);
        };
        assert!(accounts.sent.lock().contains(&"A/opus".to_owned()));
        let failure = failed.into_failure();
        assert_eq!(
            failure.classification.category,
            Category::QuotaExhausted,
            "{fallback}"
        );
        assert_eq!(
            failure.recovery.served,
            Some(Route {
                provider: "p".into(),
                model: "astra".into(),
            })
        );
    }
}

/// OpenCode keys its cache session per account, as Vis keys thread state.
#[test]
fn the_opencode_session_names_the_account() {
    let accounts = Arc::new(Accounts::default());
    accounts.spent.lock().insert("A/astra".into());
    let driver = driver_for(&accounts, "opencode-go");
    let _ = ready(driver.run(&call(), &Slot::silent()));
    assert_eq!(
        *accounts.sessions.lock(),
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
    let accounts = Arc::new(Accounts::default());
    accounts
        .model_spent
        .lock()
        .extend(["A/astra".into(), "B/astra".into()]);
    let driver = driver_for(&accounts, "p");
    assert!(
        ready(driver.run(&call(), &Slot::silent())).is_ok(),
        "{:?}",
        accounts.sent
    );
    assert_eq!(*accounts.sent.lock(), ["A/astra", "B/astra", "A/opus"]);
    assert!(driver.account_available("p", None));
    accounts.sent.lock().clear();
    assert!(ready(driver.run(&call(), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.lock(), ["A/opus"]);
}

/// Project credentials with one primary account and no ids.
struct Project;
impl Credentials for Project {
    fn resolve<'a>(
        &'a self,
        _: &'a str,
        _: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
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
    let accounts = Arc::new(Accounts::default());
    accounts.spent.lock().insert("A/astra".into());
    let time = Arc::new(Time::default());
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
    let first = base.scoped("/work/one", defined(), Arc::new(Project));
    assert!(ready(first.run(&on_x, &Slot::silent())).is_err());
    assert_eq!(*accounts.sent.lock(), ["A/astra"]);
    let next = base.scoped("/work/one", defined(), Arc::new(Project));
    assert!(!next.route_available("x"));
    assert_eq!(base.project_blocked("/work/one"), ["x"]);
    assert!(base.project_blocked("/work/two").is_empty());
    assert!(
        base.scoped("/work/two", defined(), Arc::new(Project))
            .route_available("x")
    );
}

/// A new configuration can come between the rows and their accounts.
#[test]
fn a_new_order_of_the_providers_never_moves_their_accounts() {
    let accounts = Arc::new(Accounts::default());
    let time = Arc::new(Time::default());
    let def = |id: &str, project| Definition {
        id: id.into(),
        project,
        ..Definition::default()
    };
    let configs = [["p", "project"], ["project", "p"]].map(|ids| Configured {
        providers: ids.map(|id| def(id, id == "project")).into(),
        ..Configured::default()
    });
    let driver = ModelDriver::builder(
        configs[0].clone(),
        accounts.clone(),
        time.clone(),
        time,
        accounts,
    )
    .build();
    std::thread::scope(|scope| {
        let change = scope.spawn(|| {
            for _ in 0..2000 {
                configs
                    .iter()
                    .for_each(|next| driver.configure(next.clone()));
            }
        });
        while !change.is_finished() {
            for row in driver.fleet() {
                assert_eq!(row.accounts.is_empty(), row.id == "project", "{}", row.id);
            }
        }
    });
}
