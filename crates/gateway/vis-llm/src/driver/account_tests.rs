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

/// Two accounts of provider `p`: the primary signs with `A`, account `b` with `B`.
/// `spent` lists the `credential/model` pairs whose quota is gone.
#[derive(Default)]
struct Accounts {
    spent: RefCell<BTreeSet<String>>,
    missing: RefCell<BTreeSet<String>>,
    sent: RefCell<Vec<String>>,
}
impl HttpPort for Accounts {
    fn send(&self, request: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        let token = request
            .headers
            .iter()
            .find(|(k, _)| k.eq_ignore_ascii_case("authorization"))
            .map(|(_, v)| v.trim_start_matches("Bearer ").to_owned())
            .unwrap_or_default();
        let body: Value = serde_json::from_slice(&request.body).unwrap_or_default();
        let route = format!("{token}/{}", body["model"].as_str().unwrap_or_default());
        self.sent.borrow_mut().push(route.clone());
        let (status, body) = if self.spent.borrow().contains(&route) {
            (
                402,
                br#"{"error":{"code":"insufficient_quota","message":"insufficient_quota"}}"#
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
    fn resolve<'a>(
        &'a self,
        id: &'a str,
        rejected: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>> {
        self.resolve_account(id, None, rejected)
    }
    fn accounts(&self, provider: &str) -> Vec<Account> {
        ["a", "b"]
            .into_iter()
            .map(|id| Account {
                id: id.into(),
                provider: provider.into(),
                label: id.into(),
                provider_account: None,
                is_primary: id == "a",
            })
            .collect()
    }
    fn resolve_account<'a>(
        &'a self,
        _: &'a str,
        account: Option<&'a str>,
        _: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved, CredentialError>> {
        let credential = match account {
            None => "A",
            Some(_) => "B",
        };
        Box::pin(async move {
            Ok(Resolved {
                credential: Some(credential.into()),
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
    assert!(
        ready(driver.run(&call(), &slot)).is_ok(),
        "account b serves astra: {:?}",
        accounts.sent
    );
    assert_eq!(*accounts.sent.borrow(), ["A/astra", "B/astra"]);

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
    .scoped(Vec::new(), Rc::new(Accounts::default()));
    assert_eq!(driver.fleet()[0].accounts, ["b"]);
    assert!(ready(driver.run(&call(), &Slot::silent())).is_ok());
    assert_eq!(*accounts.sent.borrow(), ["A/astra", "B/astra"]);
}

#[test]
fn thread_state_of_a_fallback_account_has_its_own_key() {
    assert_eq!(thread_key("s", None), "s");
    assert_eq!(thread_key("s", Some("b")), "s@b");
    assert_eq!(thread_key("", Some("b")), "");
}
