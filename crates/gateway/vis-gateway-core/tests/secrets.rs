use serde_json::{Value, json};
use std::sync::{
    Arc,
    atomic::{AtomicBool, Ordering},
};
use vis_codec::lock::Lock;
use vis_gateway_core::{
    Body, Config, Gateway, Ports, Request, Response,
    ports::Readiness,
    secrets::{Origin, SecretRow, Source},
    services::{ApiFuture, Events, Services},
    store::{Session, SessionFacts, Store, StoreFuture},
    testing::{CountedIds, InlineSpawner, ManualClock, race, ready},
};

const SID: &str = "00000000-0000-4000-8000-000000000055";
const OTHER: &str = "00000000-0000-4000-8000-000000000066";
const GONE: &str = "00000000-0000-4000-8000-000000000077";

/// The store side: the rows a session saved, kept in memory.
#[derive(Default)]
struct Host {
    rows: Lock<Vec<SecretRow>>,
}

impl Store for Host {
    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            Ok((id == SID).then(|| SessionFacts {
                session: Session {
                    id,
                    kind: "vis".into(),
                    channel: "desktop".into(),
                    runtime_id: "none".into(),
                    external_id: None,
                    title: None,
                    goal: None,
                    model: None,
                    version: 0,
                    created_at: 0,
                    owner_id: None,
                    project_id: None,
                    project_position: 0,
                    space_ids: Vec::new(),
                    favorite_rank: None,
                    archived_at: None,
                    origin: None,
                    imported_from: None,
                    provider: None,
                    project_name: None,
                    model_pref: None,
                    forked_from: None,
                },
                root: None,
                last_activity_ms: 0,
                answer_count: 0,
                turn_count: 0,
                is_claimed: false,
                was_failed: false,
                was_interrupted: false,
                team: vis_contract::agents::TeamCounts::default(),
            }))
        })
    }

    fn secret_rows(&self, session: String) -> StoreFuture<'_, Vec<SecretRow>> {
        Box::pin(async move {
            Ok(self
                .rows
                .lock()
                .iter()
                .filter(|row| row.session.as_deref().is_none_or(|id| id == session))
                .cloned()
                .collect())
        })
    }

    fn secret_put(&self, row: SecretRow) -> StoreFuture<'_, ()> {
        let mut rows = self.rows.lock();
        rows.retain(|have| have.session != row.session || have.name != row.name);
        rows.push(row);
        Box::pin(async { Ok(()) })
    }

    fn secret_delete(&self, session: Option<String>, name: String) -> StoreFuture<'_, bool> {
        let mut rows = self.rows.lock();
        let before = rows.len();
        rows.retain(|row| row.session != session || row.name != name);
        let gone = rows.len() != before;
        Box::pin(async move { Ok(gone) })
    }
}

fn build(host: &Arc<Host>) -> Gateway {
    Gateway::with_services(
        Config {
            token: "test-token".into(),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: host.clone(),
            ..Services::default()
        },
    )
}

fn request(method: &str, path: &str, body: Option<Value>) -> Request {
    let mut request = Request::new(method, path);
    if let Some(body) = body {
        request = request.with_body(body.to_string().into_bytes());
    }
    request.headers.insert("x-vis-protocol", "26");
    request
}

/// Calls `path` and answers its status and JSON body.
fn call(gateway: &Gateway, method: &str, path: &str, body: Option<Value>) -> (u16, Value) {
    let answer: Response = ready(gateway.handle(request(method, path, body)));
    let bytes = match answer.body {
        Body::Bytes(bytes) => bytes,
        other => panic!("expected bytes, got {other:?}"),
    };
    (
        answer.status,
        serde_json::from_slice(&bytes).unwrap_or(Value::Null),
    )
}

fn secrets_route(name: &str) -> String {
    format!("/v1/sessions/{SID}/secrets/{name}")
}

#[test]
fn a_stored_secret_is_listed_without_its_value() {
    let host = Arc::new(Host::default());
    let first = build(&host);
    let (status, info) = call(
        &first,
        "PUT",
        &secrets_route("API_TOKEN"),
        Some(json!({"value":"s3cret-token-value"})),
    );
    assert_eq!(status, 200, "{info}");
    assert_eq!(info["name"], "API_TOKEN");
    assert_eq!(info["kind"], "secret");
    assert_eq!(info["source"], "user");
    assert!(!info.to_string().contains("s3cret-token-value"));
    let listed = call(&first, "GET", &format!("/v1/sessions/{SID}/secrets"), None);
    assert_eq!(listed.0, 200, "{}", listed.1);
    assert!(!listed.1.to_string().contains("s3cret-token-value"));
    let secrets = listed.1["secrets"].as_array().expect("secrets list");
    assert_eq!(secrets.len(), 1);
    assert_eq!(secrets[0]["name"], "API_TOKEN");
    vis_testkit::assert_schema("gateway", "secret_list", &listed.1);
    // The store keeps the value; only answers leave it out.
    assert_eq!(host.rows.lock()[0].value, "s3cret-token-value");
}

#[test]
fn a_global_secret_reaches_another_session_and_can_be_dropped() {
    let host = Arc::new(Host::default());
    let first = build(&host);
    let (status, info) = call(
        &first,
        "PUT",
        &secrets_route("DATABASE_URL"),
        Some(json!({"value":"postgres://user:pw@db/app","scope":"global","hosts":["db"]})),
    );
    assert_eq!(status, 200, "{info}");
    // Another gateway over the same store sees the global row: it came from the store.
    let fresh = build(&host);
    let listed = call(&fresh, "GET", &format!("/v1/sessions/{SID}/secrets"), None);
    assert_eq!(listed.0, 200, "{}", listed.1);
    assert_eq!(listed.1["secrets"][0]["name"], "DATABASE_URL");
    let dropped = call(&fresh, "DELETE", &secrets_route("DATABASE_URL"), None);
    assert_eq!(dropped.0, 200, "{}", dropped.1);
    assert_eq!(dropped.1, json!(true));
    let again = call(&fresh, "DELETE", &secrets_route("DATABASE_URL"), None);
    assert_eq!(again.1, json!(false));
    assert!(host.rows.lock().is_empty());
}

#[test]
fn bad_requests_are_refused() {
    let host = Arc::new(Host::default());
    let first = build(&host);
    let missing = call(
        &first,
        "GET",
        &format!("/v1/sessions/{OTHER}/secrets"),
        None,
    );
    assert_eq!(missing.0, 404);
    let empty = call(
        &first,
        "PUT",
        &secrets_route("API_TOKEN"),
        Some(json!({"value":""})),
    );
    assert_eq!(empty.0, 400);
    let scope = call(
        &first,
        "PUT",
        &secrets_route("API_TOKEN"),
        Some(json!({"value":"v","scope":"everywhere"})),
    );
    assert_eq!(scope.0, 400);
    let hosts = call(
        &first,
        "PUT",
        &secrets_route("API_TOKEN"),
        Some(json!({"value":"v","hosts":[""]})),
    );
    assert_eq!(hosts.0, 400);
}

/// A jailed session with one stored secret.
struct Jailed;

impl Store for Jailed {
    fn session_get(&self, _: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async { Ok(None) })
    }

    fn secret_jail(&self, _: String) -> StoreFuture<'_, bool> {
        Box::pin(async { Ok(true) })
    }

    fn secret_rows(&self, session: String) -> StoreFuture<'_, Vec<SecretRow>> {
        Box::pin(async move {
            Ok(vec![SecretRow {
                session: Some(session),
                name: "DB_PASSWORD".into(),
                kind: "password".into(),
                source: Source::User,
                value: "hunter2-long-value".into(),
                hosts: None,
                created_at: 1,
            }])
        })
    }
}

#[test]
fn a_reset_never_lets_a_secret_through() {
    race(
        || {
            Gateway::with_services(
                Config::default(),
                Ports {
                    clock: Arc::new(ManualClock::new(1)),
                    random: Arc::new(CountedIds::default()),
                    spawner: Arc::new(InlineSpawner),
                },
                Readiness::Ready,
                Services {
                    store: Arc::new(Jailed),
                    ..Services::default()
                },
            )
        },
        |gw| {
            let masked = ready(gw.secrets_mask(SID, "pw hunter2-long-value", Origin::Tool));
            assert_eq!(masked.unwrap(), "pw [secret:DB_PASSWORD]");
        },
        |gw| gw.secrets().lock().reset(),
        |_| (),
    );
}

type Act = Box<dyn FnOnce() + Send>;

/// A store where another thread acts during the next read of rows or the next write.
#[derive(Default)]
struct Shared {
    host: Host,
    is_jailed: AtomicBool,
    is_member: AtomicBool,
    act: Lock<Option<Act>>,
}

impl Shared {
    fn next(&self, act: impl FnOnce() + Send + 'static) {
        self.act.set(Some(Box::new(act)));
    }

    fn act(&self) {
        if let Some(act) = self.act.take() {
            act();
        }
    }
}

impl Store for Shared {
    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            let known = id == SID || id == OTHER;
            let mut facts = self.host.session_get(SID.into()).await?;
            if let Some(facts) = &mut facts {
                facts.session.id = id;
                if self.is_member.load(Ordering::SeqCst) {
                    facts.session.owner_id = Some("bob".into());
                }
            }
            Ok(facts.filter(|_| known))
        })
    }

    fn secret_jail(&self, _: String) -> StoreFuture<'_, bool> {
        let is_jailed = self.is_jailed.load(Ordering::SeqCst);
        Box::pin(async move { Ok(is_jailed) })
    }

    fn secret_rows(&self, session: String) -> StoreFuture<'_, Vec<SecretRow>> {
        Box::pin(async move {
            let rows = self.host.secret_rows(session).await?;
            self.act();
            Ok(rows)
        })
    }

    fn secret_put(&self, row: SecretRow) -> StoreFuture<'_, ()> {
        self.act();
        self.host.secret_put(row)
    }

    fn secret_delete(&self, session: Option<String>, name: String) -> StoreFuture<'_, bool> {
        self.act();
        self.host.secret_delete(session, name)
    }
}

/// Keeps the kinds of the events that take their number from the sequencer.
#[derive(Default)]
struct Sequencer {
    hub: vis_events::Hub,
    kinds: Lock<Vec<vis_events::Kind>>,
}

impl Events for Sequencer {
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }

    fn publish_view<'a>(
        &'a self,
        _: Option<&'a str>,
        _: u64,
        event: vis_events::Payload,
        _: bool,
    ) -> ApiFuture<'a, ()> {
        self.kinds.lock().push(event.kind());
        Box::pin(async { Ok(()) })
    }
}

fn shared() -> (Arc<Shared>, Arc<Sequencer>, Arc<Gateway>) {
    let store = Arc::new(Shared::default());
    let events = Arc::new(Sequencer::default());
    let gateway = Gateway::with_services(
        Config {
            token: "test-token".into(),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            events: events.clone(),
            ..Services::default()
        },
    );
    (store, events, Arc::new(gateway))
}

fn put(gateway: &Gateway, value: &str, scope: &str) {
    let body = json!({"value":value,"scope":scope});
    let (status, info) = call(gateway, "PUT", &secrets_route("TOKEN"), Some(body));
    assert_eq!(status, 200, "{info}");
}

fn value(gateway: &Gateway, session: &str) -> Option<String> {
    let read = gateway.with_secrets(session, |secrets| {
        secrets.value(session, "TOKEN").map(str::to_owned)
    });
    ready(read).unwrap()
}

/// A settings read on another thread, and a tool call that needs the secrets at once.
fn reset_and_read(gateway: &Arc<Gateway>) -> impl FnOnce() + Send + 'static {
    let gateway = gateway.clone();
    move || {
        gateway.secrets().lock().reset();
        ready(gateway.secrets_load(SID)).unwrap();
    }
}

#[test]
fn a_member_session_is_jailed_whatever_the_setting_says() {
    for is_member in [false, true] {
        let (store, _, gateway) = shared();
        store.is_member.store(is_member, Ordering::SeqCst);
        ready(gateway.secrets_load(SID)).unwrap();
        assert_eq!(gateway.secrets().lock().is_jailed(SID), is_member);
    }
}

#[test]
fn a_change_during_the_load_is_not_lost() {
    let (store, _, gateway) = shared();
    let other = gateway.clone();
    store.next(move || put(&other, "new-global-value", "global"));
    assert_eq!(
        value(&gateway, OTHER).as_deref(),
        Some("new-global-value"),
        "a secret for every session, stored while this one loads"
    );
    assert_eq!(value(&gateway, GONE), None, "an unknown session");

    let (store, _, gateway) = shared();
    put(&gateway, "hunter2-long-value", "session");
    gateway.secrets().lock().reset();
    let (jail, other) = (store.clone(), gateway.clone());
    store.next(move || {
        jail.is_jailed.store(true, Ordering::SeqCst);
        other.secrets().lock().reset();
    });
    let masked = ready(gateway.secrets_mask(SID, "pw hunter2-long-value", Origin::Tool));
    assert_eq!(masked.unwrap(), "pw [secret:TOKEN]");
}

#[test]
fn a_reset_during_the_write_keeps_the_new_state() {
    let (store, _, gateway) = shared();
    put(&gateway, "old-value", "session");
    store.next(reset_and_read(&gateway));
    put(&gateway, "new-value", "session");
    assert_eq!(value(&gateway, SID).as_deref(), Some("new-value"));

    store.next(reset_and_read(&gateway));
    let gone = call(&gateway, "DELETE", &secrets_route("TOKEN"), None);
    assert_eq!(gone, (200, json!(true)));
    assert_eq!(value(&gateway, SID), None);
}

// The hub refuses a number that is not higher than the last one. A notice that took its number
// beside the sequencer made an event of the running turn fail.
#[test]
fn a_found_secret_is_stored_and_its_notice_takes_a_number_from_the_sequencer() {
    let (store, events, gateway) = shared();
    let found = SecretRow {
        session: Some(SID.into()),
        name: "TOKEN".into(),
        kind: "password".into(),
        source: Source::Detected,
        value: "found-value".into(),
        hosts: None,
        created_at: 1,
    };
    store.next(reset_and_read(&gateway));
    ready(gateway.secrets_announce(SID, vec![found], Origin::Tool)).unwrap();
    assert_eq!(value(&gateway, SID).as_deref(), Some("found-value"));
    assert_eq!(*events.kinds.lock(), [vis_events::Kind::SecretsStored]);
}
