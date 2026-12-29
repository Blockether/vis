use serde_json::{Value, json};
use std::sync::{
    Arc,
    atomic::{AtomicBool, Ordering},
};
use vis_codec::lock::Lock;
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request, Response,
    ports::Readiness,
    secrets::{Origin, SecretRow, Source},
    services::{ApiFuture, Events, Services},
    store::{SessionFacts, SessionRecord, Store, StoreError, StoreFuture},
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
    fn secret_jail(&self, _: String) -> StoreFuture<'_, bool> {
        Box::pin(async { Ok(false) })
    }

    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            Ok((id == SID).then(|| SessionFacts {
                session: SessionRecord {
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
                project_epoch: 0,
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
    request.headers.insert(Header::Protocol, "26");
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
    assert_eq!(dropped.1, json!({"value":true}));
    let again = call(&fresh, "DELETE", &secrets_route("DATABASE_URL"), None);
    assert_eq!(again.1, json!({"value":false}));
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
    /// Only the read of the jail setting fails.
    is_jail_down: AtomicBool,
    /// Every read and write of secrets fails.
    is_down: AtomicBool,
    /// A write changes the rows and never answers.
    is_stuck: AtomicBool,
    act: Lock<Option<Act>>,
}

impl Shared {
    fn up(&self) -> Result<(), StoreError> {
        let is_down = self.is_down.load(Ordering::SeqCst);
        if is_down {
            Err(StoreError::Failed)
        } else {
            Ok(())
        }
    }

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
        let is_down = self.is_jail_down.load(Ordering::SeqCst);
        Box::pin(async move {
            self.up()?;
            if is_down {
                Err(StoreError::Failed)
            } else {
                Ok(is_jailed)
            }
        })
    }

    fn secret_rows(&self, session: String) -> StoreFuture<'_, Vec<SecretRow>> {
        Box::pin(async move {
            self.up()?;
            let rows = self.host.secret_rows(session).await?;
            self.act();
            Ok(rows)
        })
    }

    fn secret_put(&self, row: SecretRow) -> StoreFuture<'_, ()> {
        Box::pin(async move {
            self.act();
            self.up()?;
            self.host.secret_put(row).await?;
            if self.is_stuck.load(Ordering::SeqCst) {
                std::future::pending::<()>().await;
            }
            Ok(())
        })
    }

    fn secret_delete(&self, session: Option<String>, name: String) -> StoreFuture<'_, bool> {
        Box::pin(async move {
            self.act();
            self.up()?;
            self.host.secret_delete(session, name).await
        })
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
    assert_eq!(gone, (200, json!({"value":true})));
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

fn masked(gateway: &Gateway, text: &str) -> String {
    ready(gateway.secrets_mask(SID, text, Origin::Tool)).unwrap()
}

/// A jailed session of the owner with TOKEN = old-long-value.
fn jailed() -> (Arc<Shared>, Arc<Gateway>) {
    let (store, _, gateway) = shared();
    store.is_jailed.store(true, Ordering::SeqCst);
    put(&gateway, "old-long-value", "session");
    // Only the store knows the value, as after a restart.
    gateway.secrets().lock().unload(SID);
    // The read is over, so a hook or an error of a test meets the write.
    value(&gateway, SID);
    (store, gateway)
}

#[test]
fn a_failed_change_uncovers_no_value() {
    let (store, gateway) = jailed();
    store.is_down.store(true, Ordering::SeqCst);
    let body = json!({"value": "new-long-value"});
    let (status, _) = call(&gateway, "PUT", &secrets_route("TOKEN"), Some(body));
    assert!(status >= 500, "{status}");
    let text = masked(&gateway, "old-long-value new-long-value");
    assert!(!text.contains("long-value"), "{text}");
    // The stored value is still the one in use.
    assert_eq!(value(&gateway, SID).as_deref(), Some("old-long-value"));
    let (status, _) = call(&gateway, "DELETE", &secrets_route("TOKEN"), None);
    assert!(status >= 500, "{status}");
    assert_eq!(masked(&gateway, "old-long-value"), "[secret:TOKEN]");
}

#[test]
fn a_new_value_is_hidden_while_the_store_writes_it() {
    let (store, gateway) = jailed();
    let other = gateway.clone();
    store.next(move || {
        let text = masked(&other, "old-long-value new-long-value");
        assert!(!text.contains("long-value"), "{text}");
    });
    put(&gateway, "new-long-value", "session");
    assert_eq!(masked(&gateway, "new-long-value"), "[secret:TOKEN]");
}

#[test]
fn a_value_on_its_way_to_the_store_stays_hidden_after_a_new_read() {
    let (store, gateway) = jailed();
    let before = gateway.secrets().lock().revision();
    let other = gateway.clone();
    let seen = Arc::new(AtomicBool::new(false));
    let was_seen = seen.clone();
    store.next(move || {
        // A request that was masked before this change must be masked again.
        assert_ne!(other.secrets().lock().revision(), before);
        was_seen.store(true, Ordering::SeqCst);
    });
    put(&gateway, "first-long-value", "session");
    assert!(seen.load(Ordering::SeqCst));

    // The store can hold the value although it reported an error.
    store.is_down.store(true, Ordering::SeqCst);
    let body = json!({"value": "lost-long-value"});
    let (status, _) = call(&gateway, "PUT", &secrets_route("TOKEN"), Some(body));
    assert!(status >= 500, "{status}");
    store.is_down.store(false, Ordering::SeqCst);
    gateway.secrets().lock().reset();
    let text = masked(&gateway, "first-long-value lost-long-value");
    assert_eq!(text, "[secret:TOKEN] [secret hidden]");
}

#[test]
fn two_changes_of_one_secret_never_mix() {
    let (store, gateway) = jailed();
    // Only the stored rows count now. The read must not take the hook of the write.
    gateway.secrets().lock().reset();
    value(&gateway, SID);
    let other = gateway.clone();
    store.next(move || {
        let gone = call(&other, "DELETE", &secrets_route("TOKEN"), None);
        assert_eq!(gone.0, 409);
    });
    put(&gateway, "new-long-value", "session");
    assert_eq!(value(&gateway, SID).as_deref(), Some("new-long-value"));
    // The value that was replaced can still be in the output of a tool.
    assert_eq!(masked(&gateway, "old-long-value"), "[secret hidden]");
    let gone = call(&gateway, "DELETE", &secrets_route("TOKEN"), None);
    assert_eq!(gone, (200, json!({"value":true})));
}

#[test]
fn a_replaced_value_stays_hidden_after_a_new_read() {
    // The reset comes during the write or after it.
    for is_late in [false, true] {
        let (store, gateway) = jailed();
        let other = gateway.clone();
        if !is_late {
            store.next(move || other.secrets().lock().reset());
        }
        put(&gateway, "new-long-value", "session");
        if is_late {
            gateway.secrets().lock().reset();
        }
        let text = masked(&gateway, "old-long-value new-long-value");
        assert_eq!(text, "[secret hidden] [secret:TOKEN]", "{is_late}");
    }
}

#[test]
fn masking_that_goes_on_during_a_read_counts() {
    let (store, gateway) = jailed();
    gateway.set_secrets_redact(false);
    assert_eq!(masked(&gateway, "old-long-value"), "old-long-value");
    gateway.secrets().lock().reset();
    let other = gateway.clone();
    store.next(move || {
        other.set_secrets_redact(true);
        other.secrets().lock().reset();
    });
    assert_eq!(masked(&gateway, "old-long-value"), "[secret:TOKEN]");
}

#[test]
fn a_change_that_is_cut_off_is_read_from_the_store() {
    let (store, gateway) = jailed();
    store.is_stuck.store(true, Ordering::SeqCst);
    let body = json!({"value": "new-long-value"});
    let mut change = Box::pin(gateway.handle(request("PUT", &secrets_route("TOKEN"), Some(body))));
    let mut cx = std::task::Context::from_waker(std::task::Waker::noop());
    assert!(change.as_mut().poll(&mut cx).is_pending());
    drop(change);
    store.is_stuck.store(false, Ordering::SeqCst);
    assert_eq!(value(&gateway, SID).as_deref(), Some("new-long-value"));
    // A tool can still print the value that was replaced.
    assert_eq!(masked(&gateway, "old-long-value"), "[secret hidden]");
    put(&gateway, "last-long-value", "session");
}

#[test]
fn a_configuration_read_during_a_deletion_keeps_no_deleted_secret() {
    let (store, _, gateway) = shared();
    put(&gateway, "global-long-value", "global");
    let route = format!("/v1/sessions/{OTHER}/secrets/TOKEN");
    let own = json!({"value": "other-long-value"});
    assert_eq!(call(&gateway, "PUT", &route, Some(own)).0, 200);
    let (other, rows) = (gateway.clone(), store.clone());
    store.next(move || {
        rows.host.rows.lock().push(SecretRow {
            session: Some(SID.into()),
            name: "TOKEN".into(),
            kind: "config".into(),
            source: Source::Config,
            value: "config-long-value".into(),
            hosts: None,
            created_at: 1,
        });
        other.secrets().lock().reset();
        value(&other, SID);
        value(&other, OTHER);
    });
    call(&gateway, "DELETE", &secrets_route("TOKEN"), None);
    assert_eq!(value(&gateway, SID).as_deref(), Some("config-long-value"));
    assert_eq!(
        call(&gateway, "DELETE", &route, None),
        (200, json!({"value":true}))
    );
    assert_eq!(value(&gateway, OTHER), None);
}

#[test]
fn one_name_with_two_values_hides_both() {
    for order in [["session", "global"], ["global", "session"]] {
        let (_, gateway) = jailed();
        for scope in order {
            put(&gateway, &format!("{scope}-long-value"), scope);
        }
        for is_read_again in [false, true] {
            if is_read_again {
                gateway.secrets().lock().reset();
            }
            let text = masked(&gateway, "global-long-value session-long-value");
            assert!(!text.contains("long-value"), "{order:?} {text}");
            assert_eq!(value(&gateway, SID).as_deref(), Some("session-long-value"));
        }
        // Without the value of the session the one for every session is in use again.
        call(&gateway, "DELETE", &secrets_route("TOKEN"), None);
        assert_eq!(value(&gateway, SID).as_deref(), Some("global-long-value"));
    }
}

#[test]
fn the_configuration_wins_over_a_stored_secret_and_both_are_hidden() {
    let (store, gateway) = jailed();
    let row = |session: Option<&str>, source, value: &str| SecretRow {
        session: session.map(str::to_owned),
        name: "TOKEN".into(),
        kind: "test".into(),
        source,
        value: value.into(),
        hosts: None,
        created_at: 1,
    };
    let config = row(Some(SID), Source::Config, "config-long-value");
    let global = row(None, Source::User, "global-long-value");
    for rows in [vec![config.clone(), global.clone()], vec![global, config]] {
        store.host.rows.set(rows);
        gateway.secrets().lock().reset();
        let text = masked(&gateway, "config-long-value global-long-value");
        assert!(!text.contains("long-value"), "{text}");
        assert_eq!(value(&gateway, SID).as_deref(), Some("config-long-value"));
    }
}

#[test]
fn an_old_value_never_gets_the_name_of_another_secret() {
    let (store, gateway) = jailed();
    store.is_member.store(true, Ordering::SeqCst);
    gateway.secrets().lock().reset();
    ready(gateway.secrets_load(SID)).unwrap();
    {
        let mut secrets = gateway.secrets().lock();
        secrets.refresh_jailed(SID);
        assert!(secrets.delete(Some(SID), "TOKEN").unwrap());
        let text = secrets.mask(SID, "old-long-value", 1).text;
        assert!(!text.contains("old-long-value"), "{text}");
        assert!(
            vis_secrets_masking::marker_names(&text).is_empty(),
            "{text}"
        );
    }
}

#[test]
fn a_failed_read_of_the_jail_is_an_error() {
    let (store, gateway) = jailed();
    gateway.secrets().lock().reset();
    store.is_jail_down.store(true, Ordering::SeqCst);
    assert!(ready(gateway.secrets_load(SID)).is_err());
}

#[test]
fn the_setting_of_the_owner_does_not_unmask_a_member() {
    for is_member in [false, true] {
        let (store, gateway) = jailed();
        store.is_member.store(is_member, Ordering::SeqCst);
        gateway.secrets().lock().reset();
        gateway.set_secrets_redact(false);
        let text = masked(&gateway, "old-long-value");
        assert_eq!(text.contains("old-long-value"), !is_member, "{text}");
    }
}

/// A reset during another global change must not leave a part of the global secrets.
#[test]
fn a_replaced_global_value_stays_hidden_after_a_new_read() {
    let (store, _, gateway) = shared();
    store.is_jailed.store(true, Ordering::SeqCst);
    put(&gateway, "old-long-value", "global");
    // Only the store knows the value, as after a restart.
    gateway.secrets().lock().delete(None, "TOKEN").unwrap();
    gateway.secrets().lock().reset();
    value(&gateway, SID);
    let other = gateway.clone();
    store.next(move || other.secrets().lock().reset());
    let body = json!({"value": "unrelated-value", "scope": "global"});
    let (status, info) = call(&gateway, "PUT", &secrets_route("UNRELATED"), Some(body));
    assert_eq!(status, 200, "{info}");
    put(&gateway, "new-long-value", "global");
    gateway.secrets().lock().reset();
    let text = masked(&gateway, "old-long-value new-long-value unrelated-value");
    assert_eq!(text, "[secret hidden] [secret:TOKEN] [secret:UNRELATED]");
}
