use serde_json::{Value, json};
use std::sync::Arc;
use vis_codec::lock::Lock;
use vis_gateway_core::{
    Body, Config, Gateway, Ports, Request, Response,
    ports::Readiness,
    secrets::{Origin, SecretRow, Source},
    services::Services,
    store::{Session, SessionFacts, Store, StoreFuture},
    testing::{CountedIds, InlineSpawner, ManualClock, race, ready},
};

const SID: &str = "00000000-0000-4000-8000-000000000055";
const OTHER: &str = "00000000-0000-4000-8000-000000000066";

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
