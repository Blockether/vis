//! What a request with the login of a person can reach.
use std::sync::Arc;
use vis_contract::{
    automations::{AutomationRecord, Definition, Target, Trigger},
    routes::ROUTES,
};
use vis_gateway_core::{
    ApiError, Body, Config, Gateway, Header, Ports, Request,
    ports::Readiness,
    services::{ApiFuture, Services, SessionHost},
    store::{
        ModelPin, NewSession, Project, SessionCreation, SessionFacts, SessionRecord, Store,
        StoreFuture,
    },
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};

const ID: &str = "00000000-0000-4000-8000-000000000055";

/// Routes that answer everybody. They give no rights to a caller.
const OPEN: [(&str, &str); 7] = [
    ("GET", "/healthz"),
    ("GET", "/openapi.json"),
    ("GET", "/docs"),
    ("GET", "/docs/*path"),
    ("GET", "/v1/web/brand"),
    ("POST", "/v1/web/launches/redeem"),
    ("POST", "/v1/hooks/:automation-id"),
];

/// A gateway on this machine that asks for no token.
fn open_gateway() -> Gateway {
    Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services::default(),
    )
}

struct ProjectStore {
    root: Option<&'static str>,
}

impl Store for ProjectStore {
    fn project_id_by_root(
        &self,
        owner: Option<String>,
        root: String,
    ) -> StoreFuture<'_, Option<String>> {
        Box::pin(async move {
            Ok(
                (owner.as_deref() == Some("local") && self.root == Some(root.as_str()))
                    .then(|| ID.into()),
            )
        })
    }

    fn session_create(&self, session: NewSession) -> StoreFuture<'_, SessionCreation> {
        Box::pin(async move {
            assert_eq!(session.project_id.as_deref(), Some(ID));
            assert_eq!(session.root.as_deref(), self.root);
            assert!(session.require_project_root);
            let mut facts = self.session_record(ID.into()).await?.unwrap();
            facts.session.runtime_id = session.runtime_id.unwrap();
            Ok(SessionCreation {
                facts,
                is_new: false,
            })
        })
    }

    fn session_record(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            let session: SessionRecord = serde_json::from_value(serde_json::json!({
                "id": id, "type": "vis", "channel": "api", "runtime_id": "test",
                "version": 0, "created_at": 0, "project_position": 0, "space_ids": []
            }))
            .unwrap();
            Ok(Some(SessionFacts {
                project_epoch: 0,
                session,
                root: self.root.map(str::to_owned),
                last_activity_ms: 0,
                answer_count: 0,
                turn_count: 0,
                is_claimed: false,
                was_failed: false,
                was_interrupted: false,
                team: Default::default(),
            }))
        })
    }

    fn automations(&self) -> StoreFuture<'_, Vec<AutomationRecord>> {
        Box::pin(async { Ok(Vec::new()) })
    }

    fn automation_get(&self, id: String) -> StoreFuture<'_, Option<AutomationRecord>> {
        Box::pin(async move {
            let definition = Definition::new(
                "Check".into(),
                vec![Trigger::Every { seconds: 60 }],
                "Check".into(),
                Target::default(),
            );
            Ok(Some(AutomationRecord::new(id, definition, 0)))
        })
    }

    fn project_get(&self, id: String) -> StoreFuture<'_, Option<Project>> {
        Box::pin(async move {
            Ok((id == ID).then(|| Project {
                id,
                owner_id: "local".into(),
                name: "Project".into(),
                color: None,
                position: 0,
                session_count: 0,
                created_at: 0,
                archived_at: None,
                root: self.root.map(str::to_owned),
            }))
        })
    }
}

impl SessionHost for ProjectStore {
    fn prepare(&self, mut session: NewSession) -> ApiFuture<'_, NewSession> {
        Box::pin(async move {
            assert_eq!(session.project_id.as_deref(), Some(ID));
            assert_eq!(session.root.as_deref(), self.root);
            session.runtime_id = Some("project-runtime".into());
            session.model = Some(ModelPin {
                provider: "test".into(),
                model: "test".into(),
            });
            Ok(session)
        })
    }
}

fn project_gateway(root: Option<&'static str>) -> Gateway {
    Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(ProjectStore { root }),
            sessions: Arc::new(ProjectStore { root }),
            ..Services::default()
        },
    )
}

fn json_request(method: &str, target: &str, body: serde_json::Value) -> Request {
    let mut request = Request::new(method, target).with_body(body.to_string().into_bytes());
    request.headers.insert(Header::Protocol, "26");
    request
        .headers
        .insert(Header::ContentType, "application/json");
    request
}

#[test]
fn a_session_in_a_rootless_project_needs_an_explicit_folder() {
    let gateway = project_gateway(None);
    let request = json_request(
        "POST",
        "/v1/sessions",
        serde_json::json!({"project_id": ID}),
    );
    let result = ready(gateway.handle(request));
    assert_eq!(result.status, 400);
    let Body::Bytes(body) = result.body else {
        panic!("expected a JSON error");
    };
    assert!(String::from_utf8(body).unwrap().contains("needs a folder"));
}

fn deny_host_folders(request: Request) -> Request {
    request.with_host_check(Arc::new(|_| {
        Box::pin(async { Err(ApiError::new(403, "test-host-denied", "No host folders")) })
    }))
}

#[test]
fn external_roots_require_remote_host_authority() {
    use serde_json::json;
    let gateway = project_gateway(Some("/known"));
    for (method, target, body) in [
        (
            "POST",
            "/v1/projects/actions/ensure".into(),
            json!({"root": "/outside"}),
        ),
        (
            "POST",
            "/v1/projects".into(),
            json!({"root": "/outside", "name": "x"}),
        ),
        (
            "PATCH",
            format!("/v1/projects/{ID}"),
            json!({"root": "/outside"}),
        ),
        ("POST", "/v1/sessions".into(), json!({"root": "/outside"})),
        (
            "POST",
            "/v1/sessions".into(),
            json!({"project_id": ID, "root": "/outside"}),
        ),
        ("POST", "/v1/sessions".into(), json!({})),
        ("GET", "/v1/sessions?root=%2Foutside".into(), json!(null)),
        (
            "GET",
            "/v1/settings?scope=project&target_id=%2Foutside".into(),
            json!(null),
        ),
        (
            "POST",
            "/v1/sessions/actions/import?root=%2Foutside".into(),
            json!(null),
        ),
        ("POST", "/v1/sessions/actions/import".into(), json!(null)),
        (
            "PATCH",
            format!("/v1/sessions/{ID}"),
            json!({"root": "/outside"}),
        ),
        (
            "POST",
            "/v1/automations".into(),
            json!({
                "name": "Check", "prompt": "Check", "target": {"mode": "new", "root": "/outside"},
                "triggers": [{"kind": "every", "seconds": 60}]
            }),
        ),
        (
            "PATCH",
            format!("/v1/automations/{ID}"),
            json!({"target": {"mode": "new", "root": "/outside"}}),
        ),
        ("POST", format!("/v1/automations/{ID}/run"), json!(null)),
    ] {
        let request = deny_host_folders(json_request(method, &target, body));
        let result = ready(gateway.handle(request));
        assert_eq!(result.status, 403, "{method} {target}");
    }
}

#[test]
fn host_authority_checks_the_same_folder_the_host_will_open() {
    let gateway = project_gateway(Some("/known"));
    let request = json_request(
        "POST",
        "/v1/projects/actions/ensure",
        serde_json::json!({"root": "/known "}),
    )
    .with_host_check(Arc::new(|root| {
        Box::pin(async move {
            assert_eq!(root.as_deref(), Some("/known"));
            Err(ApiError::new(403, "test-host-denied", "No host folders"))
        })
    }));
    assert_eq!(ready(gateway.handle(request)).status, 403);
}

#[test]
fn remote_session_create_uses_the_known_project_without_an_external_root() {
    use serde_json::json;
    let gateway = project_gateway(Some("/known"));
    for body in [
        json!({"project_id": ID}),
        json!({"project_id": ID, "root": "/known"}),
        json!({"root": "/known"}),
    ] {
        let request = deny_host_folders(json_request("POST", "/v1/sessions", body));
        let result = ready(gateway.handle(request));
        assert_eq!(result.status, 201);
        let Body::Bytes(body) = result.body else {
            panic!("expected a JSON response");
        };
        let reply: vis_contract::sessions::SessionCreated = serde_json::from_slice(&body).unwrap();
        assert_eq!(reply.runtime_id.as_deref(), Some("project-runtime"));
    }
}

#[test]
fn changing_the_root_with_a_turn_requires_remote_host_authority() {
    use serde_json::json;
    let gateway = project_gateway(Some("/known"));
    for (method, endpoint) in [
        ("POST", format!("/v1/sessions/{ID}/turns")),
        ("PATCH", format!("/v1/sessions/{ID}/turns/{ID}")),
    ] {
        let request = deny_host_folders(json_request(
            method,
            &endpoint,
            json!({"request": " /cd /outside"}),
        ));
        assert_eq!(ready(gateway.handle(request)).status, 403, "{method}");
        let allowed = json_request(method, &endpoint, json!({"request":"/cd /approved"}))
            .with_host_check(Arc::new(|_| Box::pin(async { Ok(()) })));
        assert_eq!(
            ready(gateway.handle(allowed)).status,
            403,
            "queued {method}"
        );
    }
}

/// A path of the route with an id in place of each parameter.
fn filled(pattern: &str) -> String {
    pattern
        .split('/')
        .map(|part| {
            if part.starts_with([':', '*']) {
                ID
            } else {
                part
            }
        })
        .collect::<Vec<_>>()
        .join("/")
}

#[test]
fn a_login_that_the_host_did_not_check_never_gets_the_rights_of_the_owner() {
    let gateway = open_gateway();
    assert!(!gateway.requires_token());
    let mut passed = Vec::new();
    for login in ["Vis-Identity aa.bb", "vis-identity aa.bb", "Vis-Identity"] {
        for route in ROUTES
            .iter()
            .filter(|r| !OPEN.contains(&(r.method.as_str(), r.path)))
        {
            let mut request = Request::new(route.method.as_str(), &filled(route.path));
            request.headers.insert(Header::Protocol, "26");
            request.headers.insert(Header::Authorization, login);
            let status = ready(gateway.handle(request)).status;
            if status != 401 {
                passed.push(format!(
                    "{status} {} {} {:?} {:?}",
                    route.method.as_str(),
                    route.path,
                    route.audience,
                    route.security
                ));
            }
        }
    }
    assert!(
        passed.is_empty(),
        "{} passed:\n{}",
        passed.len(),
        passed.join("\n")
    );
}

/// The refusal comes before each other check, so no ticket is used up.
#[test]
fn an_unchecked_login_is_refused_before_anything_else() {
    let gateway = open_gateway();
    let file = format!("/v1/sessions/{ID}/fs/file/content?path=%2Fa&expires=1000&ticket=no");
    let ask = |target: &str, headers: &[(&'static str, &str)]| {
        let mut request = Request::new("GET", target);
        request
            .headers
            .insert(Header::Authorization, "Vis-Identity aa.bb");
        for (name, value) in headers {
            request.headers.insert_named(name, value.to_string());
        }
        ready(gateway.handle(request))
    };
    let coded = [("x-vis-protocol", "26"), ("content-encoding", "br")];
    let answers = [
        ask("/v1/admin/status", &[]),
        ask("/v1/admin/status", &coded),
        ask(&file, &[]),
    ];
    for answer in answers {
        assert_eq!(answer.status, 401);
        // A ticket that was looked at would answer `invalid-ticket`.
        let Body::Bytes(body) = &answer.body else {
            panic!("no body")
        };
        let body: serde_json::Value = serde_json::from_slice(body).unwrap();
        assert_eq!(body["error"]["type"], "unauthorized");
    }
}

/// The routes that are open for a member. Each one has an own test with the data of
/// two owners before it comes here.
const MEMBER: [(&str, &str); 16] = [
    ("GET", "/v1/attach"),
    ("POST", "/v1/attach/:stream_id"),
    ("GET", "/v1/projects"),
    ("GET", "/v1/sessions"),
    ("POST", "/v1/sessions"),
    ("GET", "/v1/sessions/:sid"),
    ("GET", "/v1/sessions/:sid/transcript"),
    ("GET", "/v1/sessions/:sid/turns"),
    ("POST", "/v1/sessions/:sid/attachments"),
    ("GET", "/v1/capabilities"),
    ("GET", "/v1/sessions/:sid/turns/:tid/attachments/:aid"),
    ("POST", "/v1/sessions/:sid/turns"),
    ("GET", "/v1/sessions/:sid/turns/:tid"),
    ("GET", "/v1/sessions/:sid/turns/:tid/steps"),
    ("POST", "/v1/sessions/:sid/turns/:tid/cancel"),
    ("POST", "/v1/sessions/:sid/cancel-current"),
];

#[test]
fn a_checked_member_reaches_no_route_that_is_not_opened_for_members() {
    let token = "gateway-token";
    let gateways = [
        open_gateway(),
        Gateway::with_services(
            Config {
                token: token.into(),
                force_token: true,
                ..Config::default()
            },
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services::default(),
        ),
    ];
    let ask =
        |gateway: &Gateway, route: &vis_contract::routes::Route, owner: &str, secret: bool| {
            let mut request = Request::new(route.method.as_str(), &filled(route.path));
            request.headers.insert(Header::Protocol, "26");
            if secret {
                request
                    .headers
                    .insert(Header::Authorization, format!("Bearer {token}"));
            }
            ready(gateway.handle(request.with_member(owner))).status
        };
    let mut passed = Vec::new();
    for gateway in &gateways {
        for route in ROUTES {
            let status = ask(gateway, route, "bob-row", false);
            let is_open = MEMBER.contains(&(route.method.as_str(), route.path));
            if (status != 403) != is_open {
                passed.push(format!("{status} {} {}", route.method.as_str(), route.path));
            }
            // The row of the gateway owner is no member.
            for owner in ["", "local"] {
                assert_eq!(ask(gateway, route, owner, false), 401, "{}", route.path);
            }
        }
    }
    assert!(
        passed.is_empty(),
        "{} passed:\n{}",
        passed.len(),
        passed.join("\n")
    );
    // A request is a member or has the token of the gateway, never both.
    for route in ROUTES {
        assert_eq!(
            ask(&gateways[1], route, "bob-row", true),
            401,
            "{}",
            route.path
        );
    }
}

/// The owner who signs in has the rights of the owner, but not the token.
#[test]
fn a_checked_owner_needs_no_token_and_gets_none() {
    let token = "gateway-token";
    let gateway = Gateway::with_services(
        Config {
            token: token.into(),
            force_token: true,
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services::default(),
    );
    let request = |method: &str, path: &str| {
        let mut request = Request::new(method, path);
        request.headers.insert(Header::Protocol, "26");
        request
            .headers
            .insert(Header::Authorization, "Vis-Identity aa.bb");
        request
    };
    let ask = |request: Request| ready(gateway.handle(request)).status;
    let settings = || request("GET", "/v1/settings");
    let mut with_token = settings().with_owner_login();
    with_token.headers.insert(Header::GatewaySecret, token);
    let answers = [
        ask(settings()),
        ask(settings().with_owner_login()),
        // Only the token itself can give the token to another browser.
        ask(request("POST", "/v1/web/launches").with_owner_login()),
        ask(with_token),
        // A member never becomes the owner.
        ask(settings().with_owner_login().with_member("bob-row")),
    ];
    assert_eq!(answers, [401, 200, 401, 401, 403]);
}

#[test]
fn a_route_that_reads_the_body_stops_when_the_login_ends_meanwhile() {
    use std::sync::atomic::{AtomicBool, Ordering};
    let gateway = open_gateway();
    let (mut readers, mut passed) = (0, Vec::new());
    for route in ROUTES
        .iter()
        .filter(|r| !OPEN.contains(&(r.method.as_str(), r.path)))
    {
        let was_read = Arc::new(AtomicBool::new(false));
        let seen = was_read.clone();
        let mut request = Request::new(route.method.as_str(), &filled(route.path));
        request.headers.insert(Header::Protocol, "26");
        request
            .headers
            .insert(Header::ContentType, "application/json");
        let request =
            request.with_owner_login().with_body_chunks(move |_| {
                let is_first = !seen.swap(true, Ordering::Relaxed);
                std::task::Poll::Ready(is_first.then(|| {
                    Err(ApiError::new(401, "unauthorized", "The login has ended.").closing())
                }))
            });
        let status = ready(gateway.handle(request)).status;
        if was_read.load(Ordering::Relaxed) {
            readers += 1;
            if status != 401 {
                passed.push(format!("{status} {} {}", route.method.as_str(), route.path));
            }
        }
    }
    assert!(readers > 5, "only {readers} routes read the body");
    assert_eq!(passed, Vec::<String>::new());
}

/// The host knows the person, but could not read the row of this person.
#[test]
fn a_member_without_a_row_is_refused_everywhere() {
    let gateway = open_gateway();
    let mut passed = Vec::new();
    for route in ROUTES {
        let mut request = Request::new(route.method.as_str(), &filled(route.path));
        request.headers.insert(Header::Protocol, "26");
        let status = ready(gateway.handle(request.with_member(""))).status;
        if status != 401 {
            passed.push(format!("{status} {} {}", route.method.as_str(), route.path));
        }
    }
    assert_eq!(passed, Vec::<String>::new());
}
