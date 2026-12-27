//! What a request with the login of a person can reach.
use std::sync::Arc;
use vis_contract::routes::ROUTES;
use vis_gateway_core::{
    ApiError, Body, Config, Gateway, Ports, Request,
    ports::Readiness,
    services::Services,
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
            request.headers.insert("x-vis-protocol", "26");
            request.headers.insert("authorization", login);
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
            .insert("authorization", "Vis-Identity aa.bb");
        for (name, value) in headers {
            request.headers.insert(name, *value);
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
const MEMBER: [(&str, &str); 13] = [
    ("GET", "/v1/attach"),
    ("POST", "/v1/attach/:stream_id"),
    ("GET", "/v1/projects"),
    ("GET", "/v1/sessions"),
    ("POST", "/v1/sessions"),
    ("GET", "/v1/sessions/:sid"),
    ("GET", "/v1/sessions/:sid/transcript"),
    ("GET", "/v1/sessions/:sid/turns"),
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
            request.headers.insert("x-vis-protocol", "26");
            if secret {
                request
                    .headers
                    .insert("authorization", format!("Bearer {token}"));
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
        request.headers.insert("x-vis-protocol", "26");
        request
            .headers
            .insert("authorization", "Vis-Identity aa.bb");
        request
    };
    let ask = |request: Request| ready(gateway.handle(request)).status;
    let settings = || request("GET", "/v1/settings");
    let mut with_token = settings().with_owner_login();
    with_token.headers.insert("x-vis-gateway-secret", token);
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
        request.headers.insert("x-vis-protocol", "26");
        request.headers.insert("content-type", "application/json");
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
        request.headers.insert("x-vis-protocol", "26");
        let status = ready(gateway.handle(request.with_member(""))).status;
        if status != 401 {
            passed.push(format!("{status} {} {}", route.method.as_str(), route.path));
        }
    }
    assert_eq!(passed, Vec::<String>::new());
}
