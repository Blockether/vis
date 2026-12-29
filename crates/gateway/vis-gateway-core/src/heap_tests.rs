//! Limits for the heap requests of the paths that each request or step takes.

use crate::{
    Config, Gateway, Header, Ports, Request, Response,
    ports::Readiness,
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};
use std::sync::Arc;
use vis_testkit::heap::used;

fn gateway() -> Gateway {
    Gateway::new(
        Config {
            token: "test-token".into(),
            force_token: true,
            version: Some("1.10.0".into()),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
    )
}

fn get(path: &str) -> Request {
    let mut request = Request::new("GET", path);
    for (name, value) in [
        (Header::Authorization, "Bearer test-token"),
        (Header::AcceptEncoding, "gzip"),
        (Header::ClientVersion, "1.9.2"),
    ] {
        request.headers.insert(name, value);
    }
    let protocol = crate::contract_data::PROTOCOL.to_string();
    request.headers.insert(Header::Protocol, protocol);
    request
}

fn send(gateway: &Gateway, path: &str) -> (Response, usize) {
    // The first request fills the map of the handlers.
    ready(gateway.handle(get(path)));
    let request = get(path);
    let (answer, used) = used(|| ready(gateway.handle(request)));
    (answer, used.requests)
}

#[test]
fn the_way_to_a_route_and_back_costs_a_few_heap_requests() {
    let gateway = gateway();
    // Credentials, protocol, route, CORS and the error body: all but the body is static.
    let (answer, requests) = send(&gateway, "/v1/sessions/none/nothing");
    assert_eq!(answer.status, 404);
    assert!(requests <= 3, "{requests}");
}
