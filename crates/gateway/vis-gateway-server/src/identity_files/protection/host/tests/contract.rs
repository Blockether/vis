//! One identity contract, two real host fixtures. No socket or running gateway.
use crate::{
    client_proof::{
        portal::hex,
        site::{Installation, Site},
    },
    server::identity,
};
use http_body_util::Full;
use hyper::{Request, StatusCode, body::Bytes};
use vis_crypto::IdentityId;
use vis_gateway_core::Header;

use vis_contract::identity::{
    LOGIN_BEGIN_PATH as BEGIN, LOGIN_FINISH_PATH as FINISH, LOGIN_RENEW_PATH as RENEW,
    LOGOUT_PATH as LOGOUT, LoginResult as Login, SESSION_PATH as SESSION,
};
pub use vis_contract::identity::{
    LoginBegin as Begin, LoginChallenge as Challenge, LoginFinish as Finish,
};
#[derive(serde::Deserialize)]
struct Session {
    human: [u8; 32],
    role: String,
}
#[derive(serde::Deserialize)]
struct Status {
    gateway: [u8; 32],
    claimed: bool,
}
#[derive(serde::Deserialize)]
struct People {
    people: Vec<Person>,
}
#[derive(serde::Deserialize)]
struct Person {
    human: String,
    role: String,
}

pub enum Http<'a, 'slot> {
    Local(std::cell::RefCell<&'a mut Site<crate::identity_files::bootstrap::LocalOwner<'slot>>>),
    Remote,
    #[cfg(debug_assertions)]
    Gateway(crate::endpoint::RemoteEndpoint),
}

pub trait Fixture {
    fn visit<T>(&self, run: impl AsyncFnOnce(&Http<'_, '_>) -> T) -> T;
    fn expire(&self, phone: &Device<'_>, period: Period) -> String;
    fn revoke(&self, device: IdentityId);
}

pub enum Period {
    Access,
    Refresh,
}

// The next visit must reconstruct the aged credential from disk.
pub fn expired_ticket<I: Installation>(
    site: &mut Site<I>,
    phone: &Device<'_>,
    period: Period,
) -> String {
    let (attempt, document) = site.begin_login(phone.id.as_bytes()).unwrap();
    let mut credential = site
        .finish_login(&attempt, &(phone.sign)(&document))
        .unwrap();
    let authority = &site.state().unwrap().authority;
    match period {
        Period::Access => authority.expire(&mut credential),
        Period::Refresh => authority.expire_refresh(&mut credential),
    }
    format!(
        "Vis-Identity {}.{}",
        hex(phone.id.as_bytes()),
        hex(credential.ticket())
    )
}

pub struct Device<'a> {
    pub id: IdentityId,
    pub sign: &'a dyn Fn(&[u8]) -> Vec<u8>,
}

// Use the authenticated Site with isolated session pins, not a public data route.
pub fn resources_and_expiry<I: Installation>(
    site: &mut Site<I>,
    phone: Device<'_>,
    root: &std::path::Path,
) {
    use crate::{
        client_proof::session::{Members, Sessions},
        identity_files::bootstrap::SessionPins,
    };
    use std::{fs, os::unix::fs::DirBuilderExt};
    use vis_store::{NavigationStore, NewProject, NewSession};
    use vis_store_sqlite::{
        SqliteStore,
        ownership::session::{
            Binding,
            browse::{Item, Query, View},
            provision,
        },
    };
    let device = phone.id.as_bytes();
    let (attempt, document) = site.begin_login(device).unwrap();
    let proof = (phone.sign)(&document);
    let mut credential = site.finish_login(&attempt, &proof).unwrap();
    let (state, target, _) = site.resume(device, credential.ticket()).unwrap();
    let parties = state.people.parties(target).unwrap();
    let store = SqliteStore::memory().unwrap();
    let directory = root.join("contract-pins");
    fs::DirBuilder::new()
        .mode(0o700)
        .create(&directory)
        .unwrap();
    let pins = SessionPins::open(&directory, target.gateway, |id| id == target.human).unwrap();
    pins.provision(&store, target.human).unwrap();
    let own = pins.owner(target.gateway, target.human).unwrap();
    let sessions = Sessions {
        authority: &*state.authority,
        store: &store,
        members: &pins,
    };
    let input = NewSession {
        root: "/private".into(),
        ..Default::default()
    };
    let private = sessions
        .create(&credential, target, &parties, &input)
        .unwrap();
    assert!(
        sessions
            .resume(&credential, target, &parties, &private)
            .is_ok()
    );
    let other = Binding {
        row: provision(&store, "another-person").unwrap(),
        subject: "another-person".into(),
    };
    let hidden = other
        .create(
            &store,
            &NewSession {
                root: "/hidden".into(),
                ..Default::default()
            },
        )
        .unwrap();
    assert!(
        sessions
            .resume(&credential, target, &parties, &hidden)
            .is_err()
    );
    let group = |row: &str, name: &str, id: &str, root: &str| {
        let project = store
            .project_create(&NewProject {
                owner_id: Some(row.into()),
                root: Some(root.into()),
                name: name.into(),
                ..Default::default()
            })
            .unwrap();
        let space = store.space_create(Some(row), name, None).unwrap();
        store.session_set_project(id, Some(&project.id)).unwrap();
        assert!(store.space_add_session(&space.id, id).unwrap());
        (project.id, space.id)
    };
    let visible = sessions
        .create(&credential, target, &parties, &input)
        .unwrap();
    let (project, space) = group(&own, "Visible", &visible, &input.root);
    let (foreign, restricted) = group(&other.row, "Hidden", &hidden, "/hidden");
    assert!(store.space_add_session(&restricted, &visible).is_err());
    let query = Query {
        view: View::Groups,
        project: None,
        group: None,
        session: None,
        text: "",
        limit: 10,
        offset: 0,
    };
    let browse = |q| sessions.browse(&credential, target, &parties, q).unwrap();
    assert_eq!(
        browse(query).items,
        [Item::Group {
            id: space.clone(),
            name: "Visible".into(),
            sessions: 1
        }]
    );
    let page = Query {
        view: View::Sessions,
        project: Some(&project),
        group: Some(&space),
        ..query
    };
    assert!(matches!(browse(page).items.as_slice(), [Item::Session{id,..}] if id == &visible));
    assert_eq!(
        browse(Query {
            project: Some(&foreign),
            ..query
        })
        .total,
        0
    );
    assert_eq!(
        browse(Query {
            group: Some(&restricted),
            ..query
        })
        .total,
        0
    );
    state.authority.expire(&mut credential);
    // Reconstruct from the expired ticket just as Site does on the next request.
    // Refresh remains possible, but resource access must fail.
    let expired = state
        .authority
        .resume(target, &parties, credential.ticket())
        .unwrap();
    assert!(sessions.browse(&expired, target, &parties, page).is_err());
    assert!(
        sessions
            .resume(&expired, target, &parties, &private)
            .is_err()
    );
    assert!(site.resume(device, credential.ticket()).is_err());
    let (attempt, document) = site
        .login_challenge(device, Some(credential.ticket()))
        .unwrap();
    let renewed = site
        .finish_login(&attempt, &(phone.sign)(&document))
        .unwrap();
    assert_eq!(renewed.refresh_deadlines(), expired.refresh_deadlines());
    assert!(site.resume(device, renewed.ticket()).is_ok());
    let (pending, challenge) = site
        .login_challenge(device, Some(renewed.ticket()))
        .unwrap();
    renewed.observe_refresh_expiry();
    assert!(
        site.login_challenge(device, Some(renewed.ticket()))
            .is_err()
    );
    assert!(
        site.finish_login(&pending, &(phone.sign)(&challenge))
            .is_err()
    );
    assert!(
        site.login_challenge(device, Some(credential.ticket()))
            .is_err()
    );
}

pub(crate) async fn exchange(
    address: std::net::SocketAddr,
    request: Request<Full<Bytes>>,
) -> (u16, hyper::HeaderMap, Vec<u8>) {
    exchange_at(&crate::endpoint::RemoteEndpoint::Loopback(address), request).await
}

pub(crate) async fn exchange_at(
    address: &crate::endpoint::RemoteEndpoint,
    mut request: Request<Full<Bytes>>,
) -> (u16, hyper::HeaderMap, Vec<u8>) {
    use http_body_util::BodyExt;
    request
        .headers_mut()
        .insert(Header::Host.name(), address.authority().parse().unwrap());
    let socket = address.connect().await.unwrap();
    let (mut client, conn) =
        hyper::client::conn::http1::handshake(hyper_util::rt::TokioIo::new(socket))
            .await
            .unwrap();
    let driver = tokio::spawn(conn);
    let (parts, body) = client.send_request(request).await.unwrap().into_parts();
    let bytes = body.collect().await.unwrap().to_bytes();
    drop(client);
    driver.await.unwrap().unwrap();
    (parts.status.as_u16(), parts.headers, bytes.to_vec())
}

pub async fn post(
    http: &Http<'_, '_>,
    path: &str,
    headers: &[(Header, &str)],
    body: &[u8],
    expected: StatusCode,
) -> Bytes {
    let mut builder = Request::post(path)
        .header(Header::Host.name(), "127.0.0.1")
        .header(Header::ContentType.name(), "application/json");
    for (name, value) in headers {
        builder = builder.header(name.name(), *value);
    }
    let request = builder
        .body(Full::new(Bytes::copy_from_slice(body)))
        .unwrap();
    let (status, headers, bytes) = match http {
        #[cfg(debug_assertions)]
        Http::Gateway(address) => exchange_at(address, request).await,
        Http::Remote => {
            assert!(identity::accepts(path));
            identity::probe(request).await
        }
        Http::Local(site) => identity::probe_local(site, request).await,
    };
    let status = StatusCode::from_u16(status).unwrap();
    let body = Bytes::from(bytes);
    assert_eq!(status, expected, "{path}");
    assert_eq!(headers[hyper::header::CACHE_CONTROL], "no-store");
    if expected == StatusCode::FORBIDDEN {
        assert!(body.is_empty());
    }
    body
}

const PEOPLE: &str = "/v1/identity/people";

fn begin(id: IdentityId) -> Vec<u8> {
    vis_codec::json::to_vec(&Begin {
        client: *id.as_bytes(),
    })
    .unwrap()
}

pub(crate) async fn challenge(http: &Http<'_, '_>, id: IdentityId) -> Challenge {
    serde_json::from_slice(&post(http, BEGIN, &[], &begin(id), StatusCode::OK).await).unwrap()
}

fn proof(challenge: &Challenge, phone: &Device<'_>) -> Vec<u8> {
    vis_codec::json::to_vec(&Finish {
        attempt: challenge.attempt,
        proof: String::from_utf8((phone.sign)(challenge.document.as_bytes())).unwrap(),
    })
    .unwrap()
}

pub async fn login(http: &Http<'_, '_>, phone: &Device<'_>) -> String {
    finish_once(http, &challenge(http, phone.id).await, phone).await
}

pub(crate) async fn renewal(http: &Http<'_, '_>, ticket: &str) -> Challenge {
    let headers = [(Header::Authorization, ticket)];
    serde_json::from_slice(&post(http, RENEW, &headers, b"{}", StatusCode::OK).await).unwrap()
}

async fn rotate(
    http: &Http<'_, '_>,
    ticket: &str,
    phone: &Device<'_>,
    other: &Device<'_>,
) -> String {
    let headers = [(Header::Authorization, ticket)];
    post(
        http,
        RENEW,
        &headers,
        &begin(other.id),
        StatusCode::FORBIDDEN,
    )
    .await;
    let wrong = renewal(http, ticket).await;
    for signer in [other, phone] {
        post(
            http,
            FINISH,
            &[],
            &proof(&wrong, signer),
            StatusCode::FORBIDDEN,
        )
        .await;
    }
    let first = renewal(http, ticket).await;
    let second = renewal(http, ticket).await;
    let rotated = finish_once(http, &first, phone).await;
    post(
        http,
        FINISH,
        &[],
        &proof(&second, phone),
        StatusCode::FORBIDDEN,
    )
    .await;
    denied(http, &headers).await;
    rotated
}

pub(crate) async fn finish_once(
    http: &Http<'_, '_>,
    attempt: &Challenge,
    phone: &Device<'_>,
) -> String {
    let finish = proof(attempt, phone);
    let body = post(http, FINISH, &[], &finish, StatusCode::OK).await;
    let login: Login = serde_json::from_slice(&body).unwrap();
    post(http, FINISH, &[], &finish, StatusCode::FORBIDDEN).await;
    format!(
        "Vis-Identity {}.{}",
        hex(phone.id.as_bytes()),
        login.ticket.as_str()
    )
}

async fn access(http: &Http<'_, '_>, ticket: &str, owner: IdentityId) {
    let headers = [(Header::Authorization, ticket)];
    let bytes = post(http, SESSION, &headers, b"{}", StatusCode::OK).await;
    let session: Session = serde_json::from_slice(&bytes).unwrap();
    assert_eq!(&session.human, owner.as_bytes());
    assert_eq!(session.role, "Owner");
    let bytes = post(http, PEOPLE, &headers, b"{}", StatusCode::OK).await;
    let people: People = serde_json::from_slice(&bytes).unwrap();
    let [person] = people.people.as_slice() else {
        panic!("expected only the owner")
    };
    assert_eq!(person.human, hex(owner.as_bytes()));
    assert_eq!(person.role, "Owner");
}

async fn denied(http: &Http<'_, '_>, headers: &[(Header, &str)]) {
    for path in [SESSION, RENEW, PEOPLE, "/v1/identity/projects", LOGOUT] {
        post(http, path, headers, b"{}", StatusCode::FORBIDDEN).await;
    }
}

pub fn lifecycle(
    fixture: &impl Fixture,
    gateway: IdentityId,
    owner: IdentityId,
    phone: Device<'_>,
    other: Device<'_>,
) {
    let ticket = fixture.visit(async |http| {
        let body = post(http, "/v1/identity/status", &[], b"{}", StatusCode::OK).await;
        let status: Status = serde_json::from_slice(&body).unwrap();
        assert_eq!(&status.gateway, gateway.as_bytes());
        assert!(status.claimed);
        for unknown in [owner, other.id] {
            post(http, BEGIN, &[], &begin(unknown), StatusCode::FORBIDDEN).await;
        }
        let attempt = challenge(http, phone.id).await;
        for signer in [&other, &phone] {
            post(
                http,
                FINISH,
                &[],
                &proof(&attempt, signer),
                StatusCode::FORBIDDEN,
            )
            .await;
        }
        let ticket = login(http, &phone).await;
        let auth = (Header::Authorization, ticket.as_str());
        denied(http, &[]).await;
        denied(http, &[(Header::Authorization, "Bearer legacy")]).await;
        denied(http, &[auth, (Header::Origin, "https://elsewhere")]).await;
        let forged = format!(
            "Vis-Identity {}.{}",
            hex(phone.id.as_bytes()),
            "0".repeat(128)
        );
        let swapped = ticket.replace(&hex(phone.id.as_bytes()), &hex(other.id.as_bytes()));
        for invalid in [&forged, &swapped] {
            denied(http, &[(Header::Authorization, invalid)]).await;
        }
        access(http, &ticket, owner).await;
        ticket
    });
    let closed = fixture.expire(&phone, Period::Refresh);
    fixture.visit(async |http| denied(http, &[(Header::Authorization, &closed)]).await);
    let expired = fixture.expire(&phone, Period::Access);
    let rotated = fixture.visit(async |http| {
        denied(http, &[(Header::Authorization, &ticket)]).await;
        let headers = [(Header::Authorization, expired.as_str())];
        for path in [SESSION, PEOPLE] {
            post(http, path, &headers, b"{}", StatusCode::FORBIDDEN).await;
        }
        rotate(http, &expired, &phone, &other).await
    });
    fixture.visit(async |http| {
        denied(http, &[(Header::Authorization, &ticket)]).await;
        denied(http, &[(Header::Authorization, &expired)]).await;
        access(http, &rotated, owner).await;
        let pending = renewal(http, &rotated).await;
        let headers = [(Header::Authorization, rotated.as_str())];
        post(http, LOGOUT, &headers, b"{}", StatusCode::OK).await;
        post(
            http,
            FINISH,
            &[],
            &proof(&pending, &phone),
            StatusCode::FORBIDDEN,
        )
        .await;
        denied(http, &headers).await;
    });
    let expired = fixture.expire(&phone, Period::Access);
    let headers = [(Header::Authorization, expired.as_str())];
    fixture.visit(async |http| {
        post(http, SESSION, &headers, b"{}", StatusCode::FORBIDDEN).await;
        let pending = renewal(http, &expired).await;
        let closed = post(http, LOGOUT, &headers, b"{}", StatusCode::OK).await;
        assert_eq!(closed.as_ref(), br#"{"closed":true}"#);
        post(http, RENEW, &headers, b"{}", StatusCode::FORBIDDEN).await;
        post(
            http,
            FINISH,
            &[],
            &proof(&pending, &phone),
            StatusCode::FORBIDDEN,
        )
        .await;
    });
    let current = fixture.visit(async |http| {
        post(http, RENEW, &headers, b"{}", StatusCode::FORBIDDEN).await;
        denied(http, &[(Header::Authorization, &rotated)]).await;
        login(http, &phone).await
    });
    fixture.revoke(phone.id);
    fixture.visit(async |http| {
        denied(http, &[(Header::Authorization, &current)]).await;
        post(http, BEGIN, &[], &begin(phone.id), StatusCode::FORBIDDEN).await;
    });
}
