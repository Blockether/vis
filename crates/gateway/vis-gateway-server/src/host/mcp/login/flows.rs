//! Sign-in flows against a fake authorization server and MCP server. No network.

use super::*;
use std::{
    collections::VecDeque,
    pin::Pin,
    task::{Context, Poll},
};
use vis_gateway_core::testing::ManualClock;
use vis_llm_providers::ports::{Abort, ByteStream, HttpResponse, PortError};
use vis_mcp::HttpMcp;

const MCP: &str = "https://mcp.example.test/mcp";
const RESOURCE_META: &str = "https://mcp.example.test/.well-known/oauth-protected-resource/mcp";
const AS_META: &str = "https://auth.example.test/.well-known/oauth-authorization-server";
const TOKEN: &str = "https://auth.example.test/token";

struct Bytes(VecDeque<Vec<u8>>);
impl ByteStream for Bytes {
    fn poll_chunk(
        mut self: Pin<&mut Self>,
        _: &mut Context<'_>,
    ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
        Poll::Ready(self.0.pop_front().map(Ok))
    }
}
struct Stop;
impl Abort for Stop {
    fn abort(&self) {}
}

#[derive(Clone, Debug)]
struct Seen {
    url: String,
    headers: Headers,
    body: String,
}

impl Seen {
    fn fields(&self) -> BTreeMap<String, String> {
        self.body
            .split('&')
            .filter_map(|pair| pair.split_once('='))
            .map(|(k, v)| (decode(k).unwrap(), decode(v).unwrap()))
            .collect()
    }
}

type Answer = (u16, Vec<(&'static str, String)>, Value);

/// A fake of every host: protected resource metadata, authorization server
/// metadata, a queue of token answers and the MCP server.
struct Fake {
    resource: Value,
    meta: Value,
    tokens: RefCell<VecDeque<Answer>>,
    other: RefCell<BTreeMap<String, Answer>>,
    seen: RefCell<Vec<Seen>>,
}

impl Fake {
    fn new(resource: Value, meta: Value) -> Rc<Self> {
        let mut base_resource =
            json!({"resource":MCP,"authorization_servers":["https://auth.example.test"]});
        let mut base_meta = json!({"issuer":"https://auth.example.test",
            "authorization_endpoint":"https://auth.example.test/authorize","token_endpoint":TOKEN});
        for (base, extra) in [(&mut base_resource, resource), (&mut base_meta, meta)] {
            for (k, v) in extra.as_object().unwrap() {
                base[k] = v.clone();
            }
        }
        Rc::new(Self {
            resource: base_resource,
            meta: base_meta,
            tokens: RefCell::default(),
            other: RefCell::default(),
            seen: RefCell::default(),
        })
    }

    fn token(&self, status: u16, headers: Vec<(&'static str, String)>, body: Value) {
        self.tokens.borrow_mut().push_back((status, headers, body));
    }

    fn at(&self, url: &str) -> Vec<Seen> {
        self.seen
            .borrow()
            .iter()
            .filter(|s| s.url == url)
            .cloned()
            .collect()
    }
}

impl HttpPort for Fake {
    fn send(&self, r: HttpRequest) -> LocalFuture<'_, Result<HttpResponse, PortError>> {
        Box::pin(async move {
            let seen = Seen {
                url: r.url.clone(),
                headers: r.headers.clone(),
                body: String::from_utf8(r.body).unwrap(),
            };
            self.seen.borrow_mut().push(seen.clone());
            let (status, headers, body): Answer = if r.url == MCP {
                match seen.headers.get("authorization").map(String::as_str) {
                    Some("Bearer narrow") => (
                        403,
                        vec![(
                            "www-authenticate",
                            "Bearer error=\"insufficient_scope\", scope=\"files:write\"".into(),
                        )],
                        json!({}),
                    ),
                    _ => (
                        401,
                        vec![(
                            "www-authenticate",
                            format!("Bearer resource_metadata=\"{RESOURCE_META}\""),
                        )],
                        json!({}),
                    ),
                }
            } else if r.url == RESOURCE_META {
                (200, vec![], self.resource.clone())
            } else if r.url == AS_META {
                (200, vec![], self.meta.clone())
            } else if r.url == TOKEN {
                self.tokens.borrow_mut().pop_front().unwrap()
            } else if let Some(answer) = self.other.borrow().get(&r.url) {
                answer.clone()
            } else {
                (404, vec![], json!({}))
            };
            let data = body.to_string().into_bytes();
            Ok(HttpResponse {
                status,
                headers: headers
                    .into_iter()
                    .map(|(k, v)| (k.to_owned(), v))
                    .chain([("content-type".into(), "application/json".into())])
                    .collect(),
                chunks: Box::pin(Bytes(VecDeque::from([data]))),
                abort: Box::new(Stop),
            })
        })
    }
}

struct Home(PathBuf);
impl Home {
    fn new() -> Self {
        let mut bytes = [0; 8];
        getrandom::fill(&mut bytes).unwrap();
        let path = std::env::temp_dir().join(format!("vis-oauth-{}", oauth::base64url(&bytes)));
        std::fs::create_dir_all(&path).unwrap();
        Self(path)
    }
}
impl Drop for Home {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn def(auth: Value) -> Definition {
    Definition {
        name: "docs".into(),
        spec: json!({"transport":"streamable_http","url":MCP,"auth":auth}),
        managed: false,
    }
}

fn setup(fake: &Rc<Fake>) -> (Home, Rc<Login>, HttpMcp) {
    let home = Home::new();
    let login = Rc::new(Login::new(fake.clone(), home.0.clone()));
    let transport = HttpMcp::new(fake.clone(), Rc::new(ManualClock::default()));
    (home, login, transport)
}

fn query(url: &str) -> BTreeMap<String, String> {
    Seen {
        url: String::new(),
        headers: Headers::new(),
        body: url.split_once('?').unwrap().1.into(),
    }
    .fields()
}

/// Start a browser sign-in that returns to the app and complete it.
async fn sign_in(
    login: &Rc<Login>,
    transport: &HttpMcp,
    def: Definition,
) -> (BTreeMap<String, String>, Result<Value, ApiError>) {
    let row = login
        .start(SettingOwner::Global, def, CallbackMode::App, transport)
        .await
        .unwrap();
    let params = query(row["url"].as_str().unwrap());
    let done = login
        .action(
            row["flow_id"].as_str().unwrap(),
            Action::Complete(format!("{APP}?code=c1&state={}", params["state"])),
        )
        .await;
    (params, done)
}

fn proof_claims(proof: &str, jwk: &Value) -> Value {
    dpop::tests::verify(proof, jwk)
}

#[tokio::test]
async fn encoded_callback_reports_token_rejection() {
    let fake = Fake::new(json!({}), json!({}));
    let (_home, login, transport) = setup(&fake);
    fake.token(
        400,
        vec![],
        json!({"error":"invalid_grant","error_description":"private"}),
    );
    let row = login
        .start(
            SettingOwner::Global,
            def(json!({"client_id":"fixed"})),
            CallbackMode::App,
            &transport,
        )
        .await
        .unwrap();
    let params = query(row["url"].as_str().unwrap());
    let id = row["flow_id"].as_str().unwrap();
    let input = format!(
        "{APP}?code=a%3Ab%3Ac&state={}&iss=https%3A%2F%2Fauth.example.test",
        params["state"]
    );
    assert!(login.action(id, Action::Complete(input)).await.is_err());
    assert_eq!(fake.at(TOKEN)[0].fields()["code"], "a:b:c");
    assert_eq!(
        login.flows.borrow()[id].row["error"],
        "The authorization code was rejected. Start sign-in again in Vis."
    );
}

#[tokio::test]
async fn opaque_colon_delimited_tokens_survive_sign_in() {
    let fake = Fake::new(json!({}), json!({}));
    let (_home, login, transport) = setup(&fake);
    fake.token(
        200,
        vec![],
        json!({"access_token":"id:part:signature","token_type":"Bearer"}),
    );
    let server = def(json!({"client_id":"fixed"}));
    let (_, done) = sign_in(&login, &transport, server.clone()).await;
    assert_eq!(done.unwrap()["status"], "ok");
    assert_eq!(
        login
            .bearer(&SettingOwner::Global, &server, None)
            .await
            .as_deref(),
        Some("id:part:signature")
    );
    for invalid in ["", "a b", "a:b\r\nInjected:bad", "a:b\0"] {
        assert!(!bearer(invalid));
    }
}

#[tokio::test]
async fn a_dpop_sign_in_binds_its_token_and_refreshes_with_a_proof() {
    let fake = Fake::new(
        json!({"dpop_bound_access_tokens_required":true}),
        json!({"dpop_signing_alg_values_supported":["ES256"]}),
    );
    let (home, login, transport) = setup(&fake);
    // The first answer asks for the nonce of the server (RFC 9449 section 8).
    fake.token(
        400,
        vec![("dpop-nonce", "n1".into())],
        json!({"error":"use_dpop_nonce"}),
    );
    fake.token(
        200,
        vec![],
        json!({"access_token":"d1","token_type":"DPoP","expires_in":1,"refresh_token":"r1"}),
    );
    let def = def(json!({"client_id":"fixed"}));
    let (_, done) = sign_in(&login, &transport, def.clone()).await;
    assert_eq!(done.unwrap()["status"], "ok");
    let row = vault(login.path(&SettingOwner::Global, "docs"), Vault::Read)
        .await
        .unwrap();
    assert_eq!(row["token_type"], "DPoP");
    let jwk = row["dpop"]["jwk"].clone();
    let posts = fake.at(TOKEN);
    assert_eq!(posts.len(), 2);
    assert!(
        proof_claims(&posts[0].headers["dpop"], &jwk)
            .get("nonce")
            .is_none()
    );
    let claims = proof_claims(&posts[1].headers["dpop"], &jwk);
    assert_eq!(claims["htm"], "POST");
    assert_eq!(claims["htu"], TOKEN);
    assert_eq!(claims["nonce"], "n1");
    assert!(claims.get("ath").is_none());
    // Each MCP request has a proof bound to the token.
    let Binding::Bound(prover) = login.binding(&SettingOwner::Global, &def, "d1").await else {
        panic!("the token is DPoP-bound");
    };
    let claims = proof_claims(&prover("POST", MCP, Some("m1")).unwrap(), &jwk);
    assert_eq!(claims["htu"], MCP);
    assert_eq!(claims["nonce"], "m1");
    assert_eq!(
        claims["ath"],
        oauth::base64url(&vis_codec::etag::sha256(b"d1"))
    );
    // The token expires within a minute: the refresh keeps the key.
    fake.token(
        200,
        vec![],
        json!({"access_token":"d2","token_type":"DPoP","expires_in":3600}),
    );
    let next = login.bearer(&SettingOwner::Global, &def, None).await;
    assert_eq!(next.as_deref(), Some("d2"));
    let refresh = fake.at(TOKEN).pop().unwrap();
    assert_eq!(refresh.fields()["grant_type"], "refresh_token");
    let claims = proof_claims(&refresh.headers["dpop"], &jwk);
    assert_eq!(claims["nonce"], "n1");
    let row = vault(login.path(&SettingOwner::Global, "docs"), Vault::Read)
        .await
        .unwrap();
    assert_eq!(row["dpop"]["jwk"], jwk);
    drop(home);
}

#[tokio::test]
async fn a_bearer_answer_to_a_dpop_request_keeps_no_key() {
    let fake = Fake::new(json!({}), json!({}));
    let (_home, login, transport) = setup(&fake);
    fake.token(
        200,
        vec![],
        json!({"access_token":"b1","token_type":"Bearer"}),
    );
    let def = def(json!({"client_id":"fixed","dpop":true}));
    let (_, done) = sign_in(&login, &transport, def.clone()).await;
    assert_eq!(done.unwrap()["status"], "ok");
    assert!(fake.at(TOKEN)[0].headers.contains_key("dpop"));
    let row = vault(login.path(&SettingOwner::Global, "docs"), Vault::Read)
        .await
        .unwrap();
    assert_eq!(row["token_type"], "Bearer");
    assert!(row.get("dpop").is_none());
    assert!(matches!(
        login.binding(&SettingOwner::Global, &def, "b1").await,
        Binding::Bearer
    ));
}

#[tokio::test]
async fn a_dpop_bound_vis_sign_in_carries_over() {
    let fake = Fake::new(json!({}), json!({}));
    let (_home, login, _) = setup(&fake);
    let key = dpop::Key::generate().unwrap();
    let mut row = super::tests::vis_row();
    row["token_type"] = "DPoP".into();
    row["dpop"] = key.to_row();
    let path = login.path(&SettingOwner::Global, "docs");
    vault(path, Vault::Save(row)).await.unwrap();
    let def = def(json!({}));
    let status = login
        .status(&SettingOwner::Global, "docs", Some(&def))
        .await;
    assert_eq!(status["is_authorized"], true);
    let access = login.bearer(&SettingOwner::Global, &def, None).await;
    assert_eq!(access.as_deref(), Some("vis-access"));
    let Binding::Bound(prover) = login
        .binding(&SettingOwner::Global, &def, "vis-access")
        .await
    else {
        panic!("the Vis token is DPoP-bound");
    };
    let claims = proof_claims(&prover("GET", MCP, None).unwrap(), &key.to_row()["jwk"]);
    assert_eq!(
        claims["ath"],
        oauth::base64url(&vis_codec::etag::sha256(b"vis-access"))
    );
}

#[tokio::test]
async fn a_refusal_for_scope_signs_in_again_with_both_scopes() {
    let fake = Fake::new(
        json!({"scopes_supported":["files:read"]}),
        json!({"scopes_supported":["files:read","files:write","offline_access"]}),
    );
    let (_home, login, transport) = setup(&fake);
    let def = def(json!({"client_id":"fixed"}));
    fake.token(
        200,
        vec![],
        json!({"access_token":"narrow","token_type":"Bearer"}),
    );
    let (first, _) = sign_in(&login, &transport, def.clone()).await;
    // Without a challenge the sign-in asks for each scope of the resource.
    assert_eq!(first["scope"], "files:read offline_access");
    let row = vault(login.path(&SettingOwner::Global, "docs"), Vault::Read)
        .await
        .unwrap();
    assert_eq!(row["requested_scope"], "files:read offline_access");
    // A call with the narrow token gets 403 insufficient_scope.
    let _ = transport.connect_for(&def, Some("narrow")).await;
    fake.token(
        200,
        vec![],
        json!({"access_token":"wide","token_type":"Bearer"}),
    );
    let (second, _) = sign_in(&login, &transport, def).await;
    assert_eq!(second["scope"], "files:read offline_access files:write");
}

#[tokio::test]
async fn a_server_that_reads_client_documents_gets_the_vis_document() {
    let document: Value = serde_json::from_str(include_str!(
        "../../../../../../../contract/oauth/mcp-client.json"
    ))
    .unwrap();
    let fake = Fake::new(
        json!({}),
        json!({"client_id_metadata_document_supported":true}),
    );
    fake.other
        .borrow_mut()
        .insert(CLIENT_DOCUMENT.into(), (200, vec![], document));
    let (_home, login, transport) = setup(&fake);
    fake.token(200, vec![], json!({"access_token":"t1"}));
    let (params, done) = sign_in(&login, &transport, def(json!({}))).await;
    assert_eq!(params["client_id"], CLIENT_DOCUMENT);
    assert_eq!(done.unwrap()["status"], "ok");
    assert_eq!(fake.at(TOKEN)[0].fields()["client_id"], CLIENT_DOCUMENT);
    // A configured document is used as it is.
    let custom = "https://example.test/client.json";
    let start = login
        .start(
            SettingOwner::Global,
            def(json!({"client_metadata_url":custom})),
            CallbackMode::App,
            &transport,
        )
        .await
        .unwrap();
    assert_eq!(query(start["url"].as_str().unwrap())["client_id"], custom);
    // `false` turns documents off: then registration must give the client.
    let refused = login
        .start(
            SettingOwner::Global,
            def(json!({"client_metadata_url":false})),
            CallbackMode::App,
            &transport,
        )
        .await
        .unwrap_err();
    assert!(
        refused
            .envelope()
            .to_string()
            .contains("registration endpoint")
    );
    // A document that does not list the redirect is not used.
    fake.other.borrow_mut().insert(
        CLIENT_DOCUMENT.into(),
        (
            200,
            vec![],
            json!({"client_id":CLIENT_DOCUMENT,"redirect_uris":[]}),
        ),
    );
    assert!(
        login
            .start(
                SettingOwner::Global,
                def(json!({})),
                CallbackMode::App,
                &transport
            )
            .await
            .is_err()
    );
}

#[test]
fn a_loopback_redirect_matches_without_its_port() {
    assert_eq!(
        without_loopback_port("http://127.0.0.1:43123/mcp-callback"),
        "http://127.0.0.1/mcp-callback"
    );
    assert_eq!(without_loopback_port(APP), APP);
}

#[tokio::test]
async fn client_credentials_get_a_token_with_no_browser() {
    let fake = Fake::new(
        json!({"scopes_supported":["read"]}),
        json!({"token_endpoint_auth_methods_supported":["client_secret_post"]}),
    );
    let (_home, login, transport) = setup(&fake);
    let def = def(
        json!({"grant":"client_credentials","client_id":"svc","client_secret":"s3",
        "issuer":"https://auth.example.test"}),
    );
    let refused = login
        .start(
            SettingOwner::Global,
            def.clone(),
            CallbackMode::App,
            &transport,
        )
        .await
        .unwrap_err();
    assert_eq!(
        refused.envelope()["error"]["message"],
        "MCP server 'docs' signs in without a browser: its `auth.grant` is client_credentials."
    );
    fake.token(
        200,
        vec![],
        json!({"access_token":"m1","token_type":"Bearer","expires_in":3600,"refresh_token":"no"}),
    );
    let access = login
        .grant(&SettingOwner::Global, &def, &transport)
        .await
        .unwrap();
    assert_eq!(access, "m1");
    let fields = fake.at(TOKEN)[0].fields();
    assert_eq!(fields["grant_type"], "client_credentials");
    assert_eq!(fields["client_id"], "svc");
    assert_eq!(fields["client_secret"], "s3");
    assert_eq!(fields["scope"], "read");
    assert_eq!(fields["resource"], MCP);
    let row = vault(login.path(&SettingOwner::Global, "docs"), Vault::Read)
        .await
        .unwrap();
    assert!(row.get("refresh_token").is_none());
    assert_eq!(row["grant"], "client_credentials");
    assert_eq!(
        login
            .bearer(&SettingOwner::Global, &def, None)
            .await
            .as_deref(),
        Some("m1")
    );
    // The token of a grant is not the token of a browser sign-in.
    let browser = self::def(json!({"client_id":"svc","issuer":"https://auth.example.test"}));
    assert_eq!(
        login.bearer(&SettingOwner::Global, &browser, None).await,
        None
    );
    // A refusal is the answer, with no second try.
    fake.token(401, vec![], json!({"error":"invalid_client"}));
    let refused = login
        .grant(&SettingOwner::Global, &def, &transport)
        .await
        .unwrap_err();
    assert_eq!(
        refused.envelope()["error"]["message"],
        "MCP server 'docs': the token endpoint answered HTTP 401 (invalid_client)."
    );
}

#[tokio::test]
async fn a_jwt_bearer_grant_reads_its_assertion_and_signs_its_client() {
    let fake = Fake::new(json!({}), json!({}));
    let (home, login, transport) = setup(&fake);
    let key = dpop::Key::generate().unwrap();
    let pem = format!(
        "-----BEGIN PRIVATE KEY-----\n{}\n-----END PRIVATE KEY-----\n",
        key.to_row()["private_key"].as_str().unwrap()
    );
    let assertion = home.0.join("assertion.jwt");
    std::fs::write(&assertion, "workload.jwt\n").unwrap();
    let def = def(
        json!({"grant":"jwt_bearer","client_id":"svc","private_key":pem,
        "assertion_file":assertion.to_str().unwrap()}),
    );
    fake.token(200, vec![], json!({"access_token":"j1"}));
    login
        .grant(&SettingOwner::Global, &def, &transport)
        .await
        .unwrap();
    let fields = fake.at(TOKEN)[0].fields();
    assert_eq!(
        fields["grant_type"],
        "urn:ietf:params:oauth:grant-type:jwt-bearer"
    );
    assert_eq!(fields["assertion"], "workload.jwt");
    assert_eq!(
        fields["client_assertion_type"],
        "urn:ietf:params:oauth:client-assertion-type:jwt-bearer"
    );
    let signed = &fields["client_assertion"];
    let claims: Value = serde_json::from_slice(
        &vis_codec::base64::base64_decode(
            &signed
                .split('.')
                .nth(1)
                .unwrap()
                .replace('-', "+")
                .replace('_', "/"),
        )
        .unwrap(),
    )
    .unwrap();
    assert_eq!(claims["iss"], "svc");
    assert_eq!(claims["aud"], "https://auth.example.test");
    assert!(!fields.contains_key("client_id"));
    // A project server cannot make the gateway read a file.
    let project = SettingOwner::Project("p1".into());
    let refused = login.grant(&project, &def, &transport).await.unwrap_err();
    assert_eq!(
        refused.envelope()["error"]["message"],
        "MCP server 'docs': only a server of the user settings can read `auth.private_key_file`."
            .replace("private_key_file", "assertion_file")
    );
    let missing = self::def(json!({"grant":"jwt_bearer","client_id":"svc"}));
    let refused = login
        .grant(&SettingOwner::Global, &missing, &transport)
        .await
        .unwrap_err();
    assert_eq!(
        refused.envelope()["error"]["message"],
        "MCP server 'docs': `auth` has no `assertion` for the grant `jwt_bearer`."
    );
}

#[tokio::test]
async fn an_enterprise_grant_exchanges_the_identity_token_first() {
    let fake = Fake::new(json!({}), json!({}));
    let idp = "https://idp.example.test/token";
    fake.other
        .borrow_mut()
        .insert(idp.into(), (200, vec![], json!({"access_token":"jag"})));
    let (_home, login, transport) = setup(&fake);
    let def = def(json!({"grant":"enterprise_managed","client_id":"svc",
        "idp_token_endpoint":idp,"idp_id_token":"person","idp_client_id":"idpc"}));
    fake.token(200, vec![], json!({"access_token":"e1"}));
    let access = login
        .grant(&SettingOwner::Global, &def, &transport)
        .await
        .unwrap();
    assert_eq!(access, "e1");
    let exchange = fake.at(idp)[0].fields();
    assert_eq!(
        exchange["grant_type"],
        "urn:ietf:params:oauth:grant-type:token-exchange"
    );
    assert_eq!(
        exchange["requested_token_type"],
        "urn:ietf:params:oauth:token-type:id-jag"
    );
    assert_eq!(exchange["subject_token"], "person");
    assert_eq!(exchange["audience"], "https://auth.example.test");
    assert_eq!(exchange["resource"], MCP);
    assert_eq!(exchange["client_id"], "idpc");
    let fields = fake.at(TOKEN)[0].fields();
    assert_eq!(
        fields["grant_type"],
        "urn:ietf:params:oauth:grant-type:jwt-bearer"
    );
    assert_eq!(fields["assertion"], "jag");
    let none = self::def(json!({"grant":"enterprise_managed","idp_id_token":"person"}));
    let refused = login
        .grant(&SettingOwner::Global, &none, &transport)
        .await
        .unwrap_err();
    assert_eq!(
        refused.envelope()["error"]["message"],
        "MCP server 'docs': found no token endpoint of the identity provider."
    );
}
