//! Owner claim against the real installation record, ledgers and anchors.
mod sharing;
use super::*;
use crate::client_proof::{site::Site, tests::pair};
use crate::identity_files::bootstrap::verify_genesis;
use vis_contract::agents::{AgentRole, AgentStatus};
use vis_crypto::{
    IdentityId,
    genesis::{
        Kind, body,
        history::{Head, History, Journal, Record},
    },
    jws::{Context, Purpose},
};

/// No key of these fixtures ever rotates.
struct Fixed;
impl Journal for Fixed {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        *id.as_bytes() == seal
    }
    fn append(&mut self, _: IdentityId, _: Head, _: Head, _: &Record) -> bool {
        false
    }
}

struct Key {
    id: IdentityId,
    seed: u8,
    raw: Vec<u8>,
}

impl Key {
    fn new(kind: Kind, seed: u8) -> Self {
        let (keys, spare) = (pair(seed), pair(seed + 1));
        let doc = body(
            kind,
            &keys.public_keys().unwrap(),
            &spare.public_keys().unwrap(),
        )
        .unwrap();
        let id = IdentityId::from_genesis(&doc).unwrap();
        let sign = |seed, purpose| Self::proof(id, seed, purpose, &doc);
        let raw = vis_codec::json::to_vec(
            &[
                doc.clone(),
                sign(seed, Purpose::Genesis),
                sign(seed + 1, Purpose::GenesisRecovery),
            ]
            .map(|b| String::from_utf8(b).unwrap()),
        )
        .unwrap();
        Self { id, seed, raw }
    }
    fn proof(signer: IdentityId, seed: u8, purpose: Purpose, bytes: &[u8]) -> Vec<u8> {
        let context = Context {
            signer,
            epoch: 0,
            purpose,
        };
        pair(seed).sign(context, bytes).unwrap()
    }
    fn sign(&self, purpose: Purpose, bytes: &[u8]) -> Vec<u8> {
        Self::proof(self.id, self.seed, purpose, bytes)
    }
}

fn installed<'a>(
    host: &'a Host,
) -> Installed<impl Fn(&str) -> Result<&'a Memory, StoreError> + 'a> {
    Installed::new(&host.root, &host.home, |_: &str| Ok(&host.vault))
}

fn remote(name: &str) -> (Host, Zeroizing<[u8; 32]>, IdentityId) {
    let host = Host::new(name);
    host.grant(false, true);
    host.provision();
    let run = |action: &dyn Fn(Startup<'_>) -> Result<[u8; 32], StoreError>| {
        with_host(&host.root, &host.home, |_| Ok(&host.vault), action).unwrap()
    };
    let secret = run(&|s| Ok(*s.invite_owner(&host.home)?.expose()));
    let gateway = with_host(
        &host.root,
        &host.home,
        |_| Ok(&host.vault),
        |s| Ok(s.gateway_genesis(&host.home)?.id()),
    )
    .unwrap();
    (host, Zeroizing::new(secret), gateway)
}

/// One full claim. `signer` signs the ownership proof.
fn claim<I: crate::client_proof::site::Installation>(
    site: &mut Site<I>,
    gateway: IdentityId,
    secret: &Zeroizing<[u8; 32]>,
    (human, client, signer): (&Key, &Key, &Key),
) -> Result<(), vis_crypto::jws::Invalid> {
    let evidence = [human.raw.clone(), client.raw.clone()];
    let (attempt, doc) = site.begin_claim(secret.clone(), evidence, [9; 32])?;
    let challenge = Startup::owner_challenge(gateway, secret).unwrap();
    site.finish_claim(
        &attempt,
        &signer.sign(Purpose::InstallationOwner, &challenge),
        &human.sign(Purpose::ClientEnrollment, &doc),
        &client.sign(Purpose::ClientProof, &doc),
    )
}

#[test]
fn an_invited_owner_claims_once_and_returns_after_restart() {
    let (host, secret, gateway) = remote("site-claim");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    let mut site = Site::open(installed(&host), &host.root).unwrap();
    assert!(site.state().is_err());

    // A wrong secret leaves the pending attempt of the invited person alone.
    let evidence = [alice.raw.clone(), phone.raw.clone()];
    let (attempt, doc) = site
        .begin_claim(secret.clone(), evidence.clone(), [9; 32])
        .unwrap();
    let wrong = Zeroizing::new([1; 32]);
    assert!(site.begin_claim(wrong, evidence, [9; 32]).is_err());
    let challenge = Startup::owner_challenge(gateway, &secret).unwrap();
    site.finish_claim(
        &attempt,
        &alice.sign(Purpose::InstallationOwner, &challenge),
        &alice.sign(Purpose::ClientEnrollment, &doc),
        &phone.sign(Purpose::ClientProof, &doc),
    )
    .unwrap();
    assert!(site.state().is_ok());
    assert!(claim(&mut site, gateway, &secret, (&bob, &laptop, &bob)).is_err());
    drop(site);

    let mut site = Site::open(installed(&host), &host.root).unwrap();
    let state = site.state().unwrap();
    let saved = |kind, key: &Key| state.evidence.load(kind, key.id.as_bytes());
    assert!(saved(Kind::Human, &alice).is_ok());
    assert!(saved(Kind::Client, &phone).is_ok());
    assert!(saved(Kind::Human, &bob).is_err());
    assert!(claim(&mut site, gateway, &secret, (&bob, &laptop, &bob)).is_err());
}

#[test]
fn a_failed_claim_assigns_nobody_and_can_be_repeated() {
    let (host, secret, gateway) = remote("site-retry");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let bob = Key::new(Kind::Human, 50);
    let mut site = Site::open(installed(&host), &host.root).unwrap();
    // Everything is prepared here, but another person signed the ownership.
    assert!(claim(&mut site, gateway, &secret, (&alice, &phone, &bob)).is_err());
    assert!(site.state().is_err());
    assert!(site.finish_claim(&[0; 32], b"", b"", b"").is_err());
    drop(site);
    let mut site = Site::open(installed(&host), &host.root).unwrap();
    assert!(site.state().is_err());
    claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
}

#[test]
fn an_owner_without_complete_state_never_starts_again() {
    let (host, secret, gateway) = remote("site-lost");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let mut site = Site::open(installed(&host), &host.root).unwrap();
    claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
    drop(site);
    let dir = fs::read_dir(&host.root)
        .unwrap()
        .map(|e| e.unwrap().path())
        .find(|p| p.is_dir())
        .unwrap();
    for name in ["admission-anchor", "login-anchor", "login", "people"] {
        let saved = host.dir.join("saved");
        fs::rename(dir.join(name), &saved).unwrap();
        assert!(Site::open(installed(&host), &host.root).is_err(), "{name}");
        fs::DirBuilder::new()
            .mode(0o700)
            .create(dir.join(name))
            .unwrap();
        assert!(Site::open(installed(&host), &host.root).is_err(), "{name}");
        fs::remove_dir_all(dir.join(name)).unwrap();
        fs::rename(&saved, dir.join(name)).unwrap();
        assert!(Site::open(installed(&host), &host.root).is_ok(), "{name}");
    }
}

#[test]
fn a_ticket_past_its_access_period_is_refused() {
    let (host, secret, gateway) = remote("site-expired");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let mut site = Site::open(installed(&host), &host.root).unwrap();
    claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
    super::contract::resources_and_expiry(
        &mut site,
        super::contract::Device {
            id: phone.id,
            sign: &|doc| phone.sign(Purpose::ClientProof, doc),
        },
        &host.root,
    );
}

/// One request through the HTTP entry. `None` is a refusal.
async fn post(
    operation: &str,
    headers: &[(&str, &str)],
    body: serde_json::Value,
) -> Option<serde_json::Value> {
    use http_body_util::Full;
    let path = format!("/v1/identity/{operation}");
    assert!(crate::server::identity::accepts(&path));
    let mut request = hyper::Request::post(path)
        .header("host", "vis.test")
        .header("content-type", "application/json");
    for (name, value) in headers {
        request = request.header(*name, *value);
    }
    let request = request
        .body(Full::new(hyper::body::Bytes::from(body.to_string())))
        .unwrap();
    let (status, headers, body) = crate::server::identity::probe(request).await;
    assert_eq!(headers["cache-control"], "no-store");
    if status != 200 {
        assert_eq!((status, body.len()), (403, 0));
        return None;
    }
    Some(serde_json::from_slice(&body).unwrap())
}

#[tokio::test(flavor = "current_thread")]
async fn the_signer_is_served_only_by_an_activated_gateway_that_embeds_it() {
    let _turn = crate::server::identity::alone().await;
    use http_body_util::Full;
    let path = "/v1/identity/signer";
    assert!(!crate::server::identity::accepts(path));
    let (host, _, _) = remote("site-signer");
    restart(&host);
    assert!(crate::server::identity::accepts(path));
    let request = |path: &str| {
        hyper::Request::get(path)
            .header("host", "vis.test")
            .body(Full::new(hyper::body::Bytes::new()))
            .unwrap()
    };
    let (status, headers, body) = crate::server::identity::probe(request(path)).await;
    if cfg!(vis_identity_signer) {
        assert_eq!((status, &body[..4]), (200, b"\0asm".as_slice()));
        assert_eq!(headers["content-type"], "application/wasm");
    } else {
        assert_eq!((status, body.len()), (403, 0));
    }
    let query = format!("{path}?x=1");
    let (status, _, body) = crate::server::identity::probe(request(&query)).await;
    assert_eq!((status, body.len()), (403, 0));
    crate::server::identity::close();
}

async fn claim_over_http(
    host: &Host,
    secret: &[u8; 32],
    gateway: IdentityId,
    alice: &Key,
    phone: &Key,
) {
    use serde_json::json;
    let text = |bytes: Vec<u8>| String::from_utf8(bytes).unwrap();
    assert!(!crate::server::identity::accepts("/v1/identity/status"));
    let _portal = crate::server::identity::PortalGuard;
    restart(host);
    let status = post("status", &[], json!({})).await.unwrap();
    assert_eq!(
        status,
        json!({"gateway": gateway.as_bytes(), "claimed": false})
    );
    let login = json!({"client": phone.id.as_bytes()});
    assert!(post("login/begin", &[], login.clone()).await.is_none());

    let begin = json!({"secret": *secret, "human": text(alice.raw.clone()),
        "client": text(phone.raw.clone()), "nonce": vec![9; 32]});
    let foreign = [("origin", "https://evil.test")];
    assert!(post("claim/begin", &foreign, begin.clone()).await.is_none());
    let same = [("origin", "https://vis.test")];
    let reply = post("claim/begin", &same, begin.clone()).await.unwrap();
    let document = reply["document"].as_str().unwrap().as_bytes();
    let challenge = Startup::owner_challenge(gateway, secret).unwrap();
    let junk = json!({"attempt": vec![0; 32], "owner": "", "human": "", "client": ""});
    assert!(post("claim/finish", &[], junk).await.is_none());
    let finish = json!({
        "attempt": reply["attempt"],
        "owner": text(alice.sign(Purpose::InstallationOwner, &challenge)),
        "human": text(alice.sign(Purpose::ClientEnrollment, document)),
        "client": text(phone.sign(Purpose::ClientProof, document)),
    });
    assert!(post("claim/finish", &[], finish.clone()).await.is_some());
    assert!(post("claim/finish", &[], finish).await.is_none());
    assert!(post("claim/begin", &[], begin).await.is_none());
}

struct Remote<'a> {
    host: &'a Host,
    runtime: &'a tokio::runtime::Runtime,
}
impl super::contract::Fixture for Remote<'_> {
    fn visit<T>(&self, run: impl AsyncFnOnce(&super::contract::Http<'_, '_>) -> T) -> T {
        restart(self.host);
        let _portal = crate::server::identity::PortalGuard;
        self.runtime.block_on(run(&super::contract::Http::Remote))
    }
    fn expire(
        &self,
        phone: &super::contract::Device<'_>,
        period: super::contract::Period,
    ) -> String {
        super::contract::expired_ticket(&mut reopened(self.host), phone, period)
    }
    fn revoke(&self, device: IdentityId) {
        let mut site = reopened(self.host);
        let authority = &site.state().unwrap().authority;
        authority
            .revoke(authority.approved(device).unwrap())
            .unwrap();
    }
}

#[test]
fn owner_contract_remote() {
    use super::contract::{Device, lifecycle};
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .unwrap();
    let _turn = runtime.block_on(crate::server::identity::alone());
    let (host, secret, gateway) = remote("site-contract");
    let alice = Key::new(Kind::Human, 7);
    let phone = Key::new(Kind::Client, 40);
    let other = Key::new(Kind::Client, 60);
    runtime.block_on(claim_over_http(&host, &secret, gateway, &alice, &phone));
    lifecycle(
        &Remote {
            host: &host,
            runtime: &runtime,
        },
        gateway,
        alice.id,
        Device {
            id: phone.id,
            sign: &|doc| phone.sign(Purpose::ClientProof, doc),
        },
        Device {
            id: other.id,
            sign: &|doc| other.sign(Purpose::ClientProof, doc),
        },
    );
}

#[test]
fn only_a_remote_installation_opens_a_portal() {
    let host = Host::new("site-local");
    host.grant(true, true);
    let platform = |_: &str| -> Result<&'static Memory, StoreError> { panic!("vault") };
    assert!(matches!(
        open_site(&host.root, &host.home, platform),
        Ok(None)
    ));
    assert!(open_site(&host.root, &host.dir, platform).is_err());
}

#[test]
fn the_owner_link_names_the_gateway_and_carries_the_live_secret() {
    let host = Host::new("site-link");
    host.grant(false, true);
    host.provision();
    let run = |s: Startup<'_>| owner_link(&s);
    let issue = || with_host(&host.root, &host.home, |_| Ok(&host.vault), run);
    let link = issue().unwrap();
    // One invitation per installation, also when its link was lost.
    assert!(issue().is_err());
    let (id, secret) = link
        .strip_prefix("vis://owner/")
        .unwrap()
        .split_once('#')
        .unwrap();
    let site = Site::open(installed(&host), &host.root).unwrap();
    let hex = |bytes: &[u8]| bytes.iter().map(|b| format!("{b:02x}")).collect::<String>();
    assert_eq!(id, hex(site.gateway().as_bytes()));
    let mut live = [0; 32];
    for (byte, at) in live.iter_mut().zip((0..64).step_by(2)) {
        *byte = u8::from_str_radix(&secret[at..at + 2], 16).unwrap();
    }
    let check = |secret: &[u8; 32]| {
        with_host(
            &host.root,
            &host.home,
            |_| Ok(&host.vault),
            |s| s.check_invitation(&host.home, secret),
        )
    };
    assert!(check(&live).is_ok());
    live[0] ^= 1;
    assert!(check(&live).is_err());
}

fn hex(bytes: &[u8]) -> String {
    bytes.iter().map(|b| format!("{b:02x}")).collect()
}

fn text(bytes: Vec<u8>) -> String {
    String::from_utf8(bytes).unwrap()
}

/// Stop the portal, if any, and reopen its state from disk.
fn reopened(
    host: &Host,
) -> Site<Installed<impl Fn(&str) -> Result<&'static Memory, StoreError> + use<>>> {
    crate::server::identity::close();
    let vault: &'static Memory = Box::leak(Box::new(Memory(vis_codec::lock::Lock::new(
        host.vault.0.lock().clone(),
    ))));
    let installed = Installed::new(&host.root, &host.home, move |_: &str| Ok(vault));
    Site::open(installed, &host.root).unwrap()
}

fn restart(host: &Host) {
    crate::server::identity::install(Box::new(reopened(host)));
}

/// A gateway restart that must succeed.
async fn cold_start(
    host: &Host,
    gateway: IdentityId,
) -> (
    crate::store::project_admin::ProjectStore,
    std::thread::JoinHandle<()>,
) {
    let (store, worker, attached) = reopen(host, gateway).await;
    assert!(attached);
    (store, worker)
}

/// A new store and portal on the same databases, as after a gateway restart. The last
/// value says whether the portal took the projects.
async fn reopen(
    host: &Host,
    gateway: IdentityId,
) -> (
    crate::store::project_admin::ProjectStore,
    std::thread::JoinHandle<()>,
    bool,
) {
    use crate::client_proof::site::projects::Projects;
    use crate::store::{backend::Backend, project_admin::ProjectAdmin};
    let main = Backend::Sqlite(host.home.join("main").to_str().unwrap().into());
    let (store, admin, worker) = ProjectAdmin::fixture(main, host.home.clone(), gateway)
        .await
        .unwrap();
    restart(host);
    let projects = Projects::start(store.clone(), admin).await.unwrap();
    let attached = try_serve(host, projects);
    (store, worker, attached)
}

/// The stored identity of one person, somewhere below the gateway root.
fn identity_file(root: &Path, id: &IdentityId) -> std::path::PathBuf {
    let name = format!("{}.genesis", vis_codec::etag::sha256_hex(id.as_bytes()));
    let mut folders = vec![root.to_owned()];
    while let Some(folder) = folders.pop() {
        for entry in std::fs::read_dir(folder).unwrap() {
            let path = entry.unwrap().path();
            if path.is_dir() {
                folders.push(path);
            } else if path.ends_with(&name) {
                return path;
            }
        }
    }
    panic!("no identity file {name}");
}

async fn archive(store: &crate::store::project_admin::ProjectStore, id: &str, archived: bool) {
    let id = id.to_owned();
    store
        .call(move |mut requests| {
            let patch = vis_store::ProjectPatch {
                archived: Some(archived),
                ..Default::default()
            };
            requests.db().project_update(&id, &patch).map(drop)
        })
        .await
        .unwrap();
}

/// Start the portal again from disk, now with the main store.
fn serve(host: &Host, projects: crate::client_proof::site::projects::Projects) {
    assert!(try_serve(host, projects));
}

/// The rows whose work the host was told to stop.
static ENDED_WORK: vis_codec::lock::Lock<Vec<String>> = vis_codec::lock::Lock::new(Vec::new());

/// The login lock of the served site. A test that serves holds `alone`.
static SERVED: vis_codec::lock::Lock<
    Option<
        std::sync::Weak<
            crate::client_proof::authority::Authority<crate::client_proof::roster::Roster>,
        >,
    >,
> = vis_codec::lock::Lock::new(None);

fn try_serve(host: &Host, projects: crate::client_proof::site::projects::Projects) -> bool {
    use crate::client_proof::{portal::Portal, site::council::Places};
    crate::server::identity::close();
    let items = host.vault.0.lock();
    let items = items.iter().map(|(k, v)| (*k, v.clone())).collect();
    let vault: &'static Memory = Box::leak(Box::new(Memory(vis_codec::lock::Lock::new(items))));
    let installed = Installed::new(&host.root, &host.home, move |_: &str| Ok(vault));
    let mut site = Site::open(installed, &host.root).unwrap();
    let places = Places {
        main: crate::client_proof::site::council::MainStore::Remote(host.home.join("main")),
        council: host.home.join("council"),
    };
    if site.attach(projects, places).is_err() {
        return false;
    }
    SERVED.set(
        site.state()
            .ok()
            .map(|state| std::sync::Arc::downgrade(&state.authority)),
    );
    site.on_removal(std::sync::Arc::new(|row, stopped| {
        stopped();
        ENDED_WORK.lock().push(row);
        Box::pin(async { Ok(()) })
    }));
    crate::server::identity::install(Box::new(site));
    true
}

/// Log in with the device key. Returns the authorization header.
async fn login(device: &Key) -> Option<String> {
    use serde_json::json;
    let reply = post("login/begin", &[], json!({"client": device.id.as_bytes()})).await?;
    let document = reply["document"].as_str().unwrap().as_bytes();
    let proof = text(device.sign(Purpose::ClientProof, document));
    let reply = post(
        "login/finish",
        &[],
        json!({"attempt": reply["attempt"], "proof": proof}),
    )
    .await?;
    let ticket = reply["ticket"].as_str().unwrap();
    Some(format!(
        "Vis-Identity {}.{ticket}",
        hex(device.id.as_bytes())
    ))
}

/// Everything the invited browser does. Returns the code it shows.
async fn join(link: &str, person: &Key, device: &Key, name: Option<&str>) -> Option<String> {
    join_changed(link, person, device, name, |_| ()).await
}

/// Join, but let `change` alter the signed reply before it is sent.
async fn join_changed(
    link: &str,
    person: &Key,
    device: &Key,
    name: Option<&str>,
    change: impl FnOnce(&mut serde_json::Value),
) -> Option<String> {
    use crate::client_proof::invitation::admission::return_qr;
    use serde_json::json;
    let begin = json!({"scan": link, "human": text(person.raw.clone()),
        "client": text(device.raw.clone()), "nonce": vec![9; 32]});
    let reply = post("join/begin", &[], begin).await?;
    let document = reply["document"].as_str().unwrap().as_bytes();
    let human = person.sign(Purpose::ClientEnrollment, document);
    let client = device.sign(Purpose::ClientProof, document);
    let code = return_qr(document, &human, &client);
    let receipt = vis_codec::etag::sha256(code.as_bytes());
    let genesis = verify_genesis(Kind::Human, &person.raw).unwrap();
    let genesis = History::restore(genesis, [], &Fixed).unwrap();
    let profile = vis_crypto::genesis::profile::View {
        id: receipt,
        revision: 1,
        name,
    }
    .sign(&genesis, &Fixed, &pair(person.seed))
    .unwrap();
    let mut finish = json!({"attempt": reply["attempt"], "human": text(human),
        "client": text(client), "name": name, "profile": text(profile)});
    change(&mut finish);
    let reply = post("join/finish", &[], finish.clone()).await?;
    assert_eq!(reply, json!({"receipt": receipt}));
    assert!(post("join/finish", &[], finish).await.is_none());
    Some(code)
}

#[tokio::test(flavor = "current_thread")]
async fn the_owner_admits_one_person_who_never_manages_the_gateway() {
    let _turn = crate::server::identity::alone().await;
    use serde_json::json;
    let (host, secret, gateway) = remote("site-invite");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    let (eve, tablet) = (Key::new(Kind::Human, 70), Key::new(Kind::Client, 80));
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
    }
    restart(&host);
    let owner = login(&phone).await.unwrap();
    let alice_auth = [("authorization", owner.as_str())];
    let empty = || json!({});
    let link = |reply: &serde_json::Value| reply["link"].as_str().unwrap().to_owned();
    let decide = |shown: &serde_json::Value, allow: bool| json!({"request": shown["request"], "allow": allow});
    assert!(post("invite", &[], empty()).await.is_none());
    assert!(login(&laptop).await.is_none());

    // A declined person gets nothing.
    let page = json!({"page": "http://127.0.0.1:5373"});
    let issued = post("invite", &alice_auth, page).await.unwrap();
    assert_eq!(issued["pages"][0]["address"], "http://127.0.0.1:5373");
    assert!(
        issued["pages"][0]["link"]
            .as_str()
            .unwrap()
            .starts_with("http://127.0.0.1:5373/#/identity?invite=vis%3A")
    );
    assert!(issued["pages"][0]["modules"].is_array());
    assert!(
        join("vis://invite/person/0#0", &eve, &tablet, None)
            .await
            .is_none()
    );
    let code = join(&link(&issued), &eve, &tablet, None).await.unwrap();
    let shown = post("invite/scan", &alice_auth, json!({"scan": code}))
        .await
        .unwrap();
    assert_eq!(shown["name"], json!(null));
    assert!(
        post("invite/decide", &alice_auth, decide(&shown, false))
            .await
            .is_some()
    );
    assert!(
        post("invite/decide", &alice_auth, decide(&shown, true))
            .await
            .is_none()
    );
    assert!(login(&tablet).await.is_none());

    // A new invitation cancels the old one, and a wrong code ends the request.
    let old = post("invite", &alice_auth, empty()).await.unwrap();
    let issued = post("invite", &alice_auth, empty()).await.unwrap();
    assert!(
        join(&link(&old), &bob, &laptop, Some("Bob"))
            .await
            .is_none()
    );
    let code = join(&link(&issued), &bob, &laptop, Some("Bob"))
        .await
        .unwrap();
    assert!(join(&link(&issued), &eve, &tablet, None).await.is_none());
    let wrong = format!("vis://applicant#{}", "0".repeat(64));
    assert!(
        post("invite/scan", &alice_auth, json!({"scan": wrong}))
            .await
            .is_none()
    );
    assert!(
        post("invite/scan", &alice_auth, json!({"scan": code}))
            .await
            .is_none()
    );

    // The request belongs to the login that created it.
    let issued = post("invite", &alice_auth, empty()).await.unwrap();
    let code = join(&link(&issued), &bob, &laptop, Some("Bob"))
        .await
        .unwrap();
    let next = login(&phone).await.unwrap();
    let next = [("authorization", next.as_str())];
    assert!(
        post("invite/scan", &next, json!({"scan": code}))
            .await
            .is_none()
    );

    let issued = post("invite", &next, empty()).await.unwrap();
    let code = join(&link(&issued), &bob, &laptop, Some("Bob"))
        .await
        .unwrap();
    let shown = post("invite/scan", &next, json!({"scan": code}))
        .await
        .unwrap();
    assert_eq!(
        (&shown["name"], &shown["role"], &shown["human"]),
        (
            &json!("Bob"),
            &json!("Member"),
            &json!(hex(bob.id.as_bytes()))
        )
    );
    assert!(login(&laptop).await.is_none());
    assert!(
        post("invite/decide", &next, decide(&shown, true))
            .await
            .is_some()
    );

    // A refused member leaves the pending invitation of the owner alone.
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    let issued = post("invite", &next, empty()).await.unwrap();
    assert!(post("invite", &bob_auth, empty()).await.is_none());
    let code = join(&link(&issued), &eve, &tablet, None).await.unwrap();
    assert!(
        post("invite/scan", &bob_auth, json!({"scan": code}))
            .await
            .is_none()
    );
    let shown = post("invite/scan", &next, json!({"scan": code}))
        .await
        .unwrap();
    assert!(
        post("invite/decide", &bob_auth, decide(&shown, true))
            .await
            .is_none()
    );
    assert!(
        post("invite/decide", &next, decide(&shown, false))
            .await
            .is_some()
    );

    for round in 0..2 {
        if round == 1 {
            restart(&host);
        }
        let member = login(&laptop).await.unwrap();
        let bob_auth = [("authorization", member.as_str())];
        let session = post("session", &bob_auth, empty()).await.unwrap();
        assert_eq!(
            session,
            json!({"human": bob.id.as_bytes(), "role": "Member"})
        );
        for operation in ["people", "invite"] {
            assert!(post(operation, &bob_auth, empty()).await.is_none());
        }
        let owner = login(&phone).await.unwrap();
        let people = post("people", &[("authorization", owner.as_str())], empty())
            .await
            .unwrap();
        assert_eq!(
            people["people"],
            json!([
                {"human": hex(alice.id.as_bytes()), "name": null, "role": "Owner"},
                {"human": hex(bob.id.as_bytes()), "name": "Bob", "role": "Member", "admission": people["people"][1]["admission"], "allow_models":false},
            ])
        );
        assert!(login(&tablet).await.is_none());
    }
}

// USER-18: real admission and HTTP checks. Keep Guest coverage even though the
// browser invitation form only issues Member invitations.
#[tokio::test(flavor = "current_thread")]
async fn a_guest_login_has_no_personal_workspace() {
    let _turn = crate::server::identity::alone().await;
    use serde_json::json;
    use vis_gateway_core::membership::Role;
    let (host, secret, gateway) = remote("site-guest");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    let mut site = Site::open(installed(&host), &host.root).unwrap();
    claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
    drop(site);
    let mut site = reopened(&host);
    let device = phone.id.as_bytes();
    let (attempt, document) = site.begin_login(device).unwrap();
    let proof = phone.sign(Purpose::ClientProof, &document);
    let owner = site.finish_login(&attempt, &proof).unwrap();
    let (_, target, _) = site.resume(device, owner.ticket()).unwrap();
    let issued = site.invite(target, &owner, Role::Guest).unwrap();
    let token = format!("Vis-Identity {}.{}", hex(device), hex(owner.ticket()));
    let auth = [("authorization", token.as_str())];
    crate::server::identity::install(Box::new(site));
    let code = join(&issued.link, &bob, &laptop, None).await.unwrap();
    let shown = post("invite/scan", &auth, json!({"scan": code}))
        .await
        .unwrap();
    let allow = json!({"request": shown.get("request").unwrap(), "allow": true});
    post("invite/decide", &auth, allow).await.unwrap();
    let token = login(&laptop).await.unwrap();
    let guest = [("authorization", token.as_str())];
    assert_eq!(
        post("session", &guest, json!({})).await,
        Some(json!({"human": bob.id.as_bytes(), "role": "Guest"}))
    );
    assert!(
        post("personal", &guest, json!({"offset": 0}))
            .await
            .is_none()
    );
    assert!(post("people", &guest, json!({})).await.is_none());
}

#[tokio::test(flavor = "current_thread")]
async fn each_person_keeps_a_private_personal_after_restart() {
    let _turn = crate::server::identity::alone().await;
    use serde_json::json;
    let (host, secret, gateway) = remote("site-personal");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
    }
    restart(&host);
    let first = json!({"offset": 0});
    assert!(post("personal", &[], first.clone()).await.is_none());
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, None)
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan": code}))
        .await
        .unwrap();
    let allow = json!({"request": shown["request"], "allow": true});
    post("invite/decide", &auth, allow).await.unwrap();

    // Project and session of Alice, then of Bob.
    let mut saved = Vec::new();
    for device in [&phone, &laptop] {
        let login = login(device).await.unwrap();
        let auth = [("authorization", login.as_str())];
        let page = post("personal", &auth, first.clone()).await.unwrap();
        assert_eq!((&page["total"], &page["sessions"]), (&json!(0), &json!([])));
        let project = page["id"].clone();
        let made = post("personal/session", &auth, json!({"project": project}))
            .await
            .unwrap();
        saved.push((project, made["session"].clone()));
    }
    assert_ne!(saved[0].0, saved[1].0);

    for round in 0..2 {
        if round == 1 {
            restart(&host);
        }
        for (device, own, other) in [(&phone, 0, 1), (&laptop, 1, 0)] {
            let login = login(device).await.unwrap();
            let auth = [("authorization", login.as_str())];
            let ((project, session), foreign) = (&saved[own], &saved[other]);
            assert_eq!(
                post("personal", &auth, first.clone()).await.unwrap(),
                json!({"id": project, "total": 1, "sessions": [{"id": session, "title": null}]})
            );
            let open = |project, session| json!({"project": project, "session": session});
            assert_eq!(
                post("personal/history", &auth, open(project, session))
                    .await
                    .unwrap(),
                json!({"title": null, "messages": []})
            );
            for (project, session) in [
                (&foreign.0, &foreign.1),
                (project, &foreign.1),
                (&foreign.0, session),
            ] {
                assert!(
                    post("personal/history", &auth, open(project, session))
                        .await
                        .is_none()
                );
            }
            assert!(
                post("personal/session", &auth, json!({"project": foreign.0}))
                    .await
                    .is_none()
            );
        }
    }
}

// The private directory registry belongs to one gateway process, including moved roots.
fn isolated_picker(name: &str) -> bool {
    const CHILD: &str = "VIS_TEST_PRIVATE_PICKER";
    if std::env::var(CHILD).as_deref() == Ok(name) {
        return true;
    }
    let output = std::process::Command::new(std::env::current_exe().unwrap())
        .env(CHILD, name)
        .arg(name)
        .output()
        .unwrap();
    let report = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success() && report.contains("1 passed"),
        "{report} {}",
        String::from_utf8_lossy(&output.stderr)
    );
    false
}

#[tokio::test(flavor = "current_thread")]
async fn host_folders_http_rechecks_roles_and_protects_external_workspaces() {
    if !isolated_picker("host_folders_http_rechecks_roles_and_protects_external_workspaces") {
        return;
    }
    use crate::server::{self, identity};
    use http_body_util::Full;
    use serde_json::json;
    use std::{os::unix::fs::MetadataExt, sync::Arc, time::Instant};
    use vis_gateway_core::{
        Config, Request, membership::Role, ports::Readiness, services::FileCall,
    };

    let _turn = identity::alone().await;
    let (host, secret, gateway) = remote("site-host-folders");
    let (owner, device) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&owner, &device, &owner)).unwrap();
    }
    let mut options = crate::Options::new(&Default::default(), &Default::default()).unwrap();
    options.home = host.home.clone();
    let (store, opened, worker) =
        crate::store::NativeStore::start(":memory:".into(), host.home.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let (http, events, store) = server::build_gateway(
        Config {
            force_token: true,
            ..Default::default()
        },
        &options,
        store,
        Arc::new(server::NativeClock(Instant::now())),
        false,
        None,
    )
    .await
    .unwrap();
    http.set_readiness(Readiness::Ready);
    restart(&host);
    let ticket = login(&device).await.unwrap();
    let request = |path: &str, body: Option<serde_json::Value>| {
        let mut req = hyper::Request::builder()
            .method(if body.is_some() { "POST" } else { "GET" })
            .uri(path)
            .header("host", "gateway")
            .header("x-vis-protocol", "26")
            .header("authorization", &ticket);
        if body.is_some() {
            req = req.header("content-type", "application/json");
        }
        identity::probe_picker(
            http.clone(),
            req.body(Full::new(hyper::body::Bytes::from(
                body.map(|b| b.to_string()).unwrap_or_default(),
            )))
            .unwrap(),
        )
    };
    let list = |path: &Path| request(&format!("/v1/fs?path={}", path.display()), None);
    let mkdir = |path: &Path| {
        request(
            "/v1/fs/actions/mkdir",
            Some(json!({"path":path,"name":"made"})),
        )
    };
    let (active_login, existing) = {
        let mut headers = hyper::HeaderMap::new();
        headers.insert("host", "gateway".parse().unwrap());
        headers.insert("authorization", ticket.parse().unwrap());
        let login = identity::Login::read(&headers).unwrap();
        let pending = login.clone().restrict(Request::new("GET", "/v1/fs"));
        (login, pending)
    };
    let work = host.dir.join("work");
    let parent = work.join("projects");
    let public = parent.join("public");
    let private = parent.join("reserved");
    let alias = parent.join("alternate");
    let pending = work.join("future");
    fs::create_dir_all(&pending).unwrap();
    crate::host::runtime::member::reserve(&pending.join("workspace")).unwrap();
    fs::create_dir_all(&public).unwrap();
    fs::create_dir_all(private.join("files")).unwrap();
    std::os::unix::fs::symlink(&private, &alias).unwrap();
    crate::host::runtime::member::reserve(&private).unwrap();
    let grant = host.root.join("host.json");
    let original = fs::read(&grant).unwrap();
    let write_grant = |bytes: &[u8]| {
        let mut file = fs::OpenOptions::new().write(true).open(&grant).unwrap();
        file.lock().unwrap();
        file.set_len(0).unwrap();
        std::io::Write::write_all(&mut file, bytes).unwrap();
        // A child process can hold a copy of the open file until exec.
        file.unlock().unwrap();
    };
    let approve = |scope: &str, root: &Path| {
        let mut data: serde_json::Value = serde_json::from_slice(&original).unwrap();
        let meta = fs::metadata(root).unwrap();
        data["folders"] = json!([{"gateway":hex(gateway.as_bytes()),"human":hex(owner.id.as_bytes()),"client":hex(device.id.as_bytes()),"scope":scope,"root":root,"device":meta.dev(),"inode":meta.ino()}]);
        write_grant(&vis_codec::json::to_vec(&data).unwrap());
    };

    assert_eq!(list(&public).await.0, 403, "no grant");
    approve("scoped", &work);
    assert_eq!(list(&public).await.0, 200);
    restart(&host);
    assert_eq!(list(&public).await.0, 200, "grant after restart");
    write_grant(&original);
    assert_eq!(list(&public).await.0, 403, "revoked live");
    restart(&host);
    assert_eq!(list(&public).await.0, 403, "still revoked after restart");
    approve("full", &work);
    let mut site = reopened(&host);
    let authority = site.state().unwrap().authority.clone();
    identity::install(Box::new(site));
    assert_eq!(
        list(&public).await.0,
        200,
        "exact grant on the verified owner"
    );
    for role in [Role::Admin, Role::Member, Role::Guest] {
        authority.test_registry(|roster| roster.test_role(owner.id, role));
        assert!(matches!(
            active_login.entrant().await,
            Some(crate::client_proof::portal::Entrant::Member(_))
        ));
        assert_eq!(
            list(&public).await.0,
            401,
            "non-owner without a seat: {role:?}"
        );
        assert!(
            existing
                .pick_host_folder(FileCall::Browse { path: None })
                .await
                .is_err(),
            "dispatch rechecks {role:?}"
        );
        assert!(
            existing.check_host_folder(public.to_str()).await.is_err(),
            "attach rechecks {role:?}"
        );
    }
    authority.test_registry(|roster| roster.test_role(owner.id, Role::Owner));
    assert_eq!(list(&public).await.0, 200);
    for scope in ["scoped", "full"] {
        approve(scope, &work);
        let (status, body) = list(&parent).await;
        assert_eq!(status, 200);
        let listing: serde_json::Value = serde_json::from_slice(&body).unwrap();
        assert_eq!(
            listing["entries"]
                .as_array()
                .unwrap()
                .iter()
                .map(|row| row["name"].as_str().unwrap())
                .collect::<Vec<_>>(),
            ["public"],
            "{scope} hides private names without an exclude"
        );
        for path in [&private, &private.join("files"), &alias] {
            assert_eq!(list(path).await.0, 403, "{scope} {path:?}");
        }
        for path in [&parent, &private, &private.join("files"), &alias, &pending] {
            assert_eq!(mkdir(path).await.0, 403, "{scope} {path:?}");
            assert!(existing.check_host_folder(path.to_str()).await.is_err());
            assert!(!path.join("made").exists());
        }
        existing.check_host_folder(public.to_str()).await.unwrap();
        // This reservation preceded creation of the workspace's contents.
        let future = pending.join("workspace");
        fs::create_dir_all(future.join("files")).unwrap();
        let relocated = public.join("relocated");
        fs::rename(&future, &relocated).unwrap();
        assert_eq!(list(&relocated).await.0, 403, "{scope} late workspace");
        assert!(existing.check_host_folder(public.to_str()).await.is_err());
        fs::rename(&relocated, &future).unwrap();
        let moved = public.join("moved");
        fs::rename(&private, &moved).unwrap();
        assert_eq!(list(&moved).await.0, 403, "{scope} moved workspace");
        assert_eq!(list(&moved.join("files")).await.0, 403);
        assert!(existing.check_host_folder(public.to_str()).await.is_err());
        assert!(existing.check_host_folder(moved.to_str()).await.is_err());
        let staging = work.join("staging");
        fs::rename(&moved, &staging).unwrap();
        let access = active_login.test_access().unwrap();
        let create = FileCall::CreateFolder {
            path: public.display().to_string(),
            name: "late".into(),
        };
        let result = access.pick(create, || {
            fs::rename(&staging, &moved).unwrap();
            Ok(())
        });
        assert!(
            result.is_err() && !public.join("late").exists(),
            "move before mkdir"
        );
        fs::rename(&moved, &private).unwrap();
    }
    let crowded = work.join("crowded");
    fs::create_dir(&crowded).unwrap();
    for i in 0..4094 {
        fs::create_dir(crowded.join(format!("visible-{i}"))).unwrap();
    }
    let (status, body) = list(&crowded).await;
    assert_eq!(status, 200, "listing at the old raw limit");
    let names = |body: &[u8]| {
        let listing: serde_json::Value = serde_json::from_slice(body).unwrap();
        let mut names = listing["entries"]
            .as_array()
            .unwrap()
            .iter()
            .map(|row| row["name"].as_str().unwrap().to_owned())
            .collect::<Vec<_>>();
        names.sort_unstable();
        names
    };
    let before = names(&body);
    assert_eq!(before.len(), 4094);
    let hidden = crowded.join("reserved");
    fs::rename(&private, &hidden).unwrap();
    let (status, body) = list(&crowded).await;
    assert_eq!(
        status, 200,
        "a private directory must not consume the visible limit"
    );
    assert_eq!(names(&body), before);
    for name in ["visible-4094", "visible-4095"] {
        fs::create_dir(crowded.join(name)).unwrap();
    }
    let (status, body) = list(&crowded).await;
    assert_eq!(status, 200);
    assert_eq!(names(&body).len(), 4096);
    fs::create_dir(crowded.join("visible-4096")).unwrap();
    assert_eq!(list(&crowded).await.0, 403, "visible limit still applies");
    fs::rename(&hidden, &private).unwrap();
    assert_eq!(mkdir(&public).await.0, 201);
    approve("full", &private);
    assert_eq!(list(&public).await.0, 403, "do not publish a private home");
    identity::close();
    drop(http);
    drop(events);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test(flavor = "current_thread")]
async fn remote_owner_enrolls_and_removes_a_native_cli() {
    if !isolated_picker("remote_owner_enrolls_and_removes_a_native_cli") {
        return;
    }
    let _turn = crate::server::identity::alone().await;
    use serde_json::json;
    let (host, secret, gateway) = remote("site-native-device");
    let (alice, desktop) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let cli = Key::new(Kind::Client, 80);
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&alice, &desktop, &alice)).unwrap();
    }
    restart(&host);
    let owner = login(&desktop).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let native = json!({"native": true});
    assert!(post("device/offer", &[], native.clone()).await.is_none());
    let offer = post("device/offer", &auth, native.clone()).await.unwrap();
    assert!(offer.get("pages").is_none());
    let pairing = offer["pairing"].as_str().unwrap();
    let prefix = format!(
        "vis-remote:{}:{}:",
        hex(gateway.as_bytes()),
        hex(alice.id.as_bytes())
    );
    let secret = pairing.strip_prefix(&prefix).unwrap();
    assert_eq!(secret.len(), 64);
    let begin = json!({"secret": secret, "client": text(cli.raw.clone()), "nonce": vec![9; 32]});
    let mut supplied_surface = begin.clone();
    supplied_surface["surface"] = json!("browser");
    assert!(post("device/begin", &[], supplied_surface).await.is_none());
    let asked = post("device/begin", &[], begin).await.unwrap();
    let document = asked["document"].as_str().unwrap();
    let signed: serde_json::Value = serde_json::from_str(document).unwrap();
    assert_eq!(signed["enrollment"]["surface"], "native");
    assert_eq!(signed["enrollment"]["client_purpose"], "interactive");
    assert_eq!(signed["gateway"], json!(gateway.as_bytes()));
    assert_eq!(signed["enrollment"]["human"], json!(alice.id.as_bytes()));
    assert_eq!(signed["client"], json!(cli.id.as_bytes()));
    let sent = post(
        "device/finish",
        &[],
        json!({"attempt": asked["attempt"],
        "proof": text(cli.sign(Purpose::ClientProof, document.as_bytes()))}),
    )
    .await
    .unwrap();
    let review = post("device/review", &auth, json!({})).await.unwrap();
    assert_eq!(review["number"], sent["number"]);
    assert_eq!(review["document"], document);
    assert_eq!(review["surface"], "native");
    let approve = |body: &str| {
        json!({"request": review["request"],
        "proof": text(alice.sign(Purpose::ClientEnrollment, body.as_bytes()))})
    };
    let browser = document.replace(r#""surface":"native""#, r#""surface":"browser""#);
    assert_ne!(browser, document);
    assert!(
        post("device/approve", &auth, approve(&browser))
            .await
            .is_none()
    );
    assert!(login(&cli).await.is_none());
    post("device/approve", &auth, approve(document))
        .await
        .unwrap();
    restart(&host);
    let listed = post("device/list", &auth, json!({})).await.unwrap();
    assert_eq!(listed["can_offer_native"], true);
    let id = hex(cli.id.as_bytes());
    let row = listed["devices"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["client"] == id)
        .unwrap();
    assert_eq!(row["surface"], "native");
    let cli_login = login(&cli).await.unwrap();
    let native_auth = [("authorization", cli_login.as_str())];
    assert!(post("device/offer", &native_auth, native).await.is_none());
    post("device/remove", &auth, json!({"client": id,
        "proof": text(alice.sign(Purpose::Revocation, row["document"].as_str().unwrap().as_bytes()))})).await.unwrap();
    assert!(post("session", &native_auth, json!({})).await.is_none());
    restart(&host);
    assert!(login(&cli).await.is_none());
    assert!(login(&desktop).await.is_some());
}

#[tokio::test(flavor = "current_thread")]
async fn the_owner_adds_a_phone_that_never_holds_the_key_of_the_person() {
    if !isolated_picker("the_owner_adds_a_phone_that_never_holds_the_key_of_the_person") {
        return;
    }
    let _turn = crate::server::identity::alone().await;
    use serde_json::json;
    let (host, secret, gateway) = remote("site-device");
    let (alice, desktop) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    let (phone, tablet) = (Key::new(Kind::Client, 80), Key::new(Kind::Client, 100));
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&alice, &desktop, &alice)).unwrap();
    }
    restart(&host);
    let owner = login(&desktop).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, None)
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan": code}))
        .await
        .unwrap();
    let allow = json!({"request": shown["request"], "allow": true});
    post("invite/decide", &auth, allow).await.unwrap();
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];

    // Only the owner makes a code. A new code ends the last one.
    assert!(post("device/offer", &[], json!({})).await.is_none());
    assert!(post("device/offer", &bob_auth, json!({})).await.is_none());
    assert!(
        post("device/offer", &bob_auth, json!({"native": true}))
            .await
            .is_none()
    );
    let begin = |offer: &serde_json::Value, device: &Key| json!({"secret": offer["secret"], "client": text(device.raw.clone()), "nonce": vec![9; 32]});
    let old = post("device/offer", &auth, json!({})).await.unwrap();
    let offer = post("device/offer", &auth, json!({})).await.unwrap();
    assert!(
        post("device/begin", &[], begin(&old, &phone))
            .await
            .is_none()
    );
    let wrong = json!({"secret": "0".repeat(64)});
    assert!(
        post("device/begin", &[], begin(&wrong, &phone))
            .await
            .is_none()
    );
    assert!(post("device/review", &auth, json!({})).await.is_none());

    // The phone asks. The code works once.
    let asked = post("device/begin", &[], begin(&offer, &phone))
        .await
        .unwrap();
    assert!(
        post("device/begin", &[], begin(&offer, &tablet))
            .await
            .is_none()
    );
    let document = asked["document"].as_str().unwrap().as_bytes();
    // Nothing to review before the phone proves its key. A wrong proof ends nothing.
    assert!(post("device/review", &auth, json!({})).await.is_none());
    let finish = |key: &Key| {
        json!({"attempt": asked["attempt"],
            "proof": text(key.sign(Purpose::ClientProof, document))})
    };
    assert!(post("device/finish", &[], finish(&tablet)).await.is_none());
    assert!(post("device/review", &auth, json!({})).await.is_none());
    let sent = post("device/finish", &[], finish(&phone)).await.unwrap();
    assert!(login(&phone).await.is_none());

    // Both screens show one number. Only the key of the person approves.
    let review = post("device/review", &auth, json!({})).await.unwrap();
    assert_eq!(review["number"], sent["number"]);
    assert_eq!(review["document"], asked["document"]);
    assert_eq!(review["client"], hex(phone.id.as_bytes()));
    assert_eq!(review["surface"], "browser");
    let approve = |signer: &Key| {
        json!({"request": review["request"],
            "proof": text(signer.sign(Purpose::ClientEnrollment, document))})
    };
    assert!(
        post("device/approve", &bob_auth, approve(&alice))
            .await
            .is_none()
    );
    assert!(post("device/approve", &auth, approve(&bob)).await.is_none());
    let mut other = approve(&alice);
    other["request"] = json!("0".repeat(64));
    assert!(post("device/approve", &auth, other).await.is_none());
    assert!(login(&phone).await.is_none());
    post("device/approve", &auth, approve(&alice))
        .await
        .unwrap();
    assert!(
        post("device/approve", &auth, approve(&alice))
            .await
            .is_none()
    );

    for round in 0..2 {
        if round == 1 {
            restart(&host);
        }
        let phone_login = login(&phone).await.unwrap();
        let mut headers = hyper::HeaderMap::new();
        headers.insert("host", "gateway".parse().unwrap());
        headers.insert("authorization", phone_login.parse().unwrap());
        let entrant = crate::server::identity::Login::read(&headers)
            .unwrap()
            .entrant()
            .await;
        assert!(matches!(
            entrant,
            Some(crate::client_proof::portal::Entrant::Owner)
        ));
    }

    // One device leaves. The other devices and the member stay.
    let owner = login(&desktop).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let phone_login = login(&phone).await.unwrap();
    let phone_auth = [("authorization", phone_login.as_str())];
    let list = post("device/list", &auth, json!({})).await.unwrap();
    assert_eq!(list["devices"].as_array().unwrap().len(), 2);
    use vis_gateway_core::{Request, services::FileCall};
    let picker = |ticket: &str| {
        let mut headers = hyper::HeaderMap::new();
        headers.insert("host", "gateway".parse().unwrap());
        headers.insert("authorization", ticket.parse().unwrap());
        crate::server::identity::Login::read(&headers)
            .unwrap()
            .restrict(Request::new("GET", "/v1/fs"))
    };
    let browse = || FileCall::Browse { path: None };
    let device = picker(&phone_login);
    assert!(device.pick_host_folder(browse()).await.is_err());
    let work = host.dir.join("work");
    fs::create_dir(&work).unwrap();
    fs::create_dir(work.join("available")).unwrap();
    std::os::unix::fs::symlink(&host.home, work.join("alias")).unwrap();
    let grant = host.root.join("host.json");
    let original = fs::read(&grant).unwrap();
    let approve = |scope: &str, root: &Path| {
        let mut data: serde_json::Value = serde_json::from_slice(&original).unwrap();
        let meta = fs::metadata(root).unwrap();
        use std::os::unix::fs::MetadataExt;
        data["folders"] = json!([{"gateway":hex(gateway.as_bytes()), "human":hex(alice.id.as_bytes()), "client":hex(phone.id.as_bytes()),"scope":scope,"root":root,"device":meta.dev(),"inode":meta.ino()}]);
        fs::write(&grant, vis_codec::json::to_vec(&data).unwrap()).unwrap();
    };
    approve("scoped", &work);
    let listing = device
        .pick_host_folder(FileCall::Browse {
            path: Some("~".into()),
        })
        .await
        .unwrap();
    assert_eq!(listing["entries"].as_array().unwrap().len(), 1);
    assert_eq!(listing["entries"][0]["name"], "available");
    assert!(picker(&owner).pick_host_folder(browse()).await.is_err());
    device.check_host_folder(work.to_str()).await.unwrap();
    assert!(device.check_host_folder(host.owner.to_str()).await.is_err());
    let create = |path: &Path| FileCall::CreateFolder {
        path: path.display().to_string(),
        name: "created".into(),
    };
    device.pick_host_folder(create(&work)).await.unwrap();
    assert!(work.join("created").is_dir());
    approve("full", &work);
    device.check_host_folder(host.owner.to_str()).await.unwrap();
    for path in [&host.dir, &host.home, &host.root, &work.join("alias")] {
        assert!(device.check_host_folder(path.to_str()).await.is_err());
        assert!(device.pick_host_folder(create(path)).await.is_err());
        assert!(!path.join("created").exists());
    }
    use vis_gateway_core::store::Store as _;
    let (writer, opened, thread) =
        crate::store::NativeStore::start(":memory:".into(), host.home.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let write = || writer.project_ensure(None, work.display().to_string(), "Approved".into());
    crate::server::identity::with_folders(async {
        device.check_host_folder(work.to_str()).await.unwrap();
        fs::write(&grant, &original).unwrap();
        assert!(write().await.is_err(), "revoked before write");
    })
    .await;
    approve("scoped", &work);
    crate::server::identity::with_folders(async {
        device.check_host_folder(work.to_str()).await.unwrap();
        let operator = fs::File::open(&grant).unwrap();
        let dispatch = crate::server::identity::writer()().unwrap();
        assert!(operator.try_lock().is_err(), "approval must cover dispatch");
        drop(dispatch);
        operator.try_lock().unwrap();
        assert!(device.check_host_folder(work.to_str()).await.is_err());
        drop(operator);
        write().await.unwrap();
    })
    .await;
    drop(writer);
    thread.join().unwrap();
    fs::write(&grant, &original).unwrap();
    assert!(device.pick_host_folder(browse()).await.is_err());
    approve("scoped", &work);
    // Only the key of the person ends a device. The list gives the text to sign.
    let ending = |key: &Key| {
        let (client, gateway) = (hex(key.id.as_bytes()), hex(gateway.as_bytes()));
        format!(r#"{{"action":"remove-device","client":"{client}","gateway":"{gateway}"}}"#)
    };
    let remove = |key: &Key, signer: &Key, signed: &Key| {
        let proof = signer.sign(Purpose::Revocation, ending(signed).as_bytes());
        json!({"client": hex(key.id.as_bytes()), "proof": text(proof)})
    };
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    for (headers, key, signer, signed) in [
        (&bob_auth, &phone, &alice, &phone),
        (&auth, &desktop, &alice, &desktop),
        (&auth, &laptop, &alice, &laptop),
        (&phone_auth, &desktop, &bob, &desktop),
        (&phone_auth, &desktop, &alice, &phone),
    ] {
        let body = remove(key, signer, signed);
        assert!(post("device/remove", headers, body).await.is_none());
    }
    post("device/remove", &auth, remove(&phone, &alice, &phone))
        .await
        .unwrap();
    let carol = Key::new(Kind::Human, 120);
    for round in 0..2 {
        if round == 1 {
            restart(&host);
        }
        let owner = login(&desktop).await.unwrap();
        let auth = [("authorization", owner.as_str())];
        let list = post("device/list", &auth, json!({})).await.unwrap();
        assert_eq!(
            list["devices"],
            json!([{"client": hex(desktop.id.as_bytes()), "is_current": true,
                "document": ending(&desktop), "surface": "browser"}])
        );
        // Nobody joins with the removed device.
        let issued = post("invite", &auth, json!({})).await.unwrap();
        let link = issued["link"].as_str().unwrap();
        assert!(join(link, &carol, &phone, None).await.is_none());
        assert!(post("session", &phone_auth, json!({})).await.is_none());
        assert!(device.pick_host_folder(browse()).await.is_err());
        assert!(login(&phone).await.is_none());
        assert!(login(&desktop).await.is_some());
        assert!(login(&laptop).await.is_some());
    }
}

#[tokio::test(flavor = "current_thread")]
async fn a_removed_person_loses_access_at_once_and_the_data_stays() {
    let _turn = crate::server::identity::alone().await;
    use serde_json::json;
    let (host, secret, gateway) = remote("site-remove");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    let tablet = Key::new(Kind::Client, 80);
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
    }
    restart(&host);
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, None)
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan": code}))
        .await
        .unwrap();
    let allow = json!({"request": shown["request"], "allow": true});
    post("invite/decide", &auth, allow).await.unwrap();

    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    let first = json!({"offset": 0});
    let page = post("personal", &bob_auth, first.clone()).await.unwrap();
    let project = json!({"project": page["id"]});
    post("personal/session", &bob_auth, project).await.unwrap();
    let store = || {
        let label = crate::client_proof::session::label(gateway, bob.id);
        fs::read_dir(&host.root)
            .unwrap()
            .map(|e| e.unwrap().path().join("personal").join(&label))
            .find(|p| p.is_dir())
            .unwrap()
            .join("sessions/store.db")
    };
    assert!(store().is_file());

    // The same login on an ordinary request.
    use crate::client_proof::portal::Entrant;
    let enters = |login: &str, origin: Option<&str>| {
        let mut headers = hyper::HeaderMap::new();
        headers.insert("host", "gateway".parse().unwrap());
        headers.insert("authorization", login.parse().unwrap());
        if let Some(origin) = origin {
            headers.insert("origin", origin.parse().unwrap());
        }
        let login = crate::server::identity::Login::read(&headers);
        async move { login?.entrant().await }
    };
    let unknown = format!("{}.{}", owner.split_once('.').unwrap().0, "0".repeat(128));
    let seen = [
        enters(&owner, None).await,
        enters(&owner, Some("https://gateway")).await,
        enters(&member, None).await,
        enters(&owner, Some("https://elsewhere")).await,
        enters(&unknown, None).await,
        enters("Bearer token", None).await,
    ];
    let (alices, bobs) = (Some(Entrant::Owner), seen[2]);
    assert!(matches!(bobs, Some(Entrant::Member(_))));
    assert_eq!(seen, [alices, alices, bobs, None, None, None]);

    let remove = |key: &Key| json!({"human": hex(key.id.as_bytes())});
    // A member removes nobody, and the owner cannot remove the owner.
    for person in [&alice, &bob] {
        assert!(
            post("people/remove", &bob_auth, remove(person))
                .await
                .is_none()
        );
    }
    assert!(post("people/remove", &[], remove(&bob)).await.is_none());
    assert!(post("people/remove", &auth, remove(&alice)).await.is_none());
    assert!(post("session", &bob_auth, json!({})).await.is_some());

    // The login that worked a moment ago stops, not only new ones.
    post("people/remove", &auth, remove(&bob)).await.unwrap();
    for round in 0..2 {
        if round == 1 {
            restart(&host);
        }
        assert!(post("session", &bob_auth, json!({})).await.is_none());
        assert!(post("personal", &bob_auth, first.clone()).await.is_none());
        assert!(login(&laptop).await.is_none());
        assert_eq!(enters(&member, None).await, None);
        let owner = login(&phone).await.unwrap();
        assert_eq!(enters(&owner, None).await, alices);
        let auth = [("authorization", owner.as_str())];
        let people = post("people", &auth, json!({})).await.unwrap();
        assert_eq!(people["people"].as_array().unwrap().len(), 1);
        assert!(post("people/remove", &auth, remove(&bob)).await.is_none());
        // Another device does not bring the same person back.
        let issued = post("invite", &auth, json!({})).await.unwrap();
        let link = issued["link"].as_str().unwrap();
        if let Some(code) = join(link, &bob, &tablet, None).await
            && let Some(shown) = post("invite/scan", &auth, json!({"scan": code})).await
        {
            let allow = json!({"request": shown["request"], "allow": true});
            assert!(post("invite/decide", &auth, allow).await.is_none());
        }
        assert!(login(&tablet).await.is_none());
        assert!(store().is_file());
    }
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, None)
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan": code}))
        .await
        .unwrap();
    assert!(login(&laptop).await.is_none());
    post(
        "invite/decide",
        &auth,
        json!({"request":shown["request"],"allow":true}),
    )
    .await
    .unwrap();
    for round in 0..2 {
        if round == 1 {
            restart(&host);
        }
        assert_eq!(enters(&member, None).await, None);
        let new = login(&laptop).await.unwrap();
        let joined = enters(&new, None).await;
        assert!(matches!(joined, Some(Entrant::Member(_))));
        assert_ne!(joined, bobs);
        let returned = [("authorization", new.as_str())];
        let fresh = post("personal", &returned, first.clone()).await.unwrap();
        assert_ne!(fresh["id"], page["id"]);
        assert!(store().is_file());
    }
}

/// Start the portal on the main store of this host, as a gateway start does.
async fn open_main(
    host: &Host,
    gateway: IdentityId,
) -> (
    crate::store::project_admin::ProjectStore,
    std::thread::JoinHandle<()>,
) {
    use crate::client_proof::site::projects::Projects;
    use crate::store::{backend::Backend, project_admin::ProjectAdmin};
    let main = Backend::Sqlite(host.home.join("main").to_str().unwrap().into());
    let (store, admin, worker) = ProjectAdmin::fixture(main, host.home.clone(), gateway)
        .await
        .unwrap();
    serve(host, Projects::start(store.clone(), admin).await.unwrap());
    (store, worker)
}

/// The row that an ordinary request with this login gets.
async fn seat(login: &str) -> Option<String> {
    let mut headers = hyper::HeaderMap::new();
    headers.insert("host", "gateway".parse().unwrap());
    headers.insert("authorization", login.parse().unwrap());
    let login = crate::server::identity::Login::read(&headers)?;
    login.seat().await
}

#[tokio::test(flavor = "current_thread")]
async fn owner_personal_retries_after_conflicts_without_blocking_startup() {
    if !isolated_picker("owner_personal_retries_after_conflicts_without_blocking_startup") {
        return;
    }
    use vis_store::{ArchiveFilter::Include, NavigationStore, NewProject};
    use vis_store_sqlite::SqliteStore;
    let _turn = crate::server::identity::alone().await;
    let (host, secret, gateway) = remote("site-personal-retry");
    let base = host.dir.join("projects");
    let main = host.home.join("main");
    for path in [&base, &main, &host.home.join("council")] {
        fs::DirBuilder::new().mode(0o700).create(path).unwrap();
    }
    let grant = host.root.join("host.json");
    let mut settings: serde_json::Value =
        serde_json::from_slice(&fs::read(&grant).unwrap()).unwrap();
    settings["owner_projects"] = serde_json::json!(base);
    fs::write(&grant, serde_json::to_vec(&settings).unwrap()).unwrap();
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    claim(
        &mut Site::open(installed(&host), &host.root).unwrap(),
        gateway,
        &secret,
        (&alice, &phone, &alice),
    )
    .unwrap();
    let root = base.join("Personal");
    let db = SqliteStore::open(&main).unwrap();
    let alias = host.dir.join("alias");
    std::os::unix::fs::symlink(&base, &alias).unwrap();
    for (name, folder) in [
        ("Parent", base.clone()),
        ("Alias", alias),
        ("Personal", base.join("other")),
        ("Taken", root.clone()),
    ] {
        let conflict = db
            .project_create(&NewProject {
                name: name.into(),
                root: Some(folder.to_str().unwrap().into()),
                ..Default::default()
            })
            .unwrap();
        let (store, worker) = cold_start(&host, gateway).await;
        assert!(!root.exists(), "{name}");
        assert!(db.space_list(None, Include).unwrap().is_empty());
        crate::server::identity::close();
        drop(store);
        worker.join().unwrap();
        db.project_delete(&conflict.id).unwrap();
    }
    let space = db.space_create(None, "Personal", None).unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    assert!(db.project_list(None, Include).unwrap().is_empty());
    assert!(!root.exists());
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    db.space_delete(&space.id).unwrap();
    std::os::unix::fs::symlink(&host.home, &root).unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    assert!(db.project_list(None, Include).unwrap().is_empty());
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    fs::remove_file(&root).unwrap();
    db.project_create(&NewProject {
        name: "Offline".into(),
        root: Some(base.join("offline").to_str().unwrap().into()),
        ..Default::default()
    })
    .unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    assert!(root.is_dir());
    assert_eq!(db.space_list(None, Include).unwrap().len(), 1);
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    // Lose the marker after the navigation transaction has committed.
    let marker = host.root.join("owner-personal.done");
    fs::remove_file(&marker).unwrap();
    let saved = base.join("saved");
    fs::rename(&root, &saved).unwrap();
    std::os::unix::fs::symlink(&host.home, &root).unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    assert!(!marker.exists());
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    fs::remove_file(&root).unwrap();
    fs::rename(&saved, &root).unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    assert!(marker.is_file());
    assert_eq!(db.space_list(None, Include).unwrap().len(), 1);
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
}

#[tokio::test(flavor = "current_thread")]
async fn owner_personal_starts_once_after_claim() {
    if !isolated_picker("owner_personal_starts_once_after_claim") {
        return;
    }
    use crate::client_proof::{
        portal::Portal,
        site::{council::Places, projects::Projects},
    };
    use crate::store::{backend::Backend, project_admin::ProjectAdmin};
    use vis_store::{ArchiveFilter::Include, NavigationStore};
    use vis_store_sqlite::SqliteStore;
    let _turn = crate::server::identity::alone().await;
    let (host, secret, gateway) = remote("site-owner-personal");
    let base = host.dir.join("projects");
    let main = host.home.join("main");
    let council = host.home.join("council");
    for path in [&base, &main, &council] {
        fs::DirBuilder::new().mode(0o700).create(path).unwrap();
    }
    let grant = host.root.join("host.json");
    let mut settings: serde_json::Value =
        serde_json::from_slice(&fs::read(&grant).unwrap()).unwrap();
    settings["owner_projects"] = serde_json::json!(base);
    fs::write(&grant, serde_json::to_vec(&settings).unwrap()).unwrap();
    let mut original = None;
    for first in [true, false] {
        let backend = Backend::Sqlite(main.to_str().unwrap().into());
        let (store, admin, worker) = ProjectAdmin::fixture(backend, host.home.clone(), gateway)
            .await
            .unwrap();
        let db = SqliteStore::open(&main).unwrap();
        if first {
            db.space_create(None, "zbobem", None).unwrap();
        }
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        site.attach(
            Projects::start(store, admin).await.unwrap(),
            Places {
                main: crate::client_proof::site::council::MainStore::Remote(main.clone()),
                council: council.clone(),
            },
        )
        .unwrap();
        let root = base.join("Personal");
        if first {
            assert!(!root.exists());
            assert!(db.project_list(None, Include).unwrap().is_empty());
            assert_eq!(db.space_list(None, Include).unwrap().len(), 1);
            let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
            claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
        }
        assert!(root.is_dir());
        let projects = db.project_list(None, Include).unwrap();
        assert_eq!(projects.len(), 1);
        assert_eq!(projects[0].name, "Personal");
        assert_eq!(projects[0].root.as_deref(), root.to_str());
        let spaces = db.space_list(None, Include).unwrap();
        assert_eq!(spaces.len(), 2);
        let space = spaces
            .iter()
            .find(|space| space.name == "Personal")
            .unwrap();
        let ids = (projects[0].id.clone(), space.id.clone());
        assert_eq!(original.get_or_insert(ids.clone()), &ids);
        drop((db, site));
        worker.join().unwrap();
    }
}

#[tokio::test(flavor = "current_thread")]
async fn a_member_keeps_one_own_row_in_the_main_store() {
    let _turn = crate::server::identity::alone().await;
    use crate::host::runtime::member;
    use serde_json::json;
    use vis_store::NavigationStore as _;
    use vis_store_sqlite::{SqliteStore, ownership::session::Binding};
    let (host, secret, gateway) = remote("site-seat");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
    }
    let create = |name: &str| {
        let path = host.home.join(name);
        fs::DirBuilder::new().mode(0o700).create(path).unwrap();
    };
    create("council");
    create("main");
    let (store, worker) = open_main(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, None)
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan": code}))
        .await
        .unwrap();
    let allow = json!({"request": shown["request"], "allow": true});
    post("invite/decide", &auth, allow).await.unwrap();

    // Two first requests at once get one row. The owner needs none.
    let member = login(&laptop).await.unwrap();
    let (one, two) = tokio::join!(seat(&member), seat(&member));
    let row = one.unwrap();
    assert_eq!(two.as_ref(), Some(&row));
    assert_eq!(seat(&owner).await, None);
    let label = crate::client_proof::session::label(gateway, bob.id);
    let binding = Binding {
        row: row.clone(),
        subject: label.clone(),
    };
    let open = |name: &str| SqliteStore::open(host.home.join(name)).unwrap();
    binding.verify(&open("main")).unwrap();

    // Production owner switch. Please keep default denial, restart and withdrawal covered.
    let mut headers = hyper::HeaderMap::new();
    headers.insert("host", "gateway".parse().unwrap());
    headers.insert("authorization", member.parse().unwrap());
    let live = crate::server::identity::Login::read(&headers).unwrap();
    let entrant = live.checked().await.unwrap();
    let allowed = || live.clone().model_choice(entrant, row.clone());
    assert!(!allowed().await);
    let list = post("people", &auth, json!({})).await.unwrap();
    let person = &list["people"][1];
    assert_eq!(person["allow_models"], false);
    let decision = |allow: bool| json!({"human": hex(bob.id.as_bytes()), "admission":person["admission"], "allow":allow});
    let change = "people/models";
    assert!(
        post(change, &[("authorization", &member)], decision(true))
            .await
            .is_none()
    );
    let mut stale = decision(true);
    stale["admission"] = hex(&[0; 32]).into();
    assert!(post(change, &auth, stale).await.is_none());
    assert!(!allowed().await);
    for value in [true, true, false, false, true] {
        let updated = post(change, &auth, decision(value)).await.unwrap();
        assert_eq!(updated["allowed"], value);
        assert_eq!(allowed().await, value);
    }

    // The folder of the member belongs to that row alone.
    let files = fs::read_dir(&host.root)
        .unwrap()
        .map(|e| {
            e.unwrap()
                .path()
                .join("personal")
                .join(&label)
                .join("files")
        })
        .find(|p| p.is_dir())
        .unwrap()
        .canonicalize()
        .unwrap();
    assert!(member::bind(&files, "another").is_err());
    member::bind(&files, &row).unwrap();
    // The owner of the gateway does not see the project of the member.
    let projects = |owner: Option<&str>| {
        let found = open("main").project_list(owner, vis_store::ArchiveFilter::Include);
        let found = found.unwrap().into_iter().map(|p| (p.name, p.root));
        found.collect::<Vec<_>>()
    };
    let personal = ("Personal".to_owned(), files.to_str().map(str::to_owned));
    assert_eq!(projects(Some(&row)), std::slice::from_ref(&personal));
    assert_eq!(projects(None), []);

    let personal_spaces = || {
        open("main")
            .space_list(Some(&row), vis_store::ArchiveFilter::Include)
            .unwrap()
    };
    let mut spaces = personal_spaces();
    assert_eq!(spaces.len(), 1);
    assert_eq!(spaces[0].name, "Personal");
    assert_eq!(spaces[0].owner_id, row);
    let space_id = spaces[0].id.clone();
    // User changes to a default Space are not reset by later logins.
    spaces[0] = open("main")
        .space_update(
            &space_id,
            &vis_store::SpacePatch {
                name: Some("Renamed".into()),
                archived: Some(true),
                ..Default::default()
            },
        )
        .unwrap()
        .unwrap();
    // A restart keeps the row. Another database never gets a new one.
    let stop = |store, worker: std::thread::JoinHandle<()>| {
        crate::server::identity::close();
        drop(store);
        worker.join().unwrap();
    };
    stop(store, worker);
    let rename = |from: &str, to: &str| {
        fs::rename(host.home.join(from), host.home.join(to)).unwrap();
    };
    for is_other in [false, true, false] {
        member::forget_test_binding(&files);
        if is_other {
            rename("main", "kept");
            create("main");
        }
        let (store, worker) = open_main(&host, gateway).await;
        let expected = (!is_other).then(|| row.clone());
        // Before login, as when the driver recovers unattended turns.
        assert_eq!(member::forget_test_binding(&files), expected);
        let member = login(&laptop).await.unwrap();
        assert_eq!(seat(&member).await, expected, "another store: {is_other}");
        if !is_other {
            assert_eq!(personal_spaces(), spaces);
            assert_eq!(projects(Some(&row)), std::slice::from_ref(&personal));
            if !spaces.is_empty() {
                assert!(open("main").space_delete(&space_id).unwrap());
                spaces.clear();
            }
        }
        if is_other {
            stop(store, worker);
            rename("main", "replaced");
            rename("kept", "main");
            continue;
        }
        stop(store, worker);
    }

    // A removed person has no row, also when it was read a moment ago.
    let (store, worker) = open_main(&host, gateway).await;
    // Known after a restart, before the first request of the person.
    assert_eq!(member::holder(&label), Some(row.clone()));
    let (owner, member) = (login(&phone).await.unwrap(), login(&laptop).await.unwrap());
    assert_eq!(seat(&member).await, Some(row.clone()));
    ENDED_WORK.lock().clear();
    let auth = [("authorization", owner.as_str())];
    let again = post("people", &auth, json!({})).await.unwrap();
    assert_eq!(again["people"][1]["allow_models"], true);
    let remove = json!({"human": hex(bob.id.as_bytes())});
    // A store that does not answer must not keep the work of the person alive.
    let (free, stuck) = std::sync::mpsc::channel::<()>();
    let busy = store.call(move |_| {
        let _ = stuck.recv();
        Ok(())
    });
    let unstick = async {
        let end = std::time::Instant::now() + std::time::Duration::from_secs(3);
        while ENDED_WORK.lock().is_empty() && std::time::Instant::now() < end {
            tokio::time::sleep(std::time::Duration::from_millis(5)).await;
        }
        let ended = ENDED_WORK.lock().clone();
        free.send(()).unwrap();
        ended
    };
    let (_, removed, ended) = tokio::join!(busy, post("people/remove", &auth, remove), unstick);
    removed.unwrap();
    assert_eq!(
        ended,
        std::slice::from_ref(&row),
        "the work waited for the store"
    );
    assert_eq!(seat(&member).await, None);
    assert_eq!(*ENDED_WORK.lock(), std::slice::from_ref(&row));
    assert!(!member::belongs(files.to_str().unwrap(), &row));
    assert!(member::bind(&files, &row).is_err(), "a late seat");
    stop(store, worker);
    let (store, worker) = open_main(&host, gateway).await;
    assert!(member::forget_test_binding(&files).is_none());
    stop(store, worker);
}

#[tokio::test(flavor = "current_thread")]
async fn a_member_reads_only_a_shared_project_until_it_is_withdrawn() {
    let _turn = crate::server::identity::alone().await;
    use crate::client_proof::site::projects::Projects;
    use crate::store::{backend::Backend, project_admin::ProjectAdmin};
    use serde_json::json;
    use vis_contract::content::Block;
    use vis_store::{
        FinishTurn, ModelRoute, NewIteration, NewProject, NewSession, NewTurn, ProjectPatch,
        Routing, TurnStatus,
    };
    let (host, secret, gateway) = remote("site-projects");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
    }
    for name in ["council", "main"] {
        fs::DirBuilder::new()
            .mode(0o700)
            .create(host.home.join(name))
            .unwrap();
    }
    // On disk, so that the test can stop the store and open it again.
    let main = Backend::Sqlite(host.home.join("main").to_str().unwrap().into());
    let (store, admin, worker) = ProjectAdmin::fixture(main, host.home.clone(), gateway)
        .await
        .unwrap();
    // The shared project has a folder. The private project has none.
    let disk = std::env::temp_dir().join(format!("vis-share-files-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&disk);
    std::fs::create_dir_all(disk.join("shared")).unwrap();
    let disk = disk.canonicalize().unwrap();
    let folder = disk.join("shared");
    std::fs::write(folder.join("report.md"), "Week 1: 42").unwrap();
    std::fs::write(disk.join("outside.md"), "OUTSIDE").unwrap();
    let root = folder.to_str().unwrap().to_owned();
    // Two projects. The first has a normal session, a subagent and an audit.
    let (shared, private, chat, child, audit, other) = store
        .call(move |mut requests| {
            let db = requests.db();
            let project = |name: &str, root: Option<String>| {
                db.project_create(&NewProject {
                    name: name.into(),
                    root,
                    ..Default::default()
                })
                .map(|row| row.id)
            };
            let (shared, private) = (project("Analytics", Some(root))?, project("Payroll", None)?);
            let session = |pid: &str, title: &str, external: Option<&str>| {
                let id = db.session_create(&NewSession {
                    root: "/tmp".into(),
                    title: Some(title.into()),
                    external_id: external.map(str::to_owned),
                    ..Default::default()
                })?;
                db.session_set_project(&id, Some(pid))?;
                Ok::<_, vis_store::Error>(id)
            };
            let chat = session(&shared, "Report review", None)?;
            let audit = session(&shared, "Audit", Some("prompt-audit:x"))?;
            let other = session(&private, "Salaries", None)?;
            let turn = db.turn_create(&NewTurn {
                session_id: chat.clone(),
                user_request: Some("RAW".into()),
                display_request: Some("Compare weekly activations".into()),
                ..Default::default()
            })?;
            let content = crate::store::prose("Previous week: 35.");
            // A model step closes an answer. A host command has no model.
            let model = ModelRoute {
                provider: Some("p".into()),
                model: Some("m".into()),
            };
            db.iteration_append(&NewIteration {
                turn_id: turn.clone(),
                llm_routing: Some(Routing {
                    actual: Some(model),
                    ..Default::default()
                }),
                ..Default::default()
            })?;
            let command = db.turn_create(&NewTurn {
                session_id: chat.clone(),
                user_request: Some("!cat plan".into()),
                ..Default::default()
            })?;
            db.iteration_append(&NewIteration {
                turn_id: command.clone(),
                ..Default::default()
            })?;
            let output = crate::store::prose("HOST OUTPUT");
            db.turn_finish(
                &command,
                &FinishTurn {
                    status: Some(TurnStatus::Done),
                    content: Some(output),
                    ..Default::default()
                },
            )?;
            db.turn_finish(
                &turn,
                &FinishTurn {
                    status: Some(TurnStatus::Done),
                    content: Some(content),
                    ..Default::default()
                },
            )?;
            // Vis writes the answer of a goal that used its budget after a model step.
            let goal = db.turn_create(&NewTurn {
                session_id: chat.clone(),
                user_request: Some("Finish the report".into()),
                ..Default::default()
            })?;
            db.iteration_append(&NewIteration {
                turn_id: goal.clone(),
                llm_routing: Some(Routing {
                    actual: Some(ModelRoute {
                        provider: Some("p".into()),
                        model: Some("m".into()),
                    }),
                    ..Default::default()
                }),
                ..Default::default()
            })?;
            db.turn_finish(
                &goal,
                &FinishTurn {
                    status: Some(TurnStatus::Done),
                    content: Some(vec![Block::Prose {
                        id: vis_store::goal_note_id(&goal),
                        markdown: "GOAL STOPPED".into(),
                    }]),
                    ..Default::default()
                },
            )?;
            let child = "99999999-2222-4333-8444-555555555555".to_owned();
            db.agent_create(&vis_store::AgentCreate {
                id: child.clone(),
                state_id: "99999999-2222-4333-8444-555555555556".into(),
                parent: chat.clone(),
                turn: turn.clone(),
                task: "Check".into(),
                title: "Child".into(),
                role: AgentRole::Research,
                status: AgentStatus::Running,
                model: "m".into(),
                provider: "p".into(),
                inherited_turns: 0,
                key: "k".into(),
                fingerprint: "f".into(),
                checkpoint: "{}".into(),
                created_at: 1,
                after: vec![],
            })?;
            db.session_set_project(&child, Some(&shared))?;
            Ok((shared, private, chat, child, audit, other))
        })
        .await
        .unwrap();
    restart(&host);
    let projects = Projects::start(store.clone(), admin).await.unwrap();
    serve(&host, projects);

    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, None)
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan": code}))
        .await
        .unwrap();
    let allow = json!({"request": shown["request"], "allow": true});
    post("invite/decide", &auth, allow).await.unwrap();
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];

    let to =
        |key: &Key, project: &str| json!({"human": hex(key.id.as_bytes()), "project": project});
    let page = json!({"project": shared});
    let read = |session: &str| json!({"project": shared, "session": session});
    let all = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(all["projects"].as_array().unwrap().len(), 2);
    assert_eq!(all["shares"], json!([]));
    assert!(post("projects", &[], json!({})).await.is_none());
    let none = post("projects", &bob_auth, json!({})).await.unwrap();
    assert_eq!(none, json!({"projects": []}));
    assert!(
        post("projects/sessions", &bob_auth, page.clone())
            .await
            .is_none()
    );
    // A member shares nothing. The owner cannot share with the owner, with a
    // stranger or a project that does not exist.
    let stranger = Key::new(Kind::Human, 70);
    assert!(
        post("projects/share", &bob_auth, to(&bob, &shared))
            .await
            .is_none()
    );
    for refused in [
        to(&alice, &shared),
        to(&stranger, &shared),
        to(&bob, &child),
    ] {
        assert!(post("projects/share", &auth, refused).await.is_none());
    }

    // Dot names stay hidden, also when they match the search.
    std::fs::create_dir(folder.join(".git")).unwrap();
    for name in [".env", ".report.md", ".git/report.md"] {
        std::fs::write(folder.join(name), "secret").unwrap();
    }
    let find = json!({"project": shared, "text": "report"});
    let file = |project: &str, path: &str| json!({"project": project, "path": path});
    let files = [
        ("projects/files/search", find.clone()),
        ("projects/files/suggest", find),
        ("projects/files/preview", file(&shared, "report.md")),
        ("projects/files/download", file(&shared, "report.md")),
    ];
    for (route, body) in &files {
        assert!(post(route, &bob_auth, body.clone()).await.is_none());
    }

    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    for (route, body) in &files {
        assert!(
            post(route, &bob_auth, body.clone()).await.is_none(),
            "{route} before file approval"
        );
    }
    assert!(
        post("projects/allow-files", &bob_auth, to(&bob, &shared))
            .await
            .is_none()
    );
    assert!(
        post("projects/allow-files", &auth, to(&bob, &private))
            .await
            .is_none()
    );
    post("projects/allow-files", &auth, to(&bob, &shared))
        .await
        .unwrap();
    let mut replies = Vec::new();
    for (route, body) in &files {
        assert!(post(route, &[], body.clone()).await.is_none());
        let reply = post(route, &bob_auth, body.clone()).await;
        replies.push(reply.unwrap_or_else(|| panic!("{route} is refused")));
    }
    assert_eq!(replies[0], json!({"paths": ["report.md"], "more": false}));
    assert_eq!(replies[1], json!({"paths": ["report.md"], "more": false}));
    assert_eq!(replies[2], json!({"text": "Week 1: 42"}));
    assert_eq!(replies[3], json!({"base64": "V2VlayAxOiA0Mg=="}));
    // Without symlinks in the path, only the path check can refuse it.
    let absolute = folder.canonicalize().unwrap().join("report.md");
    for route in ["projects/files/search", "projects/files/suggest"] {
        for project in [private.as_str(), "guessed"] {
            let body = json!({"project": project, "text": "report"});
            assert!(post(route, &bob_auth, body).await.is_none());
        }
    }
    for route in ["projects/files/preview", "projects/files/download"] {
        for hidden in [
            file(&shared, "../outside.md"),
            file(&shared, absolute.to_str().unwrap()),
            file(&shared, "missing.md"),
            file(&shared, "REPORT.MD"),
            file(&shared, ".env"),
            file(&shared, ".report.md"),
            file(&shared, ".git/report.md"),
            file(&private, "report.md"),
            file("guessed", "report.md"),
        ] {
            assert!(post(route, &bob_auth, hidden).await.is_none());
        }
    }
    for n in 0..33 {
        std::fs::write(folder.join(format!("row-{n:02}")), "").unwrap();
    }
    let rows: Vec<_> = (0..32).map(|n| format!("row-{n:02}")).collect();
    for route in ["projects/files/search", "projects/files/suggest"] {
        let body = json!({"project": shared, "text": "row-"});
        let reply = post(route, &bob_auth, body).await.unwrap();
        assert_eq!(reply, json!({"paths": rows, "more": true}));
    }
    for n in 0..33 {
        std::fs::remove_file(folder.join(format!("row-{n:02}"))).unwrap();
    }
    let list = post("projects", &bob_auth, json!({})).await.unwrap();
    assert_eq!(
        list,
        json!({"projects": [{"id": shared, "name": "Analytics", "files": true}], "owner": format!("Person · {}", hex(&alice.id.as_bytes()[..5]))})
    );
    let sessions = post("projects/sessions", &bob_auth, page.clone())
        .await
        .unwrap();
    assert_eq!(
        sessions,
        json!({"sessions": [{"id": chat, "title": "Report review"}]})
    );
    // Production project and chat grants. Please keep unshared Space IDs private.
    let sid = chat.clone();
    let linked = store
        .call(move |mut requests| {
            let db = requests.db();
            let id = db.space_create(None, "Different name", None)?.id;
            db.space_add_session(&id, &sid)?;
            Ok(id)
        })
        .await
        .unwrap();
    assert_eq!(
        post("projects/sessions", &bob_auth, page.clone())
            .await
            .unwrap(),
        sessions
    );
    let access = post("chat/access", &auth, json!({"local":linked}))
        .await
        .unwrap();
    let who = &access["people"][0];
    let change = json!({"local":linked,"person":who["id"],"admission":who["admission"]});
    post("chat/share", &auth, change.clone()).await.unwrap();
    let room = post("chat/list", &bob_auth, json!({})).await.unwrap();
    let rooms = post("projects/sessions", &bob_auth, page.clone())
        .await
        .unwrap();
    assert_eq!(
        rooms["sessions"][0]["spaces"],
        json!([room["spaces"][0]["id"]])
    );
    let access = post("chat/access", &auth, json!({"local":linked}))
        .await
        .unwrap();
    let who = &access["people"][0];
    let withdraw = json!({"local":linked,"person":who["id"],"admission":who["admission"]});
    let prepared_sessions = |login: &str| {
        crate::server::identity::prepared_body(
            hyper::Request::post("/v1/identity/projects/sessions")
                .header("host", "vis.test")
                .header("content-type", "application/json")
                .header("authorization", login)
                .body(http_body_util::Full::new(hyper::body::Bytes::from(
                    page.to_string(),
                )))
                .unwrap(),
        )
    };
    assert!(!prepared_sessions(&member).await.await.is_empty());
    let retired_room = prepared_sessions(&member).await;
    let mut previous_room = Some(prepared_sessions(&member).await);
    post("chat/unshare", &auth, withdraw).await.unwrap();
    assert!(
        retired_room.await.is_empty(),
        "withdrawn Space link escaped"
    );
    for op in ["chat/share", "chat/unshare"] {
        let access = post("chat/access", &auth, json!({"local":linked}))
            .await
            .unwrap();
        let who = &access["people"][0];
        let update = json!({"local":linked,"person":who["id"],"admission":who["admission"]});
        post(op, &auth, update).await.unwrap();
        if op == "chat/share" {
            assert!(
                previous_room.take().unwrap().await.is_empty(),
                "old Space link revived"
            );
        }
    }
    assert_eq!(
        post("projects/sessions", &bob_auth, page.clone())
            .await
            .unwrap(),
        sessions
    );
    // A transient login lock must not hide an authorized member's workspace.
    let authority = SERVED.lock().as_ref().unwrap().upgrade().unwrap();
    #[derive(serde::Serialize)]
    struct PersonalPage {
        offset: u32,
    }
    let routes = [
        ("projects/sessions", page.clone()),
        ("projects/history", read(&chat)),
        (
            "personal",
            serde_json::to_value(PersonalPage { offset: 0 }).unwrap(),
        ),
    ];
    for (route, body) in routes.iter().chain(&files) {
        authority.test_busy_at(0);
        let result = post(route, &bob_auth, body.clone()).await;
        assert!(authority.test_busy_at(-1));
        assert!(result.is_some(), "busy login on {route}");
    }
    drop(authority);
    let history = post("projects/history", &bob_auth, read(&chat))
        .await
        .unwrap();
    // A readable transcript does not grant writes on the ordinary session API.
    {
        use crate::server::{NativeClock, NativeRandom, NativeSpawner};
        use std::{sync::Arc, time::Instant};
        use vis_gateway_core::{
            Config, Gateway, Ports, Request, ports::Readiness, services::Services,
        };
        let api = Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(NativeClock(Instant::now())),
                random: Arc::new(NativeRandom),
                spawner: Arc::new(NativeSpawner),
            },
            Readiness::Ready,
            Services {
                store: Arc::new(store.native().clone()),
                ..Default::default()
            },
        );
        let mut request = Request::new("POST", &format!("/v1/sessions/{chat}/turns"))
            .with_member(&seat(&member).await.unwrap())
            .with_body(br#"{"request":"Read-only check"}"#.to_vec());
        request.headers.insert(
            vis_contract::header::Header::Protocol,
            crate::client::PROTOCOL.to_string(),
        );
        assert_eq!(api.handle(request).await.status, 404);
    }
    let messages = history["messages"].as_array().unwrap();
    assert_eq!(messages.len(), 3);
    assert_eq!(messages[1]["answer"], json!(null));
    assert_eq!(messages[2]["answer"], json!(null));
    assert!(!history.to_string().contains("HOST OUTPUT"));
    assert!(!history.to_string().contains("GOAL STOPPED"));
    assert_eq!(messages[0]["question"], json!("Compare weekly activations"));
    assert_eq!(messages[0]["answer"], json!("Previous week: 35."));
    for hidden in [&child, &audit, &other] {
        assert!(
            post("projects/history", &bob_auth, read(hidden))
                .await
                .is_none()
        );
    }
    let elsewhere = json!({"project": private, "session": other});
    assert!(
        post("projects/history", &bob_auth, elsewhere)
            .await
            .is_none()
    );

    let prepared_history = || {
        crate::server::identity::prepared_body(
            hyper::Request::post("/v1/identity/projects/history")
                .header("host", "vis.test")
                .header("content-type", "application/json")
                .header("authorization", &member)
                .body(http_body_util::Full::new(hyper::body::Bytes::from(
                    read(&chat).to_string(),
                )))
                .unwrap(),
        )
    };
    assert!(!prepared_history().await.await.is_empty());
    let pending = prepared_history().await;
    let old = prepared_history().await;
    let old_sessions = prepared_sessions(&member).await;
    let move_to = async |project: String| {
        let session = chat.clone();
        store
            .call(move |mut requests| requests.db().session_set_project(&session, Some(&project)))
            .await
            .unwrap();
    };
    move_to(private.clone()).await;
    assert!(
        pending.await.is_empty(),
        "history escaped after project change"
    );
    move_to(shared.clone()).await;
    assert!(old.await.is_empty(), "moving back revived prepared history");
    assert!(
        old_sessions.await.is_empty(),
        "moving back revived prepared titles"
    );
    assert!(!prepared_history().await.await.is_empty());
    // Archiving pauses an open share: closed while archived, open again afterwards.
    for archived in [true, false] {
        let id = shared.clone();
        store
            .call(move |mut requests| {
                let patch = ProjectPatch {
                    archived: Some(archived),
                    ..Default::default()
                };
                requests.db().project_update(&id, &patch).map(drop)
            })
            .await
            .unwrap();
        let open = post("projects/history", &bob_auth, read(&chat)).await;
        assert_eq!(open.is_none(), archived);
        for (route, body) in &files {
            let open = post(route, &bob_auth, body.clone()).await;
            assert_eq!(open.is_none(), archived, "{route}");
        }
    }

    // A link to a file outside the project never opens. A new regular file does.
    let (report, outside) = (folder.join("report.md"), disk.join("outside.md"));
    for hard in [false, true] {
        std::fs::remove_file(&report).unwrap();
        if hard {
            std::fs::hard_link(&outside, &report).unwrap();
        } else {
            std::os::unix::fs::symlink(&outside, &report).unwrap();
        }
        for (route, body) in &files[2..] {
            let open = post(route, &bob_auth, body.clone()).await;
            assert!(open.is_none(), "{route}, hard link: {hard}");
        }
    }
    std::fs::remove_file(&report).unwrap();
    std::fs::write(&report, "Week 2: 43").unwrap();
    let (route, body) = &files[2];
    assert_eq!(
        post(route, &bob_auth, body.clone()).await,
        Some(json!({"text": "Week 2: 43"}))
    );

    // Cold restart: the share survives, and the member needs no new share.
    let before = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(before["shares"].as_array().unwrap().len(), 1);
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    for (route, body) in &files {
        let open = post(route, &bob_auth, body.clone()).await;
        assert!(open.is_none(), "{route} after a restart");
    }
    let after = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(before["shares"][0]["files"], true);
    assert_eq!(after["shares"], json!([to(&bob, &shared)]));
    assert_eq!(
        post("projects/history", &bob_auth, read(&chat)).await,
        Some(history.clone())
    );
    assert_eq!(
        post("projects/sessions", &bob_auth, page.clone()).await,
        Some(sessions.clone())
    );
    post("projects/allow-files", &auth, to(&bob, &shared))
        .await
        .unwrap();
    for (route, body) in &files {
        assert!(
            post(route, &bob_auth, body.clone()).await.is_some(),
            "{route} after renewed approval"
        );
    }

    // A name outside the readable set cannot change an unrelated suggestion.
    let suggest = || post(files[1].0, &bob_auth, files[1].1.clone());
    let before = suggest().await.unwrap();
    let alias = folder.join("unrelated.txt");
    std::fs::hard_link(disk.join("outside.md"), &alias).unwrap();
    assert_eq!(suggest().await, Some(before));
    std::fs::remove_file(alias).unwrap();

    // The result is ready but the HTTP transport has not taken it yet.
    let download = || {
        hyper::Request::post("/v1/identity/projects/files/download")
            .header("host", "vis.test")
            .header("content-type", "application/json")
            .header("authorization", member.as_str())
            .body(http_body_util::Full::new(hyper::body::Bytes::from(
                files[3].1.to_string(),
            )))
            .unwrap()
    };
    use vis_contract::projects::ProjectPatch as Edit;
    use vis_gateway_core::store::Store as _;
    let alternate = disk.join("alternate");
    std::fs::create_dir(&alternate).unwrap();
    let archive_edit = |on| Edit {
        archived: Some(on),
        ..Default::default()
    };
    let move_edit = |path: &std::path::Path| Edit {
        root: Some(path.to_str().unwrap().into()),
        ..Default::default()
    };
    for (change, restore) in [
        (archive_edit(true), archive_edit(false)),
        (move_edit(&alternate), move_edit(&folder)),
    ] {
        let delayed = crate::server::identity::prepared_body(download()).await;
        for edit in [change, restore] {
            store
                .native()
                .project_patch(shared.clone(), edit)
                .await
                .unwrap()
                .unwrap();
        }
        assert!(
            delayed.await.is_empty(),
            "old response after a project change"
        );
        assert!(
            post(files[3].0, &bob_auth, files[3].1.clone())
                .await
                .is_none()
        );
        post("projects/allow-files", &auth, to(&bob, &shared))
            .await
            .unwrap();
    }
    let delayed = crate::server::identity::prepared_body(download()).await;
    post("projects/deny-files", &auth, to(&bob, &shared))
        .await
        .unwrap();
    assert_eq!(
        post("projects", &bob_auth, json!({})).await.unwrap(),
        json!({"projects": [{"id": shared, "name": "Analytics"}], "owner": format!("Person · {}", hex(&alice.id.as_bytes()[..5]))})
    );
    assert_eq!(
        post("projects/sessions", &bob_auth, page.clone()).await,
        Some(sessions.clone())
    );
    post("projects/allow-files", &auth, to(&bob, &shared))
        .await
        .unwrap();
    assert!(delayed.await.is_empty());

    let logged_out = crate::server::identity::prepared_body(download()).await;
    post("logout", &bob_auth, json!({})).await.unwrap();
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    assert!(
        logged_out.await.is_empty(),
        "a new login cannot release an old body"
    );
    assert!(
        post(files[3].0, &bob_auth, files[3].1.clone())
            .await
            .is_some()
    );

    // The record cannot be deleted: the owner sees an error, and access still ends.
    let records = || {
        vis_store_sqlite::spaces::Spaces::open(&host.home.join("council"), "share-records").unwrap()
    };
    assert_eq!(records().share_records().unwrap(), 1);
    records().refuse_share_deletes(true).unwrap();
    let failed = post("projects/withdraw", &auth, to(&bob, &shared)).await;
    assert!(failed.is_none());
    for (route, body) in &files {
        let open = post(route, &bob_auth, body.clone()).await;
        assert!(open.is_none(), "{route} after a failed delete");
    }
    assert_eq!(records().share_records().unwrap(), 1);
    // The next use deletes the record.
    records().refuse_share_deletes(false).unwrap();
    assert_eq!(post("projects", &bob_auth, json!({})).await.unwrap(), none);
    assert_eq!(records().share_records().unwrap(), 0);
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();

    assert!(
        post("projects/withdraw", &bob_auth, to(&bob, &shared))
            .await
            .is_none()
    );
    let project_list = |login: &str| {
        crate::server::identity::prepared_body(
            hyper::Request::post("/v1/identity/projects")
                .header("host", "vis.test")
                .header("content-type", "application/json")
                .header("authorization", login)
                .body(http_body_util::Full::new(hyper::body::Bytes::from_static(
                    b"{}",
                )))
                .unwrap(),
        )
    };
    let old_projects = project_list(&member).await;
    let old_page = prepared_sessions(&member).await;
    post("projects/withdraw", &auth, to(&bob, &shared))
        .await
        .unwrap();
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    assert!(
        old_projects.await.is_empty(),
        "previous project list revived"
    );
    assert!(
        old_page.await.is_empty(),
        "previous project approval revived"
    );
    post("projects/withdraw", &auth, to(&bob, &shared))
        .await
        .unwrap();
    assert_eq!(records().share_records().unwrap(), 0);
    for (route, body) in &files {
        assert!(post(route, &bob_auth, body.clone()).await.is_none());
    }
    assert!(
        post("projects/history", &bob_auth, read(&chat))
            .await
            .is_none()
    );
    assert_eq!(post("projects", &bob_auth, json!({})).await.unwrap(), none);

    let owner_list = project_list(&owner).await;
    post("logout", &auth, json!({})).await.unwrap();
    assert!(
        owner_list.await.is_empty(),
        "owner list escaped after logout"
    );

    // A withdrawn share does not come back with a restart.
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    assert_eq!(post("projects", &bob_auth, json!({})).await.unwrap(), none);
    for (route, body) in &files {
        let open = post(route, &bob_auth, body.clone()).await;
        assert!(open.is_none(), "{route} withdrawn before the restart");
    }

    // Nor does the share of a project that is archived at the restart.
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    archive(&store, &shared, true).await;
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    assert_eq!(post("projects", &bob_auth, json!({})).await.unwrap(), none);
    assert_eq!(records().share_records().unwrap(), 0);
    archive(&store, &shared, false).await;
    for (route, body) in &files {
        let open = post(route, &bob_auth, body.clone()).await;
        assert!(open.is_none(), "{route} archived at the restart");
    }
    // The record is gone too: the active project stays closed after one more restart.
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    assert_eq!(post("projects", &bob_auth, json!({})).await.unwrap(), none);

    // Archived at the restart, and active again before the first use: still closed.
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    archive(&store, &shared, true).await;
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    // The start itself deletes the record. Nobody used a share in this run, so a second
    // restart with the active project must not open it.
    assert_eq!(records().share_records().unwrap(), 0);
    archive(&store, &shared, false).await;
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    for (route, body) in &files {
        let open = post(route, &bob_auth, body.clone()).await;
        assert!(open.is_none(), "{route} active again before the first use");
    }
    assert_eq!(post("projects", &bob_auth, json!({})).await.unwrap(), none);
    assert_eq!(records().share_records().unwrap(), 0);

    // A record that cannot be deleted stops the start. A later start deletes it.
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    archive(&store, &shared, true).await;
    records().refuse_share_deletes(true).unwrap();
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker, attached) = reopen(&host, gateway).await;
    assert!(!attached, "the start must fail while an old share stays");
    drop(store);
    worker.join().unwrap();
    assert_eq!(records().share_records().unwrap(), 1);
    records().refuse_share_deletes(false).unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    assert_eq!(records().share_records().unwrap(), 0);
    archive(&store, &shared, false).await;

    // Active at the start and archived at the first use: the share waits, and the owner
    // sees it. It opens when the project is active again.
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    archive(&store, &shared, true).await;
    assert_eq!(post("projects", &bob_auth, json!({})).await.unwrap(), none);
    for (route, body) in &files {
        let open = post(route, &bob_auth, body.clone()).await;
        assert!(open.is_none(), "{route} of an archived project");
    }
    assert_eq!(records().share_records().unwrap(), 1);
    let all = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(all["shares"].as_array().unwrap().len(), 1);
    archive(&store, &shared, false).await;
    assert_ne!(post("projects", &bob_auth, json!({})).await.unwrap(), none);

    // A restart does not approve another directory at the same path.
    post("projects/allow-files", &auth, to(&bob, &shared))
        .await
        .unwrap();
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let original = disk.join("original");
    std::fs::rename(&folder, &original).unwrap();
    std::fs::create_dir(&folder).unwrap();
    std::fs::write(folder.join("report.md"), "not shared").unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    for (route, body) in &files {
        assert!(
            post(route, &bob_auth, body.clone()).await.is_none(),
            "{route} on replacement"
        );
    }
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    std::fs::remove_dir_all(&folder).unwrap();
    std::fs::rename(&original, &folder).unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];

    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    assert_eq!(
        post("projects/sessions", &bob_auth, page.clone()).await,
        Some(sessions.clone())
    );
    for (route, body) in &files {
        assert!(
            post(route, &bob_auth, body.clone()).await.is_none(),
            "{route} without approval"
        );
    }
    post("projects/allow-files", &auth, to(&bob, &shared))
        .await
        .unwrap();
    for (route, body) in &files {
        assert!(
            post(route, &bob_auth, body.clone()).await.is_some(),
            "{route} after approval"
        );
    }

    // The disk of the folder is away at the start: the sessions stay shared without files.
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let away = disk.join("away");
    std::fs::rename(&folder, &away).unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    let seen = post("projects/sessions", &bob_auth, page.clone()).await;
    std::fs::rename(&away, &folder).unwrap();
    assert_eq!(seen, Some(sessions));
    for (route, body) in &files {
        assert!(post(route, &bob_auth, body.clone()).await.is_none());
    }

    // The identity of the person cannot be read at the first use: no access in this run.
    // The record stays, and a start with the project archived still deletes it.
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let identity = identity_file(&host.root, &bob.id);
    let aside = disk.join("identity-aside");
    std::fs::rename(&identity, &aside).unwrap();
    let _ = post("projects", &auth, json!({})).await;
    assert_eq!(records().share_records().unwrap(), 1);
    std::fs::rename(&aside, &identity).unwrap();
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    assert_eq!(post("projects", &bob_auth, json!({})).await.unwrap(), none);
    archive(&store, &shared, true).await;
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    assert_eq!(records().share_records().unwrap(), 0);
    archive(&store, &shared, false).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    assert_eq!(post("projects", &bob_auth, json!({})).await.unwrap(), none);

    // The owner sees the share of a person whose identity cannot be read, and can end it.
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    std::fs::rename(&identity, &aside).unwrap();
    let all = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(all["shares"].as_array().unwrap().len(), 1);
    post("projects/withdraw", &auth, to(&bob, &shared))
        .await
        .unwrap();
    std::fs::rename(&aside, &identity).unwrap();
    assert_eq!(records().share_records().unwrap(), 0);
    let all = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(all["shares"], json!([]));
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    assert_eq!(post("projects", &bob_auth, json!({})).await.unwrap(), none);

    // The withdrawal of an active share is the first use after a start.
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    post("projects/withdraw", &auth, to(&bob, &shared))
        .await
        .unwrap();
    assert_eq!(records().share_records().unwrap(), 0);
    let all = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(all["shares"], json!([]));
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    assert_eq!(post("projects", &bob_auth, json!({})).await.unwrap(), none);

    // A failed delete runs again at any next operation, also for another project.
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    records().refuse_share_deletes(true).unwrap();
    let failed = post("projects/withdraw", &auth, to(&bob, &shared)).await;
    assert!(failed.is_none());
    assert_eq!(records().share_records().unwrap(), 1);
    records().refuse_share_deletes(false).unwrap();
    let other = "00000000-0000-4000-8000-000000000000";
    let _ = post("projects/withdraw", &auth, to(&bob, other)).await;
    assert_eq!(records().share_records().unwrap(), 0);

    // A withdrawal is the first use after a start. The share of a project that is archived
    // now still waits, and the owner can end it before the project is active again.
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    archive(&store, &shared, true).await;
    post("projects/withdraw", &auth, to(&bob, other))
        .await
        .unwrap();
    assert_eq!(records().share_records().unwrap(), 1);
    // A withdrawal is not a success while the record of an ended share stays.
    records().refuse_share_deletes(true).unwrap();
    for project in [shared.as_str(), other] {
        let failed = post("projects/withdraw", &auth, to(&bob, project)).await;
        assert!(failed.is_none(), "{project}");
    }
    assert!(post("projects", &auth, json!({})).await.is_none());
    records().refuse_share_deletes(false).unwrap();
    post("projects/withdraw", &auth, to(&bob, other))
        .await
        .unwrap();
    assert_eq!(records().share_records().unwrap(), 0);
    archive(&store, &shared, false).await;
    let all = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(all["shares"], json!([]));

    // Removal is the first use after a start, and the record cannot be deleted. The
    // owner gets an error until a later use deletes it.
    post("projects/share", &auth, to(&bob, &shared))
        .await
        .unwrap();
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    records().refuse_share_deletes(true).unwrap();
    let gone = json!({"human": hex(bob.id.as_bytes())});
    assert!(post("people/remove", &auth, gone).await.is_none());
    assert_eq!(records().share_records().unwrap(), 1);
    assert!(post("projects", &auth, json!({})).await.is_none());
    records().refuse_share_deletes(false).unwrap();
    // A transient failure must not require a restart to return.
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, None)
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan":code}))
        .await
        .unwrap();
    post(
        "invite/decide",
        &auth,
        json!({"request":shown["request"],"allow":true}),
    )
    .await
    .unwrap();
    assert!(login(&laptop).await.is_some());
    post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(records().share_records().unwrap(), 0);
    assert!(
        post("projects/history", &bob_auth, read(&chat))
            .await
            .is_none()
    );
    let all = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(all["shares"], json!([]));
    assert_eq!(
        post("projects", &auth, json!({})).await.unwrap()["shares"],
        json!([])
    );
    post(
        "people/remove",
        &auth,
        json!({"human":hex(bob.id.as_bytes())}),
    )
    .await
    .unwrap();
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let (store, worker) = cold_start(&host, gateway).await;
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let all = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(all["shares"], json!([]));
    assert!(login(&laptop).await.is_none());
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    std::fs::remove_dir_all(&disk).unwrap();
}

#[tokio::test(flavor = "current_thread")]
async fn a_member_sends_one_file_that_only_the_owner_links_and_opens() {
    let _turn = crate::server::identity::alone().await;
    use crate::client_proof::site::projects::Projects;
    use crate::store::{backend::Backend, project_admin::ProjectAdmin};
    use serde_json::json;
    use vis_store::{NewProject, NewSession};
    let (host, secret, gateway) = remote("site-council");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
        // The claim reserves the projects of members, and nothing else.
        let owner = fs::read_dir(&host.root)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .find(|path| path.is_dir())
            .unwrap();
        let owns = crate::host::runtime::member::owns;
        assert!(owns(&owner.join("personal").join("bob")) && !owns(&owner));
    }
    for name in ["council", "main"] {
        fs::DirBuilder::new()
            .mode(0o700)
            .create(host.home.join(name))
            .unwrap();
    }
    let main = Backend::Sqlite(host.home.join("main").to_str().unwrap().into());
    let (store, admin, worker) = ProjectAdmin::fixture(main, host.home.clone(), gateway)
        .await
        .unwrap();
    let disk = std::env::temp_dir()
        .canonicalize()
        .unwrap()
        .join(format!("vis-disk-{}", std::process::id()));
    let _ = fs::remove_dir_all(&disk);
    fs::create_dir(&disk).unwrap();
    let place = disk.to_str().unwrap().to_owned();
    let (chat, audit) = store
        .call(move |mut requests| {
            let db = requests.db();
            let project = db.project_create(&NewProject {
                name: "Growth".into(),
                root: Some(place.clone()),
                ..Default::default()
            })?;
            let session = |title: &str, external: Option<&str>| {
                let id = db.session_create(&NewSession {
                    root: place.clone(),
                    title: Some(title.into()),
                    external_id: external.map(str::to_owned),
                    claimed: Some(true),
                    ..Default::default()
                })?;
                db.session_set_project(&id, Some(&project.id))?;
                Ok::<_, vis_store::Error>(id)
            };
            Ok((
                session("Report review", None)?,
                session("Audit", Some("prompt-audit:x"))?,
            ))
        })
        .await
        .unwrap();
    let projects = Projects::start(store.clone(), admin).await.unwrap();
    serve(&host, projects.clone());

    let authority = SERVED.lock().as_ref().unwrap().upgrade().unwrap();
    // Target approval, ticket validation, then the logout mutation.
    for uses in 0..3 {
        let ticket = login(&phone).await.unwrap();
        let headers = [("authorization", ticket.as_str())];
        authority.test_busy_at(uses);
        let closed = post("logout", &headers, json!({})).await;
        assert!(authority.test_busy_at(-1));
        assert!(closed.is_some(), "logout at {uses}");
        assert!(post("session", &headers, json!({})).await.is_none());
    }
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    drop(authority);
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, Some("Bob"))
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan": code}))
        .await
        .unwrap();
    let allow = json!({"request": shown["request"], "allow": true});
    post("invite/decide", &auth, allow).await.unwrap();
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    assert!(post("people", &bob_auth, json!({})).await.is_none());
    let home = post("personal", &bob_auth, json!({"offset": 0}))
        .await
        .unwrap();
    let made = post(
        "personal/session",
        &bob_auth,
        json!({"project": home["id"]}),
    )
    .await
    .unwrap();
    let one = json!({"session": made["session"]});

    assert_eq!(
        post("chat/list", &bob_auth, json!({})).await.unwrap(),
        json!({"spaces":[]})
    );
    let local = store
        .call(|mut requests| Ok(requests.db().space_create(None, "Design", None)?.id))
        .await
        .unwrap();
    let target = json!({"local":local});
    assert!(
        post("chat/access", &bob_auth, target.clone())
            .await
            .is_none()
    );
    let access = post("chat/access", &auth, target.clone()).await.unwrap();
    let person = &access["people"][0];
    assert_eq!(person["shared"], false);
    let grant = async || {
        let access = post("chat/access", &auth, target.clone()).await.unwrap();
        let person = &access["people"][0];
        json!({"local":local,"person":person["id"],"admission":person["admission"]})
    };
    let archive = async |archived| {
        let local = local.clone();
        store
            .call(move |mut requests| {
                Ok(requests
                    .db()
                    .space_update(
                        &local,
                        &vis_store::SpacePatch {
                            archived: Some(archived),
                            ..Default::default()
                        },
                    )?
                    .is_some())
            })
            .await
            .unwrap()
    };
    let original = grant().await;
    assert!(post("chat/share", &bob_auth, grant().await).await.is_none());
    post("chat/share", &auth, grant().await).await.unwrap();
    let direct = post("chat/list", &bob_auth, json!({})).await.unwrap();
    assert_eq!(direct["spaces"][0]["name"], "Design");
    let space = &direct["spaces"][0]["id"];
    assert_ne!(space, &local);
    let history = json!({"space":space});
    for (viewer, is_owner) in [(&auth, true), (&bob_auth, false)] {
        let page = post("chat/history", viewer, history.clone()).await.unwrap();
        let people = &page["people"];
        assert_eq!(people[0]["id"], hex(alice.id.as_bytes()));
        assert_eq!(people[0]["mine"], is_owner);
        assert_eq!(people[1]["id"], hex(bob.id.as_bytes()));
        assert_eq!(people[1]["mine"], !is_owner);
        let mut expected = json!({"id":space,"name":"Design","publish":true,"owner":people[0]["name"],"people":people,"pins":[]});
        if is_owner {
            expected["local"] = json!(local);
        }
        assert_eq!(
            post("chat/list", viewer, json!({})).await.unwrap(),
            json!({"spaces":[expected]})
        );
    }
    let pin = json!({"space":space,"session":chat,"attached":true});
    let pinned = post("chat/pins", &auth, pin.clone()).await.unwrap();
    assert_eq!(pinned, json!({"sessions":[chat]}));
    assert!(post("chat/pins", &bob_auth, pin.clone()).await.is_none());
    assert_eq!(
        post("chat/pins", &bob_auth, history.clone()).await.unwrap(),
        json!({"sessions":[]})
    );
    let member_row = seat(&member).await.unwrap();
    let private = store
        .call(move |mut requests| {
            let db = requests.db();
            let project = db
                .project_list(Some(&member_row), vis_store::ArchiveFilter::Exclude)?
                .remove(0);
            let sid = db.session_create(&NewSession {
                owner_id: Some(member_row),
                root: project.root.unwrap(),
                claimed: Some(true),
                ..Default::default()
            })?;
            db.session_set_project(&sid, Some(&project.id))?;
            Ok(sid)
        })
        .await
        .unwrap();
    let own = json!({"space":space,"session":private,"attached":true});
    assert_eq!(
        post("chat/pins", &bob_auth, own.clone()).await.unwrap(),
        json!({"sessions":[private]})
    );
    // Production sidebar: please keep the private pin boundary in both directions.
    for (viewer, expected) in [(&auth, &chat), (&bob_auth, &private)] {
        let list = post("chat/list", viewer, json!({})).await.unwrap();
        let pins = list["spaces"][0]["pins"].as_array().unwrap();
        assert_eq!(pins.len(), 1);
        assert_eq!(pins[0]["id"], *expected);
    }
    assert!(post("chat/pins", &auth, own).await.is_none());
    assert_eq!(
        post("chat/pins", &auth, history.clone()).await.unwrap(),
        pinned
    );
    let unpin = json!({"space":space,"session":chat,"attached":false});
    assert_eq!(
        post("chat/pins", &auth, unpin).await.unwrap(),
        json!({"sessions":[]})
    );
    assert_eq!(
        post("chat/history", &bob_auth, history.clone())
            .await
            .unwrap()["messages"],
        json!([])
    );
    post("chat/unshare", &auth, grant().await).await.unwrap();
    assert!(
        post("chat/history", &bob_auth, history.clone())
            .await
            .is_none()
    );
    assert!(
        post("chat/pins", &bob_auth, history.clone())
            .await
            .is_none()
    );
    let stale = post("chat/share", &auth, original).await;
    post("chat/share", &auth, grant().await).await.unwrap();
    assert_eq!(
        post("chat/pins", &bob_auth, history.clone()).await.unwrap(),
        json!({"sessions":[]})
    );
    let page = post("chat/history", &bob_auth, history.clone())
        .await
        .unwrap();
    let send = json!({"space":space,"text":"Hi Alice","audience":page["audience"],"request":"d954a1e2-743b-4ab9-9285-104b75193d42","mentions":[page["people"][0]["id"]]});
    let id = post("chat/write", &bob_auth, send.clone()).await.unwrap();
    assert_eq!(
        post("chat/write", &bob_auth, send.clone()).await.unwrap(),
        id
    );
    // Companion refreshes the session and both chat views together. Include
    // the same login check used by GET /v1/sessions, not just the private probe.
    let headers = hyper::Request::get("/v1/sessions?order=recent&limit=20")
        .header("host", "gateway")
        .header("authorization", &owner)
        .body(())
        .unwrap();
    let login_check = crate::server::identity::Login::read(headers.headers()).unwrap();
    for _ in 0..12 {
        let (list, messages, live, ordinary, row, access) = tokio::join!(
            post("chat/list", &auth, json!({})),
            post("chat/history", &auth, history.clone()),
            post("session", &auth, json!({})),
            login_check.checked(),
            seat(&member),
            post("chat/access", &auth, target.clone()),
        );
        assert!(access.is_some(), "chat access");
        assert!(row.is_some(), "member seat");
        assert!(ordinary.is_some(), "ordinary login");
        assert!(list.is_some(), "chat list");
        assert!(messages.is_some(), "chat history");
        assert!(live.is_some(), "login");
    }
    // This covers production code. Please keep it. Another thread holds the real
    // login lock until the test lets go. Reads must outlast it. A change must
    // refuse at once and must not run later.
    let served = SERVED.lock().clone().unwrap();
    let hold = || {
        let authority = served.upgrade().unwrap();
        let (held, ready) = std::sync::mpsc::channel();
        let (release, released) = std::sync::mpsc::channel::<()>();
        let holder = std::thread::spawn(move || {
            authority.test_registry(|_| {
                held.send(()).unwrap();
                let _ = released.recv();
            });
        });
        ready.recv().unwrap();
        move || {
            drop(release);
            holder.join().unwrap();
        }
    };
    let short = std::time::Duration::from_millis(100);
    let change = grant().await;
    // The lock is busy once. A second attempt would succeed and end the share.
    served.upgrade().unwrap().test_busy_at(0);
    assert!(post("chat/unshare", &auth, change.clone()).await.is_none());
    assert!(served.upgrade().unwrap().test_busy_at(-1));
    assert!(
        post("chat/history", &bob_auth, history.clone())
            .await
            .is_some(),
        "a refused change ran again"
    );
    let release = hold();
    assert!(post("chat/unshare", &auth, change).await.is_none());
    {
        let mut reads = std::pin::pin!(async {
            tokio::join!(
                post("chat/list", &auth, json!({})),
                post("chat/history", &auth, history.clone()),
                post("chat/access", &auth, target.clone()),
                post("session", &auth, json!({})),
                login_check.checked(),
                seat(&member),
            )
        });
        // None gave up. The test of each single use below proves the retries.
        assert!(tokio::time::timeout(short, reads.as_mut()).await.is_err());
        release();
        let (list, messages, access, live, ordinary, row) = reads.await;
        assert!(list.is_some() && messages.is_some() && access.is_some());
        assert!(live.is_some() && ordinary.is_some() && row.is_some());
    }
    // The refused change did not run later.
    assert!(
        post("chat/history", &bob_auth, history.clone())
            .await
            .is_some()
    );
    // An answer that is ready but not yet read waits for the lock too, and a
    // reader that pauses does not stop the next request.
    let ready = || {
        crate::server::identity::prepared_body(
            hyper::Request::post("/v1/identity/chat/list")
                .header("host", "vis.test")
                .header("content-type", "application/json")
                .header("authorization", owner.as_str())
                .body(http_body_util::Full::new(hyper::body::Bytes::from_static(
                    b"{}",
                )))
                .unwrap(),
        )
    };
    let (body, paused) = (ready().await, ready().await);
    let (mut body, mut paused) = (std::pin::pin!(body), std::pin::pin!(paused));
    let release = hold();
    assert!(tokio::time::timeout(short, body.as_mut()).await.is_err());
    assert!(
        tokio::time::timeout(std::time::Duration::ZERO, paused.as_mut())
            .await
            .is_err()
    );
    release();
    assert!(!body.await.is_empty(), "a busy lock emptied an answer");
    assert!(post("session", &auth, json!({})).await.is_some());
    assert!(!paused.await.is_empty());
    let page = post("chat/history", &auth, history.clone()).await.unwrap();
    assert_eq!(page["messages"].as_array().unwrap().len(), 1);
    let message = &page["messages"][0];
    assert_eq!(message["text"], "Hi Alice");
    assert_eq!(message["mine"], false);
    assert_eq!(message["sender"], page["people"][1]["name"]);
    assert_eq!(message["mentions"][0], page["people"][0]["name"]);
    let pending_list = ready().await;
    assert!(archive(true).await);
    assert!(pending_list.await.is_empty());
    assert_eq!(
        post("chat/list", &bob_auth, json!({})).await.unwrap(),
        json!({"spaces":[]})
    );
    assert!(
        post("chat/history", &bob_auth, history.clone())
            .await
            .is_none()
    );
    post("chat/unshare", &auth, grant().await).await.unwrap();
    assert!(archive(false).await);
    assert!(stale.is_none());
    post("chat/share", &auth, grant().await).await.unwrap();
    assert!(post("chat/write", &bob_auth, send).await.is_none());
    assert_eq!(
        post("chat/history", &bob_auth, history.clone())
            .await
            .unwrap()["messages"],
        json!([])
    );
    post("chat/unshare", &auth, grant().await).await.unwrap();
    // Bob invites. Only Alice can answer, and nobody reads without a login.
    assert!(post("council", &[], json!({})).await.is_none());
    assert!(post("council/check", &auth, one.clone()).await.is_none());
    assert!(post("council/invite", &auth, one.clone()).await.is_none());
    let foreign = json!({"session": chat});
    assert!(post("council/invite", &bob_auth, foreign).await.is_none());
    let state = post("council/invite", &bob_auth, one.clone())
        .await
        .unwrap();
    assert_eq!(state, json!({"state": "pending"}));
    assert!(
        post("council/check", &bob_auth, one.clone())
            .await
            .is_none()
    );
    let links = post("council", &auth, json!({})).await.unwrap();
    let bob_id = hex(bob.id.as_bytes());
    assert_eq!(
        links,
        json!({"links": [{"session": made["session"], "human": bob_id}]})
    );
    let asked = post("council/check", &auth, one.clone()).await.unwrap();
    assert_eq!(
        asked["sessions"],
        json!([{"id": chat, "title": "Report review"}])
    );
    let decide = |ticket: &serde_json::Value, id: &str| json!({"session": made["session"], "ticket": ticket, "sessions": [id]});
    let yes = decide(&asked["ticket"], &chat);
    assert!(
        post("council/decide", &bob_auth, yes.clone())
            .await
            .is_none()
    );
    assert!(
        post("council/decide", &auth, decide(&asked["ticket"], &audit))
            .await
            .is_none()
    );
    let asked = post("council/check", &auth, one.clone()).await.unwrap();
    let yes = decide(&asked["ticket"], &chat);
    let joined = post("council/decide", &auth, yes.clone()).await.unwrap();
    assert_eq!(joined, json!({"state": "joined"}));
    assert!(post("council/decide", &auth, yes).await.is_none());
    let state = post("council/status", &bob_auth, one.clone())
        .await
        .unwrap();
    assert_eq!(state, json!({"state": "joined"}));

    // This covers production code. Please keep it. The lock is busy at each of
    // its uses in turn. Every read must give its whole answer, also with a
    // linked room.
    let shown = post("chat/list", &auth, json!({})).await.unwrap();
    let linked = json!({"space": shown["spaces"][0]["id"]});
    let read = async |kind: usize| match kind {
        0 => post("chat/list", &auth, json!({})).await,
        1 => post("chat/list", &bob_auth, json!({})).await,
        2 => post("chat/history", &auth, linked.clone())
            .await
            .map(|page| page["messages"].clone()),
        3 => post("chat/access", &auth, target.clone()).await,
        4 => post("session", &auth, json!({})).await,
        5 => login_check
            .checked()
            .await
            .map(|entrant| json!(format!("{entrant:?}"))),
        _ => seat(&member).await.map(|row| json!(row)),
    };
    for kind in 0..7 {
        let whole = read(kind).await.unwrap();
        let mut uses = 0;
        loop {
            let authority = served.upgrade().unwrap();
            authority.test_busy_at(uses);
            let answer = read(kind).await;
            let happened = authority.test_busy_at(-1);
            assert_eq!(
                answer.as_ref(),
                Some(&whole),
                "read {kind}, busy at use {uses}"
            );
            if !happened {
                break;
            }
            uses += 1;
        }
        assert!(uses > 0, "read {kind} uses the lock");
    }
    let listed = post("chat/list", &bob_auth, json!({})).await.unwrap();
    let listed = listed["spaces"][0].as_object().unwrap();
    let room = listed["id"].as_str().unwrap().to_owned();
    let page = post("chat/history", &bob_auth, json!({"space":room}))
        .await
        .unwrap();
    assert_eq!(listed["people"], page["people"]);
    assert!(!listed.contains_key("local"));
    assert!(!listed.contains_key("owner"));
    let row = seat(&member).await.unwrap();
    let (sid, turn, file) = store
        .call(move |mut requests| {
            let db = requests.db();
            let p = db
                .project_list(Some(&row), vis_store::ArchiveFilter::Exclude)?
                .remove(0);
            let sid = db.session_create(&NewSession {
                owner_id: Some(row),
                root: p.root.unwrap(),
                claimed: Some(true),
                ..Default::default()
            })?;
            db.session_set_project(&sid, Some(&p.id))?;
            let turn = db.turn_create(&vis_store::NewTurn {
                session_id: sid.clone(),
                attachments: vec![vis_store::NewAttachment {
                    filename: Some("chosen.txt".into()),
                    media_type: "text/plain".into(),
                    base64: Some("SGVsbG8=".into()),
                    ..Default::default()
                }],
                ..Default::default()
            })?;
            let file = db.turns_attachments(
                std::slice::from_ref(&turn),
                &vis_store::AttachmentReadOptions {
                    inline_limit: Some(-1),
                    attachment_id: None,
                },
            )?[&turn][0]
                .info
                .id
                .clone();
            Ok((sid, turn, file))
        })
        .await
        .unwrap();
    let source = json!({"space":room,"session":sid,"turn":turn,"attachment":file});
    assert!(post("chat/review", &auth, source.clone()).await.is_none());
    let review = post("chat/review", &bob_auth, source.clone())
        .await
        .unwrap();
    assert_eq!(review["size"], 5);
    assert_eq!(review["audience"].as_array().unwrap().len(), 2);
    let confirm = json!({"ticket":review["ticket"]});
    assert!(post("chat/send", &auth, confirm.clone()).await.is_none());
    let receipt = post("chat/send", &bob_auth, confirm.clone()).await.unwrap();
    assert_eq!(
        post("chat/send", &bob_auth, confirm).await.unwrap(),
        receipt
    );
    let item = json!({"id":receipt["id"],"space":room});
    let history = json!({"space":room});
    let page = post("chat/history", &auth, history.clone()).await.unwrap();
    assert_eq!(page["messages"].as_array().unwrap().len(), 1);
    assert_eq!(page["messages"][0]["file"]["name"], "chosen.txt");
    assert!(!page.to_string().contains(&sid));
    assert_eq!(
        post("chat/open", &auth, item.clone()).await.unwrap()["data"],
        "SGVsbG8="
    );
    assert!(post("chat/withdraw", &auth, item.clone()).await.is_none());
    {
        use vis_store::SessionStore;
        let label = crate::client_proof::session::label(gateway, bob.id);
        let dir = fs::read_dir(&host.root)
            .unwrap()
            .map(|e| e.unwrap().path().join("personal").join(&label))
            .find(|p| p.is_dir())
            .unwrap();
        let personal = vis_store_sqlite::SqliteStore::open(dir.join("sessions")).unwrap();
        let pending = crate::server::identity::prepared_body(
            hyper::Request::post("/v1/identity/chat/open")
                .header("host", "vis.test")
                .header("content-type", "application/json")
                .header("authorization", owner.as_str())
                .body(http_body_util::Full::new(hyper::body::Bytes::from(
                    item.to_string(),
                )))
                .unwrap(),
        )
        .await;
        let linked = made["session"].as_str().unwrap();
        personal.session_set_archived(linked, true).unwrap();
        assert!(pending.await.is_empty());
        personal.session_set_archived(linked, false).unwrap();
    }
    let prepared = crate::server::identity::prepared_body(
        hyper::Request::post("/v1/identity/chat/open")
            .header("host", "vis.test")
            .header("content-type", "application/json")
            .header("authorization", owner.as_str())
            .body(http_body_util::Full::new(hyper::body::Bytes::from(
                item.to_string(),
            )))
            .unwrap(),
    )
    .await;
    post("chat/withdraw", &bob_auth, item.clone())
        .await
        .unwrap();
    assert!(prepared.await.is_empty());
    assert!(post("chat/open", &auth, item).await.is_none());
    let trace = post("chat/history", &auth, history).await.unwrap();
    assert_eq!(trace["messages"][0]["id"], receipt["id"]);
    assert!(!trace.to_string().contains("chosen.txt"));
    let next = post("chat/review", &bob_auth, source).await.unwrap();
    let retry = json!({"ticket":next["ticket"]});
    let next = post("chat/send", &bob_auth, retry.clone()).await.unwrap();
    let shared_item = json!({"id":next["id"],"space":room});
    let reconnect = json!({"space":room,"after":receipt["id"]});
    // An open invitation from another session must not block this link.
    let second = post(
        "personal/session",
        &bob_auth,
        json!({"project": home["id"]}),
    )
    .await
    .unwrap();
    let open = json!({"session": second["session"]});
    post("council/invite", &bob_auth, open).await.unwrap();

    // Bob saves, reviews and sends. Nothing is readable before Send.
    let words = "Account activations: 42 (35 + 7)";
    let saved = post("council/save", &bob_auth, json!({"text": words}))
        .await
        .unwrap();
    let copy = json!({"session": made["session"], "path": saved["path"]});
    assert!(post("council/review", &auth, copy.clone()).await.is_none());
    let review = post("council/review", &bob_auth, copy).await.unwrap();
    assert_eq!(review["file"]["text"], json!(words));
    assert!(post("council/open", &auth, one.clone()).await.is_none());
    let send = json!({"session": made["session"], "ticket": review["ticket"]});
    assert!(post("council/send", &auth, send.clone()).await.is_none());
    let sent = post("council/send", &bob_auth, send.clone()).await.unwrap();
    assert_eq!(sent, json!({"sent": true}));
    assert!(post("council/send", &bob_auth, send).await.is_none());

    // Alice reads the exact text with its author. Bob learns nothing about it.
    assert!(post("council/open", &bob_auth, one.clone()).await.is_none());
    let opened = post("council/open", &auth, one.clone()).await.unwrap();
    assert_eq!(opened["file"]["text"], json!(words));
    assert_eq!(opened["author"], json!({"human": bob_id, "name": "Bob"}));
    assert_eq!(opened["sessions"], json!([chat]));
    let mine = post("council", &bob_auth, json!({})).await.unwrap();
    let authority = served.upgrade().unwrap();
    for operation in ["people", "projects", "council"] {
        let expected = post(operation, &auth, json!({})).await.unwrap();
        if operation == "council" {
            assert_ne!(
                expected, mine,
                "owner sees the linked people, not just session IDs"
            );
        }
        for uses in 0.. {
            authority.test_busy_at(uses);
            let response = post(operation, &auth, json!({})).await;
            let reached = authority.test_busy_at(-1);
            assert_eq!(
                response.as_ref(),
                Some(&expected),
                "owner {operation} at {uses}"
            );
            if !reached {
                assert!(uses > 0);
                break;
            }
        }
    }
    drop(authority);
    let mut mine: Vec<_> = mine["links"].as_array().unwrap().clone();
    mine.sort_by_key(ToString::to_string);
    let mut both = vec![
        json!({"session": made["session"]}),
        json!({"session": second["session"]}),
    ];
    both.sort_by_key(ToString::to_string);
    assert_eq!(mine, both);

    // Alice sends one text back. Bob gets that text and nothing before Share.
    let words = "Our report says 35.";
    let text = json!({"session": made["session"], "text": words});
    assert!(
        post("council/prepare", &bob_auth, text.clone())
            .await
            .is_none()
    );
    let ready = post("council/prepare", &auth, text).await.unwrap();
    assert_eq!(ready["file"]["text"], json!(words));
    let share = json!({"session": made["session"], "ticket": ready["ticket"]});
    assert!(
        post("council/share", &bob_auth, share.clone())
            .await
            .is_none()
    );
    assert!(post("council/open", &bob_auth, one.clone()).await.is_none());
    let sent = post("council/share", &auth, share.clone()).await.unwrap();
    assert_eq!(sent, json!({"sent": true}));
    assert!(post("council/share", &auth, share).await.is_none());
    let got = post("council/open", &bob_auth, one.clone()).await.unwrap();
    assert_eq!(got["file"]["text"], json!(words));
    // Bob learns nothing about the sessions of Alice.
    assert_eq!(got["sessions"], json!([]));
    assert!(!got.to_string().contains(&chat));
    for (login, mine) in [(&auth, [true, false]), (&bob_auth, [false, true])] {
        let files = post("council/files", login, one.clone()).await.unwrap();
        let rows = files["files"].as_array().unwrap();
        let owned: Vec<_> = rows.iter().map(|row| row["mine"].clone()).collect();
        assert_eq!(json!(owned), json!(mine));
        assert!(!files.to_string().contains(&chat));
        let exact = json!({"session": made["session"], "file": rows[1]["id"]});
        let own = post("council/open", login, exact).await.unwrap();
        assert_eq!(own["file"]["text"], opened["file"]["text"]);
    }
    assert!(post("council/files", &[], one.clone()).await.is_none());

    // The link and its files survive a restart without a new invitation.
    serve(&host, projects);
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    let links = post("council", &auth, json!({})).await.unwrap();
    assert_eq!(
        links,
        json!({"links": [{"session": made["session"], "human": bob_id}]})
    );
    for (login, text) in [(&auth, &opened["file"]["text"]), (&bob_auth, &json!(words))] {
        let again = post("council/open", login, one.clone()).await.unwrap();
        assert_eq!(&again["file"]["text"], text);
        let files = post("council/files", login, one.clone()).await.unwrap();
        assert_eq!(files["files"].as_array().unwrap().len(), 2);
    }

    // Bob also has a live project share of this gateway run.
    let list = post("projects", &auth, json!({})).await.unwrap();
    let growth = list["projects"][0]["id"].clone();
    let share = json!({"human": bob_id, "project": growth});
    post("projects/share", &auth, share.clone()).await.unwrap();
    let list = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(list["shares"], json!([share]));
    let seen = post("projects", &bob_auth, json!({})).await.unwrap();
    assert_eq!(seen["projects"][0]["id"], growth);
    let records = || {
        vis_store_sqlite::spaces::Spaces::open(&host.home.join("council"), "share-records")
            .unwrap()
            .share_records()
            .unwrap()
    };
    assert_eq!(records(), 1);

    let catch_up = post("chat/history", &auth, reconnect.clone())
        .await
        .unwrap();
    assert_eq!(catch_up["messages"].as_array().unwrap().len(), 1);
    assert_eq!(catch_up["messages"][0]["id"], next["id"]);
    assert_eq!(
        post("chat/open", &auth, shared_item.clone()).await.unwrap()["data"],
        "SGVsbG8="
    );
    let repeated = post("chat/send", &bob_auth, retry).await;
    let pending = crate::server::identity::prepared_body(
        hyper::Request::post("/v1/identity/chat/open")
            .header("host", "vis.test")
            .header("content-type", "application/json")
            .header("authorization", member.as_str())
            .body(http_body_util::Full::new(hyper::body::Bytes::from(
                shared_item.to_string(),
            )))
            .unwrap(),
    )
    .await;
    let linked = chat.clone();
    store
        .call(move |mut requests| {
            requests.db().session_set_archived(&linked, true)?;
            Ok(())
        })
        .await
        .unwrap();
    assert_eq!((pending.await.is_empty(), repeated), (true, Some(next)));
    let delayed = crate::server::identity::delayed_save(&member);
    // Removal ends the link, the file, the project share with its record, and the login.
    post("people/remove", &auth, json!({"human": bob_id}))
        .await
        .unwrap();
    let list = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(list["shares"], json!([]));
    assert_eq!(records(), 0);
    assert!(post("projects", &bob_auth, json!({})).await.is_none());
    assert!(post("council/open", &auth, one.clone()).await.is_none());
    assert!(post("council/open", &bob_auth, one.clone()).await.is_none());
    assert!(post("council/files", &auth, one.clone()).await.is_none());
    assert!(post("council/status", &bob_auth, one).await.is_none());
    let links = post("council", &auth, json!({})).await.unwrap();
    assert_eq!(links, json!({"links": []}));

    assert!(delayed.await.is_err());
    // A legacy client cannot rename a returning person or regain previous rights.
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(
        issued["link"].as_str().unwrap(),
        &bob,
        &laptop,
        Some("Other"),
    )
    .await
    .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan":code}))
        .await
        .unwrap();
    post(
        "invite/decide",
        &auth,
        json!({"request":shown["request"],"allow":true}),
    )
    .await
    .unwrap();
    assert_eq!(shown["name"], json!("Bob"));
    let roster = post("people", &auth, json!({})).await.unwrap();
    assert!(
        roster["people"]
            .as_array()
            .unwrap()
            .iter()
            .any(|row| row["human"] == bob_id && row["name"] == "Bob")
    );
    let returned = login(&laptop).await.unwrap();
    let fresh = [("authorization", returned.as_str())];
    assert!(post("chat/history", &fresh, reconnect).await.is_none());
    assert!(post("chat/open", &fresh, shared_item).await.is_none());
    assert!(
        post("personal", &bob_auth, json!({"offset":0}))
            .await
            .is_none()
    );
    let page = post("personal", &fresh, json!({"offset":0})).await.unwrap();
    assert_ne!(page["id"], home["id"]);
    let first_save = crate::server::identity::delayed_save(&returned);
    assert_eq!(
        post("council", &auth, json!({})).await.unwrap(),
        json!({"links":[]})
    );
    assert_eq!(
        post("projects", &auth, json!({})).await.unwrap()["shares"],
        json!([])
    );
    assert!(
        post("council/open", &fresh, json!({"session":made["session"]}))
            .await
            .is_none()
    );
    post("people/remove", &auth, json!({"human":bob_id}))
        .await
        .unwrap();

    assert!(first_save.await.is_err());
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, None)
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan":code}))
        .await
        .unwrap();
    post(
        "invite/decide",
        &auth,
        json!({"request":shown["request"],"allow":true}),
    )
    .await
    .unwrap();
    let third = login(&laptop).await.unwrap();
    let again = [("authorization", third.as_str())];
    post("council/save", &again, json!({"text":"new"}))
        .await
        .unwrap();
    crate::client_proof::site::council::FAIL_WITHDRAW
        .store(true, std::sync::atomic::Ordering::SeqCst);
    assert!(
        post("people/remove", &auth, json!({"human":bob_id}))
            .await
            .is_none()
    );
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, None)
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan":code}))
        .await
        .unwrap();
    assert!(
        post(
            "invite/decide",
            &auth,
            json!({"request":shown["request"],"allow":true})
        )
        .await
        .is_none()
    );
    assert!(login(&laptop).await.is_none());

    // Removal is the first use after a start. It also ends a saved share that this
    // gateway run did not open yet.
    let (carol, tablet) = (Key::new(Kind::Human, 90), Key::new(Kind::Client, 100));
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let link = issued["link"].as_str().unwrap();
    let code = join(link, &carol, &tablet, Some("Carol")).await.unwrap();
    let shown = post("invite/scan", &auth, json!({"scan": code}))
        .await
        .unwrap();
    let allow = json!({"request": shown["request"], "allow": true});
    post("invite/decide", &auth, allow).await.unwrap();
    let carol_id = hex(carol.id.as_bytes());
    let share = json!({"human": carol_id, "project": growth});
    post("projects/share", &auth, share).await.unwrap();
    assert_eq!(records(), 1);
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    let main = Backend::Sqlite(host.home.join("main").to_str().unwrap().into());
    let (store, admin, worker) = ProjectAdmin::fixture(main, host.home.clone(), gateway)
        .await
        .unwrap();
    restart(&host);
    serve(&host, Projects::start(store.clone(), admin).await.unwrap());
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let member = login(&tablet).await.unwrap();
    let carol_auth = [("authorization", member.as_str())];
    assert_eq!(records(), 1);
    post("people/remove", &auth, json!({"human": carol_id}))
        .await
        .unwrap();
    assert_eq!(records(), 0);
    let list = post("projects", &auth, json!({})).await.unwrap();
    assert_eq!(list["shares"], json!([]));
    assert!(post("projects", &carol_auth, json!({})).await.is_none());
    crate::server::identity::close();
    drop(store);
    worker.join().unwrap();
    fs::remove_dir_all(&disk).unwrap();
}

#[tokio::test(flavor = "current_thread")]
async fn a_join_with_a_wrong_proof_or_an_unsigned_name_admits_nobody() {
    let _turn = crate::server::identity::alone().await;
    use serde_json::json;
    let (host, secret, gateway) = remote("site-join-proof");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
    }
    restart(&host);
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let changes: [fn(&mut serde_json::Value); 4] = [
        |reply| reply["human"] = reply["client"].clone(),
        |reply| reply["client"] = reply["human"].clone(),
        |reply| reply["name"] = json!("Alice"),
        |reply| reply["name"] = json!(null),
    ];
    for change in changes {
        let issued = post("invite", &auth, json!({})).await.unwrap();
        let link = issued["link"].as_str().unwrap();
        assert!(
            join_changed(link, &bob, &laptop, Some("Bob"), change)
                .await
                .is_none()
        );
        assert!(login(&laptop).await.is_none());
    }
    // The same person can still join with a correct reply, and waits for approval.
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let link = issued["link"].as_str().unwrap();
    assert!(join(link, &bob, &laptop, Some("Bob")).await.is_some());
    assert!(login(&laptop).await.is_none());
    let people = post("people", &auth, json!({})).await.unwrap();
    assert_eq!(people["people"].as_array().unwrap().len(), 1);
}

/// The ledger still names the device, so a restart would not see an owner device.
#[tokio::test]
async fn a_device_of_a_removed_member_never_becomes_a_device_of_the_owner() {
    let _turn = crate::server::identity::alone().await;
    use serde_json::json;
    let (host, secret, gateway) = remote("site-device-member");
    let (alice, desktop) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    let phone = Key::new(Kind::Client, 80);
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&alice, &desktop, &alice)).unwrap();
    }
    restart(&host);
    let owner = login(&desktop).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, None)
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan": code}))
        .await
        .unwrap();
    let allow = json!({"request": shown["request"], "allow": true});
    post("invite/decide", &auth, allow).await.unwrap();
    let remove = |key: &Key| json!({"human": hex(key.id.as_bytes())});
    post("people/remove", &auth, remove(&bob)).await.unwrap();
    for round in 0..2 {
        if round == 1 {
            restart(&host);
        }
        let owner = login(&desktop).await.unwrap();
        let auth = [("authorization", owner.as_str())];
        let offer = post("device/offer", &auth, json!({})).await.unwrap();
        let begin = |device: &Key| json!({"secret": offer["secret"], "client": text(device.raw.clone()), "nonce": vec![9; 32]});
        assert!(
            post("device/begin", &[], begin(&laptop)).await.is_none(),
            "{round}"
        );
        // The refusal does not use up the code.
        assert!(post("device/begin", &[], begin(&phone)).await.is_some());
    }
}

/// A file without a synced folder can vanish, while the approval stays.
#[test]
fn saved_evidence_is_synced_again_after_a_failed_sync() {
    use crate::identity_files::{
        bootstrap::Evidence,
        write_failures::{Point, fail_next},
    };
    let (host, _, _) = remote("site-evidence");
    let store = Evidence::open(&host.root).unwrap();
    let key = Key::new(Kind::Client, 40);
    for _ in 0..2 {
        fail_next(Point::Sync);
        assert!(store.save(Kind::Client, &key.raw).is_err());
    }
    assert_eq!(store.save(Kind::Client, &key.raw).unwrap(), key.id);
}

/// The click on Share never opens a folder of Vis, a link or a project of a member.
#[tokio::test]
async fn a_project_is_shared_only_with_a_real_folder_outside_of_vis() {
    let _turn = crate::server::identity::alone().await;
    use crate::client_proof::site::projects::Projects;
    use crate::store::{backend::Backend, project_admin::ProjectAdmin};
    use serde_json::json;
    use vis_store::{NewProject, ProjectPatch};
    use vis_store_sqlite::{SqliteStore, ownership::session::provision};
    let (host, secret, gateway) = remote("site-folders");
    let (alice, phone) = (Key::new(Kind::Human, 7), Key::new(Kind::Client, 40));
    let (bob, laptop) = (Key::new(Kind::Human, 50), Key::new(Kind::Client, 60));
    {
        let mut site = Site::open(installed(&host), &host.root).unwrap();
        claim(&mut site, gateway, &secret, (&alice, &phone, &alice)).unwrap();
    }
    for name in ["council", "main"] {
        fs::DirBuilder::new()
            .mode(0o700)
            .create(host.home.join(name))
            .unwrap();
    }
    let path = host.home.join("main").to_str().unwrap().to_owned();
    let disk = std::env::temp_dir().join(format!("vis-share-places-{}", std::process::id()));
    let _ = fs::remove_dir_all(&disk);
    for name in ["real", "moved", "swapped", "target", "member"] {
        fs::create_dir_all(disk.join(name)).unwrap();
    }
    for name in ["real", "moved", "swapped", "target"] {
        fs::write(disk.join(name).join("note.md"), "note").unwrap();
    }
    let disk = disk.canonicalize().unwrap();
    std::os::unix::fs::symlink(disk.join("target"), disk.join("link")).unwrap();
    std::os::unix::fs::symlink(&disk, disk.join("via")).unwrap();
    let home = host.home.canonicalize().unwrap();
    let roots = [
        disk.join("real"),
        disk.join("moved"),
        disk.join("swapped"),
        disk.join("link"),
        disk.join("via/target"),
        disk.join("missing"),
        home.clone(),
        home.parent().unwrap().to_owned(),
        home.join("council"),
        host.root.canonicalize().unwrap(),
    ]
    .map(|root| root.to_str().unwrap().to_owned());
    let hers = disk.join("member").to_str().unwrap().to_owned();
    let cut = disk.join("cut").to_str().unwrap().to_owned();
    fs::create_dir(&cut).unwrap();
    let main = Backend::Sqlite(path.clone());
    let (store, admin, worker) = ProjectAdmin::fixture(main, host.home.clone(), gateway)
        .await
        .unwrap();
    let row = provision(&SqliteStore::open(Path::new(&path)).unwrap(), "bob").unwrap();
    let (ids, cut, foreign) = store
        .call(move |mut requests| {
            let db = requests.db();
            let project = |owner_id: Option<String>, root: String| {
                db.project_create(&NewProject {
                    owner_id,
                    name: root.clone(),
                    root: Some(root),
                    ..Default::default()
                })
                .map(|row| row.id)
            };
            let ids = roots.into_iter().map(|root| project(None, root));
            let ids = ids.collect::<vis_store::Result<Vec<_>>>()?;
            Ok((ids, project(None, cut)?, project(Some(row), hers)?))
        })
        .await
        .unwrap();
    restart(&host);
    let projects = Projects::start(store.clone(), admin).await.unwrap();
    serve(&host, projects);
    let owner = login(&phone).await.unwrap();
    let auth = [("authorization", owner.as_str())];
    let issued = post("invite", &auth, json!({})).await.unwrap();
    let code = join(issued["link"].as_str().unwrap(), &bob, &laptop, None)
        .await
        .unwrap();
    let shown = post("invite/scan", &auth, json!({"scan": code}))
        .await
        .unwrap();
    let allow = json!({"request": shown["request"], "allow": true});
    post("invite/decide", &auth, allow).await.unwrap();

    let to = |project: &str| json!({"human": hex(bob.id.as_bytes()), "project": project});
    // A closed connection does not stop a share halfway, so it can be repeated.
    let mut share = Box::pin(post("projects/share", &auth, to(&cut)));
    let is_done =
        std::future::poll_fn(|cx| std::task::Poll::Ready(share.as_mut().poll(cx).is_ready()));
    assert!(!is_done.await);
    drop(share);
    assert!(post("projects/share", &auth, to(&cut)).await.is_some());

    let mut shared = Vec::new();
    for id in ids.iter().chain([&foreign]) {
        shared.push(post("projects/share", &auth, to(id)).await.is_some());
    }
    let expected = [
        true, true, true, false, false, false, false, false, false, false, false,
    ];
    assert_eq!(shared, expected);
    for id in &ids[..3] {
        post("projects/allow-files", &auth, to(id)).await.unwrap();
    }

    let member = login(&laptop).await.unwrap();
    let bob_auth = [("authorization", member.as_str())];
    let reads = async |ids: &[String]| {
        let mut seen = Vec::new();
        for id in ids {
            let body = json!({"project": id, "path": "note.md"});
            let reply = post("projects/files/download", &bob_auth, body).await;
            seen.push(reply.is_some());
        }
        seen
    };
    assert_eq!(reads(&ids[..2]).await, [true, true]);
    // The store waits, so each request below stands in its queue.
    let hold = async || {
        let (free, wait) = std::sync::mpsc::channel::<()>();
        let (started, is_started) = tokio::sync::oneshot::channel();
        let store = store.clone();
        let held = tokio::spawn(async move {
            let work = store.call(move |_| {
                let _ = started.send(());
                let _ = wait.recv();
                Ok(())
            });
            work.await.unwrap();
        });
        is_started.await.unwrap();
        (free, held)
    };
    let pause = || tokio::time::sleep(std::time::Duration::from_millis(150));
    let note = |id: &str| json!({"project": id, "path": "note.md"});

    // One person has one file read in the queue, so others wait for one read at most.
    let (free, held) = hold().await;
    let order = std::cell::RefCell::new(Vec::new());
    let download = async || {
        let reply = post("projects/files/download", &bob_auth, note(&ids[0])).await;
        assert!(reply.is_some());
        order.borrow_mut().push("bob");
    };
    let other = async {
        pause().await;
        let work = store.call(|_| Ok(()));
        let release = async {
            pause().await;
            free.send(()).unwrap();
        };
        let (done, ()) = tokio::join!(
            async {
                work.await.unwrap();
                order.borrow_mut().push("other");
            },
            release
        );
        done
    };
    tokio::join!(download(), download(), download(), download(), other);
    held.await.unwrap();
    let place = order.borrow().iter().position(|who| *who == "other");
    assert!(place.unwrap() <= 1, "{order:?}");

    // Withdrawing files alone stops even a queued download, not the session share.
    let (free, held) = hold().await;
    let (reply, ()) = tokio::join!(
        post("projects/files/download", &bob_auth, note(&ids[0])),
        async {
            pause().await;
            post("projects/deny-files", &auth, to(&ids[0]))
                .await
                .unwrap();
            free.send(()).unwrap();
        }
    );
    held.await.unwrap();
    assert!(reply.is_none());
    assert_eq!(reads(&ids[..2]).await, [false, true]);
    post("projects/allow-files", &auth, to(&ids[0]))
        .await
        .unwrap();

    // A share that ends while the read waits gives no file.
    let (free, held) = hold().await;
    let (reply, ended, ()) = tokio::join!(
        post("projects/files/download", &bob_auth, note(&ids[0])),
        async {
            pause().await;
            post("projects/withdraw", &auth, to(&ids[0])).await
        },
        async {
            pause().await;
            pause().await;
            free.send(()).unwrap();
        }
    );
    held.await.unwrap();
    assert!(reply.is_none() && ended.is_some());
    post("projects/share", &auth, to(&ids[0])).await.unwrap();
    assert_eq!(reads(&ids[..1]).await, [false]);
    post("projects/allow-files", &auth, to(&ids[0]))
        .await
        .unwrap();
    assert_eq!(reads(&ids[..1]).await, [true]);

    // Another folder in the row, or a new folder with the old name, is not approved.
    let (moved, target) = (ids[1].clone(), disk.join("target"));
    store
        .call(move |mut requests| {
            requests.db().project_update(
                &moved,
                &ProjectPatch {
                    root: Some(target.to_str().unwrap().into()),
                    ..Default::default()
                },
            )
        })
        .await
        .unwrap();
    assert_eq!(reads(&ids[..3]).await, [true, false, true]);
    fs::rename(disk.join("swapped"), disk.join("old")).unwrap();
    fs::create_dir(disk.join("swapped")).unwrap();
    fs::write(disk.join("swapped/note.md"), "other").unwrap();
    // Also the share that is still active closes, and it gives the old folder no more.
    assert_eq!(reads(&ids[2..3]).await, [false]);
    let mut again = Vec::new();
    for id in &ids[..3] {
        post("projects/withdraw", &auth, to(id)).await.unwrap();
        again.push(post("projects/share", &auth, to(id)).await.is_some());
    }
    assert_eq!(again, [true, false, false]);
    post("projects/allow-files", &auth, to(&ids[0]))
        .await
        .unwrap();
    assert_eq!(reads(&ids[..1]).await, [true]);

    // The same for a person who is removed while the read waits.
    let (free, held) = hold().await;
    let (reply, ended, ()) = tokio::join!(
        post("projects/files/download", &bob_auth, note(&ids[0])),
        async {
            pause().await;
            let gone = json!({"human": hex(bob.id.as_bytes())});
            post("people/remove", &auth, gone).await
        },
        async {
            pause().await;
            pause().await;
            free.send(()).unwrap();
        }
    );
    held.await.unwrap();
    assert!(reply.is_none() && ended.is_some());
    assert_eq!(reads(&ids[..1]).await, [false]);
    drop(store);
    restart(&host);
    worker.join().unwrap();
    fs::remove_dir_all(&disk).unwrap();
}
