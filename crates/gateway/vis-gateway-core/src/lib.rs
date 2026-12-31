//! The transport-neutral Vis gateway. Hosts supply ports and forward requests.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

#[cfg(test)]
mod admission_tests;
pub mod agents;
pub mod coding;
mod contract_data;
pub mod council;
pub use routes::{
    VerifiedBlock, events,
    settings::{ResponseSettings, response_settings, session_setting},
};
pub mod automation;
pub mod devices;
pub mod extensions;
#[cfg(test)]
mod heap_tests;
pub mod history;
#[cfg_attr(
    not(test),
    expect(dead_code, reason = "the private picker gate has no live caller yet")
)]
mod host_authority;

/// One native gateway per process. Identity startup closes this door before
/// any login shell, provider cache or background task can run. Never reopen
/// it: even shutdown can leave blocking work in flight. Jailed session and
/// leaf launches use their own authority, not this legacy permission.
pub mod host_helpers {
    use std::{
        io,
        sync::atomic::{AtomicBool, Ordering},
    };

    static DISABLED: AtomicBool = AtomicBool::new(false);

    pub fn disable() {
        DISABLED.store(true, Ordering::Release);
    }

    pub fn require() -> io::Result<()> {
        if DISABLED.load(Ordering::Acquire) {
            return Err(io::Error::new(
                io::ErrorKind::PermissionDenied,
                "Host helpers are disabled on an identity gateway",
            ));
        }
        Ok(())
    }
}
#[doc(hidden)]
pub use host_authority::{DirectoryId, HostScope, IdentityChain, PathAction};
mod http;
mod leases;
pub mod mcp;
pub mod membership;
pub mod ports;
pub mod prompt;
pub mod prompt_audit;
mod protocol;
mod routes;
mod rules;
pub mod secrets;
pub mod services;
mod signal;
pub mod skills;
pub mod snapshot;
pub mod store;
pub mod tasks;
pub mod testing;
pub mod tool_output;
pub mod trace_run;
pub mod turns;
pub mod views;
pub mod voice_pcm;
pub mod voice_session;

pub use http::{
    ApiError, Body, Header, HeaderText, Headers, Peer, QueryText, Request, Response, byte_range,
};
// The generator uses the same gzip encoder as the gateway.
pub use protocol::Verdict;
pub use vis_contract::{
    Method, refs, relay,
    routes::{Param, Params, QueryKey},
};

use ports::{BoxFuture, Clock, Random, Readiness, Spawner};
use std::{
    collections::HashMap,
    fmt,
    sync::{Arc, LazyLock, OnceLock, atomic::AtomicBool},
};
use vis_codec::{etag::Sha256, lock::Lock};
use vis_contract::{
    Route,
    gateway::{
        GatewayState, GatewayStatus, KeepAwake, LoadedModels, ProtocolInfo, PublicHealth,
        PublicHealthStatus,
    },
    routes::{self as contract_routes, Audience, Security, match_path},
};

#[cfg(test)]
#[global_allocator]
static HEAP: vis_testkit::heap::Counting = vis_testkit::heap::Counting;

pub const DEFAULT_HOST: &str = "127.0.0.1";
pub const DEFAULT_PORT: u16 = 7890;

/// Whether the gateway binary carries a release tag.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BuildKind {
    Release,
    /// A build without a release tag. It serves developer tools such as the prompt audit.
    Dev,
}

pub struct Config {
    pub host: String,
    pub port: u16,
    pub db: Option<String>,
    pub token: String,
    pub force_token: bool,
    pub managed: bool,
    pub pid: Option<u32>,
    pub version: Option<String>,
    pub build: Option<String>,
    pub kind: BuildKind,
    pub machine_name: Option<String>,
    /// A host can supply addresses in discovery order.
    pub addresses: Vec<String>,
}

impl Default for Config {
    fn default() -> Self {
        Self {
            host: DEFAULT_HOST.into(),
            port: DEFAULT_PORT,
            db: None,
            token: String::new(),
            force_token: false,
            managed: false,
            pid: None,
            version: None,
            build: None,
            kind: BuildKind::Release,
            machine_name: None,
            addresses: Vec::new(),
        }
    }
}

impl fmt::Debug for Config {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Config")
            .field("host", &self.host)
            .field("port", &self.port)
            .field("managed", &self.managed)
            .finish_non_exhaustive()
    }
}

pub struct Ports {
    pub clock: Arc<dyn Clock>,
    pub random: Arc<dyn Random>,
    pub spawner: Arc<dyn Spawner>,
}

impl fmt::Debug for Ports {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("Ports { .. }")
    }
}

pub type Handler =
    for<'a> fn(&'a Gateway, &'a Request, Params<'a>) -> BoxFuture<'a, Result<Response, ApiError>>;

#[derive(Debug)]
pub struct Gateway {
    block_instance: Arc<()>,
    #[cfg(test)]
    verify_actor: Option<admission_tests::Verifier>,
    config: Config,
    ports: Ports,
    services: services::Services,
    id: String,
    started_at: u64,
    readiness: Lock<Readiness>,
    awake: Lock<KeepAwake>,
    leases: Lock<leases::Leases>,
    subscriptions: routes::events::Subscriptions,
    views: Arc<views::ViewRegistry>,
    settings_secret_key: OnceLock<[u8; 32]>,
    automation_rate: Lock<automation::Rate>,
    team: agents::Team,
    web: Lock<routes::web::Launches>,
    ticket_key: routes::tickets::Key,
    uploads: routes::transcripts::Uploads,
    member_uploads: routes::transcripts::Uploads,
    secrets: Lock<secrets::Secrets>,
    secrets_redact: AtomicBool,
}

// Single-user admission only. No transport or gateway secret identifies a person.
enum Admission {
    #[cfg(test)]
    Actor(admission_tests::Principal),
    Public,
    PendingContent,
    ExtensionRead,
    Voice,
    Host,
    Private,
    /// A person other than the owner of the gateway. The host checked the login.
    Member,
    Gateway {
        exact: bool,
    },
}

/// The routes that a member can use. Each one checks who owns what it touches.
/// Every other route is closed, also a new one.
const MEMBER_ROUTES: &[(Method, &str)] = &[
    (Method::Get, "/v1/attach"),
    (Method::Post, "/v1/attach/:stream_id"),
    (Method::Get, "/v1/projects"),
    (Method::Get, "/v1/spaces"),
    (Method::Post, "/v1/spaces"),
    (Method::Patch, "/v1/spaces/:gid"),
    (Method::Delete, "/v1/spaces/:gid"),
    (Method::Put, "/v1/sessions/:sid/spaces/:gid"),
    (Method::Delete, "/v1/sessions/:sid/spaces/:gid"),
    (Method::Get, "/v1/sessions"),
    (Method::Post, "/v1/sessions"),
    (Method::Get, "/v1/sessions/:sid"),
    (Method::Get, "/v1/sessions/:sid/transcript"),
    (Method::Get, "/v1/sessions/:sid/turns"),
    (Method::Post, "/v1/sessions/:sid/attachments"),
    (Method::Get, "/v1/capabilities"),
    (Method::Get, "/v1/sessions/:sid/turns/:tid/attachments/:aid"),
    (Method::Post, "/v1/sessions/:sid/turns"),
    (Method::Get, "/v1/sessions/:sid/turns/:tid"),
    (Method::Get, "/v1/sessions/:sid/turns/:tid/steps"),
    (Method::Post, "/v1/sessions/:sid/turns/:tid/cancel"),
    (Method::Post, "/v1/sessions/:sid/cancel-current"),
];

/// The operations of the contract at the path of a request, one for each method.
type Found = Option<&'static [Route]>;

/// Whether the route answers everybody, also without a credential.
fn is_open(request: &Request, found: Found) -> bool {
    let path = request.path.as_str();
    let method = Method::parse(&request.method);
    path.starts_with("/v1/hooks/")
        || path.starts_with("/docs/")
        || found.into_iter().flatten().any(|route| {
            route.path == path
                && (route.audience == Audience::Public
                    || (Some(route.method) == method && route.security == Security::Public))
        })
}

/// Whether the request carries the login of a person. Only the host can check it.
fn names_person(request: &Request) -> bool {
    request
        .headers
        .get(Header::Authorization)
        .and_then(|value| value.split_whitespace().next())
        .is_some_and(|scheme| scheme.eq_ignore_ascii_case("vis-identity"))
}

fn member_closed() -> ApiError {
    ApiError::new(
        403,
        "member/closed",
        "This part of the gateway is only for its owner.",
    )
}

/// Fail the test when the answer is not what the contract says about the route.
#[cfg(feature = "check-answers")]
fn check_answer(route: &Route, response: &Response) {
    // `cargo test` builds the program with this feature too, and a person can start that program.
    static IS_PROGRAM: std::sync::LazyLock<bool> = std::sync::LazyLock::new(|| {
        std::env::current_exe().is_ok_and(|path| path.file_stem().is_some_and(|name| name == "vis"))
    });
    if *IS_PROGRAM {
        return;
    }
    let is_json = response.headers.get(Header::ContentType) == Some("application/json")
        && response.headers.get(Header::ContentEncoding).is_none();
    if let Body::Bytes(answer) = &response.body
        && is_json
    {
        vis_testkit::assert_answer(route.method.as_str(), route.path, response.status, answer);
    }
}

fn unauthorized() -> ApiError {
    ApiError::new(401, "unauthorized", "missing or invalid bearer token")
}

impl Gateway {
    pub fn new(config: Config, ports: Ports, readiness: Readiness) -> Self {
        Self::with_services(config, ports, readiness, services::Services::default())
    }

    pub fn with_services(
        config: Config,
        ports: Ports,
        readiness: Readiness,
        services: services::Services,
    ) -> Self {
        let fallback = format!("{}:{}", config.host, config.port);
        let mut id =
            vis_codec::etag::sha256_hex(config.db.as_deref().unwrap_or(&fallback).as_bytes());
        id.truncate(16);
        let started_at = ports.clock.monotonic_ms();
        let ticket_key = routes::tickets::key(&config.token, ports.random.as_ref());
        Self {
            block_instance: Arc::new(()),
            #[cfg(test)]
            verify_actor: None,
            config,
            ports,
            services,
            id,
            started_at,
            readiness: Lock::new(readiness),
            awake: Lock::new(KeepAwake::Inactive),
            leases: Lock::default(),
            subscriptions: Default::default(),
            views: Arc::new(views::ViewRegistry::default()),
            settings_secret_key: OnceLock::new(),
            automation_rate: Lock::default(),
            team: agents::Team::default(),
            web: Lock::default(),
            ticket_key,
            uploads: Default::default(),
            member_uploads: routes::transcripts::Uploads::for_members(),
            secrets: Lock::default(),
            secrets_redact: AtomicBool::new(true),
        }
    }

    pub fn events(&self) -> &vis_events::Hub {
        self.services.events.hub()
    }

    pub(crate) fn settings_secret_key(&self) -> [u8; 32] {
        if let Some(key) = self.settings_secret_key.get() {
            return *key;
        }
        let mut key = [0; 32];
        if !self.ports.random.fill(&mut key) {
            return key;
        }
        *self.settings_secret_key.get_or_init(|| key)
    }

    pub fn ports(&self) -> &Ports {
        &self.ports
    }

    /// Stable identifier also returned by the health route.
    pub fn instance_id(&self) -> &str {
        &self.id
    }

    pub fn services(&self) -> &services::Services {
        &self.services
    }

    pub fn views(&self) -> &Arc<views::ViewRegistry> {
        &self.views
    }

    pub fn team(&self) -> &agents::Team {
        &self.team
    }

    pub fn has_named_lease(&self, request: &Request) -> bool {
        request.can_use_lease()
            && request.headers.get(Header::ClientId).is_some_and(|id| {
                self.leases
                    .lock()
                    .named(id, self.ports.clock.monotonic_ms())
            })
    }

    pub async fn release_lease_resources(&self, ids: Vec<String>) {
        if !ids.is_empty() {
            self.services.events.release_leases(&ids);
            self.subscriptions.release(&ids);
            self.views.release(self, &ids).await;
            self.services.client_extensions.release(&ids);
            self.services.store.release_leases(ids.clone()).await;
            self.services.sessions.release_leases(ids).await;
        }
    }

    pub fn set_readiness(&self, readiness: Readiness) {
        self.readiness.set(readiness);
    }

    pub fn requires_token(&self) -> bool {
        self.config.force_token || self.config.host != DEFAULT_HOST
    }

    fn ready(&self) -> bool {
        self.readiness.get() == Readiness::Ready
    }

    pub fn protocol(&self) -> ProtocolInfo {
        ProtocolInfo {
            build: self.config.build.clone(),
            min_client: contract_data::MIN_CLIENT,
            min_gateway: contract_data::MIN_GATEWAY,
            protocol: contract_data::PROTOCOL,
            version: self.config.version.clone().unwrap_or_default(),
            dev: self.config.kind == BuildKind::Dev,
        }
    }

    pub fn verdict<'a>(&'a self, request: &'a Request) -> Verdict<'a> {
        Verdict::new(request, self.config.version.as_deref())
    }

    /// Sweep expired leases. Return their ids so a host can release their resources.
    pub fn reap_leases(&self, alive: &dyn Fn(i64) -> bool) -> Vec<String> {
        self.leases
            .lock()
            .step(leases::Input::Reap {
                now: self.ports.clock.monotonic_ms(),
                alive,
            })
            .removed
    }

    /// A managed gateway stays up while a client or a live turn needs it.
    pub fn managed_idle(&self) -> bool {
        let leases = self.leases.lock();
        self.config.managed
            && self.ready()
            && leases.len() == 0
            && self.services.turns.running_count() == 0
            && !self.web.lock().is_used(self.ports.clock.wall_ms())
            && (leases.registrations != 0
                || self
                    .ports
                    .clock
                    .monotonic_ms()
                    .saturating_sub(self.started_at)
                    >= 30_000)
    }

    // The CLI and TUI send both forms of the same proof. Neither may override the other.
    fn gateway_proof(&self, request: &Request) -> Result<Option<bool>, ApiError> {
        let bearer = request.headers.get(Header::Authorization);
        let secret = request.headers.get(Header::GatewaySecret);
        // A proxy can join repeated fields before the HTTP adapter sees them.
        if [bearer, secret, request.headers.get(Header::ClientId)]
            .into_iter()
            .flatten()
            .any(|value| value.contains(','))
        {
            return Err(unauthorized());
        }
        let token = &self.config.token;
        let matches = |scheme: &str, value: &str| {
            let expected = Sha256::new().chain_update(scheme).chain_update(token);
            !token.is_empty() && digest_eq(expected, value.trim())
        };
        let auth = bearer.map(|s| matches("Bearer ", s));
        let key = secret.map(|s| matches("", s));
        if auth.is_some() && key.is_some() && (auth != Some(true) || key != Some(true)) {
            return Err(unauthorized());
        }
        Ok((auth == Some(true) || key == Some(true))
            .then(|| bearer.into_iter().chain(secret).all(|s| s == s.trim())))
    }

    /// Answers one request. Only the host knows how to send the bytes.
    pub async fn handle(&self, mut request: Request) -> Response {
        if request.method == "OPTIONS" {
            let mut response = Response::empty(204);
            cors(&request, &mut response);
            return response;
        }
        let found = contract_routes::find(&request.path);
        let coding = request
            .headers
            .get(Header::ContentEncoding)
            .unwrap_or_default()
            .trim()
            .to_ascii_lowercase();
        // Without this a gateway that asks for no token would take a person for its owner.
        // It comes first, so such a request uses up no ticket.
        let is_unchecked =
            names_person(&request) && request.member().is_none() && !request.is_owner_login();
        let mut response = match coding.as_str() {
            _ if is_unchecked && !is_open(&request, found) => unauthorized().response(),
            "" | "identity" => self.admit(&mut request, found).await,
            "gzip" => {
                request.use_gzip();
                self.admit(&mut request, found).await
            }
            other => ApiError::new(
                415,
                "unsupported-content-encoding",
                format!(
                    "The gateway reads a request body as gzip or without a coding, not as {other}."
                ),
            )
            .closing()
            .response(),
        };
        response.headers.insert(Header::AcceptEncoding, "gzip");
        cors(&request, &mut response);
        coding::compress(&request, &mut response);
        if Method::parse(&request.method).is_some() {
            let vary = match response.headers.get(Header::Vary) {
                None | Some("Origin") => Some("Accept-Encoding, Origin".into()),
                Some(vary) => (!vary
                    .split(',')
                    .any(|v| v.trim().eq_ignore_ascii_case(Header::AcceptEncoding.name())))
                .then(|| HeaderText::from(format!("Accept-Encoding, {vary}"))),
            };
            if let Some(vary) = vary {
                response.headers.insert(Header::Vary, vary);
            }
        }
        response
    }

    fn protected_admission(
        &self,
        request: &Request,
        proof: Option<bool>,
    ) -> Result<Admission, ApiError> {
        #[cfg(test)]
        if let Some(verify) = self.verify_actor {
            return verify(request).map(Admission::Actor);
        }
        if request.is_owner_login() {
            // The rights of the owner without the token, which such a login never gives.
            return match proof {
                None => Ok(Admission::Private),
                Some(_) => Err(unauthorized()),
            };
        }
        if let Some(exact) = proof {
            Ok(Admission::Gateway { exact })
        } else if request.is_owned_stdio() {
            Ok(Admission::Host)
        } else if !self.requires_token() {
            Ok(Admission::Private)
        } else {
            Err(unauthorized())
        }
    }

    async fn admit(&self, request: &mut Request, found: Found) -> Response {
        let path = request.path.as_str();
        let method = Method::parse(&request.method);
        let hook = path.starts_with("/v1/hooks/");
        let media = routes::voice::upgrade(request);
        let content_ticket = routes::tickets::presented(request);
        if !(hook
            || path.starts_with("/docs")
            || media.is_some()
            || content_ticket
            || found
                .into_iter()
                .flatten()
                .any(|r| r.path == path && r.protocol_exempt))
        {
            let verdict = self.verdict(request);
            if !verdict.compatible() {
                return verdict.refusal(self.protocol());
            }
        }
        let proof = match self.gateway_proof(request) {
            Ok(proof) => proof,
            Err(error) => return error.response(),
        };
        let open = is_open(request, found);
        let admission = if let Some(owner) = request.member() {
            // First, so no ticket and no open route changes what a member can do.
            if proof.is_some() || owner.is_empty() || owner == "local" {
                return unauthorized().response();
            }
            Admission::Member
        } else if let Some(params) = media {
            if !routes::voice::claim(self, request, params).await {
                return routes::voice::invalid_ticket().response();
            }
            Admission::Voice
        } else if content_ticket {
            // The route still has to verify the signature, path and expiry.
            Admission::PendingContent
        } else if open {
            Admission::Public
        } else {
            match self.protected_admission(request, proof) {
                Ok(admission) => admission,
                Err(error) => return error.response(),
            }
        };
        request.admission = Some(admission);
        let lost = request
            .headers
            .get(Header::ClientId)
            .filter(|id| request.can_use_lease() && !id.is_empty())
            .filter(|id| {
                self.leases
                    .lock()
                    .step(leases::Input::Touch {
                        id,
                        now: self.ports.clock.monotonic_ms(),
                    })
                    .unknown
            });
        let early = matches!(
            (method, path),
            (
                Some(Method::Get),
                "/healthz" | "/readyz" | "/v1/admin/status"
            ) | (Some(Method::Post), "/v1/clients" | "/v1/admin/stop")
        ) || (method == Some(Method::Delete) && path.starts_with("/v1/clients/"));
        let mut response = if self.ready() || early {
            self.route(request, method, found)
                .await
                .unwrap_or_else(|e| e.response())
        } else {
            ApiError::new(503, "store-starting", "The gateway store is starting.").response()
        };
        if let Some(error) = request.coding_refusal() {
            return error.response();
        }
        if let Some(id) = lost {
            response.headers.insert(Header::LeaseUnknown, id.to_owned());
        }
        response
    }

    async fn route(
        &self,
        request: &Request,
        method: Option<Method>,
        found: Found,
    ) -> Result<Response, ApiError> {
        let path = request.path.as_str();
        let row = found.and_then(<[Route]>::first);
        if let Some((pattern, params)) =
            row.and_then(|row| Some((row.path, match_path(row.path, path)?)))
        {
            if matches!(request.admission, Some(Admission::Member))
                && !MEMBER_ROUTES
                    .iter()
                    .any(|(open, path)| Some(*open) == method && *path == pattern)
                && !(matches!(
                    (method, pattern),
                    (Some(Method::Get), "/v1/models")
                        | (Some(Method::Patch), "/v1/sessions/:sid/model")
                ) && request.may_choose_model().await)
            {
                return Err(member_closed());
            }
            if let Some(owner) = request.member()
                && params.get(Param::Sid).is_some()
            {
                routes::sessions::check_owner(self, params, owner).await?;
            }
            let route = found
                .into_iter()
                .flatten()
                .find(|r| Some(r.method) == method)
                .ok_or_else(|| ApiError::new(405, "method-not-allowed", "method not allowed"))?;
            let handler = handler_for(route)
                .ok_or_else(|| ApiError::new(501, "not-implemented", "route is not implemented"))?;
            let answer = handler(self, request, params).await;
            #[cfg(feature = "check-answers")]
            match &answer {
                Ok(response) => check_answer(route, response),
                Err(error) => check_answer(route, &error.response()),
            }
            answer
        } else {
            let stripped = path.trim_end_matches('/');
            if stripped.len() < path.len() && contract_routes::find(stripped).is_some() {
                let mut response = Response::empty(if method == Some(Method::Get) {
                    301
                } else {
                    308
                });
                let mut location = format!("/{}", stripped.trim_start_matches('/'));
                if let Some(query) = &request.raw_query {
                    location.push('?');
                    location.push_str(query);
                }
                response.headers.insert(Header::Location, location);
                return Ok(response);
            }
            Err(ApiError::new(404, "not-found", "no such route"))
        }
    }

    pub fn set_awake_status(&self, status: KeepAwake) {
        self.awake.set(status);
    }

    /// Whether the request may read what only the owner of the gateway reads. An open route asks,
    /// because `admit` checks only the others.
    fn is_owner(&self, request: &Request) -> Result<bool, ApiError> {
        let proof = self.gateway_proof(request)?;
        let is_person =
            request.member().is_some() || (names_person(request) && !request.is_owner_login());
        Ok(!is_person && self.protected_admission(request, proof).is_ok())
    }

    async fn machine_name(&self) -> Option<String> {
        let service = &self.services.configuration;
        let mut paths = service.paths.clone();
        paths.root = None;
        let config = vis_config::Config::read(
            service.files.clone(),
            paths,
            vis_config::ConfigSources::default(),
        );
        let config = config.await.ok();
        config
            .and_then(|config| vis_config::settings::effective_machine_name(&config))
            .or_else(|| self.config.machine_name.clone())
    }

    /// What anyone can read who reaches the address.
    async fn public_health(&self) -> PublicHealth {
        PublicHealth {
            status: PublicHealthStatus::Ok,
            id: self.id.clone(),
            protocol: self.protocol(),
            machine_name: self.machine_name().await,
            require_token: self.requires_token(),
            secret_match: false,
        }
    }

    async fn status(&self) -> GatewayStatus {
        let machine_name = self.machine_name().await;
        let (sse, _) = self.services.events.hub().activity_counts();
        let running_turns = self.services.turns.status_running_count();
        let leases = self.leases.lock();
        let inference = self.services.inference.as_ref();
        let count = |n: usize| u64::try_from(n).unwrap_or(u64::MAX);
        GatewayStatus {
            status: GatewayState::Running,
            id: self.id.clone(),
            protocol: self.protocol(),
            pid: self.config.pid.map(u64::from),
            host: self.config.host.clone(),
            port: self.config.port.into(),
            db: self.config.db.clone(),
            require_token: self.requires_token(),
            managed: self.config.managed,
            clients: count(leases.len().saturating_add(sse)),
            client_leases: count(leases.len()),
            sse_clients: count(sse),
            client_registrations_total: leases.registrations,
            client_releases_total: leases.releases,
            client_replacements_total: leases.replacements,
            client_leases_reaped_total: leases.reaped,
            keep_awake: self.awake.get(),
            running_turns: count(running_turns),
            speech_models: inference
                .and_then(|port| port.speech_models())
                .unwrap_or_else(|| LoadedModels {
                    models: Vec::new(),
                    bytes: 0,
                    limit_bytes: 1 << 32,
                }),
            machine_name,
            secret_match: None,
        }
    }
}

/// Looks up the implemented handler for a contract operation.
pub fn handler_for(route: &Route) -> Option<Handler> {
    static HANDLERS: LazyLock<HashMap<(Method, &str), Handler>> = LazyLock::new(|| {
        let areas = routes::AREAS.iter().copied().flatten();
        areas
            .map(|(method, path, handler)| ((*method, *path), *handler))
            .collect()
    });
    HANDLERS.get(&(route.method, route.path)).copied()
}

fn secret_eq(expected: &str, supplied: &str) -> bool {
    digest_eq(Sha256::new().chain_update(expected), supplied)
}

/// Hash both inputs before comparison so work does not depend on a matching prefix.
fn digest_eq(expected: Sha256, supplied: &str) -> bool {
    let left = expected.finalize();
    let right = Sha256::digest(supplied);
    std::hint::black_box(
        left.iter()
            .zip(right)
            .fold(0, |diff, (a, b)| diff | (a ^ b)),
    ) == 0
}

fn cors(request: &Request, response: &mut Response) {
    let headers = &mut response.headers;
    headers.insert(
        Header::AllowMethods,
        "GET, POST, PUT, PATCH, DELETE, OPTIONS",
    );
    let asked = request.headers.get(Header::RequestHeaders);
    headers.insert(
        Header::AllowHeaders,
        asked.map_or(
            HeaderText::Borrowed("Authorization, Content-Type, X-Vis-Gateway-Secret"),
            |names| names.to_owned().into(),
        ),
    );
    headers.insert(Header::ExposeHeaders, "ETag, Accept-Encoding");
    headers.insert(Header::MaxAge, "600");
    let origin = request.headers.get(Header::Origin);
    headers.insert(
        Header::AllowOrigin,
        origin.map_or(HeaderText::Borrowed("*"), |origin| origin.to_owned().into()),
    );
    if origin.is_some() {
        headers.insert(Header::AllowCredentials, "true");
    }
    let vary = headers
        .get(Header::Vary)
        .map_or(HeaderText::Borrowed("Origin"), |value| {
            format!("{value}, Origin").into()
        });
    headers.insert(Header::Vary, vary);
}
