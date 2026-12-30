mod input;
mod preflight;
mod prompt_cache;
#[cfg(any(test, feature = "websocket"))]
mod socket;
pub(crate) mod thread;
mod traffic;
mod vision;
mod warm;

use crate::{
    Account, Configured, CredentialError, Credentials, Definition, Resolved,
    transport::{Body, before},
};
use input::Refusal;
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    future::{Future, poll_fn},
    pin::Pin,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    task::{Context, Poll},
};
pub use traffic::Measurement;
use traffic::{Caption, FailedCaption, Measured};
use vis_codec::lock::Lock;
use vis_contract::{
    config::NetworkTimeouts,
    failure::Category,
    foreign,
    provider::{AuthState, AuthStatus, Pricing},
    routing::{RoutingEvent, RoutingKind, RoutingReason},
    sessions::ModelPref,
    turns::TurnFeatures,
};
use vis_engine::{
    cache::Checkpoint,
    driver::{CallRequest, InputObserver, Provider, ProviderFrame, ProviderStream, Retry, Run},
    provider_failure::{Failure, Recovery},
};
use vis_llm_providers::{
    canonical::{
        CacheTtl, CanonicalRequest, Code, Content, ExactInputCount, FailureCode, FinalResponse,
        FinishReason, Route, StreamEvent, StreamFailure, TerminalKind,
    },
    catalog::{self, Catalog, Modality, Model},
    codec::{ProviderFacts, StreamCodec, chat, cloud_code, gemini, messages, responses},
    context::{self, ContextOverflow},
    error::{Classification, Evidence, FailureKind, Repair, classify, request_repair},
    limits::{RateWindow, rate_windows},
    ports::{BoxFuture, ClockPort, Header, Headers, HttpPort, HttpRequest, TimerPort},
    presets::{ApiStyle, CodexTier, preset, prompt_cache_ttl},
    reasoning::{self, Effort},
    router::{self, Accounts, Admission, Health, Listed, Pick, ProbeCache, ProbeKey, RoutePolicy},
    sse::{Event, Reader},
};

/// The error type of a chosen model that no turn can run, as providers name it.
const BACKOFF: [u64; 6] = [1000, 2000, 4000, 8000, 15000, 15000];
/// Waits for a new credential to reach the whole provider.
const AUTH_DELAYS: [u64; 4] = [0, 2400, 3600, 4800];
const TRANSIENT_BUDGET: u64 = 180_000;
/// Retries of a stream that broke or went silent, as in Pi.
const STREAM_RETRIES: usize = 3;

#[cfg(test)]
mod retry_tests {
    use super::*;

    #[test]
    fn retry_after_replaces_the_ladder_delay_only_when_it_fits() {
        let policy =
            RetryPolicy::default().overlay(foreign::view(serde_json::json!({"rate_limit":{
                "same_provider_delays_ms":[1000], "fallback_after_ms":2100,
                "is_fallback_provider":false
            }})));
        assert!(!policy.fallback_on_rate_limit);
        for (index, elapsed, header, expected) in [
            (0, 0, Some(100), Some(100)),
            (0, 0, Some(0), Some(0)),
            (0, 100, Some(2000), Some(2000)),
            (0, 101, Some(2000), None),
            (0, 2000, None, Some(100)),
            (0, 2100, None, None),
            (1, 0, Some(100), None),
        ] {
            assert_eq!(
                policy.delay(&policy.delays_ms, index, elapsed, header),
                expected,
                "retry {index}, elapsed {elapsed}, header {header:?}"
            );
        }
        let policy = policy.overlay(foreign::view(
            serde_json::json!({"rate_limit":{"is_respect_retry_after":false}}),
        ));
        assert_eq!(
            policy.delay(&policy.delays_ms, 0, 0, Some(3000)),
            Some(1000)
        );
    }
}

#[derive(Clone, Debug)]
pub struct RetryPolicy {
    pub delays_ms: Vec<u64>,
    pub budget_ms: u64,
    pub respect_retry_after: bool,
    pub fallback_on_rate_limit: bool,
    /// The circuit breaker options of the `router:` block.
    pub breaker: router::Breaker,
    /// `router.transient_status_codes`: the HTTP statuses that may try again or
    /// another provider. `None` keeps the built-in classification.
    pub transient_status_codes: Option<Vec<u16>>,
    /// `router.budget`: spend limits of this gateway process, as in Vis.
    pub max_tokens: Option<u64>,
    pub max_cost: Option<f64>,
    /// `router.tokens.pricing`: rates per model name that replace the catalog rates.
    /// `None` for rates without a price: such a model costs nothing.
    pub pricing: BTreeMap<String, Option<Pricing>>,
}

impl Default for RetryPolicy {
    fn default() -> Self {
        Self {
            delays_ms: BACKOFF.into(),
            budget_ms: TRANSIENT_BUDGET,
            respect_retry_after: true,
            fallback_on_rate_limit: true,
            breaker: router::Breaker::default(),
            transient_status_codes: None,
            max_tokens: None,
            max_cost: None,
            pricing: BTreeMap::new(),
        }
    }
}

impl RetryPolicy {
    /// Apply the `router:` block of the configuration. Absent keys keep their defaults.
    #[must_use]
    pub fn overlay(mut self, router: router::RouterOptions) -> Self {
        self.breaker = self.breaker.overlay(&router);
        let limit = router.rate_limit;
        self.delays_ms = limit.same_provider_delays_ms.unwrap_or(self.delays_ms);
        self.budget_ms = limit.fallback_after_ms.unwrap_or(self.budget_ms);
        if let Some(respect) = limit.is_respect_retry_after {
            self.respect_retry_after = respect;
        }
        if let Some(fallback) = limit.is_fallback_provider {
            self.fallback_on_rate_limit = fallback;
        }
        if let Some(codes) = router.transient_status_codes {
            let codes = codes.into_iter();
            self.transient_status_codes = Some(codes.filter_map(|n| n.try_into().ok()).collect());
        }
        self.pricing = router.tokens.pricing;
        self.max_tokens = router.budget.max_tokens;
        self.max_cost = router.budget.max_cost;
        self
    }

    /// The verdict of `router.transient_status_codes` on a failure with an HTTP
    /// status other than a rate limit. `None` when the option is absent.
    fn configured_transient(&self, class: &Classification) -> Option<bool> {
        let codes = self.transient_status_codes.as_ref()?;
        let status = class.status?;
        (class.category != Category::RateLimited).then(|| codes.contains(&status))
    }

    /// A failure that counts toward the circuit breaker of its provider.
    fn transient(&self, class: &Classification) -> bool {
        self.configured_transient(class).unwrap_or(matches!(
            class.category,
            Category::TransportDrop
                | Category::ConnectTimeout
                | Category::UpstreamTimeout
                | Category::GatewayUnavailable
                | Category::StreamInterrupted
        ))
    }

    /// The rates that `model` costs.
    fn rates<'a>(&'a self, model: &'a Model) -> Option<&'a Pricing> {
        let configured = self.pricing.get(&model.name);
        configured.map_or(model.pricing.as_ref(), Option::as_ref)
    }

    fn delay(
        &self,
        ladder: &[u64],
        index: usize,
        elapsed: u64,
        retry_after: Option<u64>,
    ) -> Option<u64> {
        let configured = *ladder.get(index)?;
        let remain = self.budget_ms.saturating_sub(elapsed);
        if remain == 0 {
            return None;
        }
        if self.respect_retry_after
            && let Some(delay) = retry_after
        {
            (delay <= remain).then_some(delay)
        } else {
            Some(configured.min(remain))
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Timeouts {
    /// The limit of a whole attempt, 0 for none: a reply that makes progress may take long.
    pub wall: u64,
    pub headers: u64,
    pub first_byte: u64,
    pub idle: u64,
    pub semantic: u64,
}

impl Default for Timeouts {
    fn default() -> Self {
        Self {
            wall: 0,
            headers: 200_000,
            first_byte: 120_000,
            idle: 300_000,
            semantic: 240_000,
        }
    }
}

impl Timeouts {
    /// Apply only the timeout keys in a validated provider or router network entry.
    #[must_use]
    pub fn overlay(self, network: &NetworkTimeouts) -> Self {
        Self {
            wall: network.timeout_ms.unwrap_or(self.wall),
            headers: network.ttft_timeout_ms.unwrap_or(self.headers),
            first_byte: network.first_byte_timeout_ms.unwrap_or(self.first_byte),
            idle: network.idle_timeout_ms.unwrap_or(self.idle),
            semantic: network.semantic_timeout_ms.unwrap_or(self.semantic),
        }
    }
}

/// Counters of the provider traffic, for the host.
pub trait Observer: Send + Sync {
    /// Enable aggregate payload counters. Detailed mode also measures JSON fields.
    fn traffic_detail(&self) -> Option<bool> {
        None
    }
    fn traffic(&self, _run: &Run, _iteration: u64, _data: Measurement<'_>) {}
}
impl Observer for () {}

#[derive(Clone)]
pub struct ModelDriver(Arc<Driver>, Option<Arc<warm::Binding>>, CredentialMode);

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum CredentialMode {
    Standard,
    ModelOnly,
}

impl core::fmt::Debug for ModelDriver {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.debug_struct("ModelDriver").finish_non_exhaustive()
    }
}

struct Driver {
    /// Each request reads it. A change puts another one in its place.
    config: Lock<Arc<Configured>>,
    live: Lock<BTreeMap<String, Vec<Model>>>,
    /// Provider rows without accounts. Every change of `config` or `live` clears them.
    rows: Lock<Option<Vec<router::Provider>>>,
    health: Arc<Lock<Health>>,
    /// The health of this driver's project providers: one map per project, shared by
    /// every scoped driver of that project (rule 6).
    project_health: Option<(BTreeSet<String>, Arc<Lock<Health>>)>,
    /// The health maps of all projects, keyed by project. Shared with the scoped drivers.
    projects: Arc<Lock<BTreeMap<String, Arc<Lock<Health>>>>>,
    probes: Lock<ProbeCache>,
    windows: Lock<BTreeMap<String, BTreeMap<&'static str, RateWindow>>>,
    descriptions: Arc<vision::Descriptions>,
    catalog: Catalog,
    http: Arc<dyn HttpPort>,
    clock: Arc<dyn ClockPort>,
    timer: Arc<dyn TimerPort>,
    credentials: Arc<dyn Credentials>,
    #[cfg(any(test, feature = "websocket"))]
    socket: Option<Arc<dyn vis_llm_providers::ports::WebSocketPort>>,
    #[cfg(any(test, feature = "websocket"))]
    sockets: Lock<socket::Pool>,
    prefixes: Lock<traffic::Prefixes>,
    threads: thread::Pool,
    observer: Arc<dyn Observer>,
    timeouts: Timeouts,
    retry: RetryPolicy,
    /// Tokens and cost of the accepted responses of this process, for `router.budget`.
    /// Shared with the project-scoped drivers, so the budget covers the process.
    spend: Arc<Lock<(u64, f64)>>,
    /// Input tokens per byte-estimate unit of each route, learned from usage.
    /// Shared with the project-scoped drivers, like `spend`.
    calibration: Arc<Learned>,
}

/// Keeps the learned token factors, so that a restart has them.
pub trait CalibrationStore: Send + Sync {
    /// Take changed factors. A model step calls this, so it must not wait for the disk.
    fn changed(&self, table: &vis_engine::request_health::Calibration);
    /// Write what is still only in memory. This waits for the disk.
    fn save(&self);
}

/// The learned token factors and where a change goes.
#[derive(Default)]
struct Learned {
    measurements: Lock<preflight::Measurements>,
    table: Lock<vis_engine::request_health::Calibration>,
    store: Option<Arc<dyn CalibrationStore>>,
}

impl Driver {
    /// Take one usage sample. The next prediction uses it.
    fn learn(&self, route: &str, request: &CanonicalRequest, estimate: u64, input: u64) {
        let learned = &self.calibration;
        let mut table = learned.table.lock();
        // Tell the store under the lock, so that it gets the newest factors last.
        if table.observe(route, request, estimate, input)
            && let Some(store) = &learned.store
        {
            store.changed(&table);
        }
    }
}

/// The options of a driver that is not shared yet. Only `ModelDriverBuilder::build` makes a
/// `ModelDriver`, and only a `ModelDriver` can be cloned into the services. Thus each option is set
/// before the first clone. Before this type, an option set after a clone stopped the gateway.
///
/// ```
/// fn shared(driver: vis_llm::ModelDriverBuilder) -> vis_llm::ModelDriver {
///     driver.with_retry_policy(vis_llm::RetryPolicy::default()).build()
/// }
/// ```
///
/// An option on a shared driver does not compile:
///
/// ```compile_fail,E0599
/// fn late(driver: vis_llm::ModelDriverBuilder) -> vis_llm::ModelDriver {
///     let shared = driver.build();
///     let _service = shared.clone();
///     shared.with_retry_policy(vis_llm::RetryPolicy::default())
/// }
/// ```
pub struct ModelDriverBuilder(Driver);

impl core::fmt::Debug for ModelDriverBuilder {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.debug_struct("ModelDriverBuilder")
            .finish_non_exhaustive()
    }
}

impl ModelDriverBuilder {
    /// Set the retry notices and the timeouts.
    pub fn with_policy(mut self, observer: Arc<dyn Observer>, timeouts: Timeouts) -> Self {
        self.0.observer = observer;
        self.0.timeouts = timeouts;
        self
    }

    pub fn with_retry_policy(mut self, policy: RetryPolicy) -> Self {
        self.0.health = Arc::new(Lock::new(Health::new(policy.breaker)));
        self.0.retry = policy;
        self
    }

    /// Install a native thread store.
    pub fn with_thread_cursors(mut self, store: Arc<dyn thread::ThreadCursors>) -> Self {
        self.0.threads = thread::Pool::persistent(store, self.0.clock.clone());
        self
    }

    /// Start from saved token factors and give each change to `store`.
    pub fn with_calibration(
        mut self,
        saved: vis_engine::request_health::Calibration,
        store: Arc<dyn CalibrationStore>,
    ) -> Self {
        self.0.calibration = Arc::new(Learned {
            measurements: Lock::default(),
            table: Lock::new(saved),
            store: Some(store),
        });
        self
    }

    /// Only a host that can set the provider headers may use WebSockets.
    #[cfg(any(test, feature = "websocket"))]
    pub fn with_websocket(
        mut self,
        socket: Arc<dyn vis_llm_providers::ports::WebSocketPort>,
    ) -> Self {
        self.0.socket = Some(socket);
        self
    }

    /// Share the driver. After this step the options cannot change.
    pub fn build(self) -> ModelDriver {
        ModelDriver(Arc::new(self.0), None, CredentialMode::Standard)
    }
}

impl ModelDriver {
    /// Start a driver. Set its options on the builder, then call `build`.
    pub fn builder(
        config: Configured,
        http: Arc<dyn HttpPort>,
        clock: Arc<dyn ClockPort>,
        timer: Arc<dyn TimerPort>,
        credentials: Arc<dyn Credentials>,
    ) -> ModelDriverBuilder {
        ModelDriverBuilder(Driver {
            config: Lock::new(Arc::new(config.without_duplicate_ids())),
            live: Lock::default(),
            rows: Lock::default(),
            health: Arc::default(),
            project_health: None,
            projects: Arc::default(),
            probes: Lock::default(),
            windows: Lock::default(),
            catalog: Catalog::default(),
            http,
            clock,
            timer,
            credentials,
            #[cfg(any(test, feature = "websocket"))]
            socket: None,
            #[cfg(any(test, feature = "websocket"))]
            sockets: Lock::default(),
            prefixes: Lock::default(),
            threads: thread::Pool::default(),
            observer: Arc::new(()),
            timeouts: Timeouts::default(),
            retry: RetryPolicy::default(),
            spend: Arc::new(Lock::new((0, 0.0))),
            descriptions: Arc::default(),
            calibration: Arc::default(),
        })
    }

    /// Reuse native inference and stored credentials without owner callbacks or cache warming.
    pub fn model_only(&self) -> Self {
        Self(self.0.clone(), None, CredentialMode::ModelOnly)
    }

    /// Overlay reviewed providers without sharing their health or credential state with the
    /// machine fleet. Their health belongs to `key`, the project: every scoped driver of that
    /// project sees it, and so does route choice through `project_blocked`.
    pub fn scoped(
        &self,
        key: &str,
        definitions: Vec<Definition>,
        project: Arc<dyn Credentials>,
    ) -> Self {
        let ids = definitions
            .iter()
            .map(|def| def.id.clone())
            .collect::<BTreeSet<_>>();
        let mut config = Arc::unwrap_or_clone(self.config());
        config.providers.retain(|def| !ids.contains(&def.id));
        config.providers.extend(definitions);
        let credentials = Arc::new(ScopedCredentials {
            ids: ids.clone(),
            project,
            machine: self.0.credentials.clone(),
        });
        let mut driver = Self::builder(
            config,
            self.0.http.clone(),
            self.0.clock.clone(),
            self.0.timer.clone(),
            credentials,
        )
        .with_policy(self.0.observer.clone(), self.0.timeouts)
        .with_retry_policy(self.0.retry.clone());
        #[cfg(any(test, feature = "websocket"))]
        if let Some(socket) = &self.0.socket {
            driver = driver.with_websocket(socket.clone());
        }
        if let Some(store) = self.0.threads.store() {
            driver = driver.with_thread_cursors(store);
        }
        driver.0.health = self.0.health.clone();
        let health = self
            .0
            .projects
            .lock()
            .entry(key.into())
            .or_insert_with(|| Arc::new(Lock::new(Health::new(self.0.retry.breaker))))
            .clone();
        driver.0.project_health = Some((ids, health));
        driver.0.projects = self.0.projects.clone();
        driver.0.descriptions = self.0.descriptions.clone();
        driver.0.spend = self.0.spend.clone();
        driver.0.calibration = self.0.calibration.clone();
        driver.build()
    }

    /// Write the learned token factors that are still only in memory. The host calls this
    /// when it stops.
    pub fn save_calibration(&self) {
        if let Some(store) = &self.0.calibration.store {
            store.save();
        }
    }

    pub fn config(&self) -> Arc<Configured> {
        Arc::clone(&self.0.config.lock())
    }
    pub fn configure(&self, config: Configured) {
        self.0
            .config
            .replace(Arc::new(config.without_duplicate_ids()));
        self.0.rows.replace(None);
    }
    /// The health map of a health key: the project's own for its providers.
    fn health(&self, key: &str) -> &Lock<Health> {
        if let Some((ids, health)) = &self.0.project_health
            && ids.contains(router::key_provider(key))
        {
            return health;
        }
        &self.0.health
    }

    fn auth_rejected(&self, provider: &str) -> bool {
        self.0
            .probes
            .lock()
            .cached(provider)
            .is_some_and(|status| status.auth_state == AuthState::Rejected)
    }

    #[cfg(feature = "native")]
    pub(crate) fn report_quota(&self, id: &str, until: u64) {
        // A usage report reads the primary account's sign-in.
        let key = self.health_key(id, None);
        self.health(&key)
            .lock()
            .report_quota(&key, until, self.now());
    }

    /// The project providers of `project` that cannot take a turn now (rule 6).
    pub fn project_blocked(&self, project: &str) -> Vec<String> {
        let Some(health) = self.0.projects.lock().get(project).cloned() else {
            return Vec::new();
        };
        let mut blocked: Vec<String> = health
            .lock()
            .blocked(self.now())
            .iter()
            .filter(|key| !key.contains('#'))
            .map(|key| router::key_provider(key).to_owned())
            .collect();
        blocked.dedup();
        blocked
    }

    /// The account id of a route: the named account, else the provider's primary.
    /// None when the credentials list no accounts, as for project credentials.
    pub(crate) fn account_id(&self, provider: &str, account: Option<&str>) -> Option<String> {
        account.map(Into::into).or_else(|| {
            self.0
                .credentials
                .accounts(provider)
                .into_iter()
                .find(|a| a.is_primary)
                .map(|a| a.id)
        })
    }

    /// Health and quota key of a route. It names the account id, so a new account
    /// order cannot move one account's state to another.
    fn health_key(&self, provider: &str, account: Option<&str>) -> String {
        router::account_key(provider, self.account_id(provider, account).as_deref())
    }

    /// Return the current verdict without claiming a half-open provider.
    /// A provider is available while any of its accounts is.
    pub fn route_available(&self, provider: &str) -> bool {
        // Each list of the accounts reads their files, so read it once.
        let accounts = self.0.credentials.accounts(provider);
        let primary = accounts.iter().find(|a| a.is_primary);
        self.key_available(provider, primary.map(|a| a.id.as_str()), true)
            || accounts
                .iter()
                .filter(|a| !a.is_primary)
                .any(|a| self.key_available(provider, Some(&a.id), false))
    }

    pub fn account_available(&self, provider: &str, account: Option<&str>) -> bool {
        let id = self.account_id(provider, account);
        self.key_available(provider, id.as_deref(), account.is_none())
    }

    fn key_available(&self, provider: &str, id: Option<&str>, is_primary: bool) -> bool {
        let key = router::account_key(provider, id);
        // The sign-in probe checks the primary account only.
        !(is_primary && self.auth_rejected(provider))
            && matches!(
                self.health(&key).lock().admission(&key, self.now(), true),
                Admission::Ready | Admission::Trial
            )
    }

    /// Whether only the model of `pick` is held: its account is open, the model is not.
    fn model_blocked(&self, pick: &Pick<&str>) -> bool {
        let key = self.health_key(pick.provider, pick.account);
        let health = self.health(&key).lock();
        let now = self.now();
        let open = |key: &str, auth| {
            matches!(
                health.admission(key, now, auth),
                Admission::Ready | Admission::Trial
            )
        };
        open(&key, true) && !open(&router::model_key(&key, pick.model), false)
    }

    /// Fallback account ids of `provider`, in order. The primary is not listed.
    fn fallback_accounts(&self, provider: &str) -> Vec<String> {
        self.0
            .credentials
            .accounts(provider)
            .into_iter()
            .filter(|a| !a.is_primary)
            .map(|a| a.id)
            .collect()
    }

    /// Read the provider rows in place. They do not have their accounts: use `fleet`.
    pub fn with_rows<R>(&self, read: impl FnOnce(&[router::Provider]) -> R) -> R {
        let mut rows = self.0.rows.lock();
        read(rows.get_or_insert_with(|| {
            let config = self.0.config.lock();
            let live = self.0.live.lock();
            let models = |id| live.get(id).map(Vec::as_slice).unwrap_or_default();
            config
                .providers
                .iter()
                .map(|def| def.row(&self.0.catalog, models(&def.id)))
                .collect()
        }))
    }

    pub fn fleet(&self) -> Vec<router::Provider> {
        let mut fleet = self.with_rows(<[router::Provider]>::to_vec);
        let projects: BTreeSet<String> = {
            let config = self.0.config.lock();
            let defs = config.providers.iter().filter(|def| def.project);
            defs.map(|def| def.id.clone()).collect()
        };
        // Accounts can change without a new configuration.
        for row in fleet.iter_mut().filter(|row| !projects.contains(&row.id)) {
            row.accounts = self.fallback_accounts(&row.id);
        }
        fleet
    }
    /// Match the selected model and transport before skipping local transcription.
    pub fn accepts_audio(&self, route: &Route, mime: &str) -> bool {
        let config = self.config();
        let Some(def) = config.providers.iter().find(|p| p.id == route.provider) else {
            return false;
        };
        let is_accepted = self.listed(route, |model| {
            model.input_modalities.contains(&Modality::Audio)
                && vis_llm_providers::codec::accepts_recording(def.style_for(model), &def.id, mime)
        });
        is_accepted.unwrap_or_default()
    }

    /// Keep the models that a provider lists. A list that did not change keeps the rows.
    pub fn live_models(&self, id: &str, models: Vec<Model>) {
        {
            let mut live = self.0.live.lock();
            if live.get(id) == Some(&models) {
                return;
            }
            live.insert(id.into(), models);
        }
        self.0.rows.replace(None);
    }
    pub fn invalidate(&self, id: &str) {
        let accounts = self.0.credentials.accounts(id);
        {
            let mut health = self.health(id).lock();
            health.forget(id);
            for account in accounts {
                health.forget(&router::account_key(id, Some(&account.id)));
            }
        }
        self.0.probes.lock().forget(id);
        self.0.live.lock().remove(id);
        self.0.rows.replace(None);
        self.0.windows.lock().remove(id);
        #[cfg(any(test, feature = "websocket"))]
        if id == "openai-codex" {
            self.0.sockets.lock().clear();
        }
    }
    pub fn rate_windows(&self, id: &str) -> BTreeMap<&'static str, RateWindow> {
        self.0.windows.lock().get(id).cloned().unwrap_or_default()
    }
    pub fn needs_probe(&self, id: &str, key: &ProbeKey, mode: router::Probe) -> bool {
        let now = self.0.clock.monotonic_ms();
        self.0.probes.lock().needs_probe(id, key, mode, now)
    }
    pub fn record_probe(&self, id: String, key: ProbeKey, status: AuthStatus) {
        let now = self.0.clock.monotonic_ms();
        self.0.probes.lock().record(id, key, status, now);
    }
    pub fn probe_status(&self, id: &str) -> Option<AuthStatus> {
        self.0.probes.lock().cached(id).cloned()
    }
}

struct ScopedCredentials {
    ids: BTreeSet<String>,
    project: Arc<dyn Credentials>,
    machine: Arc<dyn Credentials>,
}

impl Credentials for ScopedCredentials {
    fn resolve<'a>(
        &'a self,
        id: &'a str,
        rejected: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        if self.ids.contains(id) {
            self.project.resolve(id, rejected)
        } else {
            self.machine.resolve(id, rejected)
        }
    }

    fn accounts(&self, provider: &str) -> Vec<Account> {
        if self.ids.contains(provider) {
            self.project.accounts(provider)
        } else {
            self.machine.accounts(provider)
        }
    }

    fn resolve_account<'a>(
        &'a self,
        provider: &'a str,
        account: Option<&'a str>,
        rejected: Option<&'a str>,
    ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
        if self.ids.contains(provider) {
            self.project.resolve_account(provider, account, rejected)
        } else {
            self.machine.resolve_account(provider, account, rejected)
        }
    }
}

#[derive(Default)]
struct Slot {
    traffic: Option<Lock<traffic::Traffic>>,
    frame: Lock<Option<ProviderFrame>>,
    observer: std::sync::OnceLock<InputObserver>,
    warm_generation: Option<u64>,
    silent: bool,
    /// The caller got output of the running attempt.
    shown: AtomicBool,
    /// The running request, until the provider starts to answer it.
    sent: Lock<Option<Box<Checkpoint>>>,
}
impl Slot {
    /// Tell the caller to drop what it got, because the request goes out again.
    async fn retry(
        &self,
        model: &Model,
        failed: &Failed,
        (attempt, max): (usize, usize),
        delay_ms: u64,
    ) {
        self.shown.store(false, Ordering::SeqCst);
        if self.silent {
            return;
        }
        let code = failed.failure.known();
        let reason = vis_llm_providers::error::watchdog_reason(code)
            .map_or_else(|| failed.class.category.wire(), |reason| reason);
        self.emit(ProviderFrame::Retry(Box::new(Retry {
            reason: reason.to_owned(),
            message: failed.failure.message.clone(),
            model: model.name.clone(),
            attempt,
            max_retries: max.max(attempt),
            delay_ms,
        })))
        .await;
    }

    async fn publish_input(&self, estimate: u64, exact: Option<&ExactInputCount>) {
        if let Some(observer) = self.observer.get() {
            observer(exact.map_or(estimate, |count| count.tokens)).await;
        }
    }

    fn silent() -> Self {
        Self {
            silent: true,
            ..Self::default()
        }
    }

    /// Tell the caller what the provider keeps of this request.
    async fn emit_cache(&self, sent: Option<Checkpoint>) {
        if let Some(sent) = sent {
            self.emit(ProviderFrame::Cache(Box::new(sent))).await;
        }
    }

    async fn emit(&self, frame: ProviderFrame) {
        self.frame.replace(Some(frame));
        // Stop reading until the caller consumes this frame.
        poll_fn(|cx| {
            if self.frame.lock().is_none() {
                Poll::Ready(())
            } else {
                cx.waker().wake_by_ref();
                Poll::Pending
            }
        })
        .await;
    }
}

struct Frames {
    slot: Arc<Slot>,
    work: Option<BoxFuture<'static, Result<FinalResponse, Failed>>>,
}
impl ProviderStream for Frames {
    fn observe_input(self: Pin<&mut Self>, observer: InputObserver) {
        self.slot.observer.get_or_init(|| observer);
    }

    fn poll_frame(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<ProviderFrame>> {
        let Some(work) = &mut self.work else {
            return Poll::Ready(None);
        };
        let result = work.as_mut().poll(cx);
        match result {
            Poll::Ready(result) => {
                self.work = None;
                Poll::Ready(Some(match result {
                    Ok(reply) => ProviderFrame::Reply(Box::new(reply)),
                    Err(error) => ProviderFrame::Classified(Box::new(error.into_failure())),
                }))
            }
            Poll::Pending => self
                .slot
                .frame
                .take()
                .map_or(Poll::Pending, |frame| Poll::Ready(Some(frame))),
        }
    }
}

impl Provider for ModelDriver {
    fn request(
        &self,
        mut call: CallRequest,
    ) -> BoxFuture<'_, Result<Pin<Box<dyn ProviderStream>>, StreamFailure>> {
        if self.2 == CredentialMode::ModelOnly {
            call.extra_body = None;
            call.standing_context = None;
            call.history = None;
            call.cache = None;
            let request = call.request_mut();
            request.tools = Arc::default();
            request.tool_choice = vis_llm_providers::canonical::ToolChoice::None;
        }
        let driver = self.clone();
        Box::pin(async move {
            let slot = Arc::new(Slot {
                traffic: driver
                    .0
                    .observer
                    .traffic_detail()
                    .map(|detail| Lock::new(traffic::Traffic::new(detail))),
                warm_generation: driver.warm_generation(),
                ..Slot::default()
            });
            let output = slot.clone();
            let work = Box::pin(async move {
                let result = driver.run(&call, &output).await;
                if let Some(stats) = &output.traffic {
                    let mut stats = stats.lock();
                    let mut report = stats.report(result.is_ok());
                    report.caption_candidate = call.request.evicted_image.is_some().then_some(true);
                    if let Ok(reply) = &result
                        && !report.images.is_absent()
                    {
                        driver.0.prefixes.lock().observe(
                            &call.run.session_id,
                            &mut stats,
                            &mut report,
                            reply,
                        );
                    }
                    let data = Measured::Call(&report).into();
                    driver.0.observer.traffic(&call.run, call.iteration, data);
                }
                result
            });
            Ok(Box::pin(Frames {
                slot,
                work: Some(work),
            }) as Pin<Box<dyn ProviderStream>>)
        })
    }
}

struct Failed {
    recovery: Option<Box<Recovery>>,
    failure: StreamFailure,
    class: Box<Classification>,
    repair: Option<Repair>,
    thread_repair: Option<thread::Repair>,
    thread_refusal: bool,
    overflow: Option<Box<ContextOverflow>>,
    /// The route that failed, when it is known.
    route: Option<Box<Route>>,
}
impl Failed {
    /// The connection failed and no provider answered. Another route has the same network.
    fn is_network(&self) -> bool {
        self.class.status.is_none()
            && matches!(
                self.class.category,
                Category::TransportDrop | Category::ConnectTimeout
            )
    }

    fn on(mut self, pick: &Pick<&str>) -> Self {
        self.route = Some(Box::new(Route {
            provider: pick.provider.to_owned(),
            model: pick.model.to_owned(),
        }));
        self
    }

    /// Say how many attempts a slow or retried failure made; an instant one needs no note.
    fn note_give_up(&mut self, retried: usize, elapsed_ms: u64) {
        let seconds = elapsed_ms.div_ceil(1000);
        if retried == 0 && seconds == 0 {
            return;
        }
        let attempts = retried.saturating_add(1);
        let plural = if attempts == 1 { "" } else { "s" };
        self.failure.message = format!(
            "{} Gave up after {attempts} attempt{plural} in {seconds} s.",
            self.failure.message
        );
    }

    fn into_failure(self) -> Failure {
        let mut recovery = self.recovery.map(|r| *r).unwrap_or_else(|| {
            self.overflow
                .map_or_else(Recovery::default, |overflow| Recovery {
                    reported_input: Some(overflow.input.tokens),
                    reported_limit: Some(overflow.limit),
                    ..Recovery::default()
                })
        });
        recovery.served = recovery.served.or(self.route.map(|route| *route));
        Failure {
            stream: self.failure,
            classification: *self.class,
            recovery,
        }
    }

    fn from_evidence(e: Evidence<'_>, code: FailureCode, clock: &dyn ClockPort) -> Self {
        let class = classify(&e, clock.wall_ms());
        let refusal: Refusal<'_> = foreign::read(e.body).unwrap_or_default();
        let message = refusal.error.message.or(refusal.message);
        let message = message.as_deref().unwrap_or(e.message);
        let failure = StreamFailure {
            code: Some(e.error_type.map_or(Code::Known(code), Into::into)),
            message: message.chars().take(4000).collect(),
            status: e.status,
            reached_output: e.reached_output,
        };
        Self {
            failure,
            class: Box::new(class),
            repair: request_repair(&e),
            thread_refusal: false,
            recovery: None,
            overflow: None,
            route: None,
            thread_repair: refusal
                .error
                .details
                .error_code
                .as_deref()
                .or(e.error_type)
                .and_then(thread::Repair::from_code),
        }
    }
}

fn is_model_missing(failed: &Failed) -> bool {
    failed.class.category == Category::ModelUnavailable
}

/// The provider says that the chosen model does not exist. That is an answer, not an outage:
/// no other model takes its place.
fn replaces_missing(chosen: Option<&Pick>, next: &Pick<&str>, last: Option<&Failed>) -> bool {
    chosen.is_some_and(|chosen| !chosen.same_model(next)) && last.is_some_and(is_model_missing)
}

fn fallback_event(
    from: &Pick<&str>,
    to: &Pick<&str>,
    failed: &Failed,
    now: i64,
    elapsed: u64,
) -> Option<RoutingEvent> {
    let (reason, timed) = match failed.class.category {
        Category::ModelUnavailable => (RoutingReason::ModelUnsupported, false),
        Category::RateLimited => (RoutingReason::RateLimitBudgetExhausted, true),
        Category::Auth => (RoutingReason::Authentication, false),
        Category::QuotaExhausted => (RoutingReason::QuotaExhausted, false),
        Category::TransportDrop
        | Category::ConnectTimeout
        | Category::UpstreamTimeout
        | Category::GatewayUnavailable
        | Category::StreamInterrupted => (RoutingReason::TransientError, true),
        _ => return None,
    };
    Some(RoutingEvent {
        status: failed.failure.status.map(u64::from).into(),
        elapsed_ms: timed.then_some(elapsed),
        ..switch(from, to, reason, &failed.failure.message, now)
    })
}

/// The routing event of a switch between two routes.
fn switch(
    from: &Pick<&str>,
    to: &Pick<&str>,
    reason: RoutingReason,
    error: &str,
    now: i64,
) -> RoutingEvent {
    let kind = if reason == RoutingReason::ModelUnsupported {
        RoutingKind::ModelFallback
    } else {
        RoutingKind::ProviderFallback
    };
    RoutingEvent {
        from_provider: Some(from.provider.to_owned()),
        to_provider: Some(to.provider.to_owned()),
        at_ms: Some(now),
        error: Some(error.to_owned()),
        ..RoutingEvent::new(kind, reason, from.model.to_owned(), to.model.to_owned())
    }
}

/// Trials held on health keys; each is released unless a result was learned.
struct Claim<'a> {
    health: &'a Lock<Health>,
    keys: [&'a str; 2],
    trials: [bool; 2],
}
impl Drop for Claim<'_> {
    fn drop(&mut self) {
        for (key, trial) in self.keys.into_iter().zip(self.trials) {
            if trial {
                self.health.lock().release(key);
            }
        }
    }
}

/// Whether a quota refusal names the model, so it holds that model and not the account.
/// A success clears the account and, when it has state, the model on it.
fn accept_route(health: &mut Health, key: &str, model_key: &str) {
    health.accepted(key);
    if health.knows(model_key) {
        health.accepted(model_key);
    }
}

/// A refusal that names the model blocks only that model; any other blocks the account.
fn quota_scope<'k>(message: &str, model: &str, key: &'k str, model_key: &'k str) -> &'k str {
    if names_model(message, model) {
        model_key
    } else {
        key
    }
}

fn names_model(message: &str, model: &str) -> bool {
    !model.is_empty()
        && message
            .to_ascii_lowercase()
            .contains(&model.to_ascii_lowercase())
}

/// One provider account and model to run.
#[derive(Clone, Copy)]
struct Target<'a> {
    def: &'a Definition,
    model: &'a Model,
    account: Option<&'a str>,
}

/// The thread, socket and OpenCode session key of a session on one account.
/// Without an account id (project credentials) it is the session id.
fn thread_key(session: &str, account: Option<&str>) -> String {
    match account {
        Some(account) if !session.is_empty() => format!("{session}@{account}"),
        _ => session.to_owned(),
    }
}

const fn deadline(now: u64, elapsed: u64) -> u64 {
    if elapsed == 0 {
        u64::MAX
    } else {
        now.saturating_add(elapsed)
    }
}
#[derive(Clone, Copy)]
enum Expired {
    Headers,
    FirstByte,
    Idle,
    Semantic,
    Total,
}

struct StreamDeadline {
    timeout: Timeouts,
    wall: u64,
    idle: u64,
    semantic: u64,
    received: bool,
}

impl StreamDeadline {
    fn new(now: u64, wall: u64, timeout: Timeouts) -> Self {
        Self {
            timeout,
            wall,
            idle: deadline(now, timeout.first_byte).min(deadline(now, timeout.idle)),
            semantic: deadline(now, timeout.semantic),
            received: false,
        }
    }

    fn next(&self) -> (u64, Expired) {
        let first = !self.received && self.timeout.first_byte > 0;
        let idle = if first {
            Expired::FirstByte
        } else {
            Expired::Idle
        };
        if self.wall <= self.idle && (first || self.wall <= self.semantic) {
            (self.wall, Expired::Total)
        } else if first || self.idle <= self.semantic {
            (self.idle, idle)
        } else {
            (self.semantic, Expired::Semantic)
        }
    }

    fn received(&mut self, now: u64) {
        self.received = true;
        self.idle = deadline(now, self.timeout.idle);
    }

    fn event(&mut self, now: u64, event: &StreamEvent) {
        let progresses = match event {
            StreamEvent::TextDelta { text, .. } | StreamEvent::ThinkingDelta { text, .. } => {
                !text.is_empty()
            }
            StreamEvent::ToolCallDelta { arguments, .. } => !arguments.is_empty(),
            StreamEvent::Progress
            | StreamEvent::ToolCallStart { .. }
            | StreamEvent::ToolCallEnd { .. }
            | StreamEvent::Finish { .. } => true,
            _ => false,
        };
        if progresses {
            self.semantic = deadline(now, self.timeout.semantic);
        }
    }
}

struct Attempt<'a> {
    chat_history: Option<&'a chat::HistorySpan>,
    session_id: &'a str,
    turn_id: &'a str,
    request: &'a CanonicalRequest,
    facts: &'a ProviderFacts,
    style: ApiStyle,
    project: Option<&'a str>,
    timeouts: Timeouts,
    slot: &'a Slot,
}

/// The model that the session names. A disabled fallback has no other model to refuse.
fn chosen(call: &CallRequest) -> Option<&Route> {
    let features = call.features();
    let is_chosen = features.is_model_chosen == Some(true)
        && features.model_priority.iter().flatten().next().is_none()
        && features.provider_fallback != Some(false);
    call.route.as_ref().filter(|_| is_chosen)
}

impl ModelDriver {
    fn now(&self) -> u64 {
        self.0.clock.monotonic_ms()
    }

    fn timeouts(&self, def: &Definition) -> Timeouts {
        let mut timeouts = self.0.timeouts;
        if def.id == "github-copilot" {
            let base = Timeouts::default();
            if timeouts.headers == base.headers {
                timeouts.headers = 240_000;
            }
            if timeouts.first_byte == base.first_byte {
                timeouts.first_byte = 240_000;
            }
            if timeouts.idle == base.idle {
                timeouts.idle = 120_000;
            }
            if timeouts.semantic == base.semantic {
                timeouts.semantic = 300_000;
            }
        }
        timeouts.overlay(&def.network)
    }

    fn timeout(&self, phase: Expired, limits: Timeouts, reached_output: bool) -> Failed {
        let (kind, code, label, millis, detail) = match phase {
            Expired::Headers => (
                FailureKind::Connect,
                FailureCode::StreamTtftTimeout,
                "Stream TTFT timeout",
                limits.headers,
                " with no response headers",
            ),
            Expired::FirstByte => (
                FailureKind::Watchdog,
                FailureCode::StreamFirstByteTimeout,
                "Stream first-byte timeout",
                deadline(0, limits.first_byte).min(deadline(0, limits.idle)),
                " with no stream bytes",
            ),
            Expired::Idle => (
                FailureKind::Watchdog,
                FailureCode::StreamIdleTimeout,
                "Stream idle timeout",
                limits.idle,
                " with no bytes",
            ),
            Expired::Semantic => (
                FailureKind::Watchdog,
                FailureCode::StreamSemanticTimeout,
                "Stream semantic timeout",
                limits.semantic,
                " without model/progress event",
            ),
            Expired::Total => (
                FailureKind::TotalTimeout,
                FailureCode::RequestTimeout,
                "Provider request timed out",
                limits.wall,
                "",
            ),
        };
        let message = format!("{label} ({millis}ms{detail}).");
        self.failed(
            Evidence {
                kind: Some(kind),
                message: &message,
                reached_output,
                ..Evidence::default()
            },
            code,
        )
    }

    async fn read_before<T>(&self, at: u64, read: impl Future<Output = T>) -> Result<T, ()> {
        let now = self.now();
        if at == u64::MAX {
            return Ok(read.await);
        }
        if now >= at {
            return Err(());
        }
        let data = before(&*self.0.timer, at - now, read).await?;
        // A ready reader can win the timer race on every poll.
        if self.now() >= at { Err(()) } else { Ok(data) }
    }

    /// Whether the kept list of the provider has this model.
    pub fn lists(&self, route: &Route) -> bool {
        self.listed(route, |_| ()).is_some()
    }

    /// Read the model of the route in the kept list of its provider.
    fn listed<R>(&self, route: &Route, read: impl FnOnce(&Model) -> R) -> Option<R> {
        self.with_rows(|rows| {
            let row = rows.iter().find(|row| row.id == route.provider)?;
            row.models.iter().find(|m| m.name == route.model).map(read)
        })
    }

    /// Why this model does not exist here, or `None`. This is only what Vis knows for certain:
    /// a name that no list has can still run until the provider has given its own list, and a
    /// custom provider can serve names that it does not list.
    pub fn refusal(&self, route: &Route) -> Option<String> {
        let Route { provider, model } = route;
        let config = self.config();
        let Some(def) = config.providers.iter().find(|def| def.id == *provider) else {
            return Some(format!(
                "The provider {provider} is not configured on this gateway."
            ));
        };
        let preset = preset(provider).copied();
        let is_offered = |model: &Model| catalog::offered(preset, model);
        let found = self.listed(route, is_offered).or_else(|| {
            let known = self.0.catalog.lookup(def.preset_or_custom(), model);
            let is_unknown = known == Model::from_name(model);
            let has_list = || {
                let live = self.0.live.lock();
                live.get(provider).is_some_and(|models| !models.is_empty())
            };
            (!is_unknown || preset.is_none() || !has_list()).then(|| is_offered(&known))
        });
        (found != Some(true)).then(|| format!("{provider} does not offer the model {model}."))
    }

    /// Fail when no turn can run the model that the session names.
    fn check_chosen(&self, call: &CallRequest) -> Result<(), Failed> {
        let Some(route) = chosen(call) else {
            return Ok(());
        };
        let message = self.refusal(route).or_else(|| {
            let has_no_tools = !call.request.tools.is_empty()
                && self.listed(route, |model| model.tool_call) == Some(Some(false));
            let Route { provider, model } = route;
            has_no_tools.then(|| format!("The model {model} of {provider} cannot use tools."))
        });
        message.map_or(Ok(()), |message| {
            Err(self.failed(
                Evidence {
                    message: &message,
                    error_type: Some(FailureCode::ModelNotFound.wire()),
                    ..Evidence::default()
                },
                FailureCode::ModelNotFound,
            ))
        })
    }

    /// Add the model of an explicit route to its provider. The fleet and the config come
    /// from the same configuration.
    fn offer(&self, route: &Route, config: &Configured, fleet: &mut [router::Provider]) {
        for p in fleet {
            if route.provider == p.id
                && !p.models.iter().any(|m| m.name == route.model)
                && let Some(def) = config.providers.iter().find(|d| d.id == p.id)
            {
                Arc::make_mut(&mut p.models).insert(
                    0,
                    self.0.catalog.lookup(def.preset_or_custom(), &route.model),
                );
            }
        }
    }

    /// An entry of the priority list for the router. No account in it means each account of the
    /// provider, not the primary as in a route. The id of the primary means the primary.
    fn allowed_routes(&self, entry: &ModelPref) -> Listed {
        let primary = || self.account_id(&entry.provider, None);
        let accounts = match &entry.account {
            None => Accounts::Each,
            Some(id) if primary().as_ref() == Some(id) => Accounts::Primary,
            Some(id) => Accounts::Named(id.clone()),
        };
        Listed {
            provider: entry.provider.clone(),
            model: entry.model.clone(),
            accounts,
        }
    }

    /// No other route can serve the call after this failure.
    fn ends_routing(&self, failed: &Failed) -> bool {
        let class = &failed.class;
        let configured = self.0.retry.configured_transient(class);
        failed.is_network()
            || (failed.failure.reached_output && !class.retryable)
            || (class.category == Category::RateLimited && !self.0.retry.fallback_on_rate_limit)
            || configured == Some(false)
            || configured.is_none()
                && matches!(
                    class.category,
                    Category::ContentFiltered
                        | Category::ContextLengthExceeded
                        | Category::InvalidRequest
                        | Category::ToolSchemaUnsupported
                )
    }

    async fn run(&self, call: &CallRequest, slot: &Slot) -> Result<FinalResponse, Failed> {
        let config = self.config();
        let mut fleet = self.fleet();
        if let Some(route) = &call.route {
            self.offer(route, &config, &mut fleet);
        }
        let features = call.features();
        // A managed turn names its routes in priority order; only those run.
        let entries = features.model_priority.iter().flatten();
        let models: Vec<_> = entries.map(|entry| self.allowed_routes(entry)).collect();
        self.check_chosen(call)?;
        // The route runs on the pinned account, else on the account that the first
        // priority entry names for it: the account the session stays on (rule 3).
        // An account is a Vis account id; the primary's id means the primary.
        let pin = call.route.as_ref().map(|r| Pick {
            provider: r.provider.clone(),
            account: features
                .pin_account
                .as_deref()
                .or_else(|| {
                    models
                        .first()
                        .filter(|m| m.provider == r.provider && m.model == r.model)
                        .and_then(|m| match &m.accounts {
                            Accounts::Named(id) => Some(id.as_str()),
                            Accounts::Each | Accounts::Primary => None,
                        })
                })
                .filter(|id| self.account_id(&r.provider, None).as_deref() != Some(*id))
                .map(Into::into),
            model: r.model.clone(),
        });
        let preferred = features.prefer_providers.iter().flatten();
        let preferred: Vec<_> = preferred.map(String::as_str).collect();
        let excluded_models = self.media_exclusions(call, &config, &fleet);
        let projected = self
            .describe_images(call, &config, &fleet, pin.as_ref(), &models)
            .await;
        let call = projected.as_ref().unwrap_or(call);
        if let Some(message) = self.budget_spent() {
            return Err(self.failed(
                Evidence {
                    message,
                    ..Evidence::default()
                },
                FailureCode::BudgetExhausted,
            ));
        }
        let chosen = pin.as_ref().filter(|_| chosen(call).is_some());
        let order = router::candidates(
            &fleet,
            &config.default_models,
            &RoutePolicy {
                pin: pin.as_ref(),
                chosen,
                fallback: features.provider_fallback,
                prefer_providers: &preferred,
                excluded_models,
                models: &models,
                needs_tools: !call.request.tools.is_empty(),
                needs_vision: call
                    .request
                    .messages
                    .iter()
                    .flat_map(|m| &m.parts)
                    .any(|p| matches!(p.content, Content::Image { .. })),
                ..RoutePolicy::default()
            },
        );
        // Failures of routes that sent a request. The first one says why the call left its route.
        let mut failures: Vec<Failed> = Vec::new();
        let mut cooled = None;
        let mut pending = None;
        let mut skipped = None;
        let mut trace = Vec::new();
        let mut tried = BTreeSet::new();
        for (index, pick) in order.iter().enumerate() {
            // One failed account skips only that account (rule 2).
            let key = pick.key();
            if replaces_missing(chosen, pick, failures.last())
                || tried.contains(&key)
                || tried.contains(&router::model_key(&key, pick.model))
            {
                continue;
            }
            let (Some(def), Some(model)) = (
                config.providers.iter().find(|def| def.id == pick.provider),
                fleet
                    .iter()
                    .find(|p| p.id == pick.provider)
                    .and_then(|p| p.models.iter().find(|m| m.name == pick.model)),
            ) else {
                continue;
            };
            let standby = order.get(index + 1..).unwrap_or_default().iter().find(|p| {
                !p.same_account(pick)
                    && !tried.contains(&p.key())
                    && self.account_available(p.provider, p.account)
            });
            if standby.is_some() && pick.account.is_none() && self.auth_rejected(pick.provider) {
                tried.insert(key);
                continue;
            }
            let target = Target {
                def,
                model,
                account: pick.account,
            };
            let start = self.now();
            let failed = match self
                .run_pick(call, slot, target, standby.is_some(), || {
                    let event = pending.take().zip(failures.last()).and_then(
                        |((from, elapsed), failed)| {
                            fallback_event(from, pick, failed, self.0.clock.wall_ms(), elapsed)
                        },
                    );
                    // A route the router refused sent nothing, but the switch is still a fallback.
                    let event = event.or_else(|| {
                        skipped.take().map(|from: &Pick<&str>| {
                            switch(
                                from,
                                pick,
                                RoutingReason::ProviderUnavailable,
                                "Provider unavailable",
                                self.0.clock.wall_ms(),
                            )
                        })
                    });
                    trace.extend(event);
                })
                .await
            {
                Ok(mut reply) => {
                    reply.continuation.routing_trace = trace;
                    reply.continuation.account = pick.account.map(Into::into);
                    self.charge_pick(
                        &fleet,
                        target,
                        reply.route.as_ref(),
                        reply.usage.as_ref(),
                        reply.continuation.model_fallback.as_ref(),
                    );
                    return Ok(reply);
                }
                Err(failed) => failed.on(pick),
            };
            if let Some(recovery) = failed.recovery.as_deref() {
                self.charge_pick(
                    &fleet,
                    target,
                    recovery.served.as_ref(),
                    recovery.usage.as_ref(),
                    recovery.fallback.as_ref(),
                );
            }
            if self.ends_routing(&failed) {
                // The engine compacts after an overflow, so it must see that one.
                let is_own = failed.failure.reached_output
                    || failed.class.category == Category::ContextLengthExceeded;
                let first = failures.into_iter().next().filter(|_| !is_own);
                return Err(first.unwrap_or(failed));
            }
            if !is_model_missing(&failed) {
                // A block of one model leaves the account's other models (step 5).
                tried.insert(if self.model_blocked(pick) {
                    router::model_key(&key, pick.model)
                } else {
                    key
                });
            }
            if slot.shown.load(Ordering::SeqCst) {
                if standby.is_none() {
                    return Err(failed);
                }
                slot.retry(target.model, &failed, (1, 1), 0).await;
            }
            // A route that sent nothing keeps the evidence of a real failure.
            let sent = !matches!(
                failed.failure.known(),
                Some(FailureCode::RateLimited | FailureCode::ProviderUnavailable)
            );
            if sent {
                pending = Some((pick, self.now().saturating_sub(start)));
                failures.push(failed);
            } else {
                skipped.get_or_insert(pick);
                cooled.get_or_insert(failed);
            }
        }
        Err(failures.into_iter().next().or(cooled).unwrap_or_else(|| {
            self.failed(
                Evidence {
                    message: "No provider route is available.",
                    ..Evidence::default()
                },
                FailureCode::Unroutable,
            )
        }))
    }

    fn media_exclusions<'f>(
        &self,
        call: &CallRequest,
        config: &Configured,
        fleet: &'f [router::Provider],
    ) -> BTreeSet<Pick<&'f str>> {
        let parts: Vec<_> = call
            .request
            .messages
            .iter()
            .flat_map(|m| {
                m.parts.iter().filter_map(|p| match p.content {
                    Content::Audio { .. } => Some((m.role, Modality::Audio, &p.content)),
                    Content::Video { .. } => Some((m.role, Modality::Video, &p.content)),
                    Content::Document { .. } => Some((m.role, Modality::Pdf, &p.content)),
                    _ => None,
                })
            })
            .collect();
        let mut excluded = BTreeSet::new();
        if !parts.is_empty() {
            for provider in fleet {
                let Some(def) = config.providers.iter().find(|def| def.id == provider.id) else {
                    continue;
                };
                for model in provider.models.iter() {
                    let style = def.style_for(model);
                    if parts.iter().any(|(role, kind, content)| {
                        let inputs = &model.input_modalities;
                        !(inputs.contains(kind)
                            || *kind == Modality::Pdf && inputs.contains(&Modality::File))
                            || !vis_llm_providers::codec::accepts_provider_input(
                                style, &def.id, *role, content,
                            )
                    }) {
                        excluded.insert(Pick {
                            provider: provider.id.as_str(),
                            account: None,
                            model: model.name.as_str(),
                        });
                    }
                }
            }
        }
        excluded
    }

    async fn resolve(
        &self,
        id: &str,
        account: Option<&str>,
        rejected: Option<&str>,
        headers_ms: u64,
    ) -> Result<Resolved, Failed> {
        let credentials = &self.0.credentials;
        let resolve = match self.2 {
            CredentialMode::Standard => credentials.resolve_account(id, account, rejected),
            CredentialMode::ModelOnly => {
                credentials.resolve_model_only_account(id, account, rejected)
            }
        };
        let valid = before(&*self.0.timer, headers_ms, resolve).await;
        match valid {
            Ok(Ok(resolved)) => Ok(resolved),
            Ok(Err(CredentialError::ReauthenticationRequired)) => Err(self.failed(
                Evidence {
                    kind: Some(FailureKind::ReauthenticationRequired),
                    message: CredentialError::REAUTHENTICATION_MESSAGE,
                    ..Evidence::default()
                },
                FailureCode::ReauthenticationRequired,
            )),
            Ok(Err(CredentialError::Missing)) => Err(self.failed(
                Evidence {
                    kind: Some(FailureKind::ReauthenticationRequired),
                    status: Some(401),
                    message: "The provider has no usable credential.",
                    ..Evidence::default()
                },
                FailureCode::Auth,
            )),
            _ => Err(self.failed(
                Evidence {
                    kind: Some(FailureKind::Connect),
                    message: "Cannot resolve the provider credential.",
                    ..Evidence::default()
                },
                FailureCode::Transport,
            )),
        }
    }

    /// A new credential for `id` after a rejection, or None when it did not change.
    async fn changed_credential(
        &self,
        id: &str,
        account: Option<&str>,
        resolved: &Resolved,
        headers_ms: u64,
    ) -> Option<Resolved> {
        let previous = resolved.credential.as_deref()?;
        let next = self
            .resolve(id, account, Some(previous), headers_ms)
            .await
            .ok()?;
        (next.credential.as_deref() != Some(previous)).then_some(next)
    }

    async fn run_pick(
        &self,
        call: &CallRequest,
        slot: &Slot,
        target: Target<'_>,
        has_standby: bool,
        admitted: impl FnOnce(),
    ) -> Result<FinalResponse, Failed> {
        let Target {
            def,
            model,
            account,
        } = target;
        let id = &def.id;
        // Health and quota belong to the account, not the whole provider.
        let account_id = self.account_id(id, account);
        let key = &router::account_key(id, account_id.as_deref());
        // Thread state and sockets belong to one account of the session.
        let thread = &thread_key(&call.run.session_id, account_id.as_deref());
        // A quota that names the model holds that model on this account only.
        let model_key = &router::model_key(key, &model.name);
        let health = self.health(key);
        let start = self.now();
        let admission = health.lock().claim_model(key, model_key, start, true);
        let trials = match admission {
            Ok(trials) => trials,
            Err(Admission::WaitUntil(time))
                if !has_standby
                    && time.saturating_sub(start) <= self.0.retry.breaker.max_wait_ms =>
            {
                let wait = time.saturating_sub(start);
                slot.retry(model, &self.cooling(), (1, 1), wait).await;
                self.0.timer.sleep_ms(wait).await;
                health
                    .lock()
                    .claim_model(key, model_key, self.now(), true)
                    .map_err(|_| self.cooling())?
            }
            Err(_) => return Err(self.cooling()),
        };
        let _claim = Claim {
            health,
            keys: [key, model_key],
            trials,
        };
        admitted();
        let timeouts = self.timeouts(def);
        let mut resolved = self.resolve(id, account, None, timeouts.headers).await?;
        let style_for = |resolved: &Resolved| {
            if def.project {
                model
                    .style
                    .or(resolved.style)
                    .unwrap_or_else(|| def.style_for(model))
            } else {
                def.style_for(model)
            }
        };
        let mut style = style_for(&resolved);
        let mut request = call.request.as_ref().clone();
        request.model.clone_from(&model.name);
        reasoning::reserve_thinking(&mut request);
        request.cache_account = resolved.account.clone().or(request.cache_account);
        let effort = request.reasoning_effort.take();
        let features = call.features();
        let aim = features.reasoning_effort.map(Effort::Nearest);
        let (level, effort) = reasoning::chosen(
            (
                call.reasoning_default.as_deref(),
                effort.as_deref().map(Effort::Exact).or(aim),
            ),
            (
                def.reasoning_level.as_deref(),
                def.reasoning_effort.as_deref(),
            ),
        );
        let facts_for = |style, resolved: &Resolved| {
            let display = features.thinking_display;
            let controls = reasoning::controls(id, style, model, level, effort, display);
            let mut facts = def.facts(style, resolved);
            if self.2 == CredentialMode::ModelOnly {
                // Free-form provider overrides can declare provider-side tools.
                facts.extra_body.clear();
                facts.stateless_items = true;
            }
            if self.2 == CredentialMode::Standard
                && !def.project
                && style == ApiStyle::Messages
                && features.refusal_fallback != Some(false)
            {
                messages::offer_server_fallback(id, &model.name, &mut facts.extra_body);
            }
            for (key, value) in &controls {
                facts
                    .extra_body
                    .entry(key.clone())
                    .or_insert_with(|| value.clone());
            }
            CodexTier::merge_caller(
                id,
                call.extra_body.as_ref(),
                features.codex_fast_mode.as_ref(),
                &mut facts.extra_body,
            );
            facts
        };
        let mut facts = facts_for(style, &resolved);
        // Only Anthropic gets marks from Vis. Do not send them to compatible Messages
        // servers. An explicit marker wins.
        if style == ApiStyle::Messages
            && !request.short_answer
            // Nothing reads the prefix of a call that Vis starts for itself again. But a
            // question about a turn reads the prefix of that turn.
            && (!request.background || request.aside > 0)
            && prompt_cache_ttl(id) == Some(CacheTtl::OneHour)
            && request
                .messages
                .iter()
                .all(|m| m.parts.iter().all(|p| p.cache.is_none()))
        {
            let lasting = request.lasting();
            vis_engine::prompt::mark_cache(
                request.messages.get_mut(..lasting).unwrap_or_default(),
                warm::Upkeep::of(&facts).ttl(),
                call.standing_context.as_deref(),
            );
        }
        let mut retried = 0;
        // Only the waits between attempts spend the retry budget, as in Codex.
        // A slow attempt must not end the retries.
        let mut waited = 0;
        let mut auth_retries = 0;
        let mut repaired = false;
        let mut needs_preflight = true;
        let mut exact_count = None;
        let mut prediction = preflight::Prediction::default();
        let route = format!("{id}/{}", model.name);
        loop {
            if needs_preflight {
                let learned = &self.0.calibration;
                prediction = learned.predict(call, &route, &request, call.history.as_ref());
            }
            if needs_preflight && call.request.max_tokens.is_none() {
                request.max_tokens = model.output_tokens(style, prediction.tokens);
            }
            if self.2 == CredentialMode::Standard
                && id == "opencode-go"
                && !call.run.session_id.is_empty()
            {
                facts
                    .headers
                    .insert(Header::OpencodeSession, thread.clone());
            }
            let sent_at = self.0.clock.wall_ms();
            let prepared = prompt_cache::prepare(call, &request, &facts, style, sent_at);
            slot.sent
                .replace(prepared.as_ref().map(|cache| Box::new(cache.sent())));
            let sent = prepared.as_ref().map_or(&request, |cache| &*cache.request);
            let history = call
                .history
                .as_ref()
                .filter(|_| std::ptr::eq(sent, &request));
            if needs_preflight && !std::ptr::eq(sent, &request) {
                let learned = &self.0.calibration;
                prediction = learned.predict(call, &route, sent, None);
            }
            if needs_preflight {
                exact_count = self
                    .preflight(sent, &facts, style, model, prediction.tokens)
                    .await?;
                slot.publish_input(prediction.tokens, exact_count.as_ref())
                    .await;
                needs_preflight = false;
            }
            #[cfg(any(test, feature = "websocket"))]
            let socket = if style == ApiStyle::Responses && !facts.stateless_items {
                self.try_socket(call, thread, sent, &facts, slot, timeouts)
                    .await
            } else {
                None
            };
            #[cfg(not(any(test, feature = "websocket")))]
            let socket: Option<Result<FinalResponse, Failed>> = None;
            let result = match socket {
                Some(result) => result.map(|reply| (reply, false)),
                None => {
                    self.attempt(Attempt {
                        chat_history: history.and_then(|history| history.chat.as_ref()),
                        turn_id: &call.run.turn_id,
                        session_id: thread,
                        request: sent,
                        facts: &facts,
                        style,
                        project: resolved.cloud_project.as_deref(),
                        timeouts,
                        slot,
                    })
                    .await
                }
            };
            let failed = match result {
                Ok((mut reply, can_replay)) => {
                    let input = reply
                        .usage
                        .as_ref()
                        .map(|usage| usage.input)
                        .filter(|input| *input > 0)
                        .or_else(|| exact_count.as_ref().map(|exact| exact.tokens))
                        .unwrap_or_default();
                    self.0.learn(&route, sent, prediction.units, input);
                    reply.continuation.estimated_input_tokens = Some(prediction.tokens);
                    self.0
                        .calibration
                        .measurements
                        .lock()
                        .record(prediction, input);
                    reply.continuation.exact_input_count = exact_count;
                    accept_route(&mut health.lock(), key, model_key);
                    if can_replay {
                        self.plan_warm(
                            slot.warm_generation,
                            warm::Source {
                                def,
                                account,
                                sent_at,
                                model,
                                resolved: &resolved,
                                request: sent,
                                turn_id: &call.run.turn_id,
                                facts: &facts,
                                reply: &reply,
                                style,
                                timeouts,
                            },
                        );
                    }
                    slot.emit_cache(prepared.and_then(|cache| cache.answered(&reply)))
                        .await;
                    return Ok(reply);
                }
                Err(failed) => failed,
            };
            let now = self.now();
            let category = failed.class.category;
            if !repaired
                && !failed.failure.reached_output
                && let Some(repair) = failed.repair
            {
                repaired = true;
                needs_preflight = true;
                match repair {
                    Repair::StatelessItems => facts.stateless_items = true,
                    Repair::DisableExplicitCache => facts.disable_explicit_cache = true,
                    Repair::StripAdditionalProperties => facts.strip_additional_properties = true,
                }
                slot.retry(model, &failed, (1, 1), 0).await;
                continue;
            }
            // The first rejection forces one credential refresh. An unchanged credential ends the route.
            let forced = category == Category::Auth
                && !failed.failure.reached_output
                && auth_retries == 0
                && health.lock().grant_forced_refresh(key, now);
            let fresh = if forced {
                self.changed_credential(id, account, &resolved, timeouts.headers)
                    .await
            } else {
                None
            };
            if forced && fresh.is_none() {
                health.lock().auth_failure(key, now);
                return Err(failed);
            }
            if let Some(next) = fresh {
                resolved = next;
                style = style_for(&resolved);
                facts = facts_for(style, &resolved);
                request.cache_account.clone_from(&resolved.account);
                needs_preflight = true;
                health.lock().refreshed(key, now);
            }
            if category == Category::Auth && !failed.failure.reached_output {
                let delay = AUTH_DELAYS.get(auth_retries).copied();
                if let Some(delay) = delay
                    && health.lock().propagation(key, now)
                {
                    auth_retries += 1;
                    slot.retry(model, &failed, (auth_retries, AUTH_DELAYS.len()), delay)
                        .await;
                    if delay > 0 {
                        self.0.timer.sleep_ms(delay).await;
                    }
                    continue;
                }
                health.lock().auth_failure(key, now);
                return Err(failed);
            }
            if category == Category::QuotaExhausted {
                let delay = failed
                    .class
                    .retry_after_ms
                    .filter(|ms| *ms > 0)
                    .unwrap_or(60_000);
                let scope = quota_scope(&failed.failure.message, &model.name, key, model_key);
                health
                    .lock()
                    .quota_exhausted(scope, now.saturating_add(delay));
            }
            let rate_limit = category == Category::RateLimited;
            if rate_limit {
                health
                    .lock()
                    .rate_limited(key, now, failed.class.retry_after_ms.unwrap_or(1000));
            }
            // Only the last failure of this route counts toward the circuit.
            let counts =
                rate_limit || !failed.is_network() && self.0.retry.transient(&failed.class);
            let give_up = |failed: Failed| {
                health
                    .lock()
                    .routed_failure_if(counts, key, now, rate_limit);
                Err(failed)
            };
            let retryable = self
                .0
                .retry
                .configured_transient(&failed.class)
                .unwrap_or(failed.class.retryable);
            if !retryable || features.retry == Some(false) {
                return give_up(failed);
            }
            let code = failed.failure.known();
            let watchdog = vis_llm_providers::error::watchdog_reason(code).is_some();
            let delays = &self.0.retry.delays_ms[..];
            // A silent or broken stream costs more time than a refusal: ask fewer times, and
            // go to another provider early when no text is lost.
            let tries = if !watchdog
                && !matches!(
                    category,
                    Category::StreamInterrupted | Category::UpstreamTimeout
                ) {
                delays.len()
            } else if !has_standby || failed.failure.reached_output {
                STREAM_RETRIES
            } else {
                usize::from(watchdog && code != Some(FailureCode::StreamTtftTimeout))
            };
            let ladder = delays.get(..tries).unwrap_or(delays);
            let Some(delay) =
                self.0
                    .retry
                    .delay(ladder, retried, waited, failed.class.retry_after_ms)
            else {
                let mut failed = failed;
                failed.note_give_up(retried, now.saturating_sub(start));
                return give_up(failed);
            };
            retried += 1;
            waited = waited.saturating_add(delay);
            slot.retry(model, &failed, (retried, ladder.len()), delay)
                .await;
            if delay > 0 {
                self.0.timer.sleep_ms(delay).await;
            }
        }
    }

    /// The router sent nothing, so the failure carries no HTTP status of its own.
    fn cooling(&self) -> Failed {
        self.failed(
            Evidence {
                message: "Provider unavailable",
                ..Evidence::default()
            },
            FailureCode::ProviderUnavailable,
        )
    }

    /// As in Vis (`budget-check!`): refuse a call when `router.budget` is spent.
    fn budget_spent(&self) -> Option<&'static str> {
        let (tokens, cost) = *self.0.spend.lock();
        let policy = &self.0.retry;
        if policy.max_tokens.is_some_and(|max| tokens >= max) {
            return Some("Token budget exhausted");
        }
        if policy.max_cost.is_some_and(|max| cost >= max) {
            return Some("Cost budget exhausted");
        }
        None
    }

    /// Count the tokens and the priced cost of one accepted response.
    fn charge_pick(
        &self,
        fleet: &[router::Provider],
        target: Target<'_>,
        route: Option<&Route>,
        usage: Option<&vis_llm_providers::canonical::Usage>,
        fallback: Option<&vis_llm_providers::canonical::ModelFallback>,
    ) {
        let Target { def, model, .. } = target;
        let charge_model = |name: &str, usage| {
            let configured = fleet
                .iter()
                .find(|p| p.id == def.id)
                .and_then(|p| p.models.iter().find(|m| m.name == name));
            if let Some(model) = configured {
                self.spent(model, usage);
            } else {
                self.spent(&self.0.catalog.lookup(def.preset_or_custom(), name), usage);
            }
        };
        if let Some(fallback) = fallback {
            for (name, tokens) in &fallback.declined {
                charge_model(name, Some(tokens));
            }
        }
        if fallback.is_some()
            && let Some(route) = route
        {
            charge_model(&route.model, usage);
        } else {
            self.spent(model, usage);
        }
    }

    fn spent(&self, model: &Model, usage: Option<&vis_llm_providers::canonical::Usage>) {
        let Some(usage) = usage else {
            return;
        };
        let rates = self.0.retry.rates(model);
        let cost = rates
            .and_then(|rates| crate::pricing::price(rates, usage))
            .map_or(0.0, crate::pricing::Breakdown::total);
        let mut spend = self.0.spend.lock();
        spend.0 = spend
            .0
            .saturating_add(usage.input.saturating_add(usage.output));
        spend.1 += cost;
    }

    fn failed(&self, evidence: Evidence<'_>, code: FailureCode) -> Failed {
        Failed::from_evidence(evidence, code, &*self.0.clock)
    }
}

impl ModelDriver {
    async fn attempt(&self, attempt: Attempt<'_>) -> Result<(FinalResponse, bool), Failed> {
        let Attempt {
            chat_history,
            turn_id,
            session_id,
            request,
            facts,
            style,
            project,
            timeouts,
            slot,
        } = attempt;
        let make = |kind, msg, code, reached_output| {
            self.failed(
                Evidence {
                    kind,
                    message: msg,
                    reached_output,
                    ..Evidence::default()
                },
                code,
            )
        };
        let started = self.now();
        let mut plan = None;
        let wire = match style {
            ApiStyle::Chat => chat::build_request_with_history(request, facts, chat_history),
            ApiStyle::Messages => {
                let (mut wire, body) = messages::prepare_request(request, facts);
                let has_threads = self.2 == CredentialMode::Standard
                    && facts.provider == "anthropic"
                    && facts.anthropic_identity.is_none()
                    && !session_id.is_empty();
                if let Some(past) = has_threads.then(|| body.past()).flatten() {
                    let threads = &self.0.threads;
                    plan = Some(threads.plan(session_id, &wire, body, past, self.now()));
                } else {
                    wire.body = body.encode();
                }
                wire
            }
            ApiStyle::Responses => responses::build_request(request, facts),
            ApiStyle::Gemini => gemini::build_request(request, facts),
            ApiStyle::CloudCode => {
                let project = project.ok_or_else(|| {
                    make(
                        Some(FailureKind::MetadataUnavailable),
                        "Cloud Code has no project.",
                        FailureCode::ModelUnavailable,
                        false,
                    )
                })?;
                cloud_code::build_request(request, facts, project, turn_id)
            }
        };
        slot.encoded(self.now().saturating_sub(started));
        let Some(mut pending) = plan else {
            return self
                .send_wire(wire, style, request, facts, slot, timeouts)
                .await
                .map(|reply| (reply, true));
        };
        if pending.invalid_input() {
            return Err(make(
                Some(FailureKind::MetadataUnavailable),
                "An empty thread turn requires pause_turn; a paused turn requires empty input.",
                FailureCode::InvalidThreadInput,
                false,
            ));
        }
        let result = loop {
            let started = self.now();
            let mut next = wire.clone();
            pending.write(&mut next);
            slot.encoded(self.now().saturating_sub(started));
            let result = self
                .send_wire(next, style, request, facts, slot, timeouts)
                .await;
            if let Err(failed) = &result
                && !failed.failure.reached_output
                && let Some(repair) = failed.thread_repair
                && pending.recover(repair)
            {
                continue;
            }
            break result;
        };
        let can_replay = pending.can_replay();
        self.0.threads.accept(
            session_id,
            pending,
            result.as_ref().ok(),
            result.as_ref().is_err_and(|error| error.thread_refusal),
            self.now(),
        );
        result.map(|reply| (reply, can_replay))
    }

    async fn send_wire(
        &self,
        wire: HttpRequest,
        style: ApiStyle,
        request: &CanonicalRequest,
        facts: &ProviderFacts,
        slot: &Slot,
        timeout: Timeouts,
    ) -> Result<FinalResponse, Failed> {
        let make = |kind, msg, code, reached_output| {
            self.failed(
                Evidence {
                    kind,
                    message: msg,
                    reached_output,
                    ..Evidence::default()
                },
                code,
            )
        };
        let decoder: Box<dyn StreamCodec> = match style {
            ApiStyle::Chat => Box::new(chat::Stream::new(request, facts)),
            ApiStyle::Messages => Box::new(messages::Stream::new(request, facts)),
            ApiStyle::Responses => Box::new(responses::Stream::new(request, facts)),
            ApiStyle::Gemini | ApiStyle::CloudCode => Box::new(gemini::Stream::new(request, facts)),
        };
        // Read a requested stream as SSE. Codex can omit the content type.
        let streamed = wire
            .headers
            .get(Header::Accept)
            .is_some_and(|s| s.contains("text/event-stream"));
        let now = self.now();
        let wall = deadline(now, timeout.wall);
        let headers = deadline(now, timeout.headers);
        let packed = traffic::compressed(&wire, &facts.provider);
        slot.encoded(self.now().saturating_sub(now));
        let mut body = self
            .read_before(wall.min(headers), async {
                if let Some(bytes) = packed {
                    if let Some(stats) = &slot.traffic {
                        stats
                            .lock()
                            .request(false, &wire.body, bytes.len(), self.now());
                    }
                    let mut headers = wire.headers.clone();
                    headers.insert(Header::ContentEncoding, "zstd");
                    let reply = self
                        .0
                        .http
                        .send(HttpRequest {
                            method: wire.method,
                            url: wire.url.clone(),
                            headers,
                            body: bytes,
                        })
                        .await?;
                    if reply.status != 415 {
                        return Ok(Body(reply));
                    }
                    // Unsupported encoding: retry plain JSON once within the same deadline.
                    if let Ok(raw) = Body(reply).bytes().await {
                        slot.received(raw.len());
                    }
                }
                if let Some(stats) = &slot.traffic {
                    stats
                        .lock()
                        .request(false, &wire.body, wire.body.len(), self.now());
                }
                self.0.http.send(wire).await.map(Body)
            })
            .await
            .map_err(|()| {
                let phase = if wall <= headers {
                    Expired::Total
                } else {
                    Expired::Headers
                };
                self.timeout(phase, timeout, false)
            })?
            .map_err(|_| {
                make(
                    Some(FailureKind::TransportDrop),
                    "Provider connection dropped.",
                    FailureCode::TransportDrop,
                    false,
                )
            })?;
        let status = body.0.status;
        let headers = body.0.headers.clone();
        let windows = rate_windows(&headers, self.0.clock.wall_ms());
        if !windows.is_empty() {
            self.0
                .windows
                .lock()
                .insert(facts.provider.clone(), windows);
        }
        if !(200..300).contains(&status) {
            let raw = self
                .read_before(
                    wall.min(deadline(self.now(), timeout.first_byte)),
                    body.bytes(),
                )
                .await
                .ok()
                .and_then(Result::ok)
                .unwrap_or_default();
            slot.received(raw.len());
            let text = String::from_utf8_lossy(&raw);
            let refusal = str::from_utf8(&raw).ok();
            let refusal = refusal.and_then(|text| foreign::read::<Refusal<'_>>(text).ok());
            let error = refusal.unwrap_or_default().error;
            return Err(self.failed(
                Evidence {
                    status: Some(status),
                    headers: Some(&headers),
                    body: &text,
                    message: "Provider HTTP request failed.",
                    error_type: error.code.as_deref().or(error.kind.as_deref()),
                    ..Evidence::default()
                },
                FailureCode::ProviderHttp,
            ));
        }
        let content_type = headers
            .get(Header::ContentType)
            .map(|s| s.to_ascii_lowercase());
        let sse = style != ApiStyle::CloudCode
            && content_type.as_deref().map_or(streamed, |s| {
                s.contains("text/event-stream") || (streamed && !s.contains("json"))
            });
        self.reduce(Reduction {
            body,
            decoder,
            slot,
            timeout,
            wall,
            sse,
            route: Route {
                provider: facts.provider.clone(),
                model: request.model.clone(),
            },
        })
        .await
    }

    async fn reduce(&self, stream: Reduction<'_>) -> Result<FinalResponse, Failed> {
        let Reduction {
            mut body,
            mut decoder,
            slot,
            timeout,
            wall,
            sse,
            route,
        } = stream;
        decoder.set_http_facts(body.0.status, &body.0.headers);
        let mut watchdog = StreamDeadline::new(self.now(), wall, timeout);
        let mut reader = Reader::default();
        let mut bytes = Vec::new();
        let mut reached = false;
        let reply = loop {
            let (at, phase) = watchdog.next();
            let result = self.read_before(at, body.next()).await;
            let failure = |kind, code, message, reached_output| {
                self.failed(
                    Evidence {
                        kind,
                        message,
                        reached_output,
                        ..Evidence::default()
                    },
                    code,
                )
            };
            let mut events = Vec::new();
            match result {
                Err(()) => return Err(self.timeout(phase, timeout, reached)),
                Ok(Some(Err(_))) => {
                    return Err(failure(
                        Some(FailureKind::Truncated),
                        FailureCode::StreamTruncated,
                        "Provider connection dropped during the response.",
                        reached,
                    ));
                }
                Ok(Some(Ok(chunk))) if !chunk.is_empty() => {
                    slot.received(chunk.len());
                    watchdog.received(self.now());
                    if sse {
                        let framed = reader.feed(&chunk, |event| {
                            events.extend(decoder.feed(event)?);
                            Ok(())
                        });
                        if framed.is_err() {
                            // Events decoded before the bad frame still reach the
                            // caller, so `reached` shows the output it already saw.
                            for event in events.drain(..) {
                                self.emit_event(slot, event, &body.0.headers, &mut reached)
                                    .await?;
                            }
                            return Err(failure(
                                Some(FailureKind::Truncated),
                                FailureCode::StreamTruncated,
                                "Provider stream does not use valid SSE framing.",
                                reached,
                            ));
                        }
                    } else {
                        if bytes.len().saturating_add(chunk.len())
                            > vis_llm_providers::sse::MAX_EVENT_BYTES
                        {
                            return Err(failure(
                                None,
                                FailureCode::ResponseLimit,
                                "Provider response is too large.",
                                reached,
                            ));
                        }
                        bytes.extend_from_slice(&chunk);
                    }
                }
                Ok(Some(Ok(_))) => continue,
                Ok(None) => {
                    if !sse {
                        let reply = core::str::from_utf8(&bytes).ok();
                        let reply = reply
                            .and_then(|data| decoder.feed(Event::Json { name: None, data }).ok());
                        events.extend(reply.ok_or_else(|| {
                            failure(
                                Some(FailureKind::Truncated),
                                FailureCode::StreamTruncated,
                                "Provider response does not use valid JSON.",
                                reached,
                            )
                        })?);
                    }
                    events.extend(decoder.eof());
                    for event in events {
                        self.emit_event(slot, event, &body.0.headers, &mut reached)
                            .await?;
                    }
                    break decoder.response();
                }
            }
            for event in events {
                watchdog.event(self.now(), &event);
                self.emit_event(slot, event, &body.0.headers, &mut reached)
                    .await?;
            }
            // Per-chunk work stays proportional to the chunk: the decoder is
            // read once, by value, only after it reaches its terminal event.
            if decoder.ended() {
                // The next model call then needs no new connection.
                body.0.chunks.as_mut().finish();
                break decoder.response();
            }
        };
        let mut reply = self.finish(reply, route, &body.0.headers, reached)?;
        drop(body);
        if decoder.needs_reasoning_estimate(&reply) {
            messages::estimate_reasoning(&mut reply);
        }
        Ok(reply)
    }

    async fn emit_event(
        &self,
        slot: &Slot,
        event: StreamEvent,
        headers: &Headers,
        reached: &mut bool,
    ) -> Result<(), Failed> {
        if slot.traffic.is_some() {
            slot.output(&event, self.now());
        }
        match &event {
            StreamEvent::Error { failure } => {
                let evidence = Evidence {
                    headers: Some(headers),
                    reached_output: *reached || failure.reached_output,
                    ..Evidence::from(failure)
                };
                return Err(self.failed(evidence, FailureCode::ProviderStream));
            }
            StreamEvent::TextDelta { text, .. } => *reached |= !text.is_empty(),
            StreamEvent::ToolCallDelta { arguments, .. } => *reached |= !arguments.is_empty(),
            StreamEvent::ToolCallStart { .. } | StreamEvent::ToolCallEnd { .. } => *reached = true,
            _ => {}
        }
        if !slot.silent {
            if matches!(
                event,
                StreamEvent::TextDelta { .. }
                    | StreamEvent::ThinkingDelta { .. }
                    | StreamEvent::ToolCallStart { .. }
            ) {
                slot.shown.store(true, Ordering::SeqCst);
            }
            let sent = slot.sent.take();
            if let Some(sent) = sent {
                slot.emit(ProviderFrame::Cache(sent)).await;
            }
            slot.emit(ProviderFrame::Event(event)).await;
        }
        Ok(())
    }

    fn finish(
        &self,
        mut reply: FinalResponse,
        route: Route,
        headers: &Headers,
        reached: bool,
    ) -> Result<FinalResponse, Failed> {
        let anthropic = matches!(
            route.provider.as_str(),
            "anthropic" | "anthropic-coding-plan"
        );
        if let Some(selected) = &mut reply.route {
            selected.provider = route.provider;
        } else {
            reply.route = Some(route);
        }
        let recover = |mut failure: Failed| {
            failure.recovery = Some(Box::new(Recovery {
                served: reply.route.clone(),
                fallback: reply.continuation.model_fallback.clone(),
                usage: reply.usage.clone(),
                ..Recovery::default()
            }));
            failure
        };
        if matches!(
            reply.continuation.terminal_kind,
            Some(TerminalKind::Truncated | TerminalKind::Failed) | None
        ) {
            return Err(recover(self.failed(
                Evidence {
                    kind: Some(FailureKind::Truncated),
                    headers: Some(headers),
                    message: "Provider stream ended without a terminal answer.",
                    reached_output: reached,
                    ..Evidence::default()
                },
                FailureCode::StreamTruncated,
            )));
        }
        if anthropic && let Some(reason) = reply.continuation.raw_finish_reason.as_deref() {
            let stop = match FailureCode::from_wire(reason) {
                Some(code @ FailureCode::ModelContextWindowExceeded) => Some((
                    code,
                    FailureKind::ContextOverflow,
                    "Claude reached its context window.",
                )),
                Some(code @ FailureCode::SchemaEnforcementFailed) => Some((
                    code,
                    FailureKind::SchemaEnforcementFailed,
                    "Claude could not satisfy the requested schema.",
                )),
                _ => None,
            };
            if let Some((code, kind, message)) = stop {
                return Err(recover(self.failed(
                    Evidence {
                        kind: Some(kind),
                        headers: Some(headers),
                        message,
                        reached_output: reached,
                        ..Evidence::default()
                    },
                    code,
                )));
            }
        }
        let stopped = match &reply.finish {
            // A paused turn goes on with the next request.
            Some(FinishReason::Other(reason)) if reason != "pause_turn" => Some(reason.as_str()),
            Some(FinishReason::Incomplete) => Some("incomplete"),
            _ => None,
        };
        if let Some(reason) = stopped {
            let is_transient = [
                "error",
                "network_error",
                "incomplete",
                "malformed_response",
                "malformed_function_call",
                "unexpected_tool_call",
            ]
            .iter()
            .any(|name| reason.eq_ignore_ascii_case(name));
            let message =
                format!("The provider stopped the reply with the finish reason \"{reason}\".");
            return Err(recover(self.failed(
                Evidence {
                    kind: is_transient.then_some(FailureKind::Incomplete),
                    headers: Some(headers),
                    message: &message,
                    reached_output: reached,
                    ..Evidence::default()
                },
                FailureCode::ProviderFinishReason,
            )));
        }
        if matches!(
            reply.finish,
            Some(FinishReason::Refusal | FinishReason::ContentFilter)
        ) {
            let mut failure = self.failed(
                Evidence {
                    kind: Some(FailureKind::Refusal),
                    headers: Some(headers),
                    stop_details: reply.continuation.stop_details.as_ref(),
                    message: "The provider refused this request.",
                    reached_output: reached,
                    ..Evidence::default()
                },
                FailureCode::Refusal,
            );
            failure.thread_refusal = reply.finish == Some(FinishReason::Refusal);
            return Err(recover(failure));
        }
        Ok(reply)
    }
}

struct Reduction<'a> {
    body: Body,
    decoder: Box<dyn StreamCodec>,
    slot: &'a Slot,
    timeout: Timeouts,
    wall: u64,
    sse: bool,
    route: Route,
}

#[cfg(test)]
mod account_tests;
#[cfg(test)]
mod output_tests;
#[cfg(test)]
mod prefix_tests;
#[cfg(test)]
mod recovery_tests;

#[cfg(test)]
mod duplicate_tests {
    use super::*;
    use crate::Resolved;
    use std::collections::VecDeque;
    use std::sync::atomic::{AtomicU32, AtomicU64, Ordering};
    use vis_codec::lock::Lock;
    use vis_engine::transcript::text_message;
    use vis_llm_providers::{
        canonical::Role,
        ports::{Abort, ByteStream, HttpResponse, PortError},
    };

    #[derive(Default)]
    struct Time(AtomicU64);
    impl ClockPort for Time {
        fn wall_ms(&self) -> i64 {
            0
        }
        fn monotonic_ms(&self) -> u64 {
            self.0.load(Ordering::SeqCst)
        }
    }
    impl TimerPort for Time {
        fn sleep_ms(&self, _: u64) -> BoxFuture<'_, ()> {
            Box::pin(async {})
        }
    }
    struct Chunks(Arc<Lock<VecDeque<Vec<u8>>>>);
    impl ByteStream for Chunks {
        fn poll_chunk(
            self: Pin<&mut Self>,
            _: &mut Context<'_>,
        ) -> Poll<Option<Result<Vec<u8>, PortError>>> {
            Poll::Ready(self.0.lock().pop_front().map(Ok))
        }
    }
    struct NoAbort;
    impl Abort for NoAbort {
        fn abort(&self) {}
    }
    struct Http;
    impl HttpPort for Http {
        fn send(&self, _: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
            let body = br#"{"choices":[{"index":0,"message":{"role":"assistant","content":"hi"},"finish_reason":"stop"}]}"#.to_vec();
            Box::pin(async move {
                Ok(HttpResponse {
                    status: 200,
                    headers: Headers::from([(Header::ContentType, "application/json".into())]),
                    chunks: Box::pin(Chunks(Arc::new(Lock::new(VecDeque::from([body]))))),
                    abort: Box::new(NoAbort),
                })
            })
        }
    }
    impl Credentials for Http {
        fn resolve<'a>(
            &'a self,
            _: &'a str,
            _: Option<&'a str>,
        ) -> BoxFuture<'a, Result<Resolved, CredentialError>> {
            Box::pin(async {
                Ok(Resolved {
                    credential: Some("k".into()),
                    ..Resolved::default()
                })
            })
        }
    }
    fn ready<T>(work: impl Future<Output = T>) -> T {
        let mut work = std::pin::pin!(work);
        match work
            .as_mut()
            .poll(&mut Context::from_waker(std::task::Waker::noop()))
        {
            Poll::Ready(result) => result,
            Poll::Pending => panic!("expected a scripted result"),
        }
    }

    #[test]
    fn fallback_spend_uses_each_models_rates_once() {
        use vis_llm_providers::canonical::{ModelFallback, Usage};
        let http = Arc::new(Http);
        let time = Arc::new(Time::default());
        let driver = ModelDriver::builder(
            Configured::default(),
            http.clone(),
            time.clone(),
            time,
            http,
        )
        .build();
        let model = |name: &str, rate| Model {
            pricing: Some(Pricing::new(rate, rate)),
            ..Model::from_name(name)
        };
        let def = Definition {
            id: "anthropic".into(),
            models: vec![model("first", 4.0), model("second", 5.0)],
            ..Default::default()
        };
        let target = Target {
            def: &def,
            model: &def.models[0],
            account: None,
        };
        let mut provider = def.row(&driver.0.catalog, &[]);
        provider.models = def.models.clone().into();
        let route = Route {
            provider: def.id.clone(),
            model: "second".into(),
        };
        let usage = Usage {
            input: 1_000_000,
            ..Usage::default()
        };
        let fallback = ModelFallback {
            from: "first".into(),
            to: route.model.clone(),
            category: Some("bio".into()),
            declined: vec![("first".into(), usage.clone())],
        };
        driver.charge_pick(
            &[provider],
            target,
            Some(&route),
            Some(&usage),
            Some(&fallback),
        );
        let (tokens, cost) = *driver.0.spend.lock();
        assert_eq!(tokens, 2_000_000);
        assert!((cost - 9.0).abs() < 1e-10);
    }

    #[test]
    fn anthropic_stops_preserve_usage_and_block_partial_results() {
        let http = Arc::new(Http);
        let time = Arc::new(Time::default());
        let driver = ModelDriver::builder(
            Configured::default(),
            http.clone(),
            time.clone(),
            time,
            http,
        )
        .build();
        for (raw, category) in [
            (
                "model_context_window_exceeded",
                Category::ContextLengthExceeded,
            ),
            ("schema_enforcement_failed", Category::InvalidRequest),
            ("refusal", Category::ContentFiltered),
        ] {
            let route = Route {
                provider: "anthropic".into(),
                model: "claude-opus-5-6".into(),
            };
            let mut stream = messages::Stream::new(
                &CanonicalRequest {
                    model: route.model.clone(),
                    stream: true,
                    ..Default::default()
                },
                &ProviderFacts {
                    provider: route.provider.clone(),
                    ..Default::default()
                },
            );
            for data in [
                serde_json::json!({"type":"message_start","message":{"usage":{"input_tokens":412}}}),
                serde_json::json!({"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"partial","name":"read","input":{}}}),
                serde_json::json!({"type":"content_block_stop","index":0}),
                serde_json::json!({"type":"message_delta","delta":{"stop_reason":raw},"usage":{"output_tokens":13}}),
                serde_json::json!({"type":"message_stop"}),
            ] {
                let data = &data.to_string();
                stream.feed(Event::Json { name: None, data }).unwrap();
            }
            let reply = stream.response();
            assert!(
                reply
                    .parts
                    .iter()
                    .any(|part| matches!(part.content, Content::ToolCall(_)))
            );
            let failure = driver
                .finish(reply, route, &Headers::default(), true)
                .unwrap_err()
                .into_failure();
            assert_eq!(failure.classification.category, category);
            if raw == "schema_enforcement_failed" {
                assert!(
                    serde_json::json!(failure.card("id", None, "schema"))["next_step"]
                        .as_str()
                        .unwrap()
                        .starts_with("Retry")
                );
            }
            assert_eq!(failure.recovery.usage.unwrap().output, 13);
        }
        let mut def = Definition {
            id: "anthropic".into(),
            ..Default::default()
        };
        assert_eq!(driver.timeouts(&def).wall, 0);
        def.network.timeout_ms = Some(5000);
        assert_eq!(driver.timeouts(&def).wall, 5000);
    }

    #[test]
    fn a_repeated_provider_id_routes_once() {
        let http = Arc::new(Http);
        let time = Arc::new(Time::default());
        let config = Configured {
            providers: vec![
                Definition {
                    id: "dup".into(),
                    models: vec![Model::from_name("one")],
                    ..Definition::default()
                },
                Definition {
                    id: "dup".into(),
                    models: vec![Model::from_name("two")],
                    ..Definition::default()
                },
            ],
            ..Configured::default()
        };
        let driver =
            ModelDriver::builder(config, http.clone(), time.clone(), time, http.clone()).build();
        let call = CallRequest {
            run: Run {
                run_id: "run".into(),
                session_id: "session".into(),
                turn_id: "turn".into(),
            },
            iteration: 0,
            route: None,
            attempt: 0,
            request: CanonicalRequest {
                model: "one".into(),
                messages: vec![text_message(Role::User, "hi")],
                stream: false,
                ..CanonicalRequest::default()
            }
            .into(),
            extra_body: None,
            reasoning_default: None,
            standing_context: None,
            turn_features: None,
            cache: None,
            history: None,
        };
        assert_eq!(
            driver
                .fleet()
                .iter()
                .map(|p| p.id.as_str())
                .collect::<Vec<_>>(),
            ["dup"],
            "a repeated provider ID must reach the fleet once"
        );
        let mut frames = ready(driver.request(call)).unwrap();
        loop {
            match ready(poll_fn(|cx| frames.as_mut().poll_frame(cx))).expect("frame") {
                ProviderFrame::Reply(reply) => {
                    assert_eq!(reply.parts.len(), 1);
                    assert!(
                        matches!(&reply.parts[0].content, Content::Text { text } if text == "hi")
                    );
                    return;
                }
                ProviderFrame::Failure(error) => panic!("{error:?}"),
                ProviderFrame::Classified(error) => panic!("{error:?}"),
                ProviderFrame::Retry(_) => panic!("unexpected retry frame"),
                ProviderFrame::Event(_) => {}
                ProviderFrame::Cache(_) => {}
            }
        }
    }

    /// Streams one text delta, then a frame that is not valid SSE JSON.
    struct BadFrame(AtomicU32);
    impl HttpPort for BadFrame {
        fn send(&self, _: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
            self.0.fetch_add(1, Ordering::SeqCst);
            // One chunk: the good event and the bad frame arrive together.
            let chunks = VecDeque::from([
                b"data: {\"choices\":[{\"index\":0,\"delta\":{\"content\":\"hi\"}}]}\n\ndata: {not json\n\n".to_vec(),
            ]);
            Box::pin(async move {
                Ok(HttpResponse {
                    status: 200,
                    headers: Headers::from([(Header::ContentType, "text/event-stream".into())]),
                    chunks: Box::pin(Chunks(Arc::new(Lock::new(chunks)))),
                    abort: Box::new(NoAbort),
                })
            })
        }
    }

    #[test]
    fn a_bad_sse_frame_after_output_keeps_the_output_and_is_retried() {
        let http = Arc::new(BadFrame(AtomicU32::new(0)));
        let time = Arc::new(Time::default());
        let config = Configured {
            providers: vec![Definition {
                id: "p".into(),
                models: vec![Model::from_name("one")],
                ..Definition::default()
            }],
            ..Configured::default()
        };
        let driver =
            ModelDriver::builder(config, http.clone(), time.clone(), time, Arc::new(Http)).build();
        let call = CallRequest {
            run: Run {
                run_id: "run".into(),
                session_id: "session".into(),
                turn_id: "turn".into(),
            },
            iteration: 0,
            route: None,
            attempt: 0,
            request: CanonicalRequest {
                model: "one".into(),
                messages: vec![text_message(Role::User, "hi")],
                stream: true,
                ..CanonicalRequest::default()
            }
            .into(),
            extra_body: None,
            reasoning_default: None,
            standing_context: None,
            turn_features: None,
            cache: None,
            history: None,
        };
        let mut frames = ready(driver.request(call)).unwrap();
        let mut text = String::new();
        let mut retries = 0;
        let failure = loop {
            match ready(poll_fn(|cx| frames.as_mut().poll_frame(cx))).expect("frame") {
                ProviderFrame::Event(StreamEvent::TextDelta { text: delta, .. }) => {
                    text.push_str(&delta)
                }
                ProviderFrame::Event(_) | ProviderFrame::Cache(_) => {}
                ProviderFrame::Retry(_) => {
                    retries += 1;
                    text.clear();
                }
                ProviderFrame::Classified(failure) => break failure,
                other => panic!("unexpected frame {other:?}"),
            }
        };
        assert_eq!(
            text, "hi",
            "the delta decoded before the bad frame must arrive"
        );
        assert_eq!(failure.stream.known(), Some(FailureCode::StreamTruncated));
        assert!(failure.stream.reached_output);
        assert_eq!((http.0.load(Ordering::SeqCst), retries), (4, 3));
    }
}
