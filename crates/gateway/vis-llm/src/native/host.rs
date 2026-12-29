use crate::native::{
    NativeHttp,
    calibration::{self, CalibrationFile},
    credentials::NativeCredentials,
    routes::Routes,
};
use crate::{Configured, Definition, ModelDriver, Observer, RetryPolicy, Timeouts};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::PathBuf,
    sync::Arc,
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};
use tokio::net::TcpListener;
use vis_contract::{
    config::{ConfiguredModel, ConfiguredProvider, DefaultModels},
    provider::{AuthStatus, LimitsReport, PricingSource},
    sessions::ModelPref,
    settings::RouterEdit,
};
use vis_gateway_core::{
    ApiError,
    extensions::ProviderBindings,
    services::{ApiFuture, Probe, ProviderRoutes, Routing},
    store::{ModelPin, SessionFacts},
};
use vis_llm_providers::{
    catalog::Model,
    ports::{BoxFuture, ClockPort, EntropyPort, HttpPort, PortError, TimerPort},
    presets::{ApiStyle, AuthKind, effective_style, preset},
    router::Provider,
};

#[derive(Clone, Debug, Default)]
pub struct ProviderConfig {
    pub providers: Vec<ConfiguredProvider>,
    pub default_models: DefaultModels,
    pub suppressed: Vec<String>,
    /// `provider_accounts` from `state.yml`: account order and labels.
    pub accounts: crate::native::accounts::AccountOrder,
}

#[derive(Clone, Default)]
pub struct OAuthClient {
    pub id: String,
    pub secret: Option<String>,
}

impl std::fmt::Debug for OAuthClient {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("OAuthClient").finish_non_exhaustive()
    }
}

/// One more secret of a provider entry: a half of an Alibaba AccessKey.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SecretField {
    AccessKeyId,
    AccessKeySecret,
}

#[derive(Clone)]
pub enum ConfigChange {
    Add(Box<ConfiguredProvider>),
    Remove(String),
    Key(String, Option<String>),
    Secret(String, SecretField, Option<String>),
    Thinking(RouterEdit),
    /// The account rows of one provider kind, in order. Empty removes them.
    Accounts(String, Vec<crate::native::accounts::AccountEntry>),
}
impl std::fmt::Debug for ConfigChange {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("ConfigChange").finish_non_exhaustive()
    }
}

/// Public metadata from an installed registration. Do not include credentials.
#[derive(Debug)]
pub struct ProjectProviderRow {
    pub provider: Provider,
    /// The list leaves it out until the configuration names it.
    pub is_hidden: bool,
    pub auth: Option<AuthKind>,
    pub status: AuthStatus,
    pub limits: LimitsReport,
}

/// The config owner keeps file keys and the store owner commits model pins.
/// The SDK view owner supplies opaque vault handles, not environment names.
pub trait HostHooks: Send + Sync {
    fn change(&self, _change: ConfigChange) -> ApiFuture<'_, ()> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "configuration-unavailable",
                "The provider configuration cannot be saved.",
            ))
        })
    }
    /// Read the effective fleet after a machine-config write. In-memory hosts
    /// leave this absent and keep the route's change.
    fn configured_fleet(&self) -> ApiFuture<'_, Option<ProviderConfig>> {
        Box::pin(async { Ok(None) })
    }
    fn session_pin(&self, _id: String, _pin: Option<ModelPref>) -> ApiFuture<'_, ()> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "store-unavailable",
                "The session model cannot be saved.",
            ))
        })
    }
    fn session_default(
        &self,
        _session: &SessionFacts,
        global: Option<ModelPin>,
    ) -> ApiFuture<'_, Option<ModelPin>> {
        Box::pin(async { Ok(global) })
    }
    /// Project rows may replace machine rows with the same ID. Unknown sessions
    /// return no rows. The host owns probe and cache state for each registration.
    fn project_fleet<'a>(
        &'a self,
        _session: &'a str,
        _probe: Probe,
    ) -> ApiFuture<'a, Vec<ProjectProviderRow>> {
        Box::pin(async { Ok(Vec::new()) })
    }

    /// The project of a session, the key of its project providers' health (rule 6).
    /// Unknown sessions and hosts without projects have none.
    fn project_key<'a>(&'a self, _session: &'a str) -> ApiFuture<'a, Option<String>> {
        Box::pin(async { Ok(None) })
    }

    /// Lease the reviewed registry of one live session. Unknown sessions have none.
    fn project_bindings<'a>(
        &'a self,
        _session: &'a str,
    ) -> ApiFuture<'a, Option<Arc<dyn ProviderBindings>>> {
        Box::pin(async { Ok(None) })
    }

    /// Resolve a live session to an installed provider registration in its project.
    /// A returned adapter owns its authorization state and must use machine storage.
    /// Do not construct this adapter from a URL or command in session root config.
    fn project_provider<'a>(
        &'a self,
        session: &'a str,
        id: &'a str,
    ) -> ApiFuture<'a, Option<Arc<dyn ProviderRoutes>>> {
        Box::pin(async move {
            let Some(bindings) = self.project_bindings(session).await? else {
                return Ok(None);
            };
            Ok(crate::native::routes::bound_provider(bindings, id))
        })
    }
    fn reveal_secret(&self, _handle: String) -> ApiFuture<'_, Option<String>> {
        Box::pin(async { Ok(None) })
    }
    fn forget_secret(&self, _handle: String) -> ApiFuture<'_, bool> {
        Box::pin(async { Ok(false) })
    }
}
impl HostHooks for () {}

/// Supplies an IPv4 loopback listener for a registered callback port.
pub type BindCallback = Arc<dyn Fn(u16) -> BoxFuture<'static, Option<TcpListener>> + Send + Sync>;

/// Read an existing Copilot CLI sign-in. This port never writes it.
pub type CopilotKeychain = Arc<dyn Fn() -> BoxFuture<'static, Option<String>> + Send + Sync>;

#[derive(Clone)]
pub struct NativeOptions {
    pub vis_home: PathBuf,
    pub oauth_clients: BTreeMap<String, OAuthClient>,
    pub hooks: Arc<dyn HostHooks>,
    pub observer: Arc<dyn Observer>,
    pub timeouts: Timeouts,
    pub retry: RetryPolicy,
    pub bind_callback: BindCallback,
    /// PKCE provider IDs whose configured OAuth clients register the Vis app URI.
    pub app_callbacks: BTreeSet<String>,
    /// A machine-selected GitHub Enterprise Server domain, not a provider URL.
    pub copilot_enterprise_domain: Option<String>,
    pub copilot_keychain: Option<CopilotKeychain>,
    /// The longest wait between two questions of a device sign-in. The provider names the
    /// wait, and a test does not take that long.
    pub longest_poll: Duration,
}
impl NativeOptions {
    pub fn new(vis_home: PathBuf) -> Self {
        Self {
            vis_home,
            oauth_clients: BTreeMap::new(),
            hooks: Arc::new(()),
            observer: Arc::new(()),
            timeouts: Timeouts::default(),
            retry: RetryPolicy::default(),
            app_callbacks: BTreeSet::new(),
            copilot_enterprise_domain: None,
            copilot_keychain: None,
            longest_poll: Duration::MAX,
            bind_callback: Arc::new(|port| {
                Box::pin(async move {
                    TcpListener::bind((std::net::Ipv4Addr::LOCALHOST, port))
                        .await
                        .ok()
                })
            }),
        }
    }
}
impl std::fmt::Debug for NativeOptions {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("NativeOptions").finish_non_exhaustive()
    }
}

#[derive(Clone)]
pub struct NativeProviders {
    pub driver: ModelDriver,
    pub routing: Arc<dyn Routing>,
    pub routes: Arc<dyn ProviderRoutes>,
    /// Speech engines of the configured providers.
    pub speech: Arc<dyn vis_gateway_core::ports::RemoteSpeech>,
}
impl std::fmt::Debug for NativeProviders {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("NativeProviders").finish_non_exhaustive()
    }
}

pub fn native_providers(config: ProviderConfig, options: NativeOptions) -> NativeProviders {
    native_providers_with_http(config, options, Arc::new(NativeHttp::default()))
}

/// Share the outbound transport with the other services that the host installs.
pub fn native_providers_with_http(
    config: ProviderConfig,
    options: NativeOptions,
    http: Arc<dyn HttpPort>,
) -> NativeProviders {
    let (driver, routes) = native_routes(config, options, http);
    NativeProviders {
        driver,
        routing: routes.clone(),
        speech: routes.clone(),
        routes,
    }
}

/// The driver and the routes, typed, so tests in this crate can read the route state.
pub(crate) fn native_routes(
    config: ProviderConfig,
    options: NativeOptions,
    http: Arc<dyn HttpPort>,
) -> (ModelDriver, Arc<Routes>) {
    let time = Arc::new(NativeTime::new(options.longest_poll));
    let threads = Arc::new(crate::native::threads::ThreadFiles::new(&options.vis_home));
    let saved = calibration::load(&options.vis_home);
    let learned = Arc::new(CalibrationFile::new(&options.vis_home, time.clone()));
    let home = options.vis_home.clone();
    let credentials = Arc::new(NativeCredentials::new(
        options.vis_home,
        options.oauth_clients,
        options.copilot_enterprise_domain,
        options.copilot_keychain,
        http.clone(),
        time.clone(),
    ));
    credentials.configure(config);
    let driver = ModelDriver::builder(
        credentials.fleet(),
        http.clone(),
        time.clone(),
        time.clone(),
        credentials.clone(),
    )
    .with_policy(options.observer, options.timeouts)
    .with_retry_policy(options.retry)
    .with_descriptions(home.join("image-descriptions"))
    .with_thread_cursors(threads)
    .with_calibration(saved, learned);
    #[cfg(feature = "native-websocket")]
    let driver = driver.with_websocket(Arc::new(crate::native::NativeWebSocket::default()));
    let driver = driver.build();
    let routes = Routes::new(
        driver.clone(),
        credentials,
        http,
        time,
        options.hooks,
        options.bind_callback,
        options.app_callbacks,
    );
    (driver, routes)
}

#[derive(Debug)]
pub(crate) struct NativeTime {
    start: Instant,
    longest_poll: Duration,
}
impl NativeTime {
    pub(crate) fn new(longest_poll: Duration) -> Self {
        Self {
            start: Instant::now(),
            longest_poll,
        }
    }
    /// Wait as long as a device sign-in asks for.
    pub(crate) async fn poll_wait(&self, asked_ms: u64) {
        tokio::time::sleep(Duration::from_millis(asked_ms).min(self.longest_poll)).await;
    }
}
impl ClockPort for NativeTime {
    fn wall_ms(&self) -> i64 {
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .ok()
            .and_then(|d| d.as_millis().try_into().ok())
            .unwrap_or_default()
    }
    fn monotonic_ms(&self) -> u64 {
        self.start
            .elapsed()
            .as_millis()
            .try_into()
            .unwrap_or(u64::MAX)
    }
}
impl TimerPort for NativeTime {
    fn sleep_ms(&self, duration: u64) -> BoxFuture<'_, ()> {
        Box::pin(tokio::time::sleep(Duration::from_millis(duration)))
    }
}
impl EntropyPort for NativeTime {
    fn fill(&self, bytes: &mut [u8]) -> Result<(), PortError> {
        getrandom::fill(bytes).map_err(|_| PortError::Unavailable)
    }
}

fn style(word: Option<&str>) -> Option<ApiStyle> {
    word.and_then(ApiStyle::from_word)
}

impl From<&ConfiguredProvider> for Definition {
    fn from(entry: &ConfiguredProvider) -> Self {
        let options = &entry.options;
        let responses_path = options.responses_path.clone();
        Self {
            id: entry.id.clone(),
            project: false,
            base_url: entry.base_url.clone(),
            style: if entry.api_style.is_some()
                || entry.compatibility.is_some()
                || responses_path.is_some()
            {
                Some(effective_style(
                    style(entry.api_style.as_deref()),
                    style(entry.compatibility.as_deref()),
                    None,
                    preset(&entry.id).map(|p| p.style),
                    responses_path.as_deref(),
                ))
            } else {
                None
            },
            models: entry.models.iter().map(model).collect(),
            responses_path,
            extra_body: options.extra_body.clone(),
            extra_headers: options
                .headers
                .iter()
                .filter_map(|(k, v)| Some((k.as_str(), v.as_str()?.to_owned())))
                .collect(),
            reasoning_level: entry.reasoning_level.clone(),
            reasoning_effort: entry.reasoning_effort.clone(),
            network: options.network.clone(),
        }
    }
}

fn model(entry: &ConfiguredModel) -> Model {
    let options = entry.options.clone();
    Model {
        name: entry.name.clone(),
        label: options.label,
        style: style(entry.api_style.as_deref()),
        context: entry.context,
        input_limit: entry.input_limit,
        output_limit: entry.output_limit,
        reasoning: options.is_reasoning_supported,
        tool_call: options.is_tools_supported,
        parallel_tools: options.is_parallel_tool_calls_supported,
        vision: options.is_vision_supported,
        tokenizer: options.tokenizer,
        pricing_source: options.pricing.as_ref().map(|_| PricingSource::Provider),
        pricing: options.pricing,
        ..Model::default()
    }
}

pub(crate) fn configured(config: &ProviderConfig) -> Configured {
    Configured {
        providers: config.providers.iter().map(Definition::from).collect(),
        default_models: config.default_models.clone(),
    }
}

pub(crate) fn sdk_error(code: &'static str, text: &str) -> ApiError {
    ApiError::new(400, code, text)
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_contract::foreign;

    #[test]
    fn a_documented_format_name_selects_the_api() {
        for (word, style) in [
            ("openai-responses", ApiStyle::Responses),
            ("chat-completions", ApiStyle::Chat),
            ("claude", ApiStyle::Messages),
            ("google", ApiStyle::Gemini),
        ] {
            let provider = ConfiguredProvider {
                id: "example".into(),
                compatibility: Some(word.into()),
                models: vec![ConfiguredModel {
                    name: "example".into(),
                    api_style: Some(word.into()),
                    ..ConfiguredModel::default()
                }],
                ..ConfiguredProvider::default()
            };
            let provider = Definition::from(&provider);
            assert_eq!(provider.style, Some(style), "{word}");
            assert_eq!(provider.models[0].style, Some(style), "{word}");
        }
    }

    #[test]
    fn uses_valid_config_model_capability_keys() {
        let config = ConfiguredModel {
            name: "example".into(),
            options: foreign::view(serde_json::json!({
                "is_reasoning_supported": true,
                "is_tools_supported": true,
                "is_vision_supported": true,
                "is_parallel_tool_calls_supported": false,
            })),
            ..ConfiguredModel::default()
        };
        let model = model(&config);
        assert_eq!(model.reasoning, Some(true));
        assert_eq!(model.tool_call, Some(true));
        assert_eq!(model.vision, Some(true));
        assert_eq!(model.parallel_tools, Some(false));
    }
}
