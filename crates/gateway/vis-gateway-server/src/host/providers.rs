use crate::store::NativeStore;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{borrow::Cow, io, path::PathBuf, sync::Arc};

use vis_config::{
    Config, ConfigError, ConfigSources, Tier,
    document::{self, Key},
};
use vis_contract::{
    config::DefaultModels,
    foreign::{self, trimmed, word},
    open::fields_of,
    sessions::ModelPref,
    settings::ThinkingSetting,
};
use vis_engine::driver::Run;
use vis_gateway_core::{
    ApiError,
    services::{ApiFuture, Configuration, Routing},
    store::{Binding, ModelPin, SessionFacts, Store as _},
};
use vis_llm::native::accounts::{self, AccountEntry, AccountOrder};
use vis_llm::native::{
    ConfigChange, HostHooks, NativeOptions, NativeProviders, OAuthClient, ProviderConfig,
    SecretField, native_providers_with_http,
};
use vis_llm::{Measurement, Observer};
use vis_llm_providers::{ports::HttpPort, router::RouterOptions};

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(super) mod project;

pub(super) async fn start(
    mut config: Configuration,
    store: Arc<NativeStore>,
    http: Arc<dyn HttpPort>,
    owned_stdio: bool,
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    runtime: Arc<super::runtime::Installed>,
) -> io::Result<NativeProviders> {
    // Provider keys and key commands are machine configuration, never project input.
    let root = config.paths.root.take();
    let hooks = Arc::new(Hooks {
        config,
        owned_root: root.filter(|_| owned_stdio),
        store,
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        runtime,
    });
    let config = hooks.read().await.map_err(io::Error::other)?;
    let providers = hooks
        .provider_config(&config)
        .await
        .map_err(io::Error::other)?;
    let mut options = native_options(PathBuf::from(&hooks.config.paths.home), &config);
    options.hooks = hooks;
    options.observer = Arc::new(Journal);
    let providers = native_providers_with_http(providers, options, http);
    if !owned_stdio {
        crate::server::spawn(Box::pin(refresh_limits(Arc::downgrade(&providers.routing))));
    }
    Ok(providers)
}

fn native_options(home: PathBuf, config: &Config) -> NativeOptions {
    let mut options = NativeOptions::new(home);
    options.copilot_enterprise_domain = nonblank_env("VIS_COPILOT_ENTERPRISE_DOMAIN");
    #[cfg(target_os = "macos")]
    if let Some(path) = std::env::var_os("VIS_COPILOT_KEYCHAIN") {
        options.copilot_keychain = vis_llm::native::macos_copilot_keychain(PathBuf::from(path));
    }
    // Public desktop client IDs from the pinned provider registrations.
    options.oauth_clients = [
        (
            "anthropic-coding-plan",
            "9d1c250a-e61b-44d9-88ed-5944d1962f5e",
            None,
        ),
        ("openai-codex", "app_EMoamEEZ73f0CkXaXp7hrann", None),
        ("github-copilot", "Iv1.b507a08c87ecfe98", None),
        (
            "antigravity",
            "1071006060591-tmhssin2h21lcre235vtolojh4g403ep.apps.googleusercontent.com",
            std::env::var("VIS_ANTIGRAVITY_CLIENT_SECRET").ok(),
        ),
    ]
    .into_iter()
    .map(|(provider, id, secret)| {
        (
            provider.into(),
            OAuthClient {
                id: id.into(),
                secret,
            },
        )
    })
    .collect();
    // The operator must supply a client registered for the Vis app URI. Do not
    // send that URI to the stock loopback clients, or change device flows.
    for (provider, id_var, secret_var) in APP_CLIENT_ENV {
        let id = nonblank_env(id_var);
        let secret = nonblank_env(secret_var);
        set_app_client(&mut options, provider, id, secret);
    }
    {
        let RouterConfig { router } = foreign::view(config.expanded());
        options.timeouts = options.timeouts.overlay(&router.network);
        options.retry = options.retry.overlay(router);
    }
    options
}

async fn refresh_limits(routing: std::sync::Weak<dyn Routing>) {
    let interval = std::time::Duration::from_millis(vis_llm_providers::limits::REFRESH_MS);
    while let Some(router) = routing.upgrade() {
        let next = tokio::time::sleep(interval);
        router.refresh_limits().await;
        drop(router);
        next.await;
    }
}

// An owned engine can use an anonymous loopback provider from its working directory.
// Do not expand project environment values or resolve machine credentials for it.
fn owned_loopback(raw: &Value) -> Option<vis_config::ProviderConfig> {
    let mut file = vis_config::ProviderConfig::read(raw);
    file.providers.retain(|entry| {
        entry.api_key.is_none()
            && entry.api_key_command.is_none()
            && vis_llm_providers::presets::preset(&entry.id).is_none()
            && entry.base_url.as_deref().is_some_and(|url| {
                url.parse::<hyper::Uri>().ok().is_some_and(|uri| {
                    matches!(uri.scheme_str(), Some("http" | "https"))
                        && uri.authority().is_some_and(|a| {
                            !a.as_str().contains('@')
                                && a.host()
                                    .trim_matches(['[', ']'])
                                    .parse::<std::net::IpAddr>()
                                    .is_ok_and(|ip| ip.is_loopback())
                        })
                })
            })
    });
    // Headers for native providers are host configuration, not overlay input.
    for entry in &mut file.providers {
        entry.options.headers.clear();
    }
    (!file.providers.is_empty()).then_some(file)
}

#[cfg(test)]
#[test]
fn owned_overlay_admits_only_anonymous_custom_loopback_providers() {
    use serde_json::json;
    let raw = json!({"providers":[
        {"id":"local", "base_url":"http://127.0.0.1:321/v1", "models":["test-model"]},
        {"id":"outside", "base_url":"https://example.invalid/v1"},
        {"id":"user-info", "base_url":"http://x@127.0.0.1:321/v1"},
        {"id":"key", "base_url":"http://127.0.0.1:321/v1", "api_key":"${MACHINE_KEY}"},
        {"id":"command", "base_url":"http://127.0.0.1:321/v1", "api_key_command":["do-not-start"]},
        {"id":"openai", "base_url":"http://127.0.0.1:321/v1"}
    ]});
    let file = owned_loopback(&raw).unwrap();
    assert_eq!(file.providers.len(), 1);
    assert_eq!(file.providers[0].id, "local");
    assert_eq!(file.providers[0].models[0].name, "test-model");
}

const APP_CLIENT_ENV: [(&str, &str, &str); 2] = [
    (
        "anthropic-coding-plan",
        "VIS_ANTHROPIC_APP_CLIENT_ID",
        "VIS_ANTHROPIC_APP_CLIENT_SECRET",
    ),
    (
        "antigravity",
        "VIS_ANTIGRAVITY_APP_CLIENT_ID",
        "VIS_ANTIGRAVITY_APP_CLIENT_SECRET",
    ),
];

fn nonblank_env(key: &str) -> Option<String> {
    let value = std::env::var(key).ok()?;
    (!value.trim().is_empty()).then_some(value)
}

fn set_app_client(
    options: &mut NativeOptions,
    provider: &str,
    id: Option<String>,
    secret: Option<String>,
) {
    if let Some(id) = id {
        options
            .oauth_clients
            .insert(provider.into(), OAuthClient { id, secret });
        options.app_callbacks.insert(provider.into());
    }
}

/// The project of a session: its canonical root, else the session itself. Project providers
/// keep their health under this key, so every turn of the project sees it (rule 6).
pub(in crate::host) fn project_key(session: Binding<'_>) -> String {
    session.root.map_or_else(
        || session.id.to_owned(),
        |root| {
            let path = std::path::Path::new(root);
            path.canonicalize()
                .unwrap_or_else(|_| path.into())
                .to_string_lossy()
                .into_owned()
        },
    )
}

/// The model that the project of a session names, else `global`. The host opens
/// no file in the project of a member.
async fn project_default(
    config: &Configuration,
    root: Option<String>,
    is_member: bool,
    global: Option<ModelPin>,
) -> Result<Option<ModelPin>, ApiError> {
    if is_member {
        return Ok(global);
    }
    let Some(root) = root else {
        return Ok(None);
    };
    let mut paths = config.paths.clone();
    paths.root = Some(root);
    let config = Config::read(config.files.clone(), paths, ConfigSources::default())
        .await
        .map_err(config_error)?;
    let chosen: DefaultModels = foreign::view(config.layer(Tier::Overlay));
    let Some(model) = chosen.default_model.as_deref() else {
        return Ok(global);
    };
    let (provider, model) = match chosen.default_provider.as_deref() {
        Some(provider) => (provider, model),
        None => match model.split_once('/') {
            Some(pair) => pair,
            None => match &global {
                Some(pin) => (pin.provider.as_str(), model),
                None => return Ok(None),
            },
        },
    };
    Ok(Some(ModelPin {
        provider: provider.into(),
        model: model.into(),
    }))
}

struct Hooks {
    config: Configuration,
    owned_root: Option<String>,
    store: Arc<NativeStore>,
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    runtime: Arc<super::runtime::Installed>,
}

impl Hooks {
    async fn provider_config(&self, config: &Config) -> Result<ProviderConfig, ConfigError> {
        let mut file = config.providers();
        if file.providers.is_empty()
            && let Some(root) = &self.owned_root
        {
            let mut paths = self.config.paths.clone();
            paths.root = Some(root.clone());
            let project =
                Config::read(self.config.files.clone(), paths, ConfigSources::default()).await?;
            if let Some(local) = owned_loopback(project.layer(Tier::Overlay)) {
                file = local;
            }
        }
        let global = config.global_raw();
        let suppressed = foreign::view::<Saved>(&global).removed_providers;
        file.providers
            .retain(|entry| !suppressed.contains(&entry.id));
        Ok(ProviderConfig {
            providers: file.providers,
            default_models: file.default_models,
            suppressed,
            accounts: account_order(&global),
        })
    }

    async fn read(&self) -> Result<Config, ConfigError> {
        Config::read(
            self.config.files.clone(),
            self.config.paths.clone(),
            ConfigSources::default(),
        )
        .await
    }
}

impl HostHooks for Hooks {
    fn configured_fleet(&self) -> ApiFuture<'_, Option<ProviderConfig>> {
        Box::pin(async move {
            let config = self.read().await.map_err(config_error)?;
            self.provider_config(&config)
                .await
                .map(Some)
                .map_err(config_error)
        })
    }

    fn change(&self, change: ConfigChange) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let config = self.read().await.map_err(config_error)?;
            // Start from the unexpanded layer. Do not copy resolved credentials into YAML.
            let raw = config.global_raw();
            config
                .update(Tier::State, |state| update(state, &raw, change))
                .await
                .map_err(config_error)
        })
    }

    fn session_pin(&self, id: String, pin: Option<ModelPref>) -> ApiFuture<'_, ()> {
        Box::pin(async move { Ok(self.store.set_model_pin(id, pin).await?) })
    }

    fn session_default(
        &self,
        session: &SessionFacts,
        global: Option<ModelPin>,
    ) -> ApiFuture<'_, Option<ModelPin>> {
        let (root, is_member) = (session.root.clone(), session.is_member());
        Box::pin(project_default(&self.config, root, is_member, global))
    }

    fn project_key<'a>(&'a self, session: &'a str) -> ApiFuture<'a, Option<String>> {
        Box::pin(async move {
            let facts = self.store.session_scope(session.into()).await?;
            Ok(facts.map(|facts| project_key(facts.binding())))
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn project_bindings<'a>(
        &'a self,
        session: &'a str,
    ) -> ApiFuture<'a, Option<Arc<dyn vis_gateway_core::extensions::ProviderBindings>>> {
        Box::pin(async move {
            Ok(self
                .runtime
                .provider_scope(session, false)
                .await?
                .map(|lease| -> Arc<dyn vis_gateway_core::extensions::ProviderBindings> { lease }))
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn project_fleet<'a>(
        &'a self,
        session: &'a str,
        probe: vis_gateway_core::services::Probe,
    ) -> ApiFuture<'a, Vec<vis_llm::native::ProjectProviderRow>> {
        Box::pin(async move {
            let Some(lease) = self.runtime.provider_scope(session, false).await? else {
                return Ok(Vec::new());
            };
            Ok(project::fleet(&lease, probe).await)
        })
    }

    // SDK vault handles need a session-scoped issuer. Never treat a handle as an env key.
}

fn config_error(err: ConfigError) -> ApiError {
    if err == ConfigError::Conflict {
        ApiError::new(409, "settings/conflict", err.to_string())
    } else {
        ApiError::new(
            503,
            "configuration-unavailable",
            "The provider configuration cannot be saved.",
        )
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct SavedAccount {
    #[serde(deserialize_with = "trimmed")]
    account: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    label: Option<String>,
}

/// `provider_accounts` from `state.yml`. Rows without a UUID or label are skipped.
fn account_order(raw: &Value) -> AccountOrder {
    document::fields(raw, &[Key::ProviderAccounts.into()])
        .into_iter()
        .flatten()
        .map(|(provider, rows)| {
            let rows = rows.as_array().into_iter().flatten();
            let rows = rows.map(foreign::view).filter_map(|row: SavedAccount| {
                Some(AccountEntry {
                    account: row.account.filter(|id| accounts::valid_id(id))?,
                    label: row.label?,
                })
            });
            (provider.clone(), rows.collect())
        })
        .collect()
}

fn update(state: &mut Value, raw: &Value, change: ConfigChange) {
    if let ConfigChange::Accounts(provider, rows) = change {
        set_accounts(state, &provider, &rows);
        return;
    }
    // Adding or removing changes the machine store, not lower-priority YAML.
    let membership = matches!(change, ConfigChange::Add(_) | ConfigChange::Remove(_));
    let saved: Saved = foreign::view(raw);
    let mut providers = if membership {
        foreign::view::<Saved>(&*state).providers
    } else {
        saved.providers
    };
    let mut removed = saved.removed_providers.clone();
    match change {
        ConfigChange::Add(entry) => {
            removed.retain(|v| v != &entry.id);
            let models = entry.models.into_iter().map(|model| model.name);
            let entry = fields_of(NewProvider {
                id: entry.id,
                base_url: entry.base_url,
                api_style: entry.api_style,
                models: models.collect(),
            });
            providers.push(entry.into());
        }
        ConfigChange::Remove(id) => {
            if fallback_provider(&foreign::view(&*state), &providers) == Some(&id) {
                for key in [Key::FallbackProvider, Key::FallbackModel] {
                    document::remove(state, &[key.into()]);
                }
            }
            providers.retain(|entry| !is_provider(entry, &id));
            if !removed.contains(&id) {
                removed.push(id);
            }
        }
        ConfigChange::Key(id, key) => {
            set_provider(&mut providers, &id, Key::ApiKey, key);
        }
        ConfigChange::Secret(id, field, value) => {
            let key = match field {
                SecretField::AccessKeyId => Key::AccessKeyId,
                SecretField::AccessKeySecret => Key::AccessKeySecret,
            };
            set_provider(&mut providers, &id, key, value);
        }
        ConfigChange::Thinking(edit) => {
            let field = match edit.setting {
                ThinkingSetting::ReasoningLevel => Key::ReasoningLevel,
                ThinkingSetting::ReasoningEffort => Key::ReasoningEffort,
            };
            set_provider(
                &mut providers,
                &edit.provider,
                field,
                edit.value.into_value(),
            );
        } // The default models returned above.
        ConfigChange::Accounts(..) => {}
    }
    if membership && providers.is_empty() {
        document::remove(state, &[Key::Providers.into()]);
    } else {
        document::put(state, &[Key::Providers.into()], providers.into());
    }
    if saved.removed_providers != removed {
        document::set(state, &[Key::RemovedProviders.into()], removed);
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct RouterConfig {
    #[serde(deserialize_with = "foreign::object")]
    router: RouterOptions,
}

/// The provider lists of `state.yml`. An entry keeps the keys that Vis does not know.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Saved {
    #[serde(deserialize_with = "foreign::values")]
    providers: Vec<Value>,
    #[serde(deserialize_with = "foreign::words")]
    removed_providers: Vec<String>,
}

/// A provider that the user adds in Settings.
#[derive(Serialize)]
struct NewProvider {
    id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    base_url: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    api_style: Option<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    models: Vec<String>,
}

/// The provider of the fallback, when `providers` can name it.
fn fallback_provider<'a>(defaults: &'a DefaultModels, providers: &[Value]) -> Option<&'a str> {
    let model = defaults.fallback_model.as_deref();
    model
        .and_then(|model| model.split_once('/'))
        .map(|(prefix, _)| prefix.trim())
        .filter(|prefix| providers.iter().any(|entry| is_provider(entry, prefix)))
        .or_else(|| defaults.fallback_provider.as_deref().map(str::trim))
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Named<'a> {
    #[serde(borrow, deserialize_with = "word")]
    id: Option<Cow<'a, str>>,
}

fn is_provider(entry: &Value, id: &str) -> bool {
    foreign::view::<Named<'_>>(entry).id.as_deref() == Some(id)
}

fn set_accounts(state: &mut Value, provider: &str, rows: &[AccountEntry]) {
    let place = [Key::ProviderAccounts.into(), provider.into()];
    if rows.is_empty() {
        document::remove(state, &place);
    } else {
        document::set(state, &place, rows);
    }
}

/// Set one key of a provider in `state.yml`, or remove it. The entry keeps its other keys.
fn set_provider(providers: &mut Vec<Value>, id: &str, key: Key, value: Option<String>) {
    let known = providers.iter_mut().find(|entry| is_provider(entry, id));
    match (known, value) {
        (Some(entry), Some(value)) => document::put(entry, &[key.into()], value.into()),
        (Some(entry), None) => {
            document::remove(entry, &[key.into()]);
        }
        (None, Some(value)) => {
            let mut entry = Value::Null;
            document::set(&mut entry, &[Key::Id.into()], id);
            document::put(&mut entry, &[key.into()], value.into());
            providers.push(entry);
        }
        (None, None) => {}
    }
}

/// The measurements of one request, and the step that sent it.
#[derive(Serialize)]
struct Traffic<'a> {
    #[serde(flatten)]
    data: Measurement<'a>,
    turn_id: &'a str,
    iteration: u64,
}

struct Journal;
impl Observer for Journal {
    fn traffic_detail(&self) -> Option<bool> {
        match std::env::var("VIS_LLM_METRICS").as_deref() {
            Ok("1") => Some(false),
            Ok("detail") => Some(true),
            _ => None,
        }
    }

    fn traffic(&self, run: &Run, iteration: u64, data: Measurement<'_>) {
        let report = vis_codec::json::to_string(&Traffic {
            data,
            turn_id: &run.turn_id,
            iteration,
        });
        if let Ok(report) = report {
            glog!(session = run.session_id; "LLM transport {report}");
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_contract::{
        config::ConfiguredProvider,
        settings::{RouterEdit, RouterRole},
    };

    #[tokio::test]
    async fn the_project_of_a_member_names_no_default_model() {
        let files = vis_config::MemoryConfigFiles::default();
        let text = "default_provider: p\ndefault_model: m\n";
        files
            .values
            .lock()
            .text
            .insert("/work/.vis/config.yml".into(), text.into());
        let config = Configuration {
            files: Arc::new(files),
            ..Default::default()
        };
        let mut seen = Vec::new();
        for is_member in [false, true] {
            let root = Some("/work".to_owned());
            let pin = project_default(&config, root, is_member, None)
                .await
                .unwrap();
            seen.push(pin.map(|pin| pin.model));
        }
        assert_eq!(seen, [Some("m".into()), None]);
    }

    #[test]
    fn app_client_replaces_only_the_explicit_registration() {
        let mut options = NativeOptions::new(PathBuf::from("unused"));
        options.oauth_clients.insert(
            "antigravity".into(),
            OAuthClient {
                id: "stock".into(),
                secret: Some("stock-secret".into()),
            },
        );
        set_app_client(&mut options, "antigravity", None, Some("unused".into()));
        assert_eq!(options.oauth_clients["antigravity"].id, "stock");
        assert!(!options.app_callbacks.contains("antigravity"));
        set_app_client(&mut options, "antigravity", Some("app".into()), None);
        assert_eq!(options.oauth_clients["antigravity"].id, "app");
        assert!(options.oauth_clients["antigravity"].secret.is_none());
        assert!(options.app_callbacks.contains("antigravity"));
    }

    #[test]
    fn host_provider_yaml_headers_reach_the_native_definition() {
        let raw = vis_config::yaml::read(
            "providers:\n  - id: test\n    llm_headers:\n      X-Test-Header: test-value\n",
        )
        .unwrap();
        vis_config::validate(&raw).unwrap();
        let entry = vis_config::ProviderConfig::read(&raw).providers.remove(0);
        assert_eq!(
            vis_llm::Definition::from(&entry).extra_headers,
            [("x-test-header", "test-value")].into_iter().collect()
        );
    }

    #[test]
    fn owned_provider_overlay_cannot_set_native_headers() {
        let raw = json!({"providers": [{
            "id": "test",
            "base_url": "http://127.0.0.1:1234",
            "llm_headers": {"X-Test-Header": "test-value"}
        }]});
        let entry = owned_loopback(&raw).unwrap().providers.remove(0);
        assert!(entry.options.headers.is_empty());
    }

    #[test]
    fn provider_edits_keep_other_state_and_unexpanded_credentials() {
        let global = json!({"providers":[{"id":"openai","api_key":"${OPENAI_API_KEY}"}]});
        let mut state = json!({"agent_name":"Test"});
        update(
            &mut state,
            &global,
            ConfigChange::Thinking(RouterEdit {
                role: RouterRole::Thinking,
                provider: "openai".into(),
                setting: ThinkingSetting::ReasoningLevel,
                value: Some("deep".to_owned()).into(),
            }),
        );
        assert_eq!(
            state,
            json!({"agent_name":"Test","providers":[{"id":"openai","api_key":"${OPENAI_API_KEY}","reasoning_level":"deep"}]})
        );
        let raw = state.clone();
        update(&mut state, &raw, ConfigChange::Remove("openai".into()));
        assert_eq!(state["removed_providers"], json!(["openai"]));
        assert!(state.get("providers").is_none());
        assert!(vis_config::validate(&state).is_ok());
        let raw = state.clone();
        update(
            &mut state,
            &raw,
            ConfigChange::Add(Box::new(ConfiguredProvider {
                id: "openai".into(),
                ..ConfiguredProvider::default()
            })),
        );
        assert_eq!(state["removed_providers"], json!([]));
    }

    #[test]
    fn account_rows_round_trip_through_state_and_keep_providers() {
        let a = "aaaaaaaa-0000-4000-8000-000000000000";
        let b = "bbbbbbbb-0000-4000-8000-000000000000";
        let global = json!({"providers":[{"id":"openai","api_key":"${OPENAI_API_KEY}"}]});
        let mut state = json!({"agent_name":"Test"});
        let rows = vec![
            AccountEntry {
                account: b.into(),
                label: "work".into(),
            },
            AccountEntry {
                account: a.into(),
                label: "private".into(),
            },
        ];
        update(
            &mut state,
            &global,
            ConfigChange::Accounts("openai-codex".into(), rows.clone()),
        );
        assert_eq!(
            state,
            json!({"agent_name":"Test","provider_accounts":{"openai-codex":[
                {"account":b,"label":"work"},{"account":a,"label":"private"}]}})
        );
        assert_eq!(account_order(&state)["openai-codex"], rows);
        let mut bad = state.clone();
        bad["provider_accounts"]["zai"] =
            json!([{"account":"../x","label":"a"},{"account":a,"label":" "}]);
        assert!(account_order(&bad)["zai"].is_empty());
        let raw = state.clone();
        update(
            &mut state,
            &raw,
            ConfigChange::Accounts("openai-codex".into(), Vec::new()),
        );
        assert_eq!(state, json!({"agent_name":"Test"}));
    }

    #[test]
    fn an_access_key_pair_is_saved_next_to_the_api_key_and_cleared() {
        let id = "alibaba-coding-plan";
        let mut state = json!({});
        for change in [
            ConfigChange::Key(id.into(), Some("sk-test".into())),
            ConfigChange::Secret(
                id.into(),
                SecretField::AccessKeyId,
                Some("LTAI-test".into()),
            ),
            ConfigChange::Secret(
                id.into(),
                SecretField::AccessKeySecret,
                Some("secret".into()),
            ),
        ] {
            let raw = state.clone();
            update(&mut state, &raw, change);
        }
        assert_eq!(
            state["providers"],
            json!([{"id":id,"api_key":"sk-test","access_key_id":"LTAI-test","access_key_secret":"secret"}])
        );
        assert!(vis_config::validate(&state).is_ok());
        let read = vis_config::ProviderConfig::read(&state);
        let secret = read.providers[0].options.access_key_secret.as_deref();
        assert_eq!(secret, Some("secret"));
        for field in [SecretField::AccessKeyId, SecretField::AccessKeySecret] {
            let raw = state.clone();
            update(
                &mut state,
                &raw,
                ConfigChange::Secret(id.into(), field, None),
            );
        }
        assert_eq!(state["providers"], json!([{"id":id,"api_key":"sk-test"}]));
    }

    #[test]
    fn membership_does_not_copy_global_providers_into_state() {
        let global = json!({"providers":[{"id":"manual","api_key":"${MANUAL_KEY}"}]});
        let mut state = json!({});
        update(
            &mut state,
            &global,
            ConfigChange::Add(Box::new(ConfiguredProvider {
                id: "ollama".into(),
                ..ConfiguredProvider::default()
            })),
        );
        assert_eq!(state["providers"], json!([{"id":"ollama"}]));
        state["fallback_provider"] = json!("manual");
        state["fallback_model"] = json!("ollama/model");
        update(&mut state, &global, ConfigChange::Remove("ollama".into()));
        assert_eq!(state, json!({"removed_providers":["ollama"]}));
    }
}
