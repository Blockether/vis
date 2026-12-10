use crate::{events::NativeEvents, store::NativeStore};
use serde_json::{Value, json};
use std::{io, path::PathBuf, rc::Rc};

const REMOVED: &str = "removed_providers";
use vis_config::{Config, ConfigError, ConfigSources, Tier};
use vis_core::{
    ApiError,
    services::{ApiFuture, Configuration},
    store::{ModelPin, SessionFacts},
};
use vis_engine::driver::Run;
use vis_events::Kind;
use vis_model::native::{
    ConfigChange, ConfiguredModel, ConfiguredProvider, HostHooks, NativeOptions, NativeProviders,
    OAuthClient, ProviderConfig, native_providers_with_http,
};
use vis_model::{Notice, Observer, TagsOwned};
use vis_providers::ports::HttpPort;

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
    store: Rc<NativeStore>,
    events: Rc<NativeEvents>,
    http: Rc<dyn HttpPort>,
    owned_stdio: bool,
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    runtime: Rc<super::runtime::Installed>,
) -> io::Result<NativeProviders> {
    // Provider keys and key commands are machine configuration, never project input.
    let root = config.paths.root.take();
    let hooks = Rc::new(Hooks {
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
    let mut options = NativeOptions::new(PathBuf::from(&hooks.config.paths.home));
    options.copilot_enterprise_domain = nonblank_env("VIS_COPILOT_ENTERPRISE_DOMAIN");
    #[cfg(target_os = "macos")]
    if let Some(path) = std::env::var_os("VIS_COPILOT_KEYCHAIN") {
        options.copilot_keychain = vis_model::native::macos_copilot_keychain(PathBuf::from(path));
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
        let config = config.expanded();
        let router = &config["router"];
        options.timeouts = options.timeouts.overlay(&router["network"]);
        options.retry = options.retry.overlay(&router["rate_limit"]).router(router);
    }
    #[cfg(any(
        all(
            unix,
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    {
        options.tokenizer = hooks.runtime.tokenizer_loader();
    }
    options.hooks = hooks;
    options.observer = Rc::new(Journal(events));
    #[cfg(not(any(
        all(
            unix,
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    )))]
    if let Some(resources) = std::env::var_os("VIS_GATEWAY_RESOURCES") {
        options.tokenizer = Some(super::tokenizer::loader(
            Default::default(),
            PathBuf::from(resources).join(super::tokenizer::ASSET),
        ));
    }
    Ok(native_providers_with_http(providers, options, http))
}

// An owned engine can use an anonymous loopback provider from its working directory.
// Do not expand project environment values or resolve machine credentials for it.
fn owned_loopback(raw: &Value) -> Option<vis_config::ProviderConfig> {
    let mut file = vis_config::ProviderConfig::read(raw);
    file.providers.retain(|entry| {
        entry.api_key.is_none()
            && entry.api_key_command.is_none()
            && vis_providers::presets::preset(&entry.id).is_none()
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
    (!file.providers.is_empty()).then_some(file)
}

#[cfg(test)]
#[test]
fn owned_overlay_admits_only_anonymous_custom_loopback_providers() {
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

fn convert(entry: vis_config::ConfiguredProvider) -> ConfiguredProvider {
    ConfiguredProvider {
        id: entry.id,
        base_url: entry.base_url,
        api_style: entry.api_style,
        compatibility: entry.compatibility,
        api_key: entry.api_key,
        api_key_command: entry.api_key_command.map(|command| match command {
            vis_config::Command::Args(args) => args,
            // A scalar is one executable name. Do not evaluate it in a shell.
            vis_config::Command::Shell(name) => vec![name],
        }),
        models: entry
            .models
            .into_iter()
            .map(|model| ConfiguredModel {
                name: model.name,
                api_style: model.api_style,
                context: model.context,
                input_limit: model.input_limit,
                output_limit: model.output_limit,
                options: model.options,
            })
            .collect(),
        reasoning_level: entry.reasoning_level,
        reasoning_effort: entry.reasoning_effort,
        options: entry.options,
    }
}

struct Hooks {
    config: Configuration,
    owned_root: Option<String>,
    store: Rc<NativeStore>,
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    runtime: Rc<super::runtime::Installed>,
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
        let suppressed = config
            .global_raw()
            .get(REMOVED)
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
            .filter_map(|v| v.as_str().map(str::to_owned))
            .collect::<Vec<_>>();
        file.providers
            .retain(|entry| !suppressed.contains(&entry.id));
        Ok(ProviderConfig {
            providers: file.providers.into_iter().map(convert).collect(),
            tags: TagsOwned {
                default_provider: file.default_provider,
                default_model: file.default_model,
                fallback_provider: file.fallback_provider,
                fallback_model: file.fallback_model,
            },
            suppressed,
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

    fn session_pin(&self, id: String, pin: Option<ModelPin>) -> ApiFuture<'_, ()> {
        Box::pin(async move { Ok(self.store.set_model_pin(id, pin).await?) })
    }

    fn session_default(
        &self,
        session: &SessionFacts,
        global: Option<ModelPin>,
    ) -> ApiFuture<'_, Option<ModelPin>> {
        let root = session.root.clone();
        Box::pin(async move {
            let Some(root) = root else {
                return Ok(None);
            };
            let mut paths = self.config.paths.clone();
            paths.root = Some(root);
            let config = Config::read(self.config.files.clone(), paths, ConfigSources::default())
                .await
                .map_err(config_error)?;
            let overlay = config.layer(Tier::Overlay);
            let Some(model) = overlay["default_model"].as_str() else {
                return Ok(global);
            };
            let (provider, model) = match overlay["default_provider"].as_str() {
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
    ) -> ApiFuture<'a, Option<Rc<dyn vis_core::extensions::ProviderBindings>>> {
        Box::pin(async move {
            Ok(self
                .runtime
                .provider_scope(session)
                .await?
                .map(|lease| lease as Rc<dyn vis_core::extensions::ProviderBindings>))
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
        probe: vis_core::services::Probe,
    ) -> ApiFuture<'a, Vec<vis_model::native::ProjectProviderRow>> {
        Box::pin(async move {
            let Some(lease) = self.runtime.provider_scope(session).await? else {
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

fn update(state: &mut Value, raw: &Value, change: ConfigChange) {
    if let ConfigChange::Tags(tags) = change {
        for (key, value) in [
            ("default_provider", tags.default_provider),
            ("default_model", tags.default_model),
            ("fallback_provider", tags.fallback_provider),
            ("fallback_model", tags.fallback_model),
        ] {
            if let Some(value) = value {
                state[key] = json!(value);
            } else if let Some(fields) = state.as_object_mut() {
                fields.remove(key);
            }
        }
        return;
    }
    // Adding or removing changes the machine store, not lower-priority YAML.
    let membership = matches!(change, ConfigChange::Add(_) | ConfigChange::Remove(_));
    let mut providers = (if membership { &*state } else { raw })["providers"]
        .as_array()
        .cloned()
        .unwrap_or_default();
    let mut removed = raw
        .get(REMOVED)
        .and_then(Value::as_array)
        .cloned()
        .unwrap_or_default();
    match change {
        ConfigChange::Add(entry) => {
            removed.retain(|v| v != &entry.id);
            let mut item = json!({"id":entry.id});
            if let Some(base) = entry.base_url {
                item["base_url"] = json!(base);
            }
            providers.push(item);
        }
        ConfigChange::Remove(id) => {
            let fallback = state["fallback_model"]
                .as_str()
                .and_then(|model| model.split_once('/'))
                .map(|(prefix, _)| prefix.trim())
                .filter(|prefix| providers.iter().any(|entry| entry["id"] == *prefix))
                .or_else(|| state["fallback_provider"].as_str().map(str::trim));
            if fallback == Some(id.as_str())
                && let Some(fields) = state.as_object_mut()
            {
                fields.remove("fallback_provider");
                fields.remove("fallback_model");
            }
            providers.retain(|entry| entry["id"] != id);
            if !removed.iter().any(|v| v == &id) {
                removed.push(json!(id));
            }
        }
        ConfigChange::Key(id, key) => set_provider(&mut providers, &id, "api_key", key),
        ConfigChange::Secret(id, field, value) => set_provider(&mut providers, &id, field, value),
        ConfigChange::Reasoning(id, field, value) => {
            let field = if field == "reasoning-level" {
                "reasoning_level"
            } else if field == "reasoning-effort" {
                "reasoning_effort"
            } else {
                field.as_str()
            };
            set_provider(&mut providers, &id, field, value);
        }
        // The tags returned above.
        ConfigChange::Tags(_) => {}
    }
    if membership && providers.is_empty() {
        if let Some(fields) = state.as_object_mut() {
            fields.remove("providers");
        }
    } else {
        state["providers"] = json!(providers);
    }
    if Some(&removed) != raw[REMOVED].as_array()
        && (!removed.is_empty() || raw.get(REMOVED).is_some())
    {
        state[REMOVED] = json!(removed);
    }
}

fn set_provider(providers: &mut Vec<Value>, id: &str, key: &str, value: Option<String>) {
    if let Some(entry) = providers.iter_mut().find(|p| p["id"] == id) {
        if let Some(value) = value {
            entry[key] = json!(value);
        } else if let Some(fields) = entry.as_object_mut() {
            fields.remove(key);
        }
    } else if let Some(value) = value {
        providers.push(json!({"id":id, (key):value}));
    }
}

struct Journal(Rc<NativeEvents>);
impl Observer for Journal {
    fn retry(&self, run: &Run, iteration: u64, notice: Notice) {
        let journal = self.0.clone();
        let sid = run.session_id.clone();
        let fields = retry_fields(run, iteration, notice);
        tokio::task::spawn_local(async move {
            if journal
                .publish(&sid, Kind::ProviderRetry, fields, true, true)
                .await
                .is_err()
            {
                glog!(session = sid; "Cannot save a provider retry event.");
            }
        });
    }
}

fn retry_fields(run: &Run, iteration: u64, notice: Notice) -> serde_json::Map<String, Value> {
    let mut fields = serde_json::Map::from_iter([
        ("turn_id".into(), json!(run.turn_id)),
        ("iteration".into(), json!(iteration)),
        ("attempt".into(), json!(notice.attempt)),
        ("delay_ms".into(), json!(notice.delay_ms)),
    ]);
    let event = if let Some(watchdog) = notice.watchdog {
        let kind = "llm.routing/provider-retry";
        fields.insert("max_retries".into(), json!(watchdog.max_retries));
        fields.insert(
            "error".into(),
            json!({"type":kind,"message":watchdog.message}),
        );
        json!({"type":kind,"reason":watchdog.reason,"provider":notice.provider,
            "model":watchdog.model,"attempt":notice.attempt,"delay_ms":notice.delay_ms,
            "status":null,"error":watchdog.message})
    } else {
        json!({"provider":notice.provider,"next_provider":notice.next_provider,"category":notice.category})
    };
    fields.insert("event".into(), event);
    fields
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn watchdog_retry_has_the_public_retry_budget_and_evidence() {
        let run = Run {
            session_id: "session".into(),
            turn_id: "turn".into(),
            run_id: "run".into(),
        };
        let reason = "stream-stalled";
        let message = "Stream semantic timeout (5ms without model/progress event).";
        let kind = "llm.routing/provider-retry";
        let payload = Value::Object(retry_fields(
            &run,
            2,
            Notice {
                provider: "anthropic".into(),
                next_provider: "anthropic".into(),
                category: vis_providers::error::Category::StreamInterrupted,
                watchdog: Some(vis_model::WatchdogNotice {
                    reason,
                    message: message.into(),
                    model: "model".into(),
                    max_retries: 1,
                }),
                attempt: 1,
                delay_ms: 1000,
            },
        ));
        vis_testkit::assert_schema("gateway.json", "provider_retry_payload", &payload);
        assert_eq!(
            payload,
            json!({"turn_id":"turn","iteration":2,"attempt":1,"max_retries":1,"delay_ms":1000,
            "error":{"type":kind,"message":message},"event":{"type":kind,"reason":reason,
                "provider":"anthropic","model":"model","attempt":1,"delay_ms":1000,"status":null,"error":message}})
        );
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
    fn credential_command_scalar_is_not_shell_source() {
        let entry = serde_json::from_value(json!({
            "id":"test", "api_key_command":"name with spaces; other-name"
        }))
        .unwrap();
        assert_eq!(
            convert(entry).api_key_command,
            Some(vec!["name with spaces; other-name".into()])
        );
    }

    #[test]
    fn provider_edits_keep_other_state_and_unexpanded_credentials() {
        let global = json!({"providers":[{"id":"openai","api_key":"${OPENAI_API_KEY}"}]});
        let mut state = json!({"agent_name":"Test"});
        update(
            &mut state,
            &global,
            ConfigChange::Reasoning(
                "openai".into(),
                "reasoning_level".into(),
                Some("deep".into()),
            ),
        );
        assert_eq!(
            state,
            json!({"agent_name":"Test","providers":[{"id":"openai","api_key":"${OPENAI_API_KEY}","reasoning_level":"deep"}]})
        );
        let raw = state.clone();
        update(&mut state, &raw, ConfigChange::Remove("openai".into()));
        assert_eq!(state[REMOVED], json!(["openai"]));
        assert!(state.get("providers").is_none());
        assert!(vis_config::validate(&state).is_ok());
        let raw = state.clone();
        update(
            &mut state,
            &raw,
            ConfigChange::Add(ConfiguredProvider {
                id: "openai".into(),
                ..ConfiguredProvider::default()
            }),
        );
        assert_eq!(state[REMOVED], json!([]));
    }

    #[test]
    fn an_access_key_pair_is_saved_next_to_the_api_key_and_cleared() {
        let id = "alibaba-coding-plan";
        let mut state = json!({});
        for change in [
            ConfigChange::Key(id.into(), Some("sk-test".into())),
            ConfigChange::Secret(id.into(), "access_key_id", Some("LTAI-test".into())),
            ConfigChange::Secret(id.into(), "access_key_secret", Some("secret".into())),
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
        assert_eq!(read.providers[0].options["access_key_secret"], "secret");
        for field in ["access_key_id", "access_key_secret"] {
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
            ConfigChange::Add(ConfiguredProvider {
                id: "ollama".into(),
                ..ConfiguredProvider::default()
            }),
        );
        assert_eq!(state["providers"], json!([{"id":"ollama"}]));
        state["fallback_provider"] = json!("manual");
        state["fallback_model"] = json!("ollama/model");
        update(&mut state, &global, ConfigChange::Remove("ollama".into()));
        assert_eq!(state, json!({REMOVED:["ollama"]}));
    }
}
