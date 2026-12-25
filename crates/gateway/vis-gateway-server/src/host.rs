//! Bind the native service ports at one point for both executables.

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod callbacks;
pub(crate) mod extensions;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod files;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod input;
mod mcp;
pub(crate) mod prompt_watch;
mod providers;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(crate) mod runtime;
pub(crate) mod vc;

use crate::{
    config::NativeConfigFiles,
    events::NativeEvents,
    store::NativeStore,
    turns::{Execution, Factories, NativeTurns},
};
use serde::Deserialize;
use std::{borrow::Cow, io, path::PathBuf, sync::Arc};
use vis_contract::{foreign, provider::Pricing};
use vis_engine::{
    driver::{Invocation, Tools},
    queue::Turn,
    transcript::ToolResult,
};
use vis_gateway_core::{
    ports::Clock,
    services::{ApiFuture, Configuration, ProviderRoutes, Services},
    store::SessionFacts,
};
use vis_llm::native::NativeHttp;
use vis_llm_providers::{
    canonical::{CanonicalRequest, Route},
    ports::{BoxFuture, HttpPort},
};

/// A model that the features of a turn ask for.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Pin<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    provider: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    model: Option<Cow<'a, str>>,
}

impl Pin<'_> {
    fn route(self) -> Option<Route> {
        Some(Route {
            provider: self.provider?.into(),
            model: self.model?.into(),
        })
    }
}

// Share one Tokio task type across blocking host operations.
type BlockingResult = Box<dyn std::any::Any + Send>;

#[inline(never)]
#[track_caller]
fn spawn_erased(
    task: Box<dyn FnOnce() -> BlockingResult + Send>,
) -> tokio::task::JoinHandle<BlockingResult> {
    tokio::task::spawn_blocking(task)
}

#[track_caller]
pub(crate) fn spawn_blocking<T: Send + 'static>(
    task: impl FnOnce() -> T + Send + 'static,
) -> impl std::future::Future<Output = Result<T, tokio::task::JoinError>> {
    let handle = spawn_erased(Box::new(move || Box::new(task())));
    async move {
        let value = handle.await?;
        #[expect(
            clippy::expect_used,
            reason = "spawn_erased returns the boxed value of this task"
        )]
        let value = value.downcast::<T>().expect("blocking host result type");
        Ok(*value)
    }
}

pub(crate) fn retention_duration(name: &str, default: i64) -> std::time::Duration {
    let ms = std::env::var(name)
        .ok()
        .and_then(|value| value.trim().parse::<i64>().ok())
        .unwrap_or(default);
    std::time::Duration::from_millis(ms.max(0).unsigned_abs())
}

pub(crate) async fn join(
    home: PathBuf,
    store: Arc<NativeStore>,
    events: Arc<NativeEvents>,
    clock: Arc<dyn Clock>,
    owned_stdio: bool,
) -> io::Result<(
    Services,
    NativeTurns,
    Arc<dyn vis_gateway_core::ports::RemoteSpeech>,
)> {
    #[cfg(any(unix, windows))]
    let settings = Arc::new(crate::policy_settings::NativeSettingHost::new(home.clone()));
    let configuration = Configuration {
        files: Arc::new(NativeConfigFiles::default()),
        paths: vis_config::ConfigPaths {
            home: home.to_string_lossy().into_owned(),
            root: std::env::current_dir()
                .ok()
                .map(|p| p.to_string_lossy().into_owned()),
        },
        #[cfg(any(unix, windows))]
        settings: settings.clone(),
        #[cfg(not(any(unix, windows)))]
        settings: Arc::new(vis_gateway_core::services::NoSettingHost),
    };
    let native_http = NativeHttp::from_env()?;
    let http: Arc<dyn HttpPort> = Arc::new(native_http.clone());
    let callbacks = Arc::new(crate::push::NativeCallbacks::new(http.clone()));
    let push = crate::runtime_dir::prepare_push(&home)?;
    let devices = Arc::new(crate::store::devices::NativeDevices::new(
        store.clone(),
        push.clone(),
        Some(Arc::new(crate::push::NativePush::with_state(
            native_http.clone(),
            push,
        ))),
    ));
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    let runtime = Arc::new(
        runtime::Installed::discover(home.clone(), configuration.clone(), store.as_ref().clone())
            .await,
    );
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    {
        settings.extensions.replace(Arc::downgrade(&runtime));
        runtime.start_shell_retention();
    }
    let providers = providers::start(
        configuration.clone(),
        store.clone(),
        http.clone(),
        owned_stdio,
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        runtime.clone(),
    )
    .await?;
    let speech = providers.speech.clone();
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    runtime.count_prompts_with(providers.driver.clone());
    let execution = NativeExecution {
        configuration: configuration.clone(),
        callbacks: callbacks.clone(),
        provider: Arc::new(providers.driver),
        routes: providers.routes.clone(),
        gateway: vis_codec::lock::Lock::default(),
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        runtime: runtime.clone(),
    };
    let mcp = Arc::new(mcp::registry(
        configuration.clone(),
        store.clone(),
        http,
        native_http,
        clock.clone(),
    ));
    mcp::supervise(&mcp);
    let turns =
        NativeTurns::with_factories(store.clone(), events.clone(), clock, Arc::new(execution));
    let sessions = crate::server::NativeSessionHost {
        turns: Some(turns.clone()),
        logs: Some(crate::runtime_dir::logs(&home)),
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        runtime: Some(runtime.clone()),
        ..Default::default()
    };
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    let files = Arc::new(files::SessionFiles {
        configuration: configuration.clone(),
        store: store.clone(),
    });
    let services = Services {
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        shell: runtime.clone(),
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        files,
        sessions: Arc::new(sessions),
        configuration,
        mcp,
        automation_io: Some(callbacks),
        devices: Some(devices),
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        views: runtime.clone(),
        extensions: Arc::new(extensions::NativeExtensions {
            #[cfg(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            ))]
            runtime,
        }),
        audit: Arc::new(crate::prompt_audit::AuditFiles),
        review: Some(Arc::new(crate::review::Review)),
        routing: providers.routing,
        providers: providers.routes,
        turns: Arc::new(turns.clone()),
        store,
        events,
        ..Services::default()
    };
    Ok((services, turns, speech))
}

struct NativeExecution {
    configuration: Configuration,
    callbacks: Arc<crate::push::NativeCallbacks>,
    provider: Arc<vis_llm::ModelDriver>,
    routes: Arc<dyn ProviderRoutes>,
    /// Set by `attach`; masks the secrets in MCP sampling requests.
    gateway: vis_codec::lock::Lock<std::sync::Weak<vis_gateway_core::Gateway>>,
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    runtime: Arc<runtime::Installed>,
}

fn pricing(fleet: Vec<vis_llm_providers::router::Provider>, route: &Route) -> Pricing {
    let mut fallback = None::<(f64, Pricing)>;
    for provider in fleet {
        for model in provider
            .models
            .into_iter()
            .filter(|model| model.name == route.model)
        {
            let Some(pricing) = model.pricing else {
                continue;
            };
            if provider.id == route.provider {
                return pricing;
            }
            let total = pricing.input + pricing.output;
            if total > 0.0 && fallback.as_ref().is_none_or(|(best, _)| total < *best) {
                fallback = Some((total, pricing));
            }
        }
    }
    // A cold fleet may not list the model that served a pinned call or fallback.
    if matches!(
        route.provider.as_str(),
        "anthropic" | "anthropic-coding-plan"
    ) && let Some(preset) = vis_llm_providers::presets::preset(&route.provider)
        && let Some(rate) = vis_llm_providers::catalog::Catalog::default()
            .lookup(*preset, &route.model)
            .pricing
    {
        return rate;
    }
    // Use the cheapest paid catalog rate when the route has no rate.
    fallback.map_or_else(|| Pricing::new(5.0, 15.0), |(_, rate)| rate)
}

/// The `turn_limits` of the configuration of the session root. A configuration
/// that cannot be read keeps the default limits.
async fn turn_limits(
    configuration: &Configuration,
    facts: &SessionFacts,
) -> vis_engine::limits::TurnLimits {
    let mut paths = configuration.paths.clone();
    if let Some(root) = &facts.root {
        paths.root = Some(root.clone());
    }
    vis_config::Config::read(
        configuration.files.clone(),
        paths,
        vis_config::ConfigSources::default(),
    )
    .await
    .map(|config| {
        let block = config.expanded().get("turn_limits").cloned();
        vis_engine::limits::TurnLimits::from_config(&block.unwrap_or_default())
    })
    .unwrap_or_default()
}

impl Factories for NativeExecution {
    fn attach(&self, gateway: &Arc<vis_gateway_core::Gateway>) {
        self.callbacks.attach(gateway);
        self.gateway.replace(Arc::downgrade(gateway));
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        self.runtime.attach(gateway);
    }

    fn sweep_session_caches(&self) {
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        self.runtime.sweep_session_caches();
    }

    fn input_limit(&self, route: &Route, call: &vis_engine::driver::CallRequest) -> Option<i64> {
        let fleet = self.provider.fleet();
        let provider = fleet.iter().find(|p| p.id == route.provider)?;
        let model = provider.models.iter().find(|m| m.name == route.model)?;
        let reserve = call
            .extra_body
            .as_ref()
            .and_then(|body| {
                ["max_output_tokens", "max_tokens"]
                    .iter()
                    .find_map(|key| body.get(*key)?.as_u64())
            })
            .or(call.request.max_tokens)
            .unwrap_or_else(|| model.compaction_reserve());
        i64::try_from(model.input_budget(reserve)).ok()
    }

    fn pricing(&self, route: &Route) -> Option<Pricing> {
        Some(pricing(self.provider.fleet(), route))
    }

    fn titler(&self) -> Option<crate::turns::Titler> {
        Some(crate::turns::Titler {
            provider: self.provider.clone(),
            fleet: self.provider.fleet(),
        })
    }

    fn stopped(&self) {
        self.provider.save_calibration();
    }

    fn build<'a>(
        &'a self,
        facts: &'a SessionFacts,
        turn: &'a Turn,
        warmer: vis_llm::cache_warmer::CacheWarmer,
    ) -> ApiFuture<'a, Execution> {
        Box::pin(async move {
            #[allow(unused_mut)]
            let mut route = turn
                .input
                .turn_features
                .as_ref()
                .and_then(|features| features.get("model_priority"))
                .and_then(|routes| routes.get(0))
                .and_then(|pin| foreign::view::<Pin<'_>>(pin).route())
                .or_else(|| {
                    let pin = facts.session.model_pref.as_ref()?;
                    Some(Route {
                        provider: pin.provider.clone(),
                        model: pin.model.clone(),
                    })
                });
            let provider = self.provider.clone();
            #[cfg(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            ))]
            let provider =
                if let Some(lease) = self.runtime.provider_scope(&facts.session.id, true).await? {
                    route = route.or_else(|| {
                        lease.session_default(facts).map(|pin| Route {
                            provider: pin.provider,
                            model: pin.model,
                        })
                    });
                    let project = providers::project_key(facts);
                    Arc::new(
                        providers::project::driver(&self.runtime, &provider, &project, lease).await,
                    )
                } else {
                    provider
                };
            let route = match route {
                Some(route) => Some(route),
                None => self.routes.session_default(facts).await?.map(|pin| Route {
                    provider: pin.provider,
                    model: pin.model,
                }),
            };
            #[cfg(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            ))]
            let tool = {
                // A sampling request of an MCP server gets its answer from the
                // model of this turn.
                let sampling = Arc::new(mcp::SamplingModel {
                    // Masked with the secrets of the session, as the turn is.
                    provider: crate::turns::guard::sampling(
                        provider.clone(),
                        self.gateway.lock().clone(),
                        &facts.session.id,
                    ),
                    route: route.clone(),
                    // Its own run keeps the provider state of the turn.
                    run: vis_engine::driver::Run {
                        session_id: format!("mcp-sampling-{}", facts.session.id),
                        turn_id: format!("mcp-sampling-{}", turn.turn_id),
                        run_id: format!("mcp-sampling-{}", turn.turn_id),
                    },
                });
                self.runtime
                    .tool(facts, &turn.turn_id, Some(turn), Some(sampling))
                    .await?
            };
            #[cfg(not(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            )))]
            let (tools, definitions, source_key, language, runtime_prompt) = {
                let _ = turn;
                let tools: Arc<dyn Tools> = Arc::new(Unavailable);
                (tools, vec![], String::new(), None, None)
            };
            #[cfg(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            ))]
            let (tools, definitions, source_key, language, runtime_prompt) = tool.map_or_else(
                || {
                    let tools: Arc<dyn Tools> = Arc::new(Unavailable);
                    (tools, vec![], String::new(), None, None)
                },
                |(tools, definition, source_key, language, prompt)| {
                    let tools: Arc<dyn Tools> = tools;
                    (
                        tools,
                        vec![definition],
                        source_key,
                        Some(language),
                        Some(prompt),
                    )
                },
            );
            let limits = turn_limits(&self.configuration, facts).await;
            Ok(Execution {
                extension_command: None,
                accepts_audio: {
                    let driver = provider.clone();
                    let selected = route.clone();
                    Box::new(move |mime| {
                        selected
                            .as_ref()
                            .is_some_and(|route| driver.accepts_audio(route, mime))
                    })
                },
                limits,
                provider: Arc::new(provider.warming(warmer, crate::server::spawn)),
                tools,
                request: CanonicalRequest {
                    stream: true,
                    tools: definitions,
                    ..Default::default()
                },
                route,
                source_key,
                language,
                runtime_prompt,
            })
        })
    }
}

struct Unavailable;
impl Tools for Unavailable {
    fn preflight(&self, _: &Invocation) -> Option<String> {
        Some("No confined worker for this session runtime is installed.".into())
    }

    fn run(&self, _: Invocation) -> BoxFuture<'_, ToolResult> {
        Box::pin(async {
            ToolResult {
                error: Some("No confined worker for this session runtime is installed.".into()),
                ..Default::default()
            }
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn blocking_task_starts_before_wait_and_returns_its_value() {
        tokio::runtime::Builder::new_current_thread()
            .enable_time()
            .build()
            .unwrap()
            .block_on(async {
                let (started, ready) = tokio::sync::oneshot::channel();
                let task = spawn_blocking(move || {
                    started.send(()).unwrap();
                    String::from("result")
                });
                tokio::time::timeout(std::time::Duration::from_secs(5), ready)
                    .await
                    .unwrap()
                    .unwrap();
                assert_eq!(task.await.unwrap(), "result");

                let failed = spawn_blocking(|| panic!("blocking task failed"));
                assert!(failed.await.unwrap_err().is_panic());
            });
    }

    #[test]
    fn cold_anthropic_fleet_prices_failed_attempts_from_the_catalog() {
        for provider in ["anthropic", "anthropic-coding-plan"] {
            for (model, input, output, cached) in [
                ("claude-opus-5-6", 4.0, 20.0, 0.2),
                ("claude-sonnet-5-6", 2.0, 10.0, 0.1),
            ] {
                let route = Route {
                    provider: provider.into(),
                    model: model.into(),
                };
                let rates = pricing(Vec::new(), &route);
                assert_eq!((rates.input, rates.output), (input, output));
                assert_eq!(rates.cache_read, Some(cached));
            }
        }
    }

    #[test]
    fn pricing_keeps_explicit_free_rates_and_uses_paid_fallbacks() {
        use vis_llm_providers::{catalog::Model, router::Provider};
        let route = Route {
            provider: "local".into(),
            model: "model".into(),
        };
        let offer = |id: &str, pricing| Provider {
            id: id.into(),
            models: vec![Model {
                name: route.model.clone(),
                pricing,
                ..Default::default()
            }],
            ..Default::default()
        };
        let rate = Pricing::new(2.0, 3.0);
        let free = Pricing::new(0.0, 0.0);
        assert_eq!(
            pricing(
                vec![
                    offer("remote", Some(rate.clone())),
                    offer("local", Some(free.clone()))
                ],
                &route
            ),
            free
        );
        assert_eq!(
            pricing(
                vec![
                    offer("remote", Some(rate.clone())),
                    offer("other", Some(free)),
                    offer("local", None)
                ],
                &route
            ),
            rate
        );
        assert_eq!(
            pricing(vec![offer("local", None)], &route),
            Pricing::new(5.0, 15.0)
        );
    }
}
