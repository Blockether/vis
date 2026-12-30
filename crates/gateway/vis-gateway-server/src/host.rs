//! Bind the native service ports at one point for both executables.

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod callbacks;
pub(crate) mod environment;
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

pub(crate) mod project_work;
pub(crate) use project_work::hand_over;

use crate::{
    config::NativeConfigFiles,
    events::NativeEvents,
    store::NativeStore,
    turns::{Execution, Factories, NativeTurns},
};
use serde::Deserialize;
use std::{io, path::PathBuf, sync::Arc};
use vis_contract::{
    env::Var,
    foreign,
    provider::Pricing,
    sessions::{ModelPref, TurnRoute},
    turns::TurnFeatures,
};
use vis_engine::{
    driver::{Invocation, Tools},
    queue::Turn,
    transcript::ToolResult,
};
use vis_gateway_core::{
    ApiError,
    ports::Clock,
    services::{ApiFuture, Configuration, ProviderRoutes, RouteRow, Routing, Services},
    store::{SessionFacts, Store as _},
};
use vis_llm::native::NativeHttp;
use vis_llm_providers::{
    canonical::{CanonicalRequest, Route, ToolChoice},
    ports::{BoxFuture, HttpPort},
};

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

/// A time in milliseconds. A number below zero counts as zero, which turns a limit off.
pub(crate) fn retention_duration(var: Var, default: i64) -> std::time::Duration {
    let ms = var.number::<i64>().unwrap_or(default);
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
    crate::server::spawn(Box::pin({
        let http = native_http.clone();
        async move {
            if let Err(error) = http.ready().await {
                glog!("{error}");
            }
        }
    }));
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
        callbacks: callbacks.clone(),
        provider: Arc::new(providers.driver),
        routes: providers.routes.clone(),
        store: store.clone(),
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
    callbacks: Arc<crate::push::NativeCallbacks>,
    provider: Arc<vis_llm::ModelDriver>,
    routes: Arc<dyn ProviderRoutes>,
    store: Arc<NativeStore>,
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
            .iter()
            .filter(|model| model.name == route.model)
        {
            let Some(pricing) = model.pricing.clone() else {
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

/// The answer limits that a caller puts in the free fields of its request.
#[derive(Default, Deserialize)]
#[serde(default)]
struct CallerLimits {
    #[serde(deserialize_with = "foreign::count")]
    max_output_tokens: Option<u64>,
    #[serde(deserialize_with = "foreign::count")]
    max_tokens: Option<u64>,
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
        let caller: CallerLimits = call
            .extra_body
            .as_ref()
            .map(foreign::view)
            .unwrap_or_default();
        let reserve = caller
            .max_output_tokens
            .or(caller.max_tokens)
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

    fn build_shared<'a>(
        &'a self,
        facts: &'a SessionFacts,
        turn: &'a mut Turn,
        _warmer: vis_llm::cache_warmer::CacheWarmer,
    ) -> ApiFuture<'a, Execution> {
        Box::pin(async move {
            // Do not call the ordinary factory, even to determine the route. It may
            // start extension workers before it returns any tool definitions.
            let chosen = self.shared_model(facts).await?;
            let route = Route {
                provider: chosen.provider,
                model: chosen.model,
            };
            if self.provider.refusal(&route).is_some() {
                return Err(shared_model_unavailable());
            }
            #[cfg(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            ))]
            if !self
                .runtime
                .shared_uses_native_provider(facts, &route.provider)
                .await?
            {
                return Err(shared_model_unavailable());
            }
            turn.input.provider = Some(route.provider.clone());
            turn.input.model = Some(route.model.clone());
            turn.input.turn_features = Some(TurnFeatures {
                is_model_chosen: Some(true),
                pin_account: chosen.account,
                provider_fallback: Some(false),
                refusal_fallback: Some(false),
                vision_fallback_describe: Some(false),
                ..TurnFeatures::default()
            });
            Ok(Execution {
                extension_command: None,
                accepts_audio: Box::new(|_| false),
                provider: Arc::new(self.provider.model_only()),
                tools: Arc::new(Unavailable),
                request: CanonicalRequest {
                    stream: true,
                    tool_choice: ToolChoice::None,
                    ..Default::default()
                },
                route: Some(route),
                source_key: String::new(),
                language: None,
                runtime_prompt: None,
            })
        })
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
                .and_then(|features| features.model_priority.as_ref()?.first())
                .or(facts.session.model_pref.as_ref())
                .map(|pin| Route {
                    provider: pin.provider.clone(),
                    model: pin.model.clone(),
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
                    let project = providers::project_key(facts.binding());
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
                        facts.project_epoch,
                    ),
                    route: route.clone(),
                    reasoning_default: turn.input.reasoning_default.clone(),
                    turn_features: turn.input.turn_features.as_ref().map(TurnFeatures::aside),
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
                provider: Arc::new(provider.warming(warmer, crate::server::spawn)),
                tools,
                request: CanonicalRequest {
                    stream: true,
                    tools: definitions.into(),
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

impl NativeExecution {
    async fn shared_model(&self, facts: &SessionFacts) -> Result<ModelPref, ApiError> {
        let session = &facts.session;
        let gateway = self.gateway.lock().upgrade();
        if session.model_pref.is_none()
            && let Some(gateway) = gateway
        {
            let routing = SharedRouting {
                execution: self,
                facts,
                state: gateway.services().routing.as_ref(),
            };
            if let Some(priority) =
                vis_gateway_core::agents::session_routes_with(&gateway, &session.id, &routing)
                    .await?
                && let Some(first) = priority.priority().into_iter().next()
            {
                return Ok(first);
            }
        }
        let last = self.store.session_last_route(session.id.clone()).await?;
        if let Some(chosen) = shared_saved_model(session.model_pref.as_ref(), last) {
            Ok(chosen)
        } else if let Some((provider, model)) =
            session.provider.as_ref().zip(session.model.as_ref())
        {
            Ok(ModelPref::new(provider.clone(), model.clone()))
        } else if let Some(pin) = self.routes.session_default(facts).await? {
            Ok(ModelPref::new(pin.provider, pin.model))
        } else {
            let provider = &self.provider;
            vis_llm_providers::router::selections(
                &provider.fleet(),
                &provider.config().default_models,
            )
            .0
            .map(|pick| ModelPref::new(pick.provider, pick.model))
            .ok_or_else(shared_model_unavailable)
        }
    }
}

/// The ordinary project catalog can start extension workers. Only read base driver rows here.
struct SharedRouting<'a> {
    execution: &'a NativeExecution,
    facts: &'a SessionFacts,
    state: &'a dyn Routing,
}

impl Routing for SharedRouting<'_> {
    fn route_rows<'a>(
        &'a self,
        _: &'a str,
        wanted: &'a [ModelPref],
    ) -> ApiFuture<'a, Vec<RouteRow>> {
        Box::pin(async move {
            let driver = &self.execution.provider;
            let candidates: Vec<_> = driver.with_rows(|fleet| {
                fleet
                    .iter()
                    .filter_map(|row| {
                        let preset = vis_llm_providers::presets::preset(&row.id).copied();
                        let models: Vec<_> = wanted
                            .iter()
                            .filter(|pin| pin.provider == row.id)
                            .filter(|pin| {
                                row.models.iter().any(|model| {
                                    model.name == pin.model
                                        && vis_llm_providers::catalog::offered(preset, model)
                                })
                            })
                            .map(|pin| pin.model.clone())
                            .collect();
                        (!models.is_empty()).then(|| RouteRow {
                            provider: row.id.clone(),
                            models,
                            is_usable: row.shared.is_some()
                                || driver
                                    .probe_status(&row.id)
                                    .is_none_or(|status| status.is_usable()),
                        })
                    })
                    .collect()
            });
            let mut rows = Vec::new();
            for row in candidates {
                #[cfg(any(
                    all(
                        any(target_os = "macos", target_os = "linux"),
                        any(target_arch = "aarch64", target_arch = "x86_64")
                    ),
                    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
                ))]
                if !self
                    .execution
                    .runtime
                    .shared_uses_native_provider(self.facts, &row.provider)
                    .await?
                {
                    continue;
                }
                rows.push(row);
            }
            Ok(rows)
        })
    }

    fn route_available(&self, provider: &str) -> bool {
        self.state.route_available(provider)
    }

    fn account_available(&self, provider: &str, account: &str) -> bool {
        self.state.account_available(provider, account)
    }

    fn primary_account(&self, provider: &str) -> Option<String> {
        self.state.primary_account(provider)
    }

    fn project_blocked<'a>(
        &'a self,
        _: &'a str,
    ) -> ApiFuture<'a, std::collections::BTreeSet<String>> {
        self.state.project_blocked(&self.facts.session.id)
    }
}

fn shared_saved_model(pin: Option<&ModelPref>, last: Option<TurnRoute>) -> Option<ModelPref> {
    if let Some(pin) = pin {
        let mut chosen = pin.clone();
        if chosen.account.is_none() {
            chosen.account = last
                .filter(|last| last.provider == pin.provider && last.model == pin.model)
                .and_then(|last| last.account);
        }
        Some(chosen)
    } else {
        last.map(|last| ModelPref {
            provider: last.provider,
            model: last.model,
            account: last.account,
        })
    }
}

fn shared_model_unavailable() -> ApiError {
    ApiError::new(
        503,
        "no-provider",
        "The session model is not available for shared turns.",
    )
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

    #[tokio::test]
    async fn first_shared_turn_uses_its_projects_model_order_without_extension_routing() {
        use crate::server::NativeRandom;
        use vis_engine::queue::{Admission, SessionQueue};
        use vis_gateway_core::{
            Config, Gateway, Ports,
            ports::{Random, Readiness},
            services::Probe,
            store::NewSession,
            testing::{CountedIds, InlineSpawner, ManualClock},
            turns::Submission,
        };
        use vis_llm::native::{
            HostHooks, NativeOptions, ProjectProviderRow, ProviderConfig,
            native_providers_with_http,
        };
        use vis_llm_providers::ports::{HttpRequest, HttpResponse, PortError};

        struct Cold;
        impl HostHooks for Cold {
            fn project_fleet<'a>(
                &'a self,
                _: &'a str,
                _: Probe,
            ) -> ApiFuture<'a, Vec<ProjectProviderRow>> {
                panic!("Shared routing must not inspect extension providers")
            }
        }
        impl HttpPort for Cold {
            fn send(&self, _: HttpRequest) -> BoxFuture<'_, Result<HttpResponse, PortError>> {
                panic!("Selecting a shared model must not send requests")
            }
        }

        let home =
            std::env::temp_dir().join(format!("vis-shared-route-{}", NativeRandom.uuid().unwrap()));
        let root = home.join("project");
        std::fs::create_dir_all(&root).unwrap();
        std::fs::write(
            root.join("vis.yml"),
            "toggles:\n  model_routing:\n    mode: custom\n    preset: balanced\n    custom: [{provider: fixture, model: preferred}]\n",
        )
        .unwrap();
        let (store, opened, worker) = NativeStore::start(":memory:".into(), home.clone()).unwrap();
        assert_eq!(opened.await.unwrap(), Ok(()));
        let facts = store
            .session_create(NewSession {
                root: Some(root.to_string_lossy().into_owned()),
                ..Default::default()
            })
            .await
            .unwrap()
            .facts;
        assert!(facts.session.model_pref.is_none());
        let mut turn = SessionQueue::new(facts.session.id.clone())
            .submit(Admission {
                turn_id: "turn".into(),
                now: 1,
                input: Submission {
                    request: "Question".into(),
                    ..Default::default()
                },
                previews: Default::default(),
            })
            .unwrap()
            .turn;
        let configuration = Configuration {
            files: Arc::new(NativeConfigFiles::default()),
            paths: vis_config::ConfigPaths {
                home: home.to_string_lossy().into_owned(),
                root: None,
            },
            ..Default::default()
        };
        let store = Arc::new(store);
        let mut options = NativeOptions::new(home.clone());
        options.hooks = Arc::new(Cold);
        let http = Arc::new(Cold);
        let providers = native_providers_with_http(
            ProviderConfig {
                providers: vec![vis_contract::config::ConfiguredProvider {
                    id: "fixture".into(),
                    base_url: Some("http://127.0.0.1:1".into()),
                    models: ["default", "preferred"]
                        .map(|name| vis_contract::config::ConfiguredModel {
                            name: name.into(),
                            ..Default::default()
                        })
                        .to_vec(),
                    ..Default::default()
                }],
                default_models: vis_contract::config::DefaultModels {
                    default_provider: Some("fixture".into()),
                    default_model: Some("default".into()),
                    ..Default::default()
                },
                ..Default::default()
            },
            options,
            http.clone(),
        );
        let gw = Arc::new(Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store: store.clone(),
                routing: providers.routing,
                configuration: configuration.clone(),
                ..Default::default()
            },
        ));
        let execution = NativeExecution {
            callbacks: Arc::new(crate::push::NativeCallbacks::new(http)),
            provider: Arc::new(providers.driver),
            routes: providers.routes,
            store: store.clone(),
            gateway: vis_codec::lock::Lock::new(Arc::downgrade(&gw)),
            #[cfg(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            ))]
            runtime: Arc::new(
                runtime::Installed::discover(home.clone(), configuration, store.as_ref().clone())
                    .await,
            ),
        };
        let prepared = execution
            .build_shared(&facts, &mut turn, Default::default())
            .await;
        drop((execution, gw, store));
        worker.join().unwrap();
        std::fs::remove_dir_all(home).unwrap();
        assert_eq!(prepared.unwrap().route.unwrap().model, "preferred");
        let features = turn.input.turn_features.unwrap();
        assert_eq!(features.provider_fallback, Some(false));
        assert_eq!(features.model_priority, None);
    }

    #[test]
    fn shared_model_keeps_the_account_only_for_the_selected_model() {
        let pin = ModelPref::new("provider".into(), "selected".into());
        let last = TurnRoute {
            provider: pin.provider.clone(),
            model: pin.model.clone(),
            account: Some("last-account".into()),
        };
        let chosen = shared_saved_model(Some(&pin), Some(last.clone())).unwrap();
        assert_eq!(chosen.account, last.account);
        assert_eq!(shared_saved_model(None, Some(last.clone())), Some(chosen));

        let other = TurnRoute {
            model: "other".into(),
            ..last.clone()
        };
        assert_eq!(
            shared_saved_model(Some(&pin), Some(other)),
            Some(pin.clone())
        );

        let pinned = ModelPref {
            account: Some("explicit-account".into()),
            ..pin
        };
        assert_eq!(shared_saved_model(Some(&pinned), Some(last)), Some(pinned));
    }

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
            }]
            .into(),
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
