use crate::native::{
    credentials::{NativeCredentials, adapter, random_tag},
    host::{
        BindCallback, ConfigChange, ConfiguredProvider, HostHooks, NativeTime, ProjectProviderRow,
        ProviderConfig, sdk_error,
    },
};
use crate::{Credentials, Definition, ModelDriver, Resolved, json_request};
use serde_json::{Value, json};
use std::{
    cell::RefCell,
    collections::{BTreeMap, BTreeSet},
    rc::{Rc, Weak},
};
use vis_core::{
    ApiError,
    services::{ApiFuture, Probe, ProviderOp, ProviderRoutes, Routing},
    store::{ModelPin, SessionFacts},
};
use vis_providers::{
    alibaba_console::{self, Answer, ConsoleToken},
    catalog::{self, Model},
    limits::{self, empty_report, present_report},
    ports::{ClockPort, HttpPort, HttpRequest},
    presets::{self, AuthKind, preset},
    router::{self, Pick},
};

pub(crate) mod context;
pub(crate) use context::bound_provider;
mod flows;
mod openrouter;

pub(crate) struct Routes {
    weak: Weak<Self>,
    driver: ModelDriver,
    credentials: Rc<NativeCredentials>,
    http: Rc<dyn HttpPort>,
    time: Rc<NativeTime>,
    hooks: Rc<dyn HostHooks>,
    bind_callback: BindCallback,
    app_callbacks: BTreeSet<String>,
    flows: RefCell<BTreeMap<String, flows::Flow>>,
    project_flows: RefCell<BTreeMap<String, context::Flow>>,
    mutation: tokio::sync::Mutex<()>,
    reports: RefCell<BTreeMap<String, limits::CachedReport>>,
    fetches: RefCell<BTreeMap<String, Rc<tokio::sync::OnceCell<limits::CachedReport>>>>,
    catalog_at: RefCell<BTreeMap<String, u64>>,
    /// Alibaba console tokens by provider, with the AccessKey ID that minted each.
    console: RefCell<BTreeMap<String, (String, ConsoleToken)>>,
    openrouter: openrouter::Cache,
}

fn text(value: &Value) -> Option<&str> {
    value.as_str().map(str::trim).filter(|s| !s.is_empty())
}
fn unknown(id: &str) -> ApiError {
    ApiError::new(
        404,
        "unknown-provider",
        format!("no registered provider :{id}"),
    )
}
fn upstream(code: &'static str, message: &str) -> ApiError {
    ApiError::new(502, code, message)
}
fn pin(p: Pick) -> ModelPin {
    ModelPin {
        provider: p.provider,
        model: p.model,
    }
}
fn unknown_status() -> Value {
    json!({"auth_state":"unverified","is_authenticated":false})
}

impl Routes {
    pub(crate) fn new(
        driver: ModelDriver,
        credentials: Rc<NativeCredentials>,
        http: Rc<dyn HttpPort>,
        time: Rc<NativeTime>,
        hooks: Rc<dyn HostHooks>,
        bind_callback: BindCallback,
        app_callbacks: BTreeSet<String>,
    ) -> Rc<Self> {
        let openrouter = openrouter::Cache::new(credentials.home());
        let routes = Rc::new_cyclic(|weak| Self {
            weak: weak.clone(),
            driver,
            credentials,
            http,
            time,
            hooks,
            bind_callback,
            app_callbacks,
            flows: RefCell::default(),
            project_flows: RefCell::default(),
            mutation: tokio::sync::Mutex::new(()),
            reports: RefCell::default(),
            fetches: RefCell::default(),
            catalog_at: RefCell::default(),
            console: RefCell::default(),
            openrouter,
        });
        routes.load_openrouter();
        routes
    }
    fn current(&self) -> ProviderConfig {
        self.credentials.config.borrow().clone()
    }
    fn configure(&self, config: ProviderConfig) {
        self.credentials.configure(config);
        self.driver.configure(self.credentials.fleet());
    }
    fn flush(&self, id: &str) {
        self.driver.invalidate(id);
        self.forget_usage(id);
        self.catalog_at.borrow_mut().remove(id);
        if id == "openrouter" {
            self.load_openrouter();
        }
    }
    fn definitions(&self) -> Vec<Definition> {
        self.driver.config().providers
    }
    fn lookup(&self, id: &str) -> Option<Definition> {
        self.definitions().into_iter().find(|p| p.id == id)
    }
    fn definition(&self, id: &str) -> Definition {
        self.lookup(id).unwrap_or_else(|| {
            ConfiguredProvider {
                id: id.into(),
                ..ConfiguredProvider::default()
            }
            .definition()
        })
    }
    fn primary(&self) -> Option<ModelPin> {
        router::selections(&self.driver.fleet(), self.driver.config().tags.view())
            .0
            .map(pin)
    }
    fn selection(&self) -> Value {
        let (p, f) = router::selections(&self.driver.fleet(), self.driver.config().tags.view());
        json!({"default_provider":p.as_ref().map(|p|&p.provider),"default_model":p.as_ref().map(|p|&p.model),"fallback_provider":f.as_ref().map(|p|&p.provider),"fallback_model":f.as_ref().map(|p|&p.model)})
    }
    async fn exchange(
        &self,
        request: HttpRequest,
        timeout: u64,
    ) -> Result<(u16, Value), vis_providers::ports::PortError> {
        json_request(self.http.as_ref(), self.time.as_ref(), timeout, request).await
    }
    fn cache_status(&self, def: &Definition, status: Value) -> Value {
        self.driver
            .record_probe(def.id.clone(), definition_key(def), status.clone());
        status
    }
    async fn discover(&self, def: &Definition, resolved: &Resolved) -> Option<Vec<Model>> {
        let preset = def.preset_or_custom();
        let facts = def.facts(preset.style, resolved);
        let request = catalog::model_request(preset, &facts, resolved.cloud_project.as_deref())?;
        let (code, body) = self.exchange(request, 4000).await.ok()?;
        catalog::parse_models(preset.catalog, code, &body).ok()
    }
    async fn status(&self, def: &Definition) -> Value {
        if openrouter::stock(def) {
            self.openrouter_models().await;
            return self.openrouter_status(def).await;
        }
        let result = self.credentials.resolve(&def.id, None).await;
        let status = match result {
            Ok(resolved)
                if resolved.credential.is_none()
                    && def.preset_or_custom().auth != AuthKind::Local =>
            {
                // A custom endpoint can run turns without a key. This does not
                // prove authentication. Only local presets use a liveness probe.
                unknown_status()
            }
            Ok(resolved) => {
                let preset = def.preset_or_custom();
                let facts = def.facts(preset.style, &resolved);
                let checked = if let Some(req) =
                    catalog::model_request(preset, &facts, resolved.cloud_project.as_deref())
                {
                    self.exchange(req, 4000).await.ok()
                } else {
                    None
                };
                if let Some((code, body)) = checked {
                    if let Ok(rows) = catalog::parse_models(preset.catalog, code, &body) {
                        self.driver.live_models(&def.id, rows);
                        self.catalog_at
                            .borrow_mut()
                            .insert(def.id.clone(), self.time.monotonic_ms());
                    }
                    if matches!(code, 401 | 403) {
                        json!({"auth_state":"rejected","is_authenticated":false})
                    } else if (200..300).contains(&code) {
                        json!({"auth_state":"verified","is_authenticated":true})
                    } else {
                        json!({"auth_state":"degraded","is_authenticated":resolved.credential.is_some()})
                    }
                } else {
                    json!({"auth_state":"degraded","is_authenticated":resolved.credential.is_some()})
                }
            }
            Err(crate::CredentialError::ReauthenticationRequired) => json!({
                "auth_state":"rejected","is_authenticated":false,
                "error":crate::CredentialError::REAUTHENTICATION_MESSAGE,
            }),
            Err(_) => unknown_status(),
        };
        self.cache_status(def, status)
    }
    async fn models(&self, def: &Definition, all: bool) -> Value {
        let fresh = self.catalog_at.borrow().get(&def.id).is_some_and(|at| {
            self.time.monotonic_ms().saturating_sub(*at) < catalog::LIVE_FRESH_MS
        });
        if openrouter::stock(def) {
            self.openrouter_models().await;
        } else if !fresh
            && let Ok(resolved) = self.credentials.resolve(&def.id, None).await
            && let Some(models) = self.discover(def, &resolved).await
        {
            self.driver.live_models(&def.id, models);
            self.catalog_at
                .borrow_mut()
                .insert(def.id.clone(), self.time.monotonic_ms());
        }
        let all_models = self
            .driver
            .fleet()
            .into_iter()
            .find(|p| p.id == def.id)
            .map(|p| p.models)
            .unwrap_or_else(|| def.row(&catalog::Catalog::default(), &[]).models);
        let preset = def.preset_or_custom();
        catalog::model_names(preset, &all_models, all)
    }
    fn unregistered_report(&self, id: &str) -> Value {
        let mut report = empty_report(id, "unknown-provider", self.time.wall_ms());
        report["dynamic"]["note"] = json!("Provider is not registered.");
        report
    }
    fn local_limits(&self, id: &str) -> Option<Value> {
        if !matches!(id, "ollama" | "lmstudio") {
            return None;
        }
        let mut report = empty_report(id, "unsupported", self.time.wall_ms());
        report["dynamic"]["note"] = json!("Provider does not expose limit metadata.");
        Some(report)
    }
    fn cached(&self, def: &Definition) -> Value {
        if let Some(report) = self.local_limits(&def.id) {
            return report;
        }
        if preset(&def.id).is_none() {
            return self.unregistered_report(&def.id);
        }
        self.reports
            .borrow()
            .get(&def.id)
            .map(|entry| entry.report.clone())
            .unwrap_or_else(|| {
                present_report(
                    def.preset_or_custom().label,
                    empty_report(&def.id, "unsupported", self.time.wall_ms()),
                )
            })
    }
    async fn usage(&self, def: &Definition, budget: u64) -> Value {
        if let Some(report) = self.local_limits(&def.id) {
            return report;
        }
        if preset(&def.id).is_none() {
            return self.unregistered_report(&def.id);
        }
        if let Some(entry) = self.reports.borrow().get(&def.id)
            && entry.is_fresh(self.time.monotonic_ms())
        {
            return entry.report.clone();
        }
        // Readers that miss together share one upstream call. The first reader's
        // budget bounds it, as the shared `delay` in Vis `cached-report` does.
        let flight = Rc::clone(self.fetches.borrow_mut().entry(def.id.clone()).or_default());
        let entry = flight.get_or_init(|| self.fetch_usage(def, budget)).await;
        // The first reader back stores the answer. A flush during the fetch drops it.
        let mut fetches = self.fetches.borrow_mut();
        if fetches
            .get(&def.id)
            .is_some_and(|current| Rc::ptr_eq(current, &flight))
        {
            fetches.remove(&def.id);
            self.reports
                .borrow_mut()
                .insert(def.id.clone(), entry.clone());
        }
        entry.report.clone()
    }
    /// Ask the usage endpoint once and settle its answer.
    async fn fetch_usage(&self, def: &Definition, budget: u64) -> limits::CachedReport {
        let mut ttl = if def.id == "anthropic-coding-plan" {
            limits::CLAUDE_LIMITS_FRESH_MS
        } else {
            limits::LIMITS_FRESH_MS
        };
        let wall = self.time.wall_ms();
        let preset = def.preset_or_custom();
        let report = if let Some((site, pair)) = self.console_access(def, preset.base_url) {
            ttl = alibaba_console::LIMITS_FRESH_MS;
            self.console_usage(&def.id, site, pair, budget).await
        } else if let Ok(resolved) = self.credentials.resolve(&def.id, None).await {
            let facts = def.facts(preset.style, &resolved);
            // Fixed vendor quota endpoints must never receive an override's credential.
            if def.base_url.as_deref().is_none_or(|url| {
                url.trim_end_matches('/') == preset.base_url.trim_end_matches('/')
            }) && let Some((request, timeout)) = limits::usage_request(
                &facts,
                resolved.copilot_oauth.as_deref(),
                resolved.cloud_project.as_deref(),
            ) {
                match self.exchange(request, timeout.min(budget)).await {
                    Ok((code, body)) => limits::parse_usage(
                        &def.id,
                        code,
                        &body,
                        self.primary()
                            .as_ref()
                            .filter(|p| p.provider == def.id)
                            .map(|p| p.model.as_str()),
                        resolved.account.as_deref(),
                        wall,
                    ),
                    Err(_) => empty_report(&def.id, "error", wall),
                }
            } else {
                limits::key_plan_report(&def.id, true, None, wall)
                    .unwrap_or_else(|| empty_report(&def.id, "unsupported", wall))
            }
        } else {
            limits::key_plan_report(&def.id, false, None, wall)
                .unwrap_or_else(|| empty_report(&def.id, "unauthenticated", wall))
        };
        let last_good = self
            .reports
            .borrow()
            .get(&def.id)
            .and_then(|entry| entry.last_good.clone());
        limits::settle(
            present_report(preset.label, report),
            ttl,
            self.time.monotonic_ms(),
            last_good,
        )
    }
    /// The console site and AccessKey pair of an Alibaba plan. The console region
    /// follows the inference host. Another host gets no AccessKey.
    fn console_access(
        &self,
        def: &Definition,
        preset_url: &str,
    ) -> Option<(alibaba_console::Site, (String, String))> {
        if !matches!(
            def.id.as_str(),
            "alibaba-coding-plan" | "alibaba-token-plan"
        ) {
            return None;
        }
        alibaba_console::site(def.base_url.as_deref().unwrap_or(preset_url))
            .zip(self.credentials.access_key(&def.id))
    }
    /// Read an Alibaba plan quota from the Model Studio console with an AccessKey
    /// pair. The token is kept until it expires; a signed-out token is minted again once.
    async fn console_usage(
        &self,
        id: &str,
        site: alibaba_console::Site,
        (key_id, secret): (String, String),
        budget: u64,
    ) -> Value {
        let wall = self.time.wall_ms();
        let timeout = alibaba_console::TIMEOUT_MS.min(budget);
        for _ in 0..2 {
            let (token, was_cached) = match self
                .console_token(id, site, (&key_id, &secret), wall, timeout)
                .await
            {
                Ok(minted) => minted,
                Err(report) => return report,
            };
            let Some(request) = alibaba_console::usage_request(id, site, &token) else {
                return empty_report(id, "unsupported", wall);
            };
            let Ok((code, body)) = self.exchange(request, timeout).await else {
                return empty_report(id, "error", wall);
            };
            let answer = alibaba_console::parse_usage(id, code, &body);
            if answer == Answer::SignedOut {
                self.console.borrow_mut().remove(id);
            }
            if answer == Answer::SignedOut && was_cached {
                continue;
            }
            return limits::console_report(id, answer, wall);
        }
        limits::console_report(id, Answer::SignedOut, wall)
    }
    /// The cached console token of `id`, or a new one, with whether it was cached.
    async fn console_token(
        &self,
        id: &str,
        site: alibaba_console::Site,
        (key_id, secret): (&str, &str),
        wall: i64,
        timeout: u64,
    ) -> Result<(String, bool), Value> {
        let cached = self
            .console
            .borrow()
            .get(id)
            .filter(|(minted_by, token)| minted_by == key_id && wall < token.expires_at_ms)
            .map(|(_, token)| token.token.clone());
        if let Some(token) = cached {
            return Ok((token, true));
        }
        let nonce = random_tag().map_err(|_| empty_report(id, "error", wall))?;
        let request = alibaba_console::token_request(site, key_id, secret, wall, &nonce);
        let (code, body) = self
            .exchange(request, timeout)
            .await
            .map_err(|_| empty_report(id, "error", wall))?;
        let token = alibaba_console::parse_token(code, &body, wall)
            .ok_or_else(|| limits::console_report(id, Answer::Rejected(code), wall))?;
        self.console
            .borrow_mut()
            .insert(id.into(), (key_id.into(), token.clone()));
        Ok((token.token, false))
    }
    /// Forget a provider's usage report and any fetch still in flight for it.
    fn forget_usage(&self, id: &str) {
        self.console.borrow_mut().remove(id);
        self.reports.borrow_mut().remove(id);
        self.fetches.borrow_mut().remove(id);
    }
    async fn fleet(&self, probe: Probe) -> Value {
        self.scoped_fleet(probe, Vec::new()).await
    }
    async fn scoped_fleet(&self, probe: Probe, mut project: Vec<ProjectProviderRow>) -> Value {
        if !project.is_empty() {
            let config = self.credentials.config.borrow();
            project.retain(|row| !config.suppressed.contains(&row.provider.id));
        }
        let config = self.driver.config();
        let mut work = Vec::new();
        for def in &config.providers {
            if project.iter().any(|row| row.provider.id == def.id) {
                continue;
            }
            let mode = match probe {
                Probe::All => router::Probe::Live,
                Probe::Changed => router::Probe::Changed,
                Probe::None => router::Probe::Cached,
            };
            if self.driver.needs_probe(&def.id, &definition_key(def), mode) {
                work.push(Box::pin(async {
                    self.status(def).await;
                    self.usage(def, limits::FLEET_LIMITS_BUDGET_MS).await;
                }));
            }
        }
        // Poll each row so a slow provider does not hold up the other rows.
        std::future::poll_fn(|cx| {
            work.retain_mut(|future| std::future::Future::poll(future.as_mut(), cx).is_pending());
            if work.is_empty() {
                std::task::Poll::Ready(())
            } else {
                std::task::Poll::Pending
            }
        })
        .await;
        let mut fleet = self.driver.fleet();
        for row in &project {
            if let Some(base) = fleet.iter_mut().find(|p| p.id == row.provider.id) {
                *base = row.provider.clone();
            } else {
                fleet.push(row.provider.clone());
            }
        }
        let (primary, fallback) = router::selections(&fleet, config.tags.view());
        let rows = fleet
            .iter()
            .map(|row| {
                if let Some(project) = project.iter().find(|p| p.provider.id == row.id) {
                    let mut wire = router::fleet_row(
                        row,
                        primary.as_ref(),
                        fallback.as_ref(),
                        &project.status,
                        &project.limits,
                    );
                    if row.shared.is_none()
                        && let Some(auth) = project.auth
                    {
                        wire["auth_kind"] = json!(auth.wire());
                    }
                    return wire;
                }
                router::fleet_row(
                    row,
                    primary.as_ref(),
                    fallback.as_ref(),
                    &self
                        .driver
                        .probe_status(&row.id)
                        .unwrap_or_else(unknown_status),
                    &self.cached(&self.definition(&row.id)),
                )
            })
            .collect::<Vec<_>>();
        json!({"providers":rows})
    }
    fn catalog(&self) -> Value {
        // Built-in provider registrations have no :provider/doc.
        let all: Vec<_> = presets::registered_ids()
            .into_iter()
            .map(|id| json!({"id":id,"doc":null}))
            .collect();
        let primary = self.primary();
        let mut rows = Vec::new();
        for provider in self.driver.fleet() {
            let def = self.definition(&provider.id);
            let preset = def.preset_or_custom();
            let report = self.cached(&def);
            let authenticated = self
                .driver
                .probe_status(&provider.id)
                .is_some_and(|s| s["is_authenticated"] == true);
            for model in provider.models.iter().filter(|m| m.chat_capable()) {
                let is_default = primary
                    .as_ref()
                    .is_some_and(|p| p.provider == provider.id && p.model == model.name);
                let mut row = model.wire(preset, authenticated, is_default, &report);
                row["provider"] = json!(provider.id);
                rows.push(row);
            }
        }
        json!({"providers":all,"models":rows})
    }
    async fn add(&self, input: &Value) -> Result<Value, ApiError> {
        let id = text(&input["id"])
            .ok_or_else(|| sdk_error("invalid-request", "id must be a non-blank provider id"))?;
        let p = preset(id).ok_or_else(|| {
            ApiError::new(
                404,
                "unknown-provider",
                format!("no such provider preset: {id}"),
            )
        })?;
        let _guard = self.mutation.lock().await;
        let mut config = self.current();
        if config.providers.iter().any(|p| p.id == id) {
            return Err(ApiError::new(
                409,
                "provider-exists",
                format!("{id} is already configured"),
            ));
        }
        let entry = ConfiguredProvider {
            id: id.into(),
            base_url: text(&input["base_url"])
                .map(str::to_owned)
                .or_else(|| Some(p.base_url.into())),
            ..ConfiguredProvider::default()
        };
        self.hooks.change(ConfigChange::Add(entry.clone())).await?;
        config.suppressed.retain(|p| p != id);
        config.providers.push(entry);
        self.configure(self.hooks.configured_fleet().await?.unwrap_or(config));
        self.flush(id);
        Ok(self.fleet(Probe::None).await)
    }
    async fn remove(&self, id: &str) -> Result<Value, ApiError> {
        let _guard = self.mutation.lock().await;
        let mut config = self.current();
        self.hooks.change(ConfigChange::Remove(id.into())).await?;
        self.cancel_owner(id);
        let _ = self.credentials.logout(id).await;
        config.providers.retain(|p| p.id != id);
        if !config.suppressed.iter().any(|p| p == id) {
            config.suppressed.push(id.into());
        }
        self.configure(self.hooks.configured_fleet().await?.unwrap_or(config));
        self.flush(id);
        let mut fleet = self.fleet(Probe::None).await;
        fleet["is_removed"] = json!(true);
        Ok(fleet)
    }
    async fn select(&self, input: &Value) -> Result<Value, ApiError> {
        let _guard = self.mutation.lock().await;
        let mut config = self.current();
        let role = text(&input["role"]).unwrap_or("primary");
        let id = text(&input["provider"]);
        let model = text(&input["model"]);
        if role == "thinking" {
            let provider = id.ok_or_else(|| {
                sdk_error("invalid-request", "provider must be a non-blank string")
            })?;
            let entry = config
                .providers
                .iter_mut()
                .find(|p| p.id == provider)
                .ok_or_else(|| sdk_error("invalid-request", "Unknown configured provider."))?;
            let value = text(&input["value"]).map(str::to_owned);
            let field = text(&input["setting"])
                .ok_or_else(|| sdk_error("invalid-request", "Unknown thinking setting."))?;
            let target = match field {
                "reasoning_level" | "reasoning-level" => &mut entry.reasoning_level,
                "reasoning_effort" | "reasoning-effort" => &mut entry.reasoning_effort,
                _ => return Err(sdk_error("invalid-request", "Unknown thinking setting.")),
            };
            target.clone_from(&value);
            self.hooks
                .change(ConfigChange::Reasoning(
                    provider.into(),
                    field.into(),
                    value,
                ))
                .await?;
            self.configure(config);
            return Ok(self.fleet(Probe::None).await);
        }
        if let Some(id) = id {
            let row = self
                .driver
                .fleet()
                .into_iter()
                .find(|p| p.id == id)
                .ok_or_else(|| sdk_error("invalid-request", "Unknown provider."))?;
            if model.is_none_or(|m| !row.models.iter().any(|known| known.name == m)) {
                return Err(sdk_error(
                    "invalid-request",
                    "Unknown model for this provider.",
                ));
            }
            if role == "fallback" && self.primary().is_some_and(|p| p.provider == id) {
                return Err(sdk_error(
                    "invalid-request",
                    "The fallback needs a different provider from the primary.",
                ));
            }
        }
        if role == "fallback" {
            config.tags.fallback_provider = id.map(str::to_owned);
            config.tags.fallback_model = model.map(str::to_owned);
        } else {
            config.tags.default_provider = id.map(str::to_owned);
            config.tags.default_model = model.map(str::to_owned);
            if config.tags.fallback_provider == config.tags.default_provider {
                config.tags.fallback_provider = None;
                config.tags.fallback_model = None;
            }
        }
        self.hooks
            .change(ConfigChange::Tags(config.tags.clone()))
            .await?;
        self.configure(config);
        Ok(self.selection())
    }
    async fn reset(&self, id: &str, input: &Value) -> Result<Value, ApiError> {
        if preset(id).is_none() && self.lookup(id).is_none() {
            return Err(ApiError::new(
                404,
                "unknown-provider",
                "Provider is not registered.",
            ));
        }
        if id != "openai-codex" {
            return Err(sdk_error(
                "reset-unsupported",
                "This provider has no reset credits.",
            ));
        }
        let invalid = || {
            sdk_error(
                "invalid-reset-request",
                "An account ID and an idempotency key are required.",
            )
        };
        let account = text(&input["account_id"]).ok_or_else(invalid)?;
        let key = text(&input["idempotency_key"])
            .filter(|s| s.len() <= 256)
            .ok_or_else(invalid)?;
        let definition = self.definition(id);
        let preset = definition.preset_or_custom();
        if definition
            .base_url
            .as_deref()
            .is_some_and(|base| base.trim_end_matches('/') != preset.base_url)
        {
            return Err(sdk_error(
                "reset-unsupported",
                "This endpoint has no reset credits.",
            ));
        }
        let fail = || {
            upstream(
                "reset-unconfirmed",
                "Could not confirm the reset. Retry the same attempt to check its result.",
            )
        };
        let mut resolve = self
            .credentials
            .resolve(id, None)
            .await
            .map_err(|_| fail())?;
        for attempt in 0..=1 {
            if resolve.account.as_deref() != Some(account) {
                return Err(ApiError::new(
                    409,
                    "account-changed",
                    "The Codex account changed. Review its limits before using a reset.",
                ));
            }
            let facts = definition.facts(preset.style, &resolve);
            let (req, ttl) =
                limits::reset_credit_request(&facts, account, Some(key)).ok_or_else(invalid)?;
            let (code, result) = self.exchange(req, ttl).await.map_err(|_| fail())?;
            if attempt == 0 && matches!(code, 401 | 403) {
                let rejected = resolve.credential.as_deref();
                resolve = self
                    .credentials
                    .resolve(id, rejected)
                    .await
                    .map_err(|_| fail())?;
                continue;
            }
            if code == 200
                && let Some(
                    outcome @ ("reset" | "nothing_to_reset" | "no_credit" | "already_redeemed"),
                ) = result["code"].as_str()
            {
                self.forget_usage(id);
                return Ok(json!({"outcome":outcome}));
            }
            break;
        }
        Err(fail())
    }
}

fn definition_key(def: &Definition) -> Value {
    json!({"base":def.base_url,"style":def.style.map(|s|s.wire()),"models":def.models.iter().map(|m|&m.name).collect::<Vec<_>>()})
}

impl ProviderRoutes for Routes {
    fn provider(
        &self,
        op: ProviderOp,
        provider: Option<String>,
        context: Option<String>,
        input: Value,
    ) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            let id = provider.as_deref().unwrap_or_default();
            if let Some(result) = self
                .project_operation(op, id, context.as_deref(), &input)
                .await?
            {
                return Ok(result);
            }
            match op {
                ProviderOp::Presets => {
                    let ids = self.definitions();
                    Ok(presets::picker(
                        &ids.iter().map(|p| p.id.as_str()).collect::<Vec<_>>(),
                        &[],
                    ))
                }
                ProviderOp::Add => self.add(&input).await,
                ProviderOp::Remove => self.remove(id).await,
                ProviderOp::AuthStart => self.start(id).await,
                ProviderOp::AuthComplete => self.complete_manual(&input).await,
                ProviderOp::AuthPoll => self.poll(&input),
                ProviderOp::AuthCancel => Ok(self.cancel(&input)),
                ProviderOp::Logout => self.logout(id).await,
                ProviderOp::Limits => {
                    Ok(json!({"report":self.usage(&self.definition(id),30_000).await}))
                }
                ProviderOp::Models => Ok(self
                    .models(&self.definition(id), input["show_all"] == true)
                    .await),
                ProviderOp::Status => Ok(json!({"status":self.status(&self.definition(id)).await})),
                ProviderOp::ResetCredits => self.reset(id, &input).await,
                ProviderOp::Catalog => Ok(self.catalog()),
                ProviderOp::Select => self.select(&input).await,
            }
        })
    }
    fn session_pin(&self, id: String, pin: Option<ModelPin>) -> ApiFuture<'_, ()> {
        self.hooks.session_pin(id, pin)
    }
    fn session_default(&self, session: &SessionFacts) -> ApiFuture<'_, Option<ModelPin>> {
        self.hooks
            .session_default(session, session.root.as_ref().and_then(|_| self.primary()))
    }
    fn reveal_secret(&self, handle: String) -> ApiFuture<'_, Option<String>> {
        self.hooks.reveal_secret(handle)
    }
    fn forget_secret(&self, handle: String) -> ApiFuture<'_, bool> {
        self.hooks.forget_secret(handle)
    }
}
impl Routing for Routes {
    fn route_available(&self, provider: &str) -> bool {
        self.driver.route_available(provider)
    }

    fn snapshot(&self, probe: Probe) -> ApiFuture<'_, Value> {
        Box::pin(async move { Ok(self.fleet(probe).await) })
    }
    fn snapshot_scoped<'a>(&'a self, probe: Probe, session: &'a str) -> ApiFuture<'a, Value> {
        let project = self.hooks.project_fleet(session, probe);
        Box::pin(async move { Ok(self.scoped_fleet(probe, project.await?).await) })
    }
    fn default_model(&self) -> ApiFuture<'_, ModelPin> {
        Box::pin(async {
            self.primary().ok_or_else(|| {
                ApiError::new(
                    503,
                    "no-provider",
                    "make-router requires at least one provider",
                )
            })
        })
    }
    fn validate_pin_scoped<'a>(
        &'a self,
        pin: ModelPin,
        session: &'a str,
    ) -> ApiFuture<'a, ModelPin> {
        Box::pin(async move {
            if self
                .hooks
                .project_bindings(session)
                .await?
                .is_some_and(|bindings| bindings.provider(&pin.provider).is_some())
            {
                Ok(pin)
            } else {
                self.validate_pin(pin).await
            }
        })
    }

    fn validate_pin(&self, pin: ModelPin) -> ApiFuture<'_, ModelPin> {
        Box::pin(async move {
            if self.lookup(&pin.provider).is_some() {
                Ok(pin)
            } else {
                let message = "Select a provider configured on this gateway.";
                Err(sdk_error("unknown-provider", message)
                    .public(message)
                    .extra("provider_id", pin.provider))
            }
        })
    }
}
