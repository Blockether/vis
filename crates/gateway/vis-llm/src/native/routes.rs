use crate::native::{
    accounts::AccountEntry,
    credentials::{NativeCredentials, adapter, random_tag},
    host::{
        BindCallback, ConfigChange, ConfiguredProvider, HostHooks, NativeTime, ProjectProviderRow,
        ProviderConfig, sdk_error,
    },
};
use crate::{Credentials, Definition, ModelDriver, Resolved, json_request};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::{Arc, Weak},
};
use vis_codec::lock::Lock;
use vis_gateway_core::{
    ApiError,
    services::{ApiFuture, Probe, ProviderOp, ProviderRoutes, RouteRow, Routing},
    store::{ModelPin, SessionFacts},
};
use vis_llm_providers::{
    alibaba_console::{AccessKey, ConsoleToken},
    catalog::{self, Model},
    limits::{self, empty_report, present_report},
    ports::{ClockPort, HttpPort, HttpRequest},
    presets::{self, AuthKind, preset},
    router::{self, Pick},
};

mod alibaba;
pub(crate) mod context;
pub(crate) use context::bound_provider;
mod flows;
mod openrouter;
mod speech;

/// The usage reports and the requests for them, by health key.
#[derive(Default)]
struct Usage {
    reports: BTreeMap<String, limits::CachedReport>,
    fetches: BTreeMap<String, Arc<tokio::sync::OnceCell<limits::CachedReport>>>,
}

pub(crate) struct Routes {
    weak: Weak<Self>,
    driver: ModelDriver,
    credentials: Arc<NativeCredentials>,
    http: Arc<dyn HttpPort>,
    time: Arc<NativeTime>,
    hooks: Arc<dyn HostHooks>,
    bind_callback: BindCallback,
    app_callbacks: BTreeSet<String>,
    flows: Lock<BTreeMap<String, flows::Flow>>,
    project_flows: Lock<BTreeMap<String, context::Flow>>,
    mutation: tokio::sync::Mutex<()>,
    usage: Lock<Usage>,
    catalog_at: Lock<BTreeMap<String, u64>>,
    /// Alibaba console tokens by provider, with the AccessKey ID that minted each.
    console: Lock<BTreeMap<String, (String, ConsoleToken)>>,
    /// STS keys of the Alibaba Cloud sign-in, by Alibaba plan.
    sts: Lock<BTreeMap<String, (AccessKey, i64)>>,
    /// One sign-in refresh at a time: a refresh token is used once.
    console_gate: tokio::sync::Mutex<()>,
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
fn reauthentication_status() -> Value {
    json!({
        "auth_state":"rejected","is_authenticated":false,
        "error":crate::CredentialError::REAUTHENTICATION_MESSAGE,
    })
}
fn signed_out_status() -> Value {
    json!({"auth_state":"signed_out","is_authenticated":false})
}
fn unknown_status() -> Value {
    json!({"auth_state":"unverified","is_authenticated":false})
}

impl Routes {
    pub(crate) fn new(
        driver: ModelDriver,
        credentials: Arc<NativeCredentials>,
        http: Arc<dyn HttpPort>,
        time: Arc<NativeTime>,
        hooks: Arc<dyn HostHooks>,
        bind_callback: BindCallback,
        app_callbacks: BTreeSet<String>,
    ) -> Arc<Self> {
        let openrouter = openrouter::Cache::new(credentials.home());
        let routes = Arc::new_cyclic(|weak| Self {
            weak: weak.clone(),
            driver,
            credentials,
            http,
            time,
            hooks,
            bind_callback,
            app_callbacks,
            flows: Lock::default(),
            project_flows: Lock::default(),
            mutation: tokio::sync::Mutex::new(()),
            usage: Lock::default(),
            catalog_at: Lock::default(),
            console: Lock::default(),
            sts: Lock::default(),
            console_gate: tokio::sync::Mutex::new(()),
            openrouter,
        });
        routes.load_openrouter();
        routes
    }
    fn current(&self) -> ProviderConfig {
        self.credentials.config.lock().clone()
    }
    fn configure(&self, config: ProviderConfig) {
        self.credentials.configure(config);
        self.driver.configure(self.credentials.fleet());
    }
    fn flush(&self, id: &str) {
        {
            let mut catalog_at = self.catalog_at.lock();
            self.driver.invalidate(id);
            catalog_at.remove(id);
        }
        self.forget_usage(id);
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
    async fn exchange(
        &self,
        request: HttpRequest,
        timeout: u64,
    ) -> Result<(u16, Value), vis_llm_providers::ports::PortError> {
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
        self.status_of(def, None).await
    }
    /// The sign-in status of one account (`None`: the primary), cached under
    /// its health key.
    async fn status_of(&self, def: &Definition, account: Option<&str>) -> Value {
        if account.is_none() && openrouter::stock(def) {
            self.openrouter_models().await;
            return self.openrouter_status(def).await;
        }
        let result = match account {
            None => self.credentials.resolve(&def.id, None).await,
            Some(account) => {
                self.credentials
                    .resolve_account_of(&def.id, Some(account), None)
                    .await
            }
        };
        let status = match result {
            Ok(resolved)
                if resolved.credential.is_none()
                    && def.preset_or_custom().auth != AuthKind::Local =>
            {
                // A custom endpoint can run turns without a key. This does not
                // prove authentication. Only local presets use a liveness probe.
                unknown_status()
            }
            Ok(resolved) => self.probe_status(def, &resolved).await,
            Err(crate::CredentialError::ReauthenticationRequired) => reauthentication_status(),
            Err(crate::CredentialError::Missing) if account.is_some() => signed_out_status(),
            Err(_) => unknown_status(),
        };
        let Some(account) = account else {
            let status = self.with_console(def, status);
            return self.cache_status(def, status);
        };
        self.driver.record_probe(
            router::account_key(&def.id, Some(account)),
            definition_key(def),
            status.clone(),
        );
        status
    }
    /// Ask the provider for its models with `resolved` and read the sign-in state from the answer.
    async fn probe_status(&self, def: &Definition, resolved: &Resolved) -> Value {
        let preset = def.preset_or_custom();
        let facts = def.facts(preset.style, resolved);
        let checked = if let Some(req) =
            catalog::model_request(preset, &facts, resolved.cloud_project.as_deref())
        {
            self.exchange(req, 4000).await.ok()
        } else {
            None
        };
        let Some((code, body)) = checked else {
            return json!({"auth_state":"degraded","is_authenticated":resolved.credential.is_some()});
        };
        if let Ok(rows) = catalog::parse_models(preset.catalog, code, &body) {
            self.keep_models(&def.id, rows);
        }
        if matches!(code, 401 | 403) {
            json!({"auth_state":"rejected","is_authenticated":false})
        } else if (200..300).contains(&code) {
            json!({"auth_state":"verified","is_authenticated":true})
        } else {
            json!({"auth_state":"degraded","is_authenticated":resolved.credential.is_some()})
        }
    }
    /// Keep the models that a provider lists now. A flush removes both or none.
    fn keep_models(&self, id: &str, models: Vec<Model>) {
        let mut catalog_at = self.catalog_at.lock();
        self.driver.live_models(id, models);
        catalog_at.insert(id.into(), self.time.monotonic_ms());
    }
    async fn models(&self, def: &Definition, all: bool) -> Value {
        let fresh = self.catalog_at.lock().get(&def.id).is_some_and(|at| {
            self.time.monotonic_ms().saturating_sub(*at) < catalog::LIVE_FRESH_MS
        });
        if openrouter::stock(def) {
            self.openrouter_models().await;
        } else if !fresh
            && let Ok(resolved) = self.credentials.resolve(&def.id, None).await
            && let Some(models) = self.discover(def, &resolved).await
        {
            self.keep_models(&def.id, models);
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
        self.report(&def.id).unwrap_or_else(|| {
            present_report(
                def.preset_or_custom().label,
                empty_report(&def.id, "unsupported", self.time.wall_ms()),
            )
        })
    }
    async fn usage(&self, def: &Definition, budget: u64) -> Value {
        self.usage_of(def, None, budget).await
    }
    /// The limits report of one account (`None`: the primary). Reports,
    /// fetches and quota blocks key on the account's health key.
    async fn usage_of(&self, def: &Definition, account: Option<&str>, budget: u64) -> Value {
        let key = router::account_key(&def.id, account);
        if let Some(report) = self.local_limits(&def.id) {
            return report;
        }
        if preset(&def.id).is_none() {
            return self.unregistered_report(&def.id);
        }
        // Readers that miss together share one upstream call. The first reader's
        // budget bounds it, as the shared `delay` in Vis `cached-report` does.
        let flight = {
            let mut usage = self.usage.lock();
            if let Some(entry) = usage.reports.get(&key)
                && entry.is_fresh(self.time.monotonic_ms())
            {
                return entry.report.clone();
            }
            Arc::clone(usage.fetches.entry(key.clone()).or_default())
        };
        let entry = flight
            .get_or_init(|| self.fetch_usage(def, account, budget))
            .await;
        // The first reader back stores the answer. A flush during the fetch drops it.
        let mut usage = self.usage.lock();
        if usage
            .fetches
            .get(&key)
            .is_some_and(|current| Arc::ptr_eq(current, &flight))
        {
            usage.fetches.remove(&key);
            self.report_quota(&key, entry);
            usage.reports.insert(key, entry.clone());
        }
        entry.report.clone()
    }
    fn report_quota(&self, id: &str, entry: &limits::CachedReport) {
        if entry.report.get("status").and_then(Value::as_str) != Some("ok") {
            return;
        }
        let now = self.time.monotonic_ms();
        let wall = self.time.wall_ms();
        let fallback = entry.expires_at_ms.max(now.saturating_add(60_000));
        let until = entry
            .report
            .pointer("/dynamic/limits")
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
            .filter(|row| {
                row.pointer("/presentation/is_exhausted")
                    .and_then(Value::as_bool)
                    == Some(true)
            })
            .map(|row| {
                row.pointer("/window/resets_at")
                    .and_then(Value::as_i64)
                    .map_or(fallback, |reset| {
                        now.saturating_add(reset.saturating_sub(wall).max(0).cast_unsigned())
                    })
            })
            .max()
            .unwrap_or_default();
        self.driver.report_quota(id, until);
    }
    async fn usage_credentials(
        &self,
        def: &Definition,
        account: Option<&str>,
        rejected: Option<&str>,
    ) -> Option<Resolved> {
        let resolved = match account {
            None => self.credentials.resolve(&def.id, rejected).await,
            Some(account) => {
                self.credentials
                    .resolve_account_of(&def.id, Some(account), rejected)
                    .await
            }
        };
        match resolved {
            Ok(resolved) => Some(resolved),
            Err(crate::CredentialError::ReauthenticationRequired) if account.is_some() => {
                self.driver.record_probe(
                    router::account_key(&def.id, account),
                    definition_key(def),
                    reauthentication_status(),
                );
                None
            }
            Err(crate::CredentialError::ReauthenticationRequired) => {
                self.cache_status(def, reauthentication_status());
                None
            }
            Err(_) => None,
        }
    }
    async fn subscription_usage(
        &self,
        def: &Definition,
        account: Option<&str>,
        mut resolved: Resolved,
        budget: u64,
        wall: i64,
    ) -> Value {
        let preset = def.preset_or_custom();
        let unsupported = || {
            limits::key_plan_report(&def.id, true, None, wall)
                .unwrap_or_else(|| empty_report(&def.id, "unsupported", wall))
        };
        // Fixed vendor quota endpoints must never receive an override's credential.
        if def
            .base_url
            .as_deref()
            .is_some_and(|url| url.trim_end_matches('/') != preset.base_url.trim_end_matches('/'))
        {
            return unsupported();
        }
        // Copilot usage takes the GitHub token, not the renewable inference lease.
        let mut retry = matches!(
            def.id.as_str(),
            "anthropic-coding-plan" | "openai-codex" | "antigravity"
        );
        loop {
            let Some((request, timeout)) = limits::usage_request(
                &def.facts(preset.style, &resolved),
                resolved.copilot_oauth.as_deref(),
                resolved.cloud_project.as_deref(),
            ) else {
                return unsupported();
            };
            let Ok((code, body)) = self.exchange(request, timeout.min(budget)).await else {
                return empty_report(&def.id, "error", wall);
            };
            if retry
                && matches!(code, 401 | 403)
                && let Some(rejected) = resolved.credential.as_deref()
                && let Some(fresh) = self.usage_credentials(def, account, Some(rejected)).await
                && fresh.credential != resolved.credential
            {
                retry = false;
                resolved = fresh;
                continue;
            }
            return limits::parse_usage(
                &def.id,
                code,
                &body,
                self.primary()
                    .as_ref()
                    .filter(|p| p.provider == def.id)
                    .map(|p| p.model.as_str()),
                resolved.account.as_deref(),
                wall,
            );
        }
    }
    /// Fetch usage and settle the final answer.
    async fn fetch_usage(
        &self,
        def: &Definition,
        account: Option<&str>,
        budget: u64,
    ) -> limits::CachedReport {
        // A slow response must not push expiry past the next refresh.
        let started_ms = self.time.monotonic_ms();
        let wall = self.time.wall_ms();
        let preset = def.preset_or_custom();
        // The console sign-in belongs to the primary account.
        let console = account
            .is_none()
            .then(|| self.console_access(def, preset.base_url))
            .flatten();
        let report = if let Some((site, access)) = console {
            self.console_usage(&def.id, site, &access, budget).await
        } else if let Some(resolved) = self.usage_credentials(def, account, None).await {
            self.subscription_usage(def, account, resolved, budget, wall)
                .await
        } else {
            limits::key_plan_report(&def.id, false, None, wall)
                .unwrap_or_else(|| empty_report(&def.id, "unauthenticated", wall))
        };
        let last_good = self
            .usage
            .lock()
            .reports
            .get(&router::account_key(&def.id, account))
            .and_then(|entry| entry.last_good.clone());
        limits::settle(present_report(preset.label, report), started_ms, last_good)
    }
    /// Forget a provider's usage report and any fetch still in flight for it.
    fn forget_usage(&self, id: &str) {
        self.console.lock().remove(id);
        let mut usage = self.usage.lock();
        self.driver.report_quota(id, 0);
        usage.reports.remove(id);
        usage.fetches.remove(id);
    }
    /// The last usage report of a health key.
    fn report(&self, key: &str) -> Option<Value> {
        let usage = self.usage.lock();
        usage.reports.get(key).map(|entry| entry.report.clone())
    }
    async fn fleet(&self, probe: Probe) -> Value {
        self.scoped_fleet(probe, Vec::new()).await
    }
    /// Drop the project rows that the person removed, then make the checks of the machine
    /// providers that `probe` allows.
    async fn check_fleet(&self, probe: Probe, project: &mut Vec<ProjectProviderRow>) {
        if !project.is_empty() {
            let config = self.credentials.config.lock();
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
                // A local server costs nothing to ask, and can stop at any time.
                Probe::Recent if def.preset_or_custom().auth == AuthKind::Local => {
                    router::Probe::Live
                }
                Probe::Recent => router::Probe::Recent,
                Probe::Changed => router::Probe::Changed,
                Probe::None => router::Probe::Cached,
            };
            let stale = self.account_ids(&def.id).into_iter().filter(|account| {
                let key = router::account_key(&def.id, account.as_deref());
                self.driver.needs_probe(&key, &definition_key(def), mode)
            });
            work.extend(stale.map(|account| {
                Box::pin(async move {
                    self.status_of(def, account.as_deref()).await;
                    self.usage_of(def, account.as_deref(), limits::FLEET_LIMITS_BUDGET_MS)
                        .await;
                })
            }));
        }
        poll_rows(work).await;
    }
    async fn scoped_fleet(&self, probe: Probe, mut project: Vec<ProjectProviderRow>) -> Value {
        self.check_fleet(probe, &mut project).await;
        if project.is_empty() {
            return self
                .driver
                .with_rows(|rows| self.fleet_rows(rows, &project));
        }
        let mut fleet = self.driver.fleet();
        for row in &project {
            if let Some(base) = fleet.iter_mut().find(|p| p.id == row.provider.id) {
                *base = row.provider.clone();
            } else {
                fleet.push(row.provider.clone());
            }
        }
        self.fleet_rows(&fleet, &project)
    }
    fn fleet_rows(&self, fleet: &[router::Provider], project: &[ProjectProviderRow]) -> Value {
        let config = self.driver.config();
        let (primary, fallback) = router::selections(fleet, config.tags.view());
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
                let status = self
                    .driver
                    .probe_status(&row.id)
                    .unwrap_or_else(unknown_status);
                let mut wire = router::fleet_row(
                    row,
                    primary.as_ref(),
                    fallback.as_ref(),
                    &status,
                    &self.cached(&self.definition(&row.id)),
                );
                if let Some(fields) = wire.as_object_mut() {
                    fields.insert("accounts".into(), self.account_rows(&row.id, &status));
                }
                wire
            })
            .collect();
        // Move the rows: `json!` copies them.
        let mut wire = json!({"providers":null});
        wire["providers"] = Value::Array(rows);
        wire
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
            for model in provider
                .models
                .iter()
                .filter(|m| catalog::offered(Some(preset), m))
            {
                let is_default = primary
                    .as_ref()
                    .is_some_and(|p| p.provider == provider.id && p.model == model.name);
                let mut row = model.wire(preset, authenticated, is_default, &report);
                row["provider"] = json!(provider.id);
                rows.push(row);
            }
        }
        // Move the rows: `json!` copies them.
        let mut wire = json!({"providers":all,"models":null});
        wire["models"] = Value::Array(rows);
        wire
    }
    async fn add(&self, input: &Value) -> Result<Value, ApiError> {
        let id = text(&input["id"])
            .ok_or_else(|| sdk_error("invalid-request", "id must be a non-blank provider id"))?;
        let entry = provider_entry(id, input)?;
        let _guard = self.mutation.lock().await;
        let mut config = self.current();
        if config.providers.iter().any(|p| p.id == id) {
            return Err(ApiError::new(
                409,
                "provider-exists",
                format!("{id} is already configured"),
            ));
        }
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
        for account in self.credentials.ordered_accounts(id) {
            let _ = self.credentials.logout(id, Some(&account.id)).await;
        }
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
        if input["role"] != "thinking" {
            return Err(sdk_error("invalid-request", "Expected the thinking role."));
        }
        let id = text(&input["provider"]);
        let provider =
            id.ok_or_else(|| sdk_error("invalid-request", "provider must be a non-blank string"))?;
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
        Ok(self.fleet(Probe::None).await)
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

fn unknown_account() -> ApiError {
    ApiError::new(
        404,
        "unknown-account",
        "The provider has no account with this id.",
    )
}

impl Routes {
    /// The account that `input` names. `None` is the primary, so a path with
    /// the primary's id acts exactly like the path without an account.
    fn account(&self, id: &str, input: &Value) -> Result<Option<String>, ApiError> {
        let account = input["account"].as_str().ok_or_else(unknown_account)?;
        if self.lookup(id).is_none() {
            return Err(unknown(id));
        }
        let accounts = self.credentials.ordered_accounts(id);
        match accounts.iter().position(|a| a.id == account) {
            Some(0) => Ok(None),
            Some(_) => Ok(Some(account.to_owned())),
            None => Err(unknown_account()),
        }
    }
    /// An operation on one fallback account.
    async fn account_operation(
        &self,
        op: ProviderOp,
        id: &str,
        account: &str,
        input: &Value,
    ) -> Result<Value, ApiError> {
        let def = self.definition(id);
        match op {
            ProviderOp::Status => Ok(json!({"status":self.status_of(&def, Some(account)).await})),
            ProviderOp::Limits => {
                Ok(json!({"report":self.usage_of(&def, Some(account), 30_000).await}))
            }
            ProviderOp::AuthStart => self.start_account(id, Some(account), input).await,
            ProviderOp::AuthComplete | ProviderOp::AuthPoll | ProviderOp::AuthCancel => {
                self.account_flow(op, id, Some(account), input).await
            }
            ProviderOp::Logout => self.logout_account(id, account, input).await,
            _ => Err(unknown_account()),
        }
    }
    async fn add_account(&self, id: &str, input: &Value) -> Result<Value, ApiError> {
        let label = text(&input["label"])
            .filter(|l| l.chars().count() <= 64 && !l.contains(['/', '@']))
            .ok_or_else(|| {
                sdk_error(
                    "invalid-input",
                    "label must be 1 to 64 characters without / or @.",
                )
            })?;
        let _guard = self.mutation.lock().await;
        if self.lookup(id).is_none() {
            return Err(unknown(id));
        }
        let mut rows: Vec<AccountEntry> = self
            .credentials
            .ordered_accounts(id)
            .into_iter()
            .map(|a| AccountEntry {
                account: a.id,
                label: a.label,
            })
            .collect();
        if rows.iter().any(|row| row.label == label) {
            return Err(sdk_error(
                "duplicate-label",
                "Another account of this provider has this label.",
            ));
        }
        let account = random_tag().map_err(|_| failed_account())?;
        rows.push(AccountEntry {
            account: account.clone(),
            label: label.into(),
        });
        self.hooks
            .change(ConfigChange::Accounts(id.into(), rows.clone()))
            .await?;
        let mut config = self.current();
        config.accounts.insert(id.into(), rows);
        self.configure(config);
        Ok(json!({
            "account":account,"label":label,"provider_account":null,"is_primary":false,
            "status":signed_out_status(),"limits":null,
        }))
    }
    /// The accounts of a machine row, primary first, with cached status and limits.
    fn account_rows(&self, id: &str, primary_status: &Value) -> Value {
        let rows: Vec<Value> = self
            .credentials
            .ordered_accounts(id)
            .into_iter()
            .map(|a| {
                let key = router::account_key(id, (!a.is_primary).then_some(a.id.as_str()));
                let status = if a.is_primary {
                    primary_status.clone()
                } else {
                    self.driver
                        .probe_status(&key)
                        .unwrap_or_else(signed_out_status)
                };
                json!({
                    "account":a.id,"label":a.label,"provider_account":a.provider_account,
                    "is_primary":a.is_primary,"status":status,
                    "limits":self.report(&key),
                })
            })
            .collect();
        json!(rows)
    }
    /// The fallback account ids of `id`, in order.
    /// The accounts of `id`: the primary (`None`) first, then the fallbacks in order.
    fn account_ids(&self, id: &str) -> Vec<Option<String>> {
        let mut accounts = vec![None];
        accounts.extend(self.fallbacks(id).into_iter().map(Some));
        accounts
    }
    fn fallbacks(&self, id: &str) -> Vec<String> {
        self.credentials
            .ordered_accounts(id)
            .into_iter()
            .skip(1)
            .map(|a| a.id)
            .collect()
    }
    /// Drop cached state of one fallback account after its sign-in changed.
    fn flush_account(&self, id: &str, account: &str) {
        let key = router::account_key(id, Some(account));
        self.driver.invalidate(&key);
        self.forget_usage(&key);
        self.driver.configure(self.credentials.fleet());
    }
}

fn failed_account() -> ApiError {
    ApiError::new(503, "accounts-unavailable", "Could not add the account.")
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
            // Accounts belong to machine providers; a project provider has none.
            let account = if input.get("account").is_some() {
                Some(self.account(id, &input)?)
            } else {
                None
            };
            if account.is_none()
                && let Some(result) = self
                    .project_operation(op, id, context.as_deref(), &input)
                    .await?
            {
                return Ok(result);
            }
            if let Some(Some(account)) = &account {
                return self.account_operation(op, id, account, &input).await;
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
                ProviderOp::AuthStart => self.start(id, &input).await,
                ProviderOp::AuthComplete => self.complete_manual(&input).await,
                ProviderOp::AuthPoll => self.poll(&input),
                ProviderOp::AuthCancel => Ok(self.cancel(&input)),
                ProviderOp::Logout => self.logout(id, &input).await,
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
                ProviderOp::AddAccount => self.add_account(id, &input).await,
            }
        })
    }
    fn session_pin(
        &self,
        id: String,
        pin: Option<ModelPin>,
        account: Option<String>,
    ) -> ApiFuture<'_, ()> {
        self.hooks.session_pin(id, pin, account)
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
async fn poll_rows<F: Future>(mut work: Vec<std::pin::Pin<Box<F>>>) {
    // Poll each row so a slow provider does not hold up the other rows.
    std::future::poll_fn(|cx| {
        work.retain_mut(|future| future.as_mut().poll(cx).is_pending());
        if work.is_empty() {
            std::task::Poll::Ready(())
        } else {
            std::task::Poll::Pending
        }
    })
    .await;
}

impl Routing for Routes {
    fn refresh_limits(&self) -> vis_gateway_core::ports::LocalBoxFuture<'_, ()> {
        Box::pin(async move {
            let defs = self.definitions();
            // Every account reads its own report, so quota blocks one account.
            let work: Vec<_> = defs
                .iter()
                .filter(|def| preset(&def.id).is_some())
                .flat_map(|def| {
                    self.account_ids(&def.id)
                        .into_iter()
                        .map(move |account| (def, account))
                })
                .map(|(def, account)| {
                    Box::pin(async move {
                        self.usage_of(def, account.as_deref(), limits::FLEET_LIMITS_BUDGET_MS)
                            .await;
                    })
                })
                .collect();
            poll_rows(work).await;
        })
    }

    fn route_available(&self, provider: &str) -> bool {
        self.driver.route_available(provider)
    }

    fn account_available(&self, provider: &str, account: &str) -> bool {
        self.driver.account_available(provider, Some(account))
    }

    fn project_blocked<'a>(&'a self, session: &'a str) -> ApiFuture<'a, BTreeSet<String>> {
        Box::pin(async move {
            let project = self.hooks.project_key(session).await?;
            Ok(project.map_or_else(BTreeSet::new, |project| {
                self.driver.project_blocked(&project).into_iter().collect()
            }))
        })
    }

    fn preview_fallback(&self, configured: Option<&ModelPin>) -> Option<ModelPin> {
        let preferred = configured.cloned().or_else(|| self.primary())?;
        if self.route_available(&preferred.provider) {
            return None;
        }
        let policy = router::RoutePolicy {
            needs_tools: true,
            ..Default::default()
        };
        router::candidates(
            &self.driver.fleet(),
            self.driver.config().tags.view(),
            &policy,
        )
        .into_iter()
        .find(|pick| self.route_available(&pick.provider))
        .map(pin)
    }

    fn snapshot(&self, probe: Probe) -> ApiFuture<'_, Value> {
        Box::pin(async move { Ok(self.fleet(probe).await) })
    }
    fn snapshot_scoped<'a>(&'a self, probe: Probe, session: &'a str) -> ApiFuture<'a, Value> {
        let project = self.hooks.project_fleet(session, probe);
        Box::pin(async move { Ok(self.scoped_fleet(probe, project.await?).await) })
    }
    fn route_rows<'a>(
        &'a self,
        session: &'a str,
        wanted: &'a [ModelPin],
    ) -> ApiFuture<'a, Vec<RouteRow>> {
        Box::pin(async move {
            let mut project = self.hooks.project_fleet(session, Probe::None).await?;
            self.check_fleet(Probe::None, &mut project).await;
            let row = |provider: &router::Provider, status: Option<&Value>| RouteRow {
                provider: provider.id.clone(),
                is_usable: provider.shared.is_some() || status.is_none_or(RouteRow::is_usable),
                models: wanted
                    .iter()
                    .filter(|pin| pin.provider == provider.id)
                    .filter(|pin| {
                        let preset = preset(&provider.id).copied();
                        let mut named = provider.models.iter().filter(|m| m.name == pin.model);
                        named.any(|model| catalog::offered(preset, model))
                    })
                    .map(|pin| pin.model.clone())
                    .collect(),
            };
            let is_wanted = |id: &str| wanted.iter().any(|pin| pin.provider == id);
            // A project row replaces the machine row of the same provider.
            let mut rows: Vec<_> = project
                .iter()
                .filter(|own| is_wanted(&own.provider.id))
                .map(|own| row(&own.provider, Some(&own.status)))
                .collect();
            self.driver.with_rows(|machine| {
                for provider in machine {
                    if is_wanted(&provider.id)
                        && !project.iter().any(|own| own.provider.id == provider.id)
                    {
                        let status = self.driver.probe_status(&provider.id);
                        rows.push(row(provider, status.as_ref()));
                    }
                }
            });
            Ok(rows)
        })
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

fn is_cloudflare_gateway(url: &str) -> bool {
    let parts = url.trim_end_matches('/').split('/').collect::<Vec<_>>();
    matches!(parts.as_slice(), ["https:", "", "gateway.ai.cloudflare.com", "v1", account, gateway, "compat"]
        if [account, gateway].iter().all(|s| !s.is_empty()
            && s.bytes().all(|c| c.is_ascii_alphanumeric() || matches!(c, b'-' | b'_'))))
}

fn is_custom_id(id: &str) -> bool {
    id.len() <= 64
        && id.starts_with(|c: char| c.is_ascii_lowercase())
        && id
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
}

/// An HTTP or HTTPS URL with a host, without credentials or a query.
fn is_endpoint(url: &str) -> bool {
    url.parse::<http::Uri>().is_ok_and(|uri| {
        matches!(uri.scheme_str(), Some("https" | "http"))
            && uri
                .authority()
                .is_some_and(|a| !a.as_str().contains('@') && !a.host().is_empty())
            && uri.query().is_none()
    })
}

fn provider_entry(id: &str, input: &Value) -> Result<ConfiguredProvider, ApiError> {
    let mut entry = ConfiguredProvider {
        id: id.into(),
        base_url: text(&input["base_url"]).map(str::to_owned),
        ..ConfiguredProvider::default()
    };
    if let Some(p) = preset(id) {
        if id == "cloudflare-ai-gateway"
            && !is_cloudflare_gateway(entry.base_url.as_deref().unwrap_or_default())
        {
            return Err(sdk_error(
                "invalid-request",
                "Enter the Cloudflare gateway URL ending in /compat.",
            ));
        }
        entry.base_url.get_or_insert_with(|| p.base_url.into());
        return Ok(entry);
    }
    let Some(style) = text(&input["api_style"]) else {
        return Err(ApiError::new(
            404,
            "unknown-provider",
            format!("no such provider preset: {id}"),
        ));
    };
    if !is_custom_id(id)
        || !matches!(
            style,
            "openai-compatible-chat" | "openai-compatible-responses" | "anthropic"
        )
    {
        return Err(sdk_error(
            "invalid-request",
            "Invalid provider ID or API style.",
        ));
    }
    if !entry.base_url.as_deref().is_some_and(is_endpoint) {
        return Err(sdk_error(
            "invalid-request",
            "Enter an HTTP or HTTPS base URL without credentials or a query.",
        ));
    }
    entry.api_style = Some(style.into());
    let invalid = || sdk_error("invalid-request", "Enter at least one model ID.");
    for model in input["models"]
        .as_array()
        .filter(|a| !a.is_empty())
        .ok_or_else(invalid)?
    {
        let name = text(model)
            .filter(|s| !s.contains(char::is_whitespace))
            .ok_or_else(invalid)?;
        entry.models.push(super::host::ConfiguredModel {
            name: name.into(),
            ..Default::default()
        });
    }
    Ok(entry)
}

#[test]
fn custom_provider_requires_an_endpoint_and_explicit_models() {
    let mut input =
        json!({"api_style":"anthropic","models":["org/model"],"base_url":"https://example.org/v1"});
    let entry = provider_entry("my-host", &input).unwrap();
    assert_eq!(entry.models[0].name, "org/model");
    assert_eq!(entry.definition().style, Some(presets::ApiStyle::Messages));
    assert!(provider_entry("../bad", &input).is_err());
    assert!(provider_entry("cloudflare-ai-gateway", &input).is_err());
    input["models"] = json!([]);
    assert!(provider_entry("my-host", &input).is_err());
}
