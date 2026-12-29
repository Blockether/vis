use crate::native::{
    accounts::AccountEntry,
    credentials::{NativeCredentials, adapter, random_tag},
    host::{
        BindCallback, ConfigChange, HostHooks, NativeTime, ProjectProviderRow, ProviderConfig,
        SecretField, sdk_error,
    },
};
use crate::{Credentials, Definition, ModelDriver, Resolved, json_request};
use serde::Deserialize;
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet},
    sync::{Arc, Weak},
};
use vis_codec::lock::Lock;
use vis_contract::{
    config::{ConfiguredModel, ConfiguredProvider},
    env::login,
    foreign,
    nullable::Nullable,
    provider::{
        AuthState, AuthStatus, CatalogModel, CreditReset, LimitsReport, ModelsCatalog,
        ProviderAccount, ProviderAdd, ProviderLimits, ProviderStatus, RegisteredProvider,
        ReportStatus, ResetOutcome, ResetResult, RouterFleet, RouterProvider,
    },
    sessions::ModelPref,
    settings::{RouterEdit, ThinkingSetting},
};
use vis_gateway_core::{
    ApiError,
    services::{
        ApiFuture, Probe, ProviderAnswer, ProviderOp, ProviderRoutes, ProviderTarget, RouteRow,
        Routing,
    },
    store::{ModelPin, SessionFacts},
};
use vis_llm_providers::{
    alibaba_console::{AccessKey, ConsoleToken},
    canonical::Route,
    catalog::{self, Model},
    limits::{self, empty_report, present_report},
    ports::{ClockPort, HttpPort, HttpRequest, PortError},
    presets::{self, AuthKind, preset},
    router::{self, Pick, ProbeKey},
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
    /// Set when the providers have the values of the login shell.
    shell_read: tokio::sync::OnceCell<()>,
    usage: Lock<Usage>,
    /// Alibaba console tokens by provider, with the AccessKey ID that minted each.
    console: Lock<BTreeMap<String, (String, ConsoleToken)>>,
    /// STS keys of the Alibaba Cloud sign-in, by Alibaba plan.
    sts: Lock<BTreeMap<String, (AccessKey, i64)>>,
    /// One sign-in refresh at a time: a refresh token is used once.
    console_gate: tokio::sync::Mutex<()>,
    openrouter: openrouter::Cache,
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
fn pin(p: Pick<impl Into<String>>) -> ModelPin {
    ModelPin {
        provider: p.provider.into(),
        model: p.model.into(),
    }
}
fn reauthentication_status() -> AuthStatus {
    AuthStatus {
        error: Some(crate::CredentialError::REAUTHENTICATION_MESSAGE.into()),
        ..AuthStatus::new(AuthState::Rejected, false)
    }
}
fn signed_out_status() -> AuthStatus {
    AuthStatus::new(AuthState::SignedOut, false)
}
fn unknown_status() -> AuthStatus {
    AuthStatus::new(AuthState::Unverified, false)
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
            shell_read: tokio::sync::OnceCell::new_with((!login::is_read()).then_some(())),
            usage: Lock::default(),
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
    /// Wait for the login shell, then read the providers again: that shell can have a key, or a
    /// value that the settings name.
    async fn await_shell(&self) {
        let read = || async {
            login::ready().await;
            let _guard = self.mutation.lock().await;
            // With an error, the providers stay as the start found them.
            let config = self.hooks.configured_fleet().await.ok().flatten();
            self.configure(config.unwrap_or_else(|| self.current()));
            self.load_openrouter();
        };
        self.shell_read.get_or_init(read).await;
    }
    fn configure(&self, config: ProviderConfig) {
        self.credentials.configure(config);
        self.driver.configure(self.credentials.fleet());
    }
    fn flush(&self, id: &str) {
        self.driver.invalidate(id);
        self.forget_usage(id);
        if id == "openrouter" {
            self.load_openrouter();
        }
    }
    fn definitions(&self) -> Vec<Definition> {
        self.driver.config().providers.clone()
    }
    fn lookup(&self, id: &str) -> Option<Definition> {
        let config = self.driver.config();
        config.providers.iter().find(|p| p.id == id).cloned()
    }
    fn definition(&self, id: &str) -> Definition {
        self.lookup(id).unwrap_or_else(|| Definition {
            id: id.into(),
            ..Definition::default()
        })
    }
    fn primary(&self) -> Option<ModelPin> {
        router::selections(&self.driver.fleet(), &self.driver.config().default_models)
            .0
            .map(pin)
    }
    async fn exchange(
        &self,
        request: HttpRequest,
        timeout: u64,
    ) -> Result<(u16, String), PortError> {
        json_request(self.http.as_ref(), self.time.as_ref(), timeout, request).await
    }
    fn cache_status(&self, def: &Definition, status: AuthStatus) -> AuthStatus {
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
    async fn status(&self, def: &Definition) -> AuthStatus {
        self.status_of(def, None).await
    }
    /// The sign-in status of one account (`None`: the primary), cached under
    /// its health key.
    async fn status_of(&self, def: &Definition, account: Option<&str>) -> AuthStatus {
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
    async fn probe_status(&self, def: &Definition, resolved: &Resolved) -> AuthStatus {
        let preset = def.preset_or_custom();
        let facts = def.facts(preset.style, resolved);
        let checked = if let Some(req) =
            catalog::model_request(preset, &facts, resolved.cloud_project.as_deref())
        {
            self.exchange(req, 4000).await.ok()
        } else {
            None
        };
        let degraded = AuthStatus::new(AuthState::Degraded, resolved.credential.is_some());
        let Some((code, body)) = checked else {
            return degraded;
        };
        if let Ok(rows) = catalog::parse_models(preset.catalog, code, &body) {
            self.driver.live_models(&def.id, rows);
        }
        match code {
            401 | 403 => AuthStatus::new(AuthState::Rejected, false),
            200..=299 => AuthStatus::new(AuthState::Verified, true),
            _ => degraded,
        }
    }
    /// Read the list of the provider again now: a new model can be missing from the kept one.
    async fn read_models(&self, def: &Definition) {
        if openrouter::stock(def) {
            self.reread_openrouter().await;
        } else if let Ok(resolved) = self.credentials.resolve(&def.id, None).await
            && let Some(models) = self.discover(def, &resolved).await
        {
            self.driver.live_models(&def.id, models);
        }
    }
    /// A report without limits that says why.
    fn note_report(&self, id: &str, status: ReportStatus, note: &str) -> LimitsReport {
        let mut report = empty_report(id, status, self.time.wall_ms());
        report.dynamic.note = Some(note.into());
        report
    }
    fn unregistered_report(&self, id: &str) -> LimitsReport {
        let note = "Provider is not registered.";
        self.note_report(id, ReportStatus::UnknownProvider, note)
    }
    fn local_limits(&self, id: &str) -> Option<LimitsReport> {
        let note = "Provider does not expose limit metadata.";
        matches!(id, "ollama" | "lmstudio")
            .then(|| self.note_report(id, ReportStatus::Unsupported, note))
    }
    fn cached(&self, def: &Definition) -> LimitsReport {
        if let Some(report) = self.local_limits(&def.id) {
            return report;
        }
        if preset(&def.id).is_none() {
            return self.unregistered_report(&def.id);
        }
        self.report(&def.id).unwrap_or_else(|| {
            present_report(
                def.preset_or_custom().label,
                empty_report(&def.id, ReportStatus::Unsupported, self.time.wall_ms()),
            )
        })
    }
    async fn usage(&self, def: &Definition, budget: u64) -> LimitsReport {
        self.usage_of(def, None, budget).await
    }
    /// The limits report of one account (`None`: the primary). Reports,
    /// fetches and quota blocks key on the account's health key.
    async fn usage_of(&self, def: &Definition, account: Option<&str>, budget: u64) -> LimitsReport {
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
        if entry.report.status != ReportStatus::Ok {
            return;
        }
        let now = self.time.monotonic_ms();
        let wall = self.time.wall_ms();
        let fallback = entry.expires_at_ms.max(now.saturating_add(60_000));
        let rows = entry.report.dynamic.limits.iter();
        let until = rows
            .filter(|row| row.presentation.as_ref().is_some_and(|p| p.is_exhausted))
            .map(|row| {
                limits::resets_at(row).map_or(fallback, |reset| {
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
    ) -> LimitsReport {
        let preset = def.preset_or_custom();
        let unsupported = || {
            limits::key_plan_report(&def.id, true, None, wall)
                .unwrap_or_else(|| empty_report(&def.id, ReportStatus::Unsupported, wall))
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
                return empty_report(&def.id, ReportStatus::Error, wall);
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
                .unwrap_or_else(|| empty_report(&def.id, ReportStatus::Unauthenticated, wall))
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
    fn report(&self, key: &str) -> Option<LimitsReport> {
        let usage = self.usage.lock();
        usage.reports.get(key).map(|entry| entry.report.clone())
    }
    async fn fleet(&self, probe: Probe) -> RouterFleet {
        self.scoped_fleet(probe, Vec::new(), None).await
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
    /// `is_removed` is given only in the answer to a removal.
    async fn scoped_fleet(
        &self,
        probe: Probe,
        mut project: Vec<ProjectProviderRow>,
        is_removed: Option<bool>,
    ) -> RouterFleet {
        self.check_fleet(probe, &mut project).await;
        if project.is_empty() {
            return self
                .driver
                .with_rows(|rows| self.fleet_rows(rows, &project, is_removed));
        }
        let mut fleet = self.driver.fleet();
        for row in &project {
            if let Some(base) = fleet.iter_mut().find(|p| p.id == row.provider.id) {
                *base = row.provider.clone();
            } else if !row.is_hidden {
                fleet.push(row.provider.clone());
            }
        }
        self.fleet_rows(&fleet, &project, is_removed)
    }
    fn fleet_rows(
        &self,
        fleet: &[router::Provider],
        project: &[ProjectProviderRow],
        is_removed: Option<bool>,
    ) -> RouterFleet {
        let config = self.driver.config();
        let (primary, fallback) = router::selections(fleet, &config.default_models);
        let row_of = |row, status, limits| {
            router::fleet_row(row, primary.as_ref(), fallback.as_ref(), status, limits)
        };
        let rows = fleet.iter().map(|row| {
            if let Some(project) = project.iter().find(|p| p.provider.id == row.id) {
                let (status, limits) = (&project.status, &project.limits);
                let mut wire = row_of(row, status.clone(), limits.clone());
                if row.shared.is_none()
                    && let Some(auth) = project.auth
                {
                    wire.auth_kind = auth.into();
                }
                return wire;
            }
            let status = self.driver.probe_status(&row.id);
            let status = status.unwrap_or_else(unknown_status);
            let accounts = self.account_rows(&row.id, &status);
            let limits = self.cached(&self.definition(&row.id));
            RouterProvider {
                accounts: Some(accounts),
                ..row_of(row, status, limits)
            }
        });
        RouterFleet {
            providers: rows.collect(),
            is_removed,
        }
    }
    fn catalog(&self) -> ModelsCatalog {
        // The registration of a built-in provider has no text.
        let registered = presets::registered_ids().map(|id| RegisteredProvider {
            id: id.into(),
            doc: Nullable::Null,
        });
        let primary = self.primary();
        let mut rows = Vec::new();
        for provider in self.driver.fleet() {
            let def = self.definition(&provider.id);
            let preset = def.preset_or_custom();
            let report = self.cached(&def);
            let status = self.driver.probe_status(&provider.id);
            let authenticated = status.is_some_and(|status| status.is_authenticated);
            for model in provider
                .models
                .iter()
                .filter(|m| catalog::offered(Some(preset), m))
            {
                let is_default = primary
                    .as_ref()
                    .is_some_and(|p| p.provider == provider.id && p.model == model.name);
                rows.push(CatalogModel {
                    provider: provider.id.clone(),
                    ..model.wire(preset, authenticated, is_default, &report)
                });
            }
        }
        ModelsCatalog {
            providers: registered.collect(),
            models: rows,
        }
    }
    async fn add(&self, input: ProviderAdd) -> Result<RouterFleet, ApiError> {
        let entry = provider_entry(input)?;
        let id = entry.id.clone();
        let id = id.as_str();
        let _guard = self.mutation.lock().await;
        let mut config = self.current();
        if config.providers.iter().any(|p| p.id == id) {
            return Err(ApiError::new(
                409,
                "provider-exists",
                format!("{id} is already configured"),
            ));
        }
        self.hooks
            .change(ConfigChange::Add(Box::new(entry.clone())))
            .await?;
        config.suppressed.retain(|p| p != id);
        config.providers.push(entry);
        self.configure(self.hooks.configured_fleet().await?.unwrap_or(config));
        self.flush(id);
        Ok(self.fleet(Probe::None).await)
    }
    async fn remove(&self, id: &str) -> Result<RouterFleet, ApiError> {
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
        Ok(self.scoped_fleet(Probe::None, Vec::new(), Some(true)).await)
    }
    async fn select(&self, input: RouterEdit) -> Result<RouterFleet, ApiError> {
        let _guard = self.mutation.lock().await;
        let mut config = self.current();
        let entry = config
            .providers
            .iter_mut()
            .find(|p| p.id == input.provider)
            .ok_or_else(|| sdk_error("invalid-request", "Unknown configured provider."))?;
        let value = match input.setting {
            ThinkingSetting::ReasoningLevel => &mut entry.reasoning_level,
            ThinkingSetting::ReasoningEffort => &mut entry.reasoning_effort,
        };
        *value = input.value.value().cloned();
        self.hooks.change(ConfigChange::Thinking(input)).await?;
        self.configure(config);
        Ok(self.fleet(Probe::None).await)
    }
    async fn reset(&self, id: &str, input: CreditReset) -> Result<ResetResult, ApiError> {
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
        let (account, key) = (input.account_id.trim(), input.idempotency_key.trim());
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
                limits::reset_credit_request(&facts, account, Some(key)).ok_or_else(|| {
                    sdk_error("invalid-reset-request", "The account cannot use a reset.")
                })?;
            let (code, body) = self.exchange(req, ttl).await.map_err(|_| fail())?;
            if attempt == 0 && matches!(code, 401 | 403) {
                let rejected = resolve.credential.as_deref();
                resolve = self
                    .credentials
                    .resolve(id, rejected)
                    .await
                    .map_err(|_| fail())?;
                continue;
            }
            let reply: ResetReply = foreign::read(&body).unwrap_or_default();
            if code == 200
                && let Some(outcome) = ResetOutcome::from_wire(&reply.code)
            {
                self.forget_usage(id);
                return Ok(ResetResult { outcome });
            }
            break;
        }
        Err(fail())
    }
}

/// The answer to the use of a Codex reset credit.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ResetReply<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    code: Cow<'a, str>,
}

fn unknown_account() -> ApiError {
    ApiError::new(
        404,
        "unknown-account",
        "The provider has no account with this id.",
    )
}

impl Routes {
    /// The account of a path. `None` is the primary, so a path with
    /// the primary's id acts exactly like the path without an account.
    fn account(&self, id: &str, account: String) -> Result<Option<String>, ApiError> {
        if self.lookup(id).is_none() {
            return Err(unknown(id));
        }
        let accounts = self.credentials.ordered_accounts(id);
        match accounts.iter().position(|a| a.id == account) {
            Some(0) => Ok(None),
            Some(_) => Ok(Some(account)),
            None => Err(unknown_account()),
        }
    }
    /// An operation on one fallback account.
    async fn account_operation(
        &self,
        op: ProviderOp,
        id: &str,
        account: &str,
    ) -> Result<ProviderAnswer, ApiError> {
        let def = self.definition(id);
        Ok(match op {
            ProviderOp::Status => {
                let status = self.status_of(&def, Some(account)).await;
                ProviderStatus { status }.into()
            }
            ProviderOp::Limits => {
                let report = self.usage_of(&def, Some(account), 30_000).await;
                ProviderLimits { report }.into()
            }
            ProviderOp::AuthStart(purpose) => {
                self.start_account(id, Some(account), purpose).await?.into()
            }
            ProviderOp::AuthStep { flow_id, step } => {
                self.account_flow(&flow_id, step, id, account).await?.into()
            }
            ProviderOp::Logout(purpose) => self.logout_account(id, account, purpose).await?.into(),
            _ => return Err(unknown_account()),
        })
    }
    async fn add_account(&self, id: &str, label: String) -> Result<ProviderAccount, ApiError> {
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
            label: label.clone(),
        });
        self.hooks
            .change(ConfigChange::Accounts(id.into(), rows.clone()))
            .await?;
        let mut config = self.current();
        config.accounts.insert(id.into(), rows);
        self.configure(config);
        Ok(ProviderAccount {
            limits: Nullable::Null,
            ..ProviderAccount::new(account, label, None, false, signed_out_status())
        })
    }
    /// The accounts of a machine row, primary first, with cached status and limits.
    fn account_rows(&self, id: &str, primary_status: &AuthStatus) -> Vec<ProviderAccount> {
        let accounts = self.credentials.ordered_accounts(id).into_iter();
        accounts
            .map(|a| {
                let key = router::account_key(id, (!a.is_primary).then_some(a.id.as_str()));
                let status = if a.is_primary {
                    primary_status.clone()
                } else {
                    self.driver
                        .probe_status(&key)
                        .unwrap_or_else(signed_out_status)
                };
                ProviderAccount {
                    limits: self.report(&key).into(),
                    ..ProviderAccount::new(a.id, a.label, a.provider_account, a.is_primary, status)
                }
            })
            .collect()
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

fn definition_key(def: &Definition) -> ProbeKey {
    ProbeKey {
        base_url: def.base_url.clone(),
        style: def.style,
        models: def.models.iter().map(|m| m.name.clone()).collect(),
    }
}

impl ProviderRoutes for Routes {
    fn ready(&self) -> vis_gateway_core::ports::BoxFuture<'_, ()> {
        Box::pin(self.await_shell())
    }
    fn provider(&self, op: ProviderOp, target: ProviderTarget) -> ApiFuture<'_, ProviderAnswer> {
        Box::pin(async move {
            self.await_shell().await;
            let id = target.provider.as_deref().unwrap_or_default();
            // Accounts belong to machine providers; a project provider has none.
            let account = target
                .account
                .map(|account| self.account(id, account))
                .transpose()?;
            if account.is_none()
                && let Some(result) = self
                    .project_operation(&op, id, target.context_session.as_deref())
                    .await?
            {
                return Ok(result);
            }
            if let Some(Some(account)) = &account {
                return self.account_operation(op, id, account).await;
            }
            Ok(match op {
                ProviderOp::Presets => {
                    let known = self.definitions();
                    let ids: Vec<_> = known.iter().map(|p| p.id.as_str()).collect();
                    presets::picker(&ids).into()
                }
                ProviderOp::Add(input) => self.add(input).await?.into(),
                ProviderOp::Remove => self.remove(id).await?.into(),
                ProviderOp::AuthStart(purpose) => {
                    self.start_account(id, None, purpose).await?.into()
                }
                ProviderOp::AuthStep { flow_id, step } => self.step(&flow_id, step).await?.into(),
                ProviderOp::Logout(purpose) => self.logout(id, purpose).await?.into(),
                ProviderOp::Limits => {
                    let report = self.usage(&self.definition(id), 30_000).await;
                    ProviderLimits { report }.into()
                }
                ProviderOp::Status => {
                    let status = self.status(&self.definition(id)).await;
                    ProviderStatus { status }.into()
                }
                ProviderOp::ResetCredits(input) => self.reset(id, input).await?.into(),
                ProviderOp::Catalog => self.catalog().into(),
                ProviderOp::Select(input) => self.select(input).await?.into(),
                ProviderOp::AddAccount { label } => self.add_account(id, label).await?.into(),
            })
        })
    }
    fn session_pin(&self, id: String, pin: Option<ModelPref>) -> ApiFuture<'_, ()> {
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
    fn member_models(&self) -> ApiFuture<'_, RouterFleet> {
        Box::pin(async move {
            self.await_shell().await;
            // Local presets like LM Studio have no built-in models on cold start.
            for def in self.definitions() {
                if preset(&def.id).is_some_and(|p| p.auth == AuthKind::Local) {
                    self.read_models(&def).await;
                }
            }
            Ok(self.fleet(Probe::None).await)
        })
    }

    fn refresh_limits(&self) -> vis_gateway_core::ports::BoxFuture<'_, ()> {
        Box::pin(async move {
            self.await_shell().await;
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
        let Ok(account) = self.account(provider, account.into()) else {
            return false;
        };
        let account = account.as_deref();
        let status = self
            .driver
            .probe_status(&router::account_key(provider, account));
        status.is_none_or(|status| status.is_usable())
            && self.driver.account_available(provider, account)
    }

    fn primary_account(&self, provider: &str) -> Option<String> {
        self.driver.account_id(provider, None)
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
            &self.driver.config().default_models,
            &policy,
        )
        .into_iter()
        .find(|pick| self.route_available(pick.provider))
        .map(pin)
    }

    fn snapshot(&self, probe: Probe) -> ApiFuture<'_, RouterFleet> {
        Box::pin(async move {
            self.await_shell().await;
            Ok(self.fleet(probe).await)
        })
    }
    fn snapshot_scoped<'a>(&'a self, probe: Probe, session: &'a str) -> ApiFuture<'a, RouterFleet> {
        Box::pin(async move {
            self.await_shell().await;
            let project = self.hooks.project_fleet(session, probe).await?;
            Ok(self.scoped_fleet(probe, project, None).await)
        })
    }
    fn route_rows<'a>(
        &'a self,
        session: &'a str,
        wanted: &'a [ModelPref],
    ) -> ApiFuture<'a, Vec<RouteRow>> {
        Box::pin(async move {
            let mut project = self.hooks.project_fleet(session, Probe::None).await?;
            self.check_fleet(Probe::None, &mut project).await;
            let row = |provider: &router::Provider, status: Option<&AuthStatus>| RouteRow {
                provider: provider.id.clone(),
                is_usable: provider.shared.is_some() || status.is_none_or(AuthStatus::is_usable),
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
            self.await_shell().await;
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
            self.await_shell().await;
            let Some(def) = self.lookup(&pin.provider) else {
                let message = "Select a provider configured on this gateway.";
                return Err(sdk_error("unknown-provider", message)
                    .public(message)
                    .detail(|error| error.provider_id = Some(pin.provider)));
            };
            // A client can name a provider without a model.
            if pin.model.is_empty() {
                return Ok(pin);
            }
            let route = Route {
                provider: pin.provider.clone(),
                model: pin.model.clone(),
            };
            if !self.driver.lists(&route) {
                self.read_models(&def).await;
            }
            match self.driver.refusal(&route) {
                None => Ok(pin),
                Some(message) => Err(sdk_error("unknown-model", &message)
                    .public(message)
                    .detail(|error| error.provider_id = Some(pin.provider))
                    .detail(|error| error.model = Some(pin.model))),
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

fn provider_entry(input: ProviderAdd) -> Result<ConfiguredProvider, ApiError> {
    let mut entry = ConfiguredProvider {
        id: input.id,
        base_url: input.base_url,
        ..ConfiguredProvider::default()
    };
    let id = entry.id.as_str();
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
    let Some(style) = input.api_style else {
        return Err(ApiError::new(
            404,
            "unknown-provider",
            format!("no such provider preset: {id}"),
        ));
    };
    if !is_custom_id(id) {
        return Err(sdk_error("invalid-request", "Invalid provider ID."));
    }
    if !entry.base_url.as_deref().is_some_and(is_endpoint) {
        return Err(sdk_error(
            "invalid-request",
            "Enter an HTTP or HTTPS base URL without credentials or a query.",
        ));
    }
    let models = input.models.unwrap_or_default();
    if models.is_empty() {
        return Err(sdk_error("invalid-request", "Enter at least one model ID."));
    }
    entry.api_style = Some(style.wire().into());
    let models = models.into_iter().map(|name| ConfiguredModel {
        name,
        ..ConfiguredModel::default()
    });
    entry.models = models.collect();
    Ok(entry)
}

#[test]
fn custom_provider_requires_an_endpoint_and_explicit_models() {
    use vis_contract::provider::ProviderApiStyle;
    let entry = |id: &str, models: &[&str]| {
        provider_entry(ProviderAdd {
            id: id.into(),
            base_url: Some("https://example.org/v1".into()),
            api_style: Some(ProviderApiStyle::Anthropic),
            models: Some(models.iter().map(|&id| id.into()).collect()),
        })
    };
    let added = entry("my-host", &["org/model"]).unwrap();
    assert_eq!(added.models[0].name, "org/model");
    assert_eq!(
        Definition::from(&added).style,
        Some(presets::ApiStyle::Messages)
    );
    assert!(entry("../bad", &["org/model"]).is_err());
    assert!(entry("cloudflare-ai-gateway", &["org/model"]).is_err());
    assert!(entry("my-host", &[]).is_err());
}
