//! Pure fleet selection, probe decisions and request health.
use crate::catalog::{Model, offered, offered_models};
use crate::presets::{ApiStyle, preset};
use serde::Deserialize;
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet, VecDeque},
    sync::Arc,
};
use vis_contract::{
    config::DefaultModels,
    foreign::{count, view},
    provider::{AuthState, AuthStatus, LimitsReport, RouterAuthKind, RouterProvider},
};

pub const HEALTH_WINDOW_MS: u64 = 60_000;
pub const MAX_ROUTE_WAIT_MS: u64 = 30_000;
pub const AUTH_PROPAGATION_MS: u64 = 30_000;
pub const AUTH_COOLDOWN_MS: u64 = 300_000;
pub const MAX_AUTH_COOLDOWN_MS: u64 = 3_600_000;

#[derive(Clone, Debug, Default)]
pub struct Provider {
    pub id: String,
    pub label: String,
    pub base_url: Option<String>,
    /// Each request reads the fleet, so the copies share the models.
    pub models: Arc<Vec<Model>>,
    pub reachable: bool,
    pub available: bool,
    pub managed: bool,
    pub shared: Option<String>,
    pub reasoning_level: Option<String>,
    pub reasoning_effort: Option<String>,
    /// Fallback account ids of this provider, in order. The primary is implicit and first.
    pub accounts: Vec<String>,
}

/// One route. `account` None is the primary account of `provider`. The list of all routes
/// borrows its names from the fleet: a request seldom needs more than the first one.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialOrd)]
pub struct Pick<S = String> {
    pub provider: S,
    pub account: Option<S>,
    pub model: S,
}

impl<S: PartialEq<T>, T> PartialEq<Pick<T>> for Pick<S> {
    fn eq(&self, other: &Pick<T>) -> bool {
        self.same_model(other) && self.same_account(other)
    }
}

impl<S> Pick<S> {
    pub fn same_model<T>(&self, other: &Pick<T>) -> bool
    where
        S: PartialEq<T>,
    {
        self.provider == other.provider && self.model == other.model
    }

    pub fn same_account<T>(&self, other: &Pick<T>) -> bool
    where
        S: PartialEq<T>,
    {
        self.provider == other.provider
            && match (&self.account, &other.account) {
                (Some(account), Some(other)) => account == other,
                (None, None) => true,
                (Some(_), None) | (None, Some(_)) => false,
            }
    }
}

impl<S: AsRef<str>> Pick<S> {
    pub fn borrowed(&self) -> Pick<&str> {
        Pick {
            provider: self.provider.as_ref(),
            account: self.account.as_ref().map(S::as_ref),
            model: self.model.as_ref(),
        }
    }

    /// The health and quota key of this route's account.
    pub fn key(&self) -> String {
        let account = self.account.as_ref().map(S::as_ref);
        account_key(self.provider.as_ref(), account)
    }
}

/// Health and quota key of one account: the provider id for the primary,
/// `provider@account` for a fallback account.
pub fn account_key(provider: &str, account: Option<&str>) -> String {
    account.map_or_else(
        || provider.to_owned(),
        |account| format!("{provider}@{account}"),
    )
}

/// The provider id of a health key.
pub fn key_provider(key: &str) -> &str {
    let account = key.split_once('#').map_or(key, |(account, _)| account);
    account
        .split_once('@')
        .map_or(account, |(provider, _)| provider)
}

/// Health key of one model on one account (`account_key`), for a quota that names the model.
pub fn model_key(account: &str, model: &str) -> String {
    format!("{account}#{model}")
}

fn tagged<'a, 'f>(
    provider: Option<&'a str>,
    model: Option<&'a str>,
    fleet: &'f [Provider],
    primary: bool,
) -> Option<Pick> {
    let nonblank = |s: &'a str| {
        let s = s.trim();
        (!s.is_empty()).then_some(s)
    };
    let mut model = model.and_then(nonblank);
    let mut selected = provider
        .and_then(nonblank)
        .and_then(|id| fleet.iter().find(|p| p.id == id));
    if let Some(name) = model
        && !selected.is_some_and(|p| p.models.iter().any(|m| m.name == name))
        && let Some((id, candidate)) = name.split_once('/')
        && let Some(p) = fleet.iter().find(|p| p.id == id)
    {
        selected = Some(p);
        model = Some(candidate);
    }
    let p = selected.or_else(|| primary.then(|| fleet.first()).flatten())?;
    let model = model
        .and_then(|m| p.models.iter().find(|model| model.name == m))
        .or_else(|| p.models.first())?;
    Some(Pick {
        provider: p.id.clone(),
        account: None,
        model: model.name.clone(),
    })
}

pub fn selections(fleet: &[Provider], defaults: &DefaultModels) -> (Option<Pick>, Option<Pick>) {
    let tagged = |provider: &Option<String>, model: &Option<String>, primary| {
        tagged(provider.as_deref(), model.as_deref(), fleet, primary)
    };
    let primary = tagged(&defaults.default_provider, &defaults.default_model, true);
    let fallback =
        tagged(&defaults.fallback_provider, &defaults.fallback_model, false).filter(|pick| {
            !primary
                .as_ref()
                .is_some_and(|p| p.provider == pick.provider)
        });
    (primary, fallback)
}

/// One entry of a priority list: a model and the accounts that can run it.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Listed {
    pub provider: String,
    pub model: String,
    pub accounts: Accounts,
}

/// The accounts of a provider that a priority entry allows. In a [`Pick`] no account means the
/// primary, so an entry cannot be a `Pick`.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Accounts {
    /// Each account of the provider, in account order.
    Each,
    Primary,
    /// The fallback account with this id.
    Named(String),
}

impl Listed {
    fn is_for(&self, route: &Pick<&str>) -> bool {
        self.provider == route.provider && self.model == route.model
    }

    /// Whether the entry is for the account of `route` alone.
    fn names(&self, route: &Pick<&str>) -> bool {
        let is_account = match &self.accounts {
            Accounts::Each => false,
            Accounts::Primary => route.account.is_none(),
            Accounts::Named(id) => route.account == Some(id.as_str()),
        };
        is_account && self.is_for(route)
    }
}

#[derive(Clone, Debug, Default)]
pub struct RoutePolicy<'a> {
    pub pin: Option<&'a Pick>,
    /// The model that the session names. It runs also when nobody knows if it can use tools.
    pub chosen: Option<&'a Pick>,
    pub fallback: Option<bool>,
    pub prefer_providers: &'a [&'a str],
    pub scores: BTreeMap<Pick<&'a str>, i32>,
    pub excluded_providers: BTreeSet<String>,
    pub excluded_models: BTreeSet<Pick<&'a str>>,
    pub needs_tools: bool,
    pub needs_vision: bool,
    /// Entries in priority order. Not empty: only the pin and the routes that they allow run.
    pub models: &'a [Listed],
}

pub fn candidates<'f>(
    fleet: &'f [Provider],
    defaults: &DefaultModels,
    policy: &RoutePolicy<'_>,
) -> Vec<Pick<&'f str>> {
    let (primary, fallback) = selections(fleet, defaults);
    let first = policy.pin.or(primary.as_ref());
    let mut ranked = Vec::new();
    for (pi, p) in fleet.iter().enumerate() {
        if policy.excluded_providers.contains(&p.id) {
            continue;
        }
        for (mi, m) in p.models.iter().enumerate() {
            let group = Pick {
                provider: p.id.as_str(),
                account: None,
                model: m.name.as_str(),
            };
            let is_chosen = policy.chosen.is_some_and(|pick| pick.same_model(&group));
            // Custom models can omit capability metadata. Only an explicit
            // refusal excludes them from turns that offer tools.
            let lacks_tools = policy.needs_tools
                && match m.tool_call {
                    Some(supported) => !supported,
                    None => !is_chosen && preset(&p.id).is_some(),
                };
            // A disabled fallback must return the pinned route's own error.
            if policy.fallback != Some(false)
                && (!p.reachable
                    || !p.available
                    || !offered(preset(&p.id).copied(), m)
                    || lacks_tools
                    || policy.needs_vision
                        && !m
                            .vision
                            .unwrap_or_else(|| m.input_modalities.contains("image")))
            {
                continue;
            }
            if policy.excluded_models.contains(&group) {
                continue;
            }
            let score = policy.scores.get(&group).copied().unwrap_or(0);
            let preferred = policy
                .prefer_providers
                .iter()
                .position(|v| *v == p.id)
                .unwrap_or(usize::MAX);
            for (root, account_rank, pick) in
                account_routes(group, &p.accounts, first, fallback.as_ref(), policy)
            {
                ranked.push((
                    (
                        root,
                        preferred,
                        core::cmp::Reverse(score),
                        pi,
                        mi,
                        account_rank,
                    ),
                    pick,
                ));
            }
        }
    }
    ranked.sort_by_key(|(key, _)| *key);
    ranked.into_iter().map(|(_, pick)| pick).collect()
}

/// The routes of one model, one per account, each with its root rank and account rank.
fn account_routes<'f>(
    group: Pick<&'f str>,
    accounts: &'f [String],
    first: Option<&Pick>,
    fallback: Option<&Pick>,
    policy: &RoutePolicy<'_>,
) -> impl Iterator<Item = (usize, usize, Pick<&'f str>)> {
    let pinned_model = first.is_some_and(|pin| pin.same_model(&group));
    // Entries for the pinned model limit it to their accounts too.
    let is_limited = !policy.models.is_empty()
        && (!pinned_model || policy.models.iter().any(|m| m.is_for(&group)));
    let all = core::iter::once(None).chain(accounts.iter().map(|id| Some(id.as_str())));
    all.enumerate().filter_map(move |(ai, account)| {
        let pick = Pick { account, ..group };
        let pinned = first.is_some_and(|pin| *pin == pick);
        if policy.fallback == Some(false) && !pinned {
            return None;
        }
        let named = policy.models.iter().position(|m| m.names(&pick));
        let listed = named.or_else(|| {
            let mut entries = policy.models.iter();
            entries.position(|m| m.accounts == Accounts::Each && m.is_for(&pick))
        });
        let is_pin = pinned && policy.pin.is_some();
        if is_limited && !is_pin && listed.is_none() {
            return None;
        }
        let root = if pinned || (pinned_model && named.is_none()) {
            0
        } else if let Some(at) = listed {
            at.saturating_add(1)
        } else if fallback.is_some_and(|f| f.same_model(&pick)) {
            usize::MAX - 1
        } else {
            usize::MAX
        };
        // Rule 2: the same model on the next account before the next model.
        let account_rank = if pinned { 0 } else { ai.saturating_add(1) };
        Some((root, account_rank, pick))
    })
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Probe {
    Live,
    /// Ask unless a check of this definition succeeded in the last `VERDICT_FRESH_MS`.
    Recent,
    Changed,
    Cached,
}

/// The time that a good sign-in check holds, as long as a limits report. A bad one does
/// not hold: the next read shows whether the person repaired it.
pub const VERDICT_FRESH_MS: u64 = crate::limits::REFRESH_MS;

/// What a check of a provider depends on. Another key asks for a new check.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct ProbeKey {
    pub base_url: Option<String>,
    pub style: Option<ApiStyle>,
    pub models: Vec<String>,
}

#[derive(Clone, Debug)]
struct Verdict {
    key: ProbeKey,
    status: AuthStatus,
    checked_ms: u64,
}

#[derive(Clone, Debug, Default)]
pub struct ProbeCache(BTreeMap<String, Verdict>);

impl ProbeCache {
    pub fn needs_probe(&self, id: &str, key: &ProbeKey, mode: Probe, now_ms: u64) -> bool {
        let known = self.0.get(id).filter(|v| v.key == *key);
        match mode {
            Probe::Live => true,
            Probe::Cached => false,
            Probe::Changed => known.is_none(),
            Probe::Recent => !known.is_some_and(|v| {
                v.status.auth_state == AuthState::Verified
                    && now_ms.saturating_sub(v.checked_ms) < VERDICT_FRESH_MS
            }),
        }
    }
    pub fn record(&mut self, id: String, key: ProbeKey, status: AuthStatus, now_ms: u64) {
        self.0.insert(
            id,
            Verdict {
                key,
                status,
                checked_ms: now_ms,
            },
        );
    }
    pub fn cached(&self, id: &str) -> Option<&AuthStatus> {
        self.0.get(id).map(|v| &v.status)
    }
    pub fn forget(&mut self, id: &str) {
        self.0.remove(id);
    }
    pub fn clear(&mut self) {
        self.0.clear();
    }
}

/// One provider of the fleet, as clients see it. The caller adds the accounts.
pub fn fleet_row(
    p: &Provider,
    root: Option<&Pick>,
    fallback: Option<&Pick>,
    status: AuthStatus,
    limits: LimitsReport,
) -> RouterProvider {
    let preset = preset(&p.id).copied();
    let default_model = root.filter(|v| v.provider == p.id);
    let fallback_model = fallback.filter(|v| v.provider == p.id);
    let is_managed = p.managed || p.shared.is_some();
    let auth_kind = match preset {
        Some(preset) if p.shared.is_none() => preset.auth.into(),
        None if !is_managed => RouterAuthKind::ApiKey,
        _ => RouterAuthKind::Managed,
    };
    let status = match &p.shared {
        Some(detail) => AuthStatus {
            detail: Some(detail.clone()),
            ..AuthStatus::new(AuthState::Unverified, false)
        },
        None => status,
    };
    let offered = offered_models(preset, &p.models);
    let preset_url = || preset.map(|preset| preset.base_url.to_owned());
    RouterProvider {
        id: p.id.clone(),
        label: p.label.clone(),
        is_managed,
        auth_kind,
        base_url: p.base_url.clone().or_else(preset_url),
        models: offered.iter().map(|m| m.name.clone()).collect(),
        model_details: offered.iter().map(|m| m.detail(preset)).collect(),
        is_default: default_model.is_some(),
        default_model: default_model.map(|pick| pick.model.clone()),
        is_fallback: fallback_model.is_some(),
        fallback_model: fallback_model.map(|pick| pick.model.clone()),
        reasoning_level: p.reasoning_level.clone(),
        reasoning_effort: p.reasoning_effort.clone(),
        status,
        limits,
        accounts: None,
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Admission {
    Ready,
    Trial,
    WaitUntil(u64),
    Busy,
}

/// A refusal or a report blocked the route. Once its deadline passes, one request tries
/// it before the others follow.
#[derive(Debug, Default)]
struct QuotaProbe {
    refusal: bool,
    report: bool,
}

#[derive(Debug, Default)]
struct ProviderHealth {
    recent: VecDeque<u64>,
    opened_until: Option<u64>,
    trial: bool,
    limited_until: u64,
    quota_until: u64,
    report_until: u64,
    quota_probe: QuotaProbe,
    forced_refreshes: VecDeque<u64>,
    refreshed_at: Option<u64>,
    auth_until: u64,
    auth_strikes: u32,
}

/// The circuit breaker options of the `router:` config block, with the defaults of
/// Vis (`svar` `router-default-opts`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Breaker {
    /// Failures in the window before the circuit opens.
    pub failure_threshold: usize,
    /// How long an open circuit stays open after transient failures.
    pub recovery_ms: u64,
    /// How long an open circuit stays open after rate limits.
    pub cooldown_ms: u64,
    /// The time that a failure counts against the provider.
    pub window_ms: u64,
    /// The longest wait for a cooling provider with no other route.
    pub max_wait_ms: u64,
}

impl Default for Breaker {
    fn default() -> Self {
        Self {
            failure_threshold: 5,
            recovery_ms: HEALTH_WINDOW_MS,
            cooldown_ms: HEALTH_WINDOW_MS,
            window_ms: HEALTH_WINDOW_MS,
            max_wait_ms: MAX_ROUTE_WAIT_MS,
        }
    }
}

impl Breaker {
    /// Read the validated `router:` block. Absent keys keep their defaults.
    #[must_use]
    pub fn overlay(self, router: &Value) -> Self {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Options {
            #[serde(deserialize_with = "count")]
            failure_threshold: Option<u64>,
            #[serde(deserialize_with = "count")]
            recovery_ms: Option<u64>,
            #[serde(deserialize_with = "count")]
            cooldown_ms: Option<u64>,
            #[serde(deserialize_with = "count")]
            window_ms: Option<u64>,
            #[serde(deserialize_with = "count")]
            max_wait_ms: Option<u64>,
        }
        let options: Options = view(router);
        let or = |count: Option<u64>, default| count.filter(|n| *n > 0).unwrap_or(default);
        let failures = options.failure_threshold.filter(|n| *n > 0);
        Self {
            failure_threshold: failures
                .and_then(|n| usize::try_from(n).ok())
                .unwrap_or(self.failure_threshold),
            recovery_ms: or(options.recovery_ms, self.recovery_ms),
            cooldown_ms: or(options.cooldown_ms, self.cooldown_ms),
            window_ms: or(options.window_ms, self.window_ms),
            max_wait_ms: or(options.max_wait_ms, self.max_wait_ms),
        }
    }
}

#[derive(Debug, Default)]
pub struct Health {
    providers: BTreeMap<String, ProviderHealth>,
    breaker: Breaker,
}

fn prune(times: &mut VecDeque<u64>, now: u64, window: u64) {
    while times
        .front()
        .is_some_and(|time| time.saturating_add(window) <= now)
    {
        times.pop_front();
    }
}

impl Health {
    pub fn new(breaker: Breaker) -> Self {
        Self {
            providers: BTreeMap::new(),
            breaker,
        }
    }

    pub fn breaker(&self) -> Breaker {
        self.breaker
    }

    fn entry(&mut self, provider: &str) -> &mut ProviderHealth {
        self.providers.entry(provider.into()).or_default()
    }

    /// Count one failure; open the circuit for `open_ms` at the threshold or after a trial.
    fn failure(&mut self, provider: &str, now: u64, open_ms: u64) {
        let Breaker {
            failure_threshold,
            window_ms,
            ..
        } = self.breaker;
        let p = self.entry(provider);
        prune(&mut p.recent, now, window_ms);
        p.recent.push_back(now);
        if p.trial || p.recent.len() >= failure_threshold {
            p.opened_until = Some(now.saturating_add(open_ms));
            p.trial = false;
            p.recent.clear();
        }
    }

    pub fn admission(&self, provider: &str, now: u64, enforce_auth: bool) -> Admission {
        let Some(p) = self.providers.get(provider) else {
            return Admission::Ready;
        };
        let limit = p
            .opened_until
            .unwrap_or_default()
            .max(p.limited_until)
            .max(p.quota_until)
            .max(p.report_until)
            .max(if enforce_auth { p.auth_until } else { 0 });
        if limit > now {
            return Admission::WaitUntil(limit);
        }
        let probe = p.opened_until.is_some() || p.quota_probe.refusal || p.quota_probe.report;
        match (probe, p.trial) {
            (false, _) => Admission::Ready,
            (true, true) => Admission::Busy,
            (true, false) => Admission::Trial,
        }
    }

    /// Claim an account (`key`) and one model on it (`model`). A block of either holds the
    /// route. `Ok` names the trials claimed: `[account, model]`; release each when no result
    /// is learned.
    pub fn claim_model(
        &mut self,
        key: &str,
        model: &str,
        now: u64,
        enforce_auth: bool,
    ) -> Result<[bool; 2], Admission> {
        let account = self.admission(key, now, enforce_auth);
        let own = self.admission(model, now, false);
        match (account, own) {
            (Admission::WaitUntil(a), Admission::WaitUntil(b)) => {
                Err(Admission::WaitUntil(a.max(b)))
            }
            (Admission::WaitUntil(t), _) | (_, Admission::WaitUntil(t)) => {
                Err(Admission::WaitUntil(t))
            }
            (Admission::Busy, _) | (_, Admission::Busy) => Err(Admission::Busy),
            _ => Ok([
                self.claim(key, now, enforce_auth) == Admission::Trial,
                self.claim(model, now, false) == Admission::Trial,
            ]),
        }
    }

    /// Whether `key` has any state, so a success does not add rows for every model.
    pub fn knows(&self, key: &str) -> bool {
        self.providers.contains_key(key)
    }

    /// The keys that cannot take a request now, sorted.
    pub fn blocked(&self, now: u64) -> Vec<String> {
        self.providers
            .keys()
            .filter(|key| {
                matches!(
                    self.admission(key, now, true),
                    Admission::WaitUntil(_) | Admission::Busy
                )
            })
            .cloned()
            .collect()
    }

    /// Check and claim a half-open provider in one operation. Call `release` if no result is learned.
    pub fn claim(&mut self, provider: &str, now: u64, enforce_auth: bool) -> Admission {
        let verdict = self.admission(provider, now, enforce_auth);
        if verdict == Admission::Trial {
            self.entry(provider).trial = true;
        }
        verdict
    }

    pub fn release(&mut self, provider: &str) {
        if let Some(p) = self.providers.get_mut(provider) {
            p.trial = false;
        }
    }

    pub fn transient_failure(&mut self, provider: &str, now: u64) {
        self.routed_failure(provider, now, false);
    }

    /// As in Vis (`cb-record-failure!`): one failed route of a call, after its
    /// retries, counts once toward the circuit. A rate limit opens it for the
    /// cooldown time, another failure for the recovery time.
    pub fn routed_failure_if(&mut self, counts: bool, provider: &str, now: u64, rate_limit: bool) {
        if counts {
            self.routed_failure(provider, now, rate_limit);
        }
    }

    pub fn routed_failure(&mut self, provider: &str, now: u64, rate_limit: bool) {
        let open_ms = if rate_limit {
            self.breaker.cooldown_ms
        } else {
            self.breaker.recovery_ms
        };
        self.failure(provider, now, open_ms);
    }

    /// The provider asked to wait `delay` ms (a real 429 or Retry-After).
    pub fn rate_limited(&mut self, provider: &str, now: u64, delay: u64) {
        let p = self.entry(provider);
        p.limited_until = p.limited_until.max(now.saturating_add(delay));
        p.trial = false;
    }

    /// A concurrent success or an older usage report cannot lift a direct refusal.
    pub fn quota_exhausted(&mut self, provider: &str, until: u64) {
        let p = self.entry(provider);
        p.quota_until = p.quota_until.max(until);
        p.quota_probe.refusal = true;
        p.trial = false;
    }

    /// A usage report blocks until `until`. A report row whose reset already passed
    /// (`until <= now`) blocks nothing and ends the report's own block.
    pub fn report_quota(&mut self, provider: &str, until: u64, now: u64) {
        let p = self.entry(provider);
        p.report_until = until;
        p.quota_probe.report = until > now;
    }

    /// Drop the state of a key and of the models on it.
    pub fn forget(&mut self, provider: &str) {
        let models = model_key(provider, "");
        self.providers
            .retain(|key, _| key != provider && !key.starts_with(&models));
    }

    pub fn accepted(&mut self, provider: &str) {
        let p = self.entry(provider);
        p.recent.clear();
        p.opened_until = None;
        p.trial = false;
        p.limited_until = 0;
        p.auth_until = 0;
        p.auth_strikes = 0;
        p.refreshed_at = None;
        p.quota_probe = QuotaProbe::default();
    }

    pub fn grant_forced_refresh(&mut self, provider: &str, now: u64) -> bool {
        let p = self.entry(provider);
        prune(&mut p.forced_refreshes, now, HEALTH_WINDOW_MS);
        if p.forced_refreshes.len() >= 6 {
            return false;
        }
        p.forced_refreshes.push_back(now);
        true
    }

    pub fn refreshed(&mut self, provider: &str, now: u64) {
        self.entry(provider).refreshed_at = Some(now);
    }
    pub fn propagation(&self, provider: &str, now: u64) -> bool {
        self.providers
            .get(provider)
            .and_then(|p| p.refreshed_at)
            .is_some_and(|at| now.saturating_sub(at) < AUTH_PROPAGATION_MS)
    }

    pub fn auth_failure(&mut self, provider: &str, now: u64) -> u64 {
        let p = self.entry(provider);
        if now >= p.auth_until.saturating_add(MAX_AUTH_COOLDOWN_MS) {
            p.auth_strikes = 0;
        }
        p.auth_strikes = p.auth_strikes.saturating_add(1);
        let cooldown = (AUTH_COOLDOWN_MS << (p.auth_strikes - 1).min(8)).min(MAX_AUTH_COOLDOWN_MS);
        p.auth_until = now.saturating_add(cooldown);
        p.trial = false;
        p.auth_until
    }
}
