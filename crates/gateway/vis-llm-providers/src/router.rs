//! Pure fleet selection, probe decisions and request health.
use crate::catalog::{Model, offered, offered_models};
use crate::presets::preset;
use serde_json::{Value, json};
use std::collections::{BTreeMap, BTreeSet, VecDeque};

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
    pub models: Vec<Model>,
    pub reachable: bool,
    pub available: bool,
    pub managed: bool,
    pub shared: Option<String>,
    pub reasoning_level: Option<String>,
    pub reasoning_effort: Option<String>,
    /// Fallback account ids of this provider, in order. The primary is implicit and first.
    pub accounts: Vec<String>,
}

/// One route. `account` None is the primary account of `provider`.
#[derive(Clone, Debug, Eq, PartialEq, Ord, PartialOrd)]
pub struct Pick {
    pub provider: String,
    pub account: Option<String>,
    pub model: String,
}

impl Pick {
    /// The health and quota key of this route's account.
    pub fn key(&self) -> String {
        account_key(&self.provider, self.account.as_deref())
    }

    fn same_model(&self, other: &Self) -> bool {
        self.provider == other.provider && self.model == other.model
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

#[derive(Clone, Copy, Debug, Default)]
pub struct Tags<'a> {
    pub default_provider: Option<&'a str>,
    pub default_model: Option<&'a str>,
    pub fallback_provider: Option<&'a str>,
    pub fallback_model: Option<&'a str>,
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

pub fn selections(fleet: &[Provider], tags: Tags<'_>) -> (Option<Pick>, Option<Pick>) {
    let primary = tagged(tags.default_provider, tags.default_model, fleet, true);
    let fallback =
        tagged(tags.fallback_provider, tags.fallback_model, fleet, false).filter(|pick| {
            !primary
                .as_ref()
                .is_some_and(|p| p.provider == pick.provider)
        });
    (primary, fallback)
}

#[derive(Clone, Debug, Default)]
pub struct RoutePolicy<'a> {
    pub pin: Option<&'a Pick>,
    pub fallback: Option<bool>,
    pub prefer_providers: &'a [&'a str],
    pub scores: BTreeMap<Pick, i32>,
    pub excluded_providers: BTreeSet<String>,
    pub excluded_models: BTreeSet<Pick>,
    pub needs_tools: bool,
    pub needs_vision: bool,
    /// Subagent routes in priority order. Not empty: only the pin and these routes run.
    pub models: &'a [Pick],
}

pub fn candidates(fleet: &[Provider], tags: Tags<'_>, policy: &RoutePolicy<'_>) -> Vec<Pick> {
    let (primary, fallback) = selections(fleet, tags);
    let first = policy.pin.or(primary.as_ref());
    let mut ranked = Vec::new();
    for (pi, p) in fleet.iter().enumerate() {
        if policy.excluded_providers.contains(&p.id) {
            continue;
        }
        for (mi, m) in p.models.iter().enumerate() {
            // Custom models can omit capability metadata. Only an explicit
            // refusal excludes them from turns that offer tools.
            let lacks_tools = policy.needs_tools
                && match m.tool_call {
                    Some(supported) => !supported,
                    None => preset(&p.id).is_some(),
                };
            let group = Pick {
                provider: p.id.clone(),
                account: None,
                model: m.name.clone(),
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
                account_routes(&group, &p.accounts, first, fallback.as_ref(), policy)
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
fn account_routes(
    group: &Pick,
    accounts: &[String],
    first: Option<&Pick>,
    fallback: Option<&Pick>,
    policy: &RoutePolicy<'_>,
) -> Vec<(usize, usize, Pick)> {
    let pinned_model = first.is_some_and(|pin| pin.same_model(group));
    let pin_account = first.and_then(|pin| pin.account.as_ref());
    let mut routes = Vec::new();
    let all = core::iter::once(None).chain(accounts.iter().map(Some));
    for (ai, account) in all.enumerate() {
        let pick = Pick {
            account: account.cloned(),
            ..group.clone()
        };
        let pinned = pinned_model && pick.account.as_ref() == pin_account;
        if policy.fallback == Some(false) && !pinned {
            continue;
        }
        // An entry that names an account lists only that account.
        let listed = policy.models.iter().position(|m| *m == pick).or_else(|| {
            policy
                .models
                .iter()
                .position(|m| m.account.is_none() && m.same_model(&pick))
        });
        if !policy.models.is_empty() && !pinned_model && listed.is_none() {
            continue;
        }
        let root = if pinned_model {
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
        routes.push((root, account_rank, pick));
    }
    routes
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

#[derive(Clone, Debug)]
struct Verdict {
    definition: Value,
    status: Value,
    checked_ms: u64,
}

#[derive(Clone, Debug, Default)]
pub struct ProbeCache(BTreeMap<String, Verdict>);

impl ProbeCache {
    /// A definition is comparable provider data, with opaque functions replaced by a stable marker.
    /// It must not include plaintext credentials.
    pub fn needs_probe(&self, id: &str, definition: &Value, mode: Probe, now_ms: u64) -> bool {
        let known = self.0.get(id).filter(|v| v.definition == *definition);
        match mode {
            Probe::Live => true,
            Probe::Cached => false,
            Probe::Changed => known.is_none(),
            Probe::Recent => !known.is_some_and(|v| {
                v.status["auth_state"] == "verified"
                    && now_ms.saturating_sub(v.checked_ms) < VERDICT_FRESH_MS
            }),
        }
    }
    pub fn record(&mut self, id: String, definition: Value, status: Value, now_ms: u64) {
        self.0.insert(
            id,
            Verdict {
                definition,
                status,
                checked_ms: now_ms,
            },
        );
    }
    pub fn cached(&self, id: &str) -> Option<&Value> {
        self.0.get(id).map(|v| &v.status)
    }
    pub fn forget(&mut self, id: &str) {
        self.0.remove(id);
    }
    pub fn clear(&mut self) {
        self.0.clear();
    }
}

pub fn fleet_row(
    p: &Provider,
    root: Option<&Pick>,
    fallback: Option<&Pick>,
    status: &Value,
    limits: &Value,
) -> Value {
    let preset = preset(&p.id);
    let root = root.filter(|v| v.provider == p.id);
    let fallback = fallback.filter(|v| v.provider == p.id);
    let managed = p.managed || p.shared.is_some();
    let auth_kind = if p.shared.is_some() {
        "managed"
    } else {
        preset.map_or(if managed { "managed" } else { "api-key" }, |p| {
            p.auth.wire()
        })
    };
    let default_status;
    let status = if let Some(detail) = &p.shared {
        default_status =
            json!({"is_authenticated":false,"auth_state":"unverified","detail":detail});
        &default_status
    } else {
        status
    };
    let offered = offered_models(preset.copied(), &p.models);
    let model_details: Vec<_>=offered.iter().map(|m|preset.map_or_else(||json!({"name":m.name,"is_reasoning_effort_configurable":m.effort_configurable.unwrap_or_default(),"reasoning_effort_options":m.effort_options,"verbosity_style":null,"thinking_display_style":null,"modalities":{"input":m.inputs(),"output":m.output_modalities}}),|preset|m.detail(*preset))).collect();
    let names: Vec<_> = offered.iter().map(|m| &m.name).collect();
    let mut row = json!({"id":p.id,"label":p.label,"is_managed":managed,"auth_kind":auth_kind,"base_url":p.base_url.as_deref().or_else(||preset.map(|p|p.base_url)),
        "models":names,"model_details":null,
        "is_default":root.is_some(),"default_model":root.map(|p|&p.model),"is_fallback":fallback.is_some(),"fallback_model":fallback.map(|p|&p.model),
        "reasoning_level":p.reasoning_level,"reasoning_effort":p.reasoning_effort,"status":status,"limits":limits});
    // `json!` copies each value. A catalog can have hundreds of models: move them.
    row["model_details"] = Value::Array(model_details);
    row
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
    pub fn overlay(mut self, router: &Value) -> Self {
        let number = |key: &str| router.get(key).and_then(Value::as_u64).filter(|n| *n > 0);
        if let Some(n) = number("failure_threshold").and_then(|n| usize::try_from(n).ok()) {
            self.failure_threshold = n;
        }
        for (key, slot) in [
            ("recovery_ms", &mut self.recovery_ms),
            ("cooldown_ms", &mut self.cooldown_ms),
            ("window_ms", &mut self.window_ms),
            ("max_wait_ms", &mut self.max_wait_ms),
        ] {
            if let Some(n) = number(key) {
                *slot = n;
            }
        }
        self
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
