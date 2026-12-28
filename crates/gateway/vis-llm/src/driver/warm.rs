//! Replay the last cache prefix in one independent request.
use super::*;
use crate::{
    cache_warmer::{CacheWarmer, Plan, Savings, WarmCost},
    pricing,
};
use vis_codec::etag::{hex, json_sha256};
use vis_llm_providers::{
    codec::{Refresh, has_budget},
    presets::refreshes_short_marks,
};

pub(super) struct Binding {
    warmer: CacheWarmer,
    spawn: fn(BoxFuture<'static, ()>),
}

/// How Vis keeps the prefix of a session in the cache of Anthropic. The marks and the
/// refresh come from this one place: with short marks and no refresh, a long tool costs the
/// whole prefix.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Upkeep {
    /// Marks of one hour. A refresh helps only a turn that waits longer.
    LongMarks,
    /// Marks of 5 minutes, which cost less to write. A refresh keeps the prefix while the
    /// turn runs.
    Refresh,
}

impl Upkeep {
    /// A suggestion has the fields of its turn, so both get the same answer.
    pub(super) fn of(facts: &ProviderFacts) -> Self {
        if refreshes_short_marks(&facts.provider)
            && messages::bypasses_threads(&facts.extra_body)
            && !has_budget(&facts.extra_body)
        {
            Self::Refresh
        } else {
            Self::LongMarks
        }
    }

    pub(super) fn ttl(self) -> CacheTtl {
        match self {
            Self::LongMarks => CacheTtl::OneHour,
            Self::Refresh => CacheTtl::FiveMinutes,
        }
    }
}

pub(super) struct Source<'a> {
    pub def: &'a Definition,
    pub account: Option<&'a str>,
    /// When the request went out. The provider counts the lifetime of the prefix from there.
    pub sent_at: i64,
    pub model: &'a Model,
    pub resolved: &'a Resolved,
    pub request: &'a CanonicalRequest,
    pub turn_id: &'a str,
    pub facts: &'a ProviderFacts,
    pub reply: &'a FinalResponse,
    pub style: ApiStyle,
    pub timeouts: Timeouts,
}

struct Replay {
    upkeep: Upkeep,
    /// The Vis id of the account that has the prefix. `None` is the primary account.
    account: Option<String>,
    route: Route,
    wire: HttpRequest,
    style: ApiStyle,
    scope: String,
    timeouts: Timeouts,
    rates: Pricing,
}

impl ModelDriver {
    /// Keep a refreshable cache alive for this session. The host runs the local timer task.
    pub fn warming(&self, warmer: CacheWarmer, spawn: fn(BoxFuture<'static, ()>)) -> Self {
        let binding = Binding { warmer, spawn };
        Self(self.0.clone(), Some(Arc::new(binding)))
    }

    pub(super) fn warm_generation(&self) -> Option<u64> {
        self.1
            .as_ref()
            .map(|binding| binding.warmer.request_started())
    }

    pub(super) fn plan_warm(&self, generation: Option<u64>, source: Source<'_>) {
        let Some((binding, generation)) = self.1.as_ref().zip(generation) else {
            return;
        };
        let sent_at = source.sent_at;
        let Some((replay, ttl, savings)) = Replay::new(source) else {
            return;
        };
        let from = match replay.upkeep {
            Upkeep::LongMarks => self.0.clock.wall_ms(),
            Upkeep::Refresh => sent_at,
        };
        let plan = Plan { ttl, savings, from };
        // The task must not keep the session warmer alive.
        let driver = Self(self.0.clone(), None);
        let replay = Arc::new(replay);
        if let Some(task) = binding.warmer.schedule(
            generation,
            plan,
            self.0.clock.clone(),
            self.0.timer.clone(),
            move |at| {
                let (driver, replay) = (driver.clone(), replay.clone());
                Box::pin(async move { driver.replay_warm(&replay, at).await })
            },
        ) {
            (binding.spawn)(task);
        }
    }

    async fn replay_warm(&self, replay: &Replay, started_at: i64) -> Option<WarmCost> {
        let id = &replay.route.provider;
        // The scope check below drops an account that is not the one of the request.
        let account = replay.account.as_deref();
        let key = &self.health_key(id, account);
        let health = self.health(key);
        let def = self
            .0
            .config
            .lock()
            .providers
            .iter()
            .find(|def| &def.id == id)?
            .clone();
        let _claim = replay.claim(health, key, self.now())?;
        let resolved = self
            .resolve(id, account, None, replay.timeouts.headers)
            .await
            .ok()?;
        let facts = def.facts(replay.style, &resolved);
        if scope(&facts, &resolved) != replay.scope {
            return None;
        }
        let mut wire = replay.wire.clone();
        wire.headers.extend(signing_headers(&facts));
        let request = CanonicalRequest {
            model: replay.route.model.clone(),
            ..Default::default()
        };
        let reply = self
            .send_wire(
                wire,
                replay.style,
                &request,
                &facts,
                &Slot::silent(),
                replay.timeouts,
            )
            .await
            .ok()?;
        health.lock().accepted(key);
        let usage = reply.usage?;
        Some(WarmCost {
            started_at,
            route: reply.route.unwrap_or_else(|| replay.route.clone()),
            cost: pricing::price(&replay.rates, &usage),
            usage,
        })
    }
}

impl Replay {
    /// Take the account for one refresh, if it is free.
    fn claim<'a>(&self, health: &'a Lock<Health>, key: &'a str, now: u64) -> Option<Claim<'a>> {
        let mut state = health.lock();
        // After a limit one request tries the account and the others wait for it. The next
        // turn must not wait for a refresh.
        if self.upkeep == Upkeep::Refresh && state.admission(key, now, true) != Admission::Ready {
            return None;
        }
        let trial = match state.claim(key, now, true) {
            Admission::Ready => false,
            Admission::Trial => true,
            _ => return None,
        };
        Some(Claim {
            health,
            keys: [key, key],
            trials: [trial, false],
        })
    }

    fn new(source: Source<'_>) -> Option<(Self, CacheTtl, Savings)> {
        let Source {
            def,
            account,
            model,
            resolved,
            request,
            turn_id,
            facts,
            reply,
            style,
            timeouts,
            ..
        } = source;
        if facts.disable_explicit_cache || reply.continuation.model_fallback.is_some() {
            return None;
        }
        let default_ttl = prompt_cache_ttl(&def.id)?;
        let route = reply
            .route
            .as_ref()
            .filter(|r| r.provider == def.id && r.model == model.name)?;
        let usage = reply.usage.as_ref()?;
        let cached = usage.cache_read.saturating_add(usage.cache_write);
        let rates = model.pricing.as_ref()?;
        let estimate = |ttl| {
            let paid_write = style == ApiStyle::Messages || usage.cache_write != 0;
            Savings::new(rates, usage.input, cached, paid_write.then_some(ttl))
        };
        let short = estimate(CacheTtl::FiveMinutes)?;
        let long = estimate(CacheTtl::OneHour)?;
        // Do not build the request again unless at least one tier can pay for a warm.
        if !short.worth_warming() && !long.worth_warming() {
            return None;
        }
        let project = resolved.cloud_project.as_deref();
        let refresh = Refresh::of(request, facts, style, project, turn_id)?;
        let ttl = refresh.ttl().unwrap_or(default_ttl);
        let savings = match ttl {
            CacheTtl::FiveMinutes => short,
            CacheTtl::OneHour => long,
        };
        if !savings.worth_warming() || refresh.has_budget() {
            return None;
        }
        let mut wire = refresh.into_request(facts);
        wire.headers.retain(|name, _| !auth_header(name));
        let scope = scope(&def.facts(style, resolved), resolved);
        let upkeep = Upkeep::of(facts);
        Some((
            Self {
                upkeep,
                // With long marks only the primary account gets a refresh.
                account: account
                    .filter(|_| upkeep == Upkeep::Refresh)
                    .map(str::to_owned),
                wire,
                route: route.clone(),
                style,
                timeouts,
                rates: rates.clone(),
                scope,
            },
            ttl,
            savings,
        ))
    }
}

/// The auth headers of `facts` with lowercase names, to sign a replayed request.
fn signing_headers(facts: &ProviderFacts) -> impl Iterator<Item = (String, String)> + '_ {
    facts.headers.iter().filter_map(|(name, value)| {
        let name = name.to_ascii_lowercase();
        auth_header(&name).then(|| (name, value.clone()))
    })
}

fn auth_header(name: &str) -> bool {
    matches!(
        name,
        "authorization" | "x-api-key" | "x-goog-api-key" | "proxy-authorization"
    )
}

fn scope(facts: &ProviderFacts, resolved: &Resolved) -> String {
    let headers: Vec<_> = facts
        .headers
        .iter()
        .filter(|(name, _)| resolved.account.is_none() || !auth_header(&name.to_ascii_lowercase()))
        .collect();
    hex(&json_sha256(&(
        &facts.base_url,
        &facts.anthropic_identity,
        &resolved.account,
        &resolved.cloud_project,
        resolved.style.map(|style| style as u8),
        headers,
    )))
}

#[cfg(test)]
mod tests;
