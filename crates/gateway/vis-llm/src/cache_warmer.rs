//! Keep a refreshable prompt cache alive while a session waits.

use crate::pricing::{self, Breakdown};
use serde::Serialize;
use serde_json::{Value, json};
use std::sync::{Arc, Weak};
use vis_codec::lock::Lock;
use vis_contract::provider::Pricing;
use vis_engine::driver::Cancel;
use vis_llm_providers::{
    canonical::{CacheTtl, Route, Usage},
    ports::{BoxFuture, ClockPort, TimerPort},
};

const MARGIN_MS: i64 = 10_000;
const RUNNING_MS: i64 = 60 * 60 * 1000;
const MIN_SAVING: f64 = 0.05;

#[derive(Clone, Debug)]
pub struct WarmCost {
    pub started_at: i64,
    pub route: Route,
    pub usage: Usage,
    pub cost: Option<Breakdown>,
}

/// The tokens of one warm call in the saved row of a turn.
#[derive(Serialize)]
struct WarmTokens {
    input: u64,
    output: u64,
    cached: u64,
    cache_created: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    reasoning: Option<u64>,
}

impl WarmCost {
    pub fn fields(&self) -> Value {
        let usage = &self.usage;
        let tokens = WarmTokens {
            input: usage.input,
            output: usage.output,
            cached: usage.cache_read,
            cache_created: usage.cache_write,
            reasoning: Some(usage.reasoning).filter(|tokens| *tokens != 0),
        };
        json!({"created-at":self.started_at,"model":self.route.model,"provider":self.route.provider,
            "tokens":tokens,"cost-usd":self.cost.map(Breakdown::total)})
    }
}

#[derive(Clone, Debug, Default)]
pub struct CacheWarmer(Arc<Lock<State>>);

#[derive(Debug, Default)]
struct State {
    generation: u64,
    closed: bool,
    active: Option<Active>,
    costs: Vec<WarmCost>,
}

#[derive(Debug)]
struct Active(Arc<Cancel>);

impl Drop for Active {
    fn drop(&mut self) {
        self.0.stop();
    }
}

pub(crate) struct Plan {
    pub ttl: CacheTtl,
    pub savings: Savings,
    /// The moment from which the lifetime of the prefix counts.
    pub from: i64,
}

pub(crate) struct Savings(f64);

impl Savings {
    pub fn new(
        rates: &Pricing,
        input: u64,
        cached: u64,
        write_ttl: Option<CacheTtl>,
    ) -> Option<Self> {
        let cached = cached.min(input);
        if cached == 0 {
            return None;
        }
        let mut usage = Usage {
            input,
            cache_read: cached,
            ..Usage::default()
        };
        let hit = pricing::price(rates, &usage)?.total();
        usage.output = 1;
        let warm = pricing::price(rates, &usage)?.total();
        usage.output = 0;
        usage.cache_read = 0;
        if let Some(ttl) = write_ttl {
            usage.cache_write = cached;
            match ttl {
                CacheTtl::FiveMinutes => usage.cache_write_5m = cached,
                CacheTtl::OneHour => usage.cache_write_1h = cached,
            }
        }
        let miss = pricing::price(rates, &usage)?.total();
        let avoided = (miss - hit).max(0.0);
        Some(Self(avoided - warm))
    }

    pub fn worth_warming(&self) -> bool {
        self.0 >= MIN_SAVING
    }
}

fn delay(ttl: i64) -> Option<i64> {
    (ttl > MARGIN_MS).then(|| {
        (ttl - ttl / 10 - i64::from(ttl % 10 != 0))
            .min(ttl - MARGIN_MS)
            .max(1000)
    })
}

impl CacheWarmer {
    pub fn disarm(&self) {
        self.request_started();
    }

    pub fn close(&self) {
        self.0.lock().closed = true;
        self.disarm();
    }

    pub(crate) fn request_started(&self) -> u64 {
        let (generation, active) = {
            let mut state = self.0.lock();
            state.generation = state.generation.wrapping_add(1);
            (state.generation, state.active.take())
        };
        drop(active);
        generation
    }

    pub fn take_costs(&self) -> Vec<WarmCost> {
        core::mem::take(&mut self.0.lock().costs)
    }

    pub fn restore_costs(&self, mut costs: Vec<WarmCost>) {
        let mut state = self.0.lock();
        costs.append(&mut state.costs);
        state.costs = costs;
    }

    pub(crate) fn schedule(
        &self,
        generation: u64,
        plan: Plan,
        clock: Arc<dyn ClockPort>,
        timer: Arc<dyn TimerPort>,
        send: impl Fn(i64) -> BoxFuture<'static, Option<WarmCost>> + Send + Sync + 'static,
    ) -> Option<BoxFuture<'static, ()>> {
        let ttl = match plan.ttl {
            CacheTtl::FiveMinutes => 300_000,
            CacheTtl::OneHour => 3_600_000,
        };
        let delay = delay(ttl)?;
        let mut state = self.0.lock();
        if state.closed
            || state.generation != generation
            || state.active.is_some()
            || !plan.savings.worth_warming()
        {
            return None;
        }
        let stop = Arc::new(Cancel::default());
        let replied_at = clock.wall_ms();
        state.active = Some(Active(stop.clone()));
        let state = Arc::downgrade(&self.0);
        let task = WarmLoop {
            state,
            generation,
            clock,
            timer,
            delay,
            late: (ttl - delay) / 2,
            until: replied_at.saturating_add(RUNNING_MS),
        };
        Some(Box::pin(async move {
            stop.race(task.run(plan.from, send)).await;
            task.clear();
        }))
    }
}

struct WarmLoop {
    state: Weak<Lock<State>>,
    generation: u64,
    clock: Arc<dyn ClockPort>,
    timer: Arc<dyn TimerPort>,
    delay: i64,
    late: i64,
    until: i64,
}

impl WarmLoop {
    fn clear(&self) {
        if let Some(state) = self.state.upgrade() {
            let active = {
                let mut state = state.lock();
                (state.generation == self.generation)
                    .then(|| state.active.take())
                    .flatten()
            };
            drop(active);
        }
    }

    fn allowed(&self, now: i64, due: i64) -> Option<()> {
        let state = self.state.upgrade()?;
        let state = state.lock();
        (state.generation == self.generation
            && state.active.is_some()
            && now <= self.until
            && now <= due.saturating_add(self.late))
        .then_some(())
    }

    async fn run(
        &self,
        mut from: i64,
        send: impl Fn(i64) -> BoxFuture<'static, Option<WarmCost>>,
    ) -> Option<()> {
        loop {
            let due = from.saturating_add(self.delay);
            let wait = due.saturating_sub(self.clock.wall_ms()).max(0) as u64;
            self.timer.sleep_ms(wait).await;
            let now = self.clock.wall_ms();
            self.allowed(now, due)?;
            let cost = send(now).await?;
            self.state.upgrade()?.lock().costs.push(cost);
            from = now;
        }
    }
}

#[cfg(test)]
pub(crate) mod tests;
