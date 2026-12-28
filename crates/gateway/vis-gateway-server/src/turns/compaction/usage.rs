//! Usage of the emergency summary call.
//!
//! The summary is a provider call beside the turn's request. Its money joins the turn
//! total; its tokens never enter the request measurement, the pressure sample, the
//! prompt cache or the iteration count.

use serde_json::{Value, json};
use vis_contract::{
    provider::Pricing,
    sessions::{EmergencySummary, SummaryTokens},
};
use vis_llm::pricing::{self, Breakdown};
use vis_llm_providers::canonical::{Route, Usage};

/// One call made beside the request, kept apart from the measured input.
pub(crate) struct SideCall {
    created_at: u64,
    route: Route,
    usage: Usage,
    cost: Option<Breakdown>,
}

pub(crate) fn attach(fields: &mut Value, calls: &[SideCall]) {
    if !calls.is_empty()
        && let Some(map) = fields.as_object_mut()
    {
        let summaries: Vec<_> = calls.iter().map(SideCall::summary).collect();
        map.insert("emergency_summaries".into(), json!(summaries));
    }
}

impl SideCall {
    /// Price the call with the rates of its own route. Without rates the tokens stay.
    pub(crate) fn new(
        created_at: u64,
        route: Route,
        usage: Usage,
        rates: Option<&Pricing>,
    ) -> Self {
        let cost = rates.and_then(|rates| pricing::price(rates, &usage));
        Self {
            created_at,
            route,
            usage,
            cost,
        }
    }

    /// The price this call added to the turn total.
    pub(crate) fn cost(&self) -> Option<Breakdown> {
        self.cost
    }

    fn summary(&self) -> EmergencySummary {
        let usage = &self.usage;
        let some = |tokens: u64| Some(tokens).filter(|tokens| *tokens != 0);
        EmergencySummary {
            created_at: self.created_at,
            provider: self.route.provider.clone(),
            model: self.route.model.clone(),
            tokens: SummaryTokens {
                cached: some(usage.cache_read),
                cache_created: some(usage.cache_write),
                reasoning: some(usage.reasoning),
                ..SummaryTokens::new(usage.input, usage.output)
            },
            cost_usd: self.cost.map(Breakdown::total),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn route() -> Route {
        Route {
            provider: "test".into(),
            model: "test-model".into(),
        }
    }

    #[test]
    fn a_side_call_reports_its_tokens_and_a_known_price() {
        let usage = Usage {
            input: 400,
            output: 20,
            ..Usage::default()
        };
        let priced = SideCall::new(7, route(), usage, Some(&Pricing::new(3.0, 15.0)));
        assert_eq!(
            json!(priced.summary()),
            json!({"created_at":7,"model":"test-model","provider":"test",
                "tokens":{"input":400,"output":20},"cost_usd":0.0015})
        );
        let usage = Usage {
            input: 10,
            output: 4,
            cache_read: 6,
            reasoning: 2,
            ..Usage::default()
        };
        let unknown = SideCall::new(0, route(), usage, None);
        let summary = json!(unknown.summary());
        assert_eq!(
            summary["tokens"],
            json!({"input":10,"output":4,"cached":6,"reasoning":2})
        );
        assert_eq!(summary["cost_usd"], Value::Null);
        assert!(unknown.cost().is_none());
    }
}
