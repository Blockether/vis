//! Usage of the emergency summary call.
//!
//! The summary is a provider call beside the turn's request. Its money joins the turn
//! total; its tokens never enter the request measurement, the pressure sample, the
//! prompt cache or the iteration count.

use vis_contract::{
    provider::Pricing,
    usage::{SideCall, SideCallTokens},
};
use vis_llm::pricing::{self, Breakdown};
use vis_llm_providers::canonical::{Route, Usage};

/// One call made beside the request, kept apart from the measured input.
pub(crate) struct PricedCall {
    pub(crate) call: SideCall,
    /// The price that this call added to the turn total.
    pub(crate) cost: Option<Breakdown>,
}

impl PricedCall {
    /// Price the call with the rates of its own route. Without rates the tokens stay.
    pub(crate) fn new(
        created_at: u64,
        route: Route,
        usage: &Usage,
        rates: Option<&Pricing>,
    ) -> Self {
        let cost = rates.and_then(|rates| pricing::price(rates, usage));
        let some = |tokens: u64| Some(tokens).filter(|tokens| *tokens != 0);
        let call = SideCall {
            created_at,
            provider: route.provider,
            model: route.model,
            tokens: SideCallTokens {
                cached: some(usage.cache_read),
                cache_created: some(usage.cache_write),
                reasoning: some(usage.reasoning),
                ..SideCallTokens::new(usage.input, usage.output)
            },
            cost_usd: cost.map(Breakdown::total),
        };
        Self { call, cost }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};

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
        let priced = PricedCall::new(7, route(), &usage, Some(&Pricing::new(3.0, 15.0)));
        assert_eq!(
            json!(priced.call),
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
        let unknown = PricedCall::new(0, route(), &usage, None);
        let summary = json!(unknown.call);
        assert_eq!(
            summary["tokens"],
            json!({"input":10,"output":4,"cached":6,"reasoning":2})
        );
        assert_eq!(summary["cost_usd"], Value::Null);
        assert!(unknown.cost.is_none());
    }
}
