//! Usage of the emergency summary call.
//!
//! The summary is a provider call beside the turn's request. Its money joins the turn
//! total; its tokens never enter the request measurement, the pressure sample, the
//! prompt cache or the iteration count.

use serde_json::{Value, json};
use vis_llm::pricing::{self, Breakdown};
use vis_llm_providers::canonical::{Route, Usage};

/// One call made beside the request, kept apart from the measured input.
pub(crate) struct SideCall {
    created_at: i64,
    route: Route,
    usage: Usage,
    cost: Option<Breakdown>,
}

pub(crate) fn attach(fields: &mut Value, calls: &[SideCall]) {
    if !calls.is_empty()
        && let Some(map) = fields.as_object_mut()
    {
        map.insert(
            "emergency_summaries".into(),
            Value::Array(calls.iter().map(SideCall::fields).collect()),
        );
    }
}

impl SideCall {
    /// Price the call with the rates of its own route. Without rates the tokens stay.
    pub(crate) fn new(created_at: i64, route: Route, usage: Usage, rates: Option<&Value>) -> Self {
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

    pub(crate) fn fields(&self) -> Value {
        let usage = &self.usage;
        let mut tokens = json!({"input":usage.input,"output":usage.output});
        for (key, value) in [
            ("cached", usage.cache_read),
            ("cache_created", usage.cache_write),
            ("reasoning", usage.reasoning),
        ] {
            if value != 0
                && let Some(map) = tokens.as_object_mut()
            {
                map.insert(key.into(), json!(value));
            }
        }
        json!({"created-at":self.created_at,"model":self.route.model,
            "provider":self.route.provider,"tokens":tokens,
            "cost-usd":self.cost.map(Breakdown::total)})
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

    fn usage() -> Usage {
        Usage {
            input: 400,
            output: 20,
            ..Usage::default()
        }
    }

    #[test]
    fn a_priced_call_keeps_its_own_tokens_and_money() {
        let call = SideCall::new(7, route(), usage(), Some(&json!({"input":3,"output":15})));
        assert_eq!(
            call.fields(),
            json!({"created-at":7,"model":"test-model","provider":"test",
                "tokens":{"input":400,"output":20},"cost-usd":0.0015})
        );
        assert!((call.cost().unwrap().total() - 0.0015).abs() < 1e-12);
    }

    #[test]
    fn unknown_rates_keep_the_tokens_and_drop_the_money() {
        let call = SideCall::new(7, route(), usage(), None);
        assert_eq!(call.fields()["tokens"]["input"], 400);
        assert_eq!(call.fields()["cost-usd"], Value::Null);
        assert!(call.cost().is_none());
    }

    #[test]
    fn cache_and_reasoning_appear_only_when_used() {
        let usage = Usage {
            input: 10,
            output: 4,
            cache_read: 6,
            reasoning: 2,
            ..Usage::default()
        };
        let tokens = SideCall::new(0, route(), usage, None).fields()["tokens"].clone();
        assert_eq!(tokens["cached"], 6);
        assert_eq!(tokens["reasoning"], 2);
        assert!(tokens.get("cache_created").is_none());
    }
}
