//! Estimate USD from usage and a model price per million tokens.
use vis_contract::{
    gateway::TurnCost,
    provider::{Pricing, PricingTier},
};
use vis_llm_providers::{canonical::Usage, presets::CodexTier};

#[derive(Clone, Copy, Debug, Default)]
pub struct Breakdown {
    uncached: f64,
    read: f64,
    write: f64,
    output: f64,
}

impl Breakdown {
    pub fn total(self) -> f64 {
        self.uncached + self.read + self.write + self.output
    }

    pub fn scaled(self, tier: Option<CodexTier>) -> Self {
        let factor = tier.map_or(1.0, CodexTier::cost_multiplier);
        Self {
            uncached: self.uncached * factor,
            read: self.read * factor,
            write: self.write * factor,
            output: self.output * factor,
        }
    }

    pub fn add(&mut self, step: Self) {
        self.uncached += step.uncached;
        self.read += step.read;
        self.write += step.write;
        self.output += step.output;
    }

    /// Add the parts of the price to the total of a turn.
    pub fn parts(self, cost: &mut TurnCost) {
        cost.input_cost = Some(self.uncached + self.read + self.write);
        cost.input_uncached_cost = Some(self.uncached);
        cost.input_cached_cost = Some(self.read);
        cost.input_cache_write_cost = Some(self.write);
        cost.output_cost = Some(self.output);
    }
}

pub fn price(rates: &Pricing, usage: &Usage) -> Option<Breakdown> {
    if usage.unbilled {
        return Some(Breakdown::default());
    }
    // The rate of the highest tier that this request reaches.
    let tier_rate = |rate: fn(&PricingTier) -> Option<f64>| {
        let tiers = rates.tiers.iter().flatten();
        tiers
            .filter(|tier| usage.input > tier.above_tokens)
            .filter_map(|tier| Some((tier.above_tokens, rate(tier)?)))
            .max_by_key(|(limit, _)| *limit)
            .map(|(_, rate)| rate)
    };
    let input = tier_rate(|tier| tier.input).unwrap_or(rates.input);
    let output = tier_rate(|tier| tier.output).unwrap_or(rates.output);
    let read = tier_rate(|tier| tier.cache_read).or(rates.cache_read);
    let one_hour = usage.cache_write_1h.min(usage.cache_write);
    // Older responses give only the total. Count writes without a TTL at the short rate.
    let short = usage.cache_write - one_hour;
    let fallback = if usage.cache_write_5m != 0 || one_hour != 0 {
        input * 1.25
    } else {
        input
    };
    let short_rate = tier_rate(|tier| tier.cache_write_5m)
        .or_else(|| tier_rate(|tier| tier.cache_write))
        .or(rates.cache_write_5m)
        .or(rates.cache_write)
        .unwrap_or(fallback);
    let long_rate = tier_rate(|tier| tier.cache_write_1h)
        .or(rates.cache_write_1h)
        .unwrap_or(input * 2.0);
    let per_million = |tokens: u64, rate: f64| {
        if tokens == 0 {
            0.0
        } else {
            tokens as f64 * (rate / 1_000_000.0)
        }
    };
    let cost = Breakdown {
        uncached: per_million(usage.regular_input(), input),
        read: per_million(usage.cache_read, read.unwrap_or(input)),
        write: per_million(short, short_rate) + per_million(one_hour, long_rate),
        output: per_million(usage.output, output),
    };
    cost.total().is_finite().then_some(cost)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};

    fn pricing(json: Value) -> Pricing {
        serde_json::from_value(json).unwrap()
    }

    #[test]
    fn waived_refusal_keeps_tokens_without_charging_input() {
        let usage = Usage {
            input: 535,
            unbilled: true,
            ..Usage::default()
        };
        let rates = pricing(json!({"input":4,"output":15}));
        assert_eq!(price(&rates, &usage).unwrap().total(), 0.0);
    }

    #[test]
    fn price_splits_cache_writes_by_ttl() {
        let usage = Usage {
            input: 1_000,
            output: 50,
            cache_read: 100,
            cache_write: 200,
            cache_write_5m: 80,
            cache_write_1h: 100,
            ..Usage::default()
        };
        let rates = pricing(json!({"input":3,"output":15,"cache_read":0.3}));
        let cost = price(&rates, &usage).unwrap();
        assert!((cost.write - 0.000975).abs() < 1e-12);
        assert!((cost.total() - 0.003855).abs() < 1e-12);

        let rates = pricing(
            json!({"input":3,"output":15,"cache_write_5m":4,"cache_write_1h":7,
                           "tiers":[{"above_tokens":900,"input":5,"cache_write":8},
                                    {"above_tokens":950,"cache_write_1h":11}]}),
        );
        let cost = price(&rates, &usage).unwrap();
        assert!((cost.write - 0.0019).abs() < 1e-12);
        let usage = Usage {
            input: 900,
            ..usage
        };
        assert!((price(&rates, &usage).unwrap().write - 0.0011).abs() < 1e-12);
    }

    #[test]
    fn explicit_short_write_tier_beats_the_catalog_alias() {
        let rates = pricing(json!({"input":3,"output":15,"cache_write":4,
                           "tiers":[{"above_tokens":900,"cache_write_5m":8},
                                    {"above_tokens":950,"cache_write":11}]}));
        let usage = Usage {
            input: 1_000,
            cache_write: 100,
            cache_write_5m: 100,
            ..Usage::default()
        };
        assert!((price(&rates, &usage).unwrap().write - 0.0008).abs() < 1e-12);
    }

    #[test]
    fn haiku_cache_writes_use_the_catalog_context_tier() {
        use vis_llm_providers::{catalog::Catalog, presets::preset};

        let rates = Catalog::default()
            .lookup(*preset("anthropic").unwrap(), "claude-haiku-5-5")
            .pricing
            .unwrap();
        let usage = Usage {
            input: 120_000,
            cache_write: 100_000,
            cache_write_5m: 50_000,
            cache_write_1h: 50_000,
            ..Usage::default()
        };
        assert!((price(&rates, &usage).unwrap().total() - 0.09125).abs() < 1e-12);
    }

    #[test]
    fn price_keeps_cache_and_output_reasoning_from_billing_twice() {
        let rates = pricing(json!({"input":5,"output":15,"cache_read":1,"cache_write":7,
                           "tiers":[{"above_tokens":200000,"input":8}]}));
        let usage = Usage {
            input: 100,
            output: 20,
            cache_read: 40,
            cache_write: 20,
            reasoning: 15,
            ..Usage::default()
        };
        let cost = price(&rates, &usage).unwrap();
        assert!((cost.total() - 0.00068).abs() < 1e-12);
        let parts = |cost: Breakdown| {
            let mut turn = TurnCost::new(cost.total());
            cost.parts(&mut turn);
            [
                turn.input_cost,
                turn.input_uncached_cost,
                turn.input_cached_cost,
                turn.input_cache_write_cost,
                turn.output_cost,
            ]
            .map(Option::unwrap)
        };
        let base = parts(cost);
        assert!((base[0] - 0.00038).abs() < 1e-12);
        assert!((base[1] + base[2] + base[3] - base[0]).abs() < 1e-12);
        let charged = parts(cost.scaled(Some(CodexTier::UltraFast)));
        for (charged, base) in charged.iter().zip(base) {
            assert!((charged - base * 6.0).abs() < 1e-12);
        }
        let usage = Usage {
            input: 250000,
            ..Usage::default()
        };
        assert_eq!(price(&rates, &usage).map(Breakdown::total), Some(2.0));
    }
}
