//! Estimate USD from usage and a model price per million tokens.
use serde_json::{Value, json};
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

    pub fn fields(self, cost: &mut Value) {
        cost["input_cost"] = json!(self.uncached + self.read + self.write);
        cost["input_uncached_cost"] = json!(self.uncached);
        cost["input_cached_cost"] = json!(self.read);
        cost["input_cache_write_cost"] = json!(self.write);
        cost["cache_read_cost"] = json!(self.read);
        cost["cache_write_cost"] = json!(self.write);
        cost["output_cost"] = json!(self.output);
        if cost.get("total_cost").is_none() {
            cost["total_cost"] = json!(self.total());
        }
    }
}

pub fn price(rates: &Value, usage: &Usage) -> Option<Breakdown> {
    if usage.unbilled {
        return Some(Breakdown::default());
    }
    let read = |row: &Value, key: &str| row[key].as_f64().filter(|n| n.is_finite() && *n >= 0.0);
    let tier_rate = |key| {
        rates["tiers"]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(|row| {
                let limit = row["above_tokens"].as_u64()?;
                if usage.input <= limit {
                    return None;
                }
                read(row, key).map(|n| (limit, n))
            })
            .max_by_key(|(limit, _)| *limit)
            .map(|(_, n)| n)
    };
    let rate = |key| tier_rate(key).or_else(|| read(rates, key));
    let input = rate("input")?;
    let output = rate("output")?;
    let one_hour = usage.cache_write_1h.min(usage.cache_write);
    // Older responses give only the total. Count writes without a TTL at the short rate.
    let short = usage.cache_write - one_hour;
    let fallback = if usage.cache_write_5m != 0 || one_hour != 0 {
        input * 1.25
    } else {
        input
    };
    let short_rate = tier_rate("cache_write_5m")
        .or_else(|| tier_rate("cache_write"))
        .or_else(|| read(rates, "cache_write_5m"))
        .or_else(|| read(rates, "cache_write"))
        .unwrap_or(fallback);
    let long_rate = rate("cache_write_1h").unwrap_or(input * 2.0);
    let per_million = |tokens: u64, rate: f64| {
        if tokens == 0 {
            0.0
        } else {
            tokens as f64 * (rate / 1_000_000.0)
        }
    };
    let cost = Breakdown {
        uncached: per_million(usage.regular_input(), input),
        read: per_million(usage.cache_read, rate("cache_read").unwrap_or(input)),
        write: per_million(short, short_rate) + per_million(one_hour, long_rate),
        output: per_million(usage.output, output),
    };
    cost.total().is_finite().then_some(cost)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn waived_refusal_keeps_tokens_without_charging_input() {
        let usage = Usage {
            input: 535,
            unbilled: true,
            ..Usage::default()
        };
        let rates = json!({"input":4,"output":15});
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
        let rates = json!({"input":3,"output":15,"cache_read":0.3});
        let cost = price(&rates, &usage).unwrap();
        assert!((cost.write - 0.000975).abs() < 1e-12);
        assert!((cost.total() - 0.003855).abs() < 1e-12);

        let rates = json!({"input":3,"output":15,"cache_write_5m":4,"cache_write_1h":7,
                           "tiers":[{"above_tokens":900,"input":5,"cache_write":8},
                                    {"above_tokens":950,"cache_write_1h":11}]});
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
        let rates = json!({"input":3,"output":15,"cache_write":4,
                           "tiers":[{"above_tokens":900,"cache_write_5m":8},
                                    {"above_tokens":950,"cache_write":11}]});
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
        let rates = json!({"input":5,"output":15,"cache_read":1,"cache_write":7,
                           "tiers":[{"above_tokens":200000,"input":8}]});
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
        let mut fields = Value::Null;
        cost.fields(&mut fields);
        assert!((fields["input_cost"].as_f64().unwrap() - 0.00038).abs() < 1e-12);
        assert_eq!(fields["input_cached_cost"], fields["cache_read_cost"]);
        assert_eq!(fields["input_cache_write_cost"], fields["cache_write_cost"]);
        let mut charged = Value::Null;
        cost.scaled(Some(CodexTier::UltraFast)).fields(&mut charged);
        for (field, base) in fields.as_object().unwrap() {
            let delta = charged[field].as_f64().unwrap() - base.as_f64().unwrap() * 6.0;
            assert!(delta.abs() < 1e-12, "{field}");
        }
        let usage = Usage {
            input: 250000,
            ..Usage::default()
        };
        assert_eq!(price(&rates, &usage).map(Breakdown::total), Some(2.0));
        assert!(price(&Value::Null, &usage).is_none());
    }
}
