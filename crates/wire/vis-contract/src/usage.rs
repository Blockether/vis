//! What a session used: its totals, the last measured model call against the budget, and the calls
//! beside the steps. `vis-gen` writes the types from `contract/schema/gateway.json`.

include!("usage_gen.rs");

use serde::{Deserialize, Serialize};

/// The request health as a saved step has it. The step also has the measured input, so the numbers
/// against the budget are not here.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct StoredHealth {
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub breakdown: Vec<HealthPart>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub counted_projection: Option<CountedProjection>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub token_count_source: Option<TokenCountSource>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub token_count_model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub budget_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub reminder_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model_input_limit: Option<u64>,
    /// What the gateway expected before the provider counted.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub estimated_input_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub before_fold_input_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub prompt_cache: Option<PromptCacheReading>,
    /// The other roots, also when there are none.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub roots: Option<Vec<HealthRoot>>,
    /// The store has equal roots once and names them here.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub roots_digest: Option<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub emergency_summaries: Vec<SideCall>,
    /// The requests that only kept the prompt cache warm.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub cache_warms: Vec<SideCall>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub fold_events: Vec<FoldEvent>,
}

/// How much of `total` is `part`, in whole percent. `None` without a total.
#[must_use]
pub fn percent(part: u64, total: u64) -> Option<u64> {
    let (part, total) = (u128::from(part), u128::from(total));
    let half = total / 2;
    let percent = part
        .saturating_mul(100)
        .saturating_add(half)
        .checked_div(total)?;
    Some(u64::try_from(percent).unwrap_or(u64::MAX))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[global_allocator]
    static HEAP: vis_testkit::heap::Counting = vis_testkit::heap::Counting;

    #[test]
    fn a_percent_rounds_the_half_up() {
        let rounded = [
            (1, 200, 1),
            (1, 201, 0),
            (162_177, 200_000, 81),
            (0, 5, 0),
            (3, 2, 150),
        ];
        for (part, total, expected) in rounded {
            assert_eq!(percent(part, total), Some(expected), "{part} of {total}");
        }
        assert_eq!(percent(3, 0), None);
        assert_eq!(percent(u64::MAX, u64::MAX), Some(100));
    }

    /// The gateway reads this text for each step. Through a tree this row takes 109 requests.
    #[test]
    fn a_saved_health_is_read_without_a_tree() {
        let parts = r#"{"label":"tools","tokens":9000},"#.repeat(6);
        let stored = format!(
            r#"{{"breakdown":[{}],"token_count_source":"byte-estimate","budget_tokens":200000,
            "model_input_limit":1000000,"prompt_cache":{{"provider_id":"p","model":"m",
            "is_fresh":true,"latest_age_ms":5,"fresh_for_ms":300000,"window_size":10,
            "sample_count":7}},"roots_digest":"abc"}}"#,
            parts.trim_end_matches(',')
        );
        let (health, used) =
            vis_testkit::heap::used(|| serde_json::from_str::<StoredHealth>(&stored));
        let health = health.unwrap();
        assert_eq!(health.breakdown.len(), 6);
        assert!(health.prompt_cache.is_some());
        assert!(used.requests <= 20, "{used:?}");
    }
}
