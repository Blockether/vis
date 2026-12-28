//! What a session used: its totals, the last measured model call against the budget, and the calls
//! beside the steps. `vis-gen` writes the types from `contract/schema/gateway.json`.

include!("usage_gen.rs");

use crate::{
    calls::CacheWarm,
    foreign,
    open::{fitting_rows, or_default},
};
use serde::{Deserialize, Deserializer, Serialize};

/// The request health as a saved step has it. The step also has the measured input, so the numbers
/// against the budget are not here. A field that does not fit reads as absent.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct StoredHealth {
    #[serde(
        deserialize_with = "fitting_rows",
        skip_serializing_if = "Vec::is_empty"
    )]
    pub breakdown: Vec<HealthPart>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub counted_projection: Option<CountedProjection>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub token_count_source: Option<TokenCountSource>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub token_count_model: Option<String>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub budget_tokens: Option<u64>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub reminder_tokens: Option<u64>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub model_input_limit: Option<u64>,
    /// What the gateway expected before the provider counted.
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub estimated_input_tokens: Option<u64>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub before_fold_input_tokens: Option<u64>,
    #[serde(
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub prompt_cache: Option<PromptCacheReading>,
    /// The other roots, also when there are none.
    #[serde(
        deserialize_with = "known_rows",
        skip_serializing_if = "Option::is_none"
    )]
    pub roots: Option<Vec<HealthRoot>>,
    /// The store has equal roots once and names them here.
    #[serde(
        rename = "roots-digest",
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub roots_digest: Option<String>,
    #[serde(deserialize_with = "summaries", skip_serializing_if = "Vec::is_empty")]
    pub emergency_summaries: Vec<SideCall>,
    #[serde(
        rename = "cache-warms",
        deserialize_with = "fitting_rows",
        skip_serializing_if = "Vec::is_empty"
    )]
    pub cache_warms: Vec<CacheWarm>,
    #[serde(
        deserialize_with = "fitting_rows",
        skip_serializing_if = "Vec::is_empty"
    )]
    pub fold_events: Vec<FoldEvent>,
}

/// The same row when each field has its shape, as in nearly all rows.
#[derive(Deserialize)]
#[serde(remote = "StoredHealth")]
struct Whole {
    #[serde(default)]
    breakdown: Vec<HealthPart>,
    counted_projection: Option<CountedProjection>,
    token_count_source: Option<TokenCountSource>,
    token_count_model: Option<String>,
    budget_tokens: Option<u64>,
    reminder_tokens: Option<u64>,
    model_input_limit: Option<u64>,
    estimated_input_tokens: Option<u64>,
    before_fold_input_tokens: Option<u64>,
    prompt_cache: Option<PromptCacheReading>,
    #[serde(default, deserialize_with = "whole_roots")]
    roots: Option<Vec<HealthRoot>>,
    #[serde(rename = "roots-digest")]
    roots_digest: Option<String>,
    #[serde(default, deserialize_with = "whole_summaries")]
    emergency_summaries: Vec<SideCall>,
    #[serde(default, rename = "cache-warms")]
    cache_warms: Vec<CacheWarm>,
    #[serde(default)]
    fold_events: Vec<FoldEvent>,
}

impl StoredHealth {
    /// Reads a saved row. Only a row with a field that does not fit goes through a tree. A row
    /// that is not an object reads as empty.
    ///
    /// # Errors
    /// The text is not JSON.
    pub fn read(json: &str) -> serde_json::Result<Self> {
        #[derive(Deserialize)]
        struct Row(#[serde(with = "Whole")] StoredHealth);

        if json.starts_with('{')
            && let Ok(Row(whole)) = serde_json::from_str(json)
        {
            return Ok(whole);
        }
        foreign::read(json)
    }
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

fn known_rows<'de, D: Deserializer<'de>>(rows: D) -> Result<Option<Vec<HealthRoot>>, D::Error> {
    fitting_rows(rows).map(Some)
}

fn whole_roots<'de, D: Deserializer<'de>>(rows: D) -> Result<Option<Vec<HealthRoot>>, D::Error> {
    Vec::deserialize(rows).map(Some)
}

/// Vis 1.10 and older wrote `created-at` and `cost-usd`.
#[derive(Deserialize)]
struct SavedSummary {
    #[serde(alias = "created-at")]
    created_at: u64,
    provider: String,
    model: String,
    tokens: SideCallTokens,
    #[serde(alias = "cost-usd")]
    cost_usd: Option<f64>,
}

impl From<SavedSummary> for SideCall {
    fn from(saved: SavedSummary) -> Self {
        Self {
            created_at: saved.created_at,
            provider: saved.provider,
            model: saved.model,
            tokens: saved.tokens,
            cost_usd: saved.cost_usd,
        }
    }
}

fn summaries<'de, D: Deserializer<'de>>(rows: D) -> Result<Vec<SideCall>, D::Error> {
    let rows: Vec<SavedSummary> = fitting_rows(rows)?;
    Ok(rows.into_iter().map(SideCall::from).collect())
}

fn whole_summaries<'de, D: Deserializer<'de>>(rows: D) -> Result<Vec<SideCall>, D::Error> {
    let rows = Vec::<SavedSummary>::deserialize(rows)?;
    Ok(rows.into_iter().map(SideCall::from).collect())
}

impl CacheWarm {
    /// The call as an answer has it. `None` for an older row without its time or its model.
    #[must_use]
    pub fn side_call(self) -> Option<SideCall> {
        Some(SideCall {
            created_at: self.created_at?.try_into().ok()?,
            provider: self.provider?,
            model: self.model?,
            tokens: SideCallTokens {
                cached: self.tokens.cached,
                cache_created: self.tokens.cache_created,
                reasoning: self.tokens.reasoning,
                ..SideCallTokens::new(
                    self.tokens.input.unwrap_or_default(),
                    self.tokens.output.unwrap_or_default(),
                )
            },
            cost_usd: self.cost_usd,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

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

    /// Databases have both texts. The keys of the wire type are the keys of the new one.
    #[test]
    fn an_emergency_summary_reads_in_its_old_and_its_new_text() {
        let stored = r#"{"emergency_summaries":[
            {"cost-usd":0.0015,"created-at":7,"model":"m","provider":"p","tokens":{"input":400,"output":20}},
            {"cost_usd":0.0015,"created_at":7,"model":"m","provider":"p","tokens":{"input":400,"output":20}}]}"#;
        let health: StoredHealth = serde_json::from_str(stored).unwrap();
        let summary = SideCall {
            created_at: 7,
            provider: "p".into(),
            model: "m".into(),
            tokens: SideCallTokens::new(400, 20),
            cost_usd: Some(0.0015),
        };
        assert_eq!(health.emergency_summaries, [summary.clone(), summary]);
        let written = serde_json::to_value(&health).unwrap();
        let stored: serde_json::Value = serde_json::from_str(stored).unwrap();
        assert_eq!(
            written["emergency_summaries"][0],
            stored["emergency_summaries"][1]
        );
    }

    #[test]
    fn a_field_of_another_shape_does_not_hide_the_others() {
        let health: StoredHealth = serde_json::from_value(json!({
            "budget_tokens":"many", "model_input_limit":100, "breakdown":[{"label":"a"},{"label":"b","tokens":2}],
            "roots":[{"root":"/work"}], "prompt_cache":[], "cache-warms":{"cost-usd":1},
            "budget_state":"within-budget", "roots-digest":"d",
        }))
        .unwrap();
        let expected = StoredHealth {
            model_input_limit: Some(100),
            breakdown: vec![HealthPart::new("b".into(), 2)],
            roots: Some(Vec::new()),
            roots_digest: Some("d".into()),
            ..StoredHealth::default()
        };
        assert_eq!(health, expected);
        assert_eq!(
            serde_json::to_value(expected).unwrap(),
            json!({"model_input_limit":100,"breakdown":[{"label":"b","tokens":2}],"roots":[],"roots-digest":"d"})
        );
    }

    /// The gateway reads this text for each step. Through a tree this row takes 109 requests.
    #[test]
    fn a_saved_health_is_read_without_a_tree() {
        let parts = r#"{"label":"tools","tokens":9000},"#.repeat(6);
        let stored = format!(
            r#"{{"breakdown":[{}],"token_count_source":"byte-estimate","budget_tokens":200000,
            "model_input_limit":1000000,"prompt_cache":{{"provider_id":"p","model":"m",
            "is_fresh":true,"latest_age_ms":5,"fresh_for_ms":300000,"window_size":10,
            "sample_count":7}},"roots-digest":"abc"}}"#,
            parts.trim_end_matches(',')
        );
        let (health, used) = vis_testkit::heap::used(|| StoredHealth::read(&stored));
        let health = health.unwrap();
        assert_eq!(health.breakdown.len(), 6);
        assert!(health.prompt_cache.is_some());
        assert!(used.requests <= 20, "{used:?}");
        assert_eq!(health, serde_json::from_str(&stored).unwrap());
    }

    #[test]
    fn a_saved_health_of_another_shape_reads_as_before() {
        for (row, breakdown, roots) in [
            (r#"[]"#, 0, None),
            (r#"7"#, 0, None),
            (
                r#" {"breakdown":[{"label":"a"},{"label":"b","tokens":2}],"roots":null}"#,
                1,
                Some(0),
            ),
            (
                r#"{"budget_tokens":"many","roots":[{"root":"/work"},{"path":"/work"}]}"#,
                0,
                Some(1),
            ),
        ] {
            let health = StoredHealth::read(row).unwrap();
            assert_eq!(health.breakdown.len(), breakdown, "{row}");
            assert_eq!(health.roots.map(|roots| roots.len()), roots, "{row}");
        }
        assert!(StoredHealth::read(r#"{"budget_tokens":1"#).is_err());
        assert!(StoredHealth::read(r#"{"budget_tokens":1} x"#).is_err());
    }

    #[test]
    fn a_warm_without_its_time_or_model_is_not_in_an_answer() {
        let old: CacheWarm = serde_json::from_str(r#"{"cost-usd":0.01}"#).unwrap();
        assert_eq!(old.side_call(), None);
        let warm: CacheWarm =
            serde_json::from_value(json!({"created-at":2,"provider":"p","model":"m",
            "tokens":{"input":2,"output":1,"cached":1},"cost-usd":0.5}))
            .unwrap();
        assert_eq!(
            serde_json::to_value(warm.side_call()).unwrap(),
            json!({"created_at":2,"provider":"p","model":"m","cost_usd":0.5,
                "tokens":{"input":2,"output":1,"cached":1}})
        );
    }
}
