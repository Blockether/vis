use crate::prelude::*;
pub use vis_contract::usage::{ExtensionUsage, SubagentUsage, UsageTotals};
use vis_contract::{
    calls::CacheWarm,
    usage::{
        BudgetState, HealthPart, HealthRoot, RequestHealth, RootGuidance, StoredHealth, percent,
    },
};

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnStats {
    pub turn_count: i64,
    pub answer_count: i64,
    pub is_latest_turn_interrupted: bool,
    pub is_latest_turn_failed: bool,
    pub latest_turn_at: Option<i64>,
}

/// The last model call of a session that the provider measured.
#[derive(Debug)]
pub struct Measurement {
    pub input_tokens: u64,
    pub call: u64,
    pub turn: u64,
    pub iteration: u64,
    pub measured_at: u64,
    pub is_stale: bool,
    pub saved: StoredHealth,
}

impl Measurement {
    /// The measured input against the budget that the step had.
    pub fn health(self) -> RequestHealth {
        let Self {
            input_tokens: input,
            saved,
            ..
        } = self;
        let some = |budget: &u64| *budget > 0;
        let budget = saved.budget_tokens.filter(some);
        let is_ready =
            |root: &&HealthRoot| matches!(root.guidance, Some(RootGuidance::Available { .. }));
        let count = |roots: usize| u64::try_from(roots).unwrap_or(u64::MAX);
        let ready = |roots: &Vec<HealthRoot>| count(roots.iter().filter(is_ready).count());
        let warms = saved.cache_warms.into_iter();
        RequestHealth {
            before_fold_input_tokens: saved.before_fold_input_tokens,
            budget_tokens: saved.budget_tokens,
            reminder_tokens: saved.reminder_tokens,
            model_input_limit: saved.model_input_limit,
            budget_used_percent: budget.and_then(|budget| percent(input, budget)),
            budget_used_ratio: budget.map(|budget| ratio(input, budget)),
            budget_remaining_tokens: budget
                .filter(|budget| input < *budget)
                .map(|budget| budget.abs_diff(input)),
            budget_overage_tokens: budget
                .filter(|budget| input >= *budget)
                .map(|budget| input.abs_diff(budget)),
            counted_projection: saved.counted_projection,
            token_count_source: saved.token_count_source,
            token_count_model: saved.token_count_model,
            breakdown: given(split_reported(saved.breakdown, input)),
            root_count: saved.roots.as_ref().map(|roots| count(roots.len())),
            estimated_root_count: saved.roots.as_ref().map(ready),
            roots: saved.roots,
            emergency_summaries: given(saved.emergency_summaries),
            cache_warms: given(warms.filter_map(CacheWarm::side_call).collect()),
            fold_events: given(saved.fold_events),
            ..RequestHealth::new(
                input,
                self.call,
                self.turn,
                self.iteration,
                self.measured_at,
                self.is_stale,
                budget_state(
                    input,
                    budget,
                    saved.model_input_limit,
                    saved.reminder_tokens,
                ),
            )
        }
    }
}

/// The used part of a budget, 1 when it is all used.
#[expect(
    clippy::as_conversions,
    clippy::cast_precision_loss,
    reason = "a count of tokens is far below 2^53"
)]
fn ratio(input: u64, budget: u64) -> f64 {
    (input as f64 / budget as f64).min(1.0)
}

fn given<T>(rows: Vec<T>) -> Option<Vec<T>> {
    Some(rows).filter(|rows| !rows.is_empty())
}

fn budget_state(
    input: u64,
    budget: Option<u64>,
    limit: Option<u64>,
    reminder: Option<u64>,
) -> BudgetState {
    let at = |mark: Option<u64>| mark.is_some_and(|mark| input >= mark);
    if budget.is_none() {
        BudgetState::BudgetUnreported
    } else if at(limit) {
        BudgetState::InputLimit
    } else if at(budget) {
        BudgetState::OverBudget
    } else if at(reminder) {
        BudgetState::FoldReminder
    } else {
        BudgetState::WithinBudget
    }
}

/// Scale the local breakdown so its rows add up to the reported input. Each
/// row ends at the rounded-down share of the running total, so rows keep their
/// shares and the last one ends at the input. Without a total the rows stay.
fn split_reported(mut rows: Vec<HealthPart>, input: u64) -> Vec<HealthPart> {
    let total: u128 = rows.iter().map(|row| u128::from(row.tokens)).sum();
    if input == 0 || total == 0 {
        return rows;
    }
    let (mut seen, mut given) = (0_u128, 0_u64);
    for row in &mut rows {
        seen = seen.saturating_add(u128::from(row.tokens));
        let upto = seen.saturating_mul(u128::from(input)).checked_div(total);
        let upto = u64::try_from(upto.unwrap_or_default()).unwrap_or(u64::MAX);
        row.tokens = upto.saturating_sub(given);
        given = upto;
    }
    rows
}

/// Add how much of the input came from a provider cache.
pub fn with_shares(totals: UsageTotals) -> UsageTotals {
    let share = |part: i64, all: i64| {
        let all = u64::try_from(all).ok()?;
        percent(part.max(0).unsigned_abs(), all).map(|share| share.min(100))
    };
    UsageTotals {
        cache_read_share_percent: share(totals.input_cache_read_tokens, totals.input_tokens),
        reusable_prefix_coverage_percent: share(
            totals.prompt_cache_reused_tokens,
            totals.prompt_cache_reusable_tokens,
        ),
        reusable_prefix_estimated: totals.prompt_cache_estimated_sample_count > 0,
        ..totals
    }
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct RequestUsage {
    pub position: i64,
    pub input_tokens: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PreviousRequestUsage {
    pub last_request_tokens: i64,
    pub last_request_turn_id: String,
    pub last_request_turn_position: i64,
    pub last_request_iteration: i64,
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    /// The clients read the same cases.
    const CASES: &str = include_str!("../../../../contract/fixtures/session-health.json");

    fn measured(input_tokens: u64, saved: Value) -> RequestHealth {
        let measurement = Measurement {
            input_tokens,
            call: 1,
            turn: 1,
            iteration: 1,
            measured_at: 1,
            is_stale: false,
            saved: serde_json::from_value(saved).unwrap(),
        };
        measurement.health()
    }

    #[test]
    fn a_saved_health_gives_the_numbers_of_each_client_case() {
        // The position and the freshness of a call come from the database.
        const FROM_ROWS: [&str; 3] = ["call", "stale", "projected_input_tokens"];
        let fixture: Value = serde_json::from_str(CASES).unwrap();
        for case in fixture["cases"].as_array().unwrap() {
            let saved = &case["recorded_health"];
            let Some(input) = saved["last_request_tokens"].as_u64() else {
                continue;
            };
            let health = json!(measured(input, saved.clone()));
            for (key, shown) in case["health"].as_object().unwrap() {
                // Clients show an empty list as no list.
                let is_same =
                    health[key] == *shown || (health[key].is_null() && *shown == json!([]));
                let is_ours = !FROM_ROWS.contains(&key.as_str());
                assert!(
                    is_same || !is_ours,
                    "{} {key}: {}",
                    case["name"],
                    health[key]
                );
            }
        }
    }

    #[test]
    fn the_rows_split_the_reported_input_by_their_local_shares() {
        let health = measured(
            100,
            json!({"budget_tokens":1000,"breakdown":[{"label":"System","tokens":10},
                {"label":"Messages","tokens":20},{"label":"Tools","tokens":30}]}),
        );
        let split = health.breakdown.unwrap().into_iter().map(|row| row.tokens);
        assert_eq!(split.collect::<Vec<_>>(), [16, 34, 50]);
    }

    #[test]
    fn the_budget_state_follows_the_measured_input() {
        let limits = json!({"budget_tokens":100,"reminder_tokens":75,"model_input_limit":200});
        for (input, state) in [
            (74, BudgetState::WithinBudget),
            (75, BudgetState::FoldReminder),
            (100, BudgetState::OverBudget),
            (200, BudgetState::InputLimit),
        ] {
            assert_eq!(measured(input, limits.clone()).budget_state, state);
        }
        let over = measured(150, limits);
        assert_eq!(
            (over.budget_used_percent, over.budget_used_ratio),
            (Some(150), Some(1.0))
        );
        assert_eq!(
            (over.budget_overage_tokens, over.budget_remaining_tokens),
            (Some(50), None)
        );
        let unknown = measured(150, json!({"budget_tokens":0,"model_input_limit":100}));
        assert_eq!(unknown.budget_state, BudgetState::BudgetUnreported);
        assert_eq!(unknown.budget_used_percent, None);
    }
}
