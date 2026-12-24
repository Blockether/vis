//! The usage of a session with its shares. The engine owns the request health in it.

use super::super::common::*;
use crate::{ApiError, Gateway, Params, Request, Response, services::ApiFuture};
use serde::Deserialize;
use serde_json::{Value, json};
use vis_contract::open::or_default;

pub(super) fn usage<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        answer(200, session_usage(g, &id).await?)
    })
}

pub(crate) async fn session_usage(g: &Gateway, id: &str) -> Result<Value, ApiError> {
    let store = &g.services().store;
    let usage = store.session_usage(id.to_ascii_lowercase()).await?;
    Ok(json!({"usage":usage.map(usage_metrics)}))
}

/// The totals that give the cache shares.
#[derive(Default, Deserialize)]
#[serde(default)]
struct CacheTotals {
    input_tokens: f64,
    input_cache_read_tokens: f64,
    prompt_cache_reusable_tokens: f64,
    prompt_cache_reused_tokens: f64,
    prompt_cache_estimated_sample_count: f64,
}

pub(in crate::routes) fn usage_metrics(mut usage: Value) -> Value {
    let totals = CacheTotals::deserialize(&usage).unwrap_or_default();
    let Some(fields) = usage.as_object_mut() else {
        return usage;
    };
    let is_estimated = totals.prompt_cache_estimated_sample_count > 0.0;
    fields.insert("reusable_prefix_estimated".into(), json!(is_estimated));
    let percent = |part: f64, all: f64| ((100.0 * part / all).round() as i64).min(100);
    if totals.input_tokens > 0.0 {
        let share = percent(totals.input_cache_read_tokens, totals.input_tokens);
        fields.insert("cache_read_share_percent".into(), json!(share));
    }
    let ready = totals.prompt_cache_reusable_tokens;
    if ready > 0.0 {
        let share = percent(totals.prompt_cache_reused_tokens, ready);
        fields.insert("reusable_prefix_coverage_percent".into(), json!(share));
    }
    if let Some(health) = fields.get_mut("health") {
        health_metrics(health);
    }
    usage
}

/// The facts of a request health that give its metrics.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Health {
    #[serde(deserialize_with = "or_default")]
    last_request_tokens: u64,
    #[serde(deserialize_with = "or_default")]
    breakdown: Vec<Share>,
    #[serde(deserialize_with = "or_default")]
    roots: Option<Vec<Root>>,
}

/// A row of the local breakdown.
#[derive(Deserialize)]
struct Share {
    #[serde(default, deserialize_with = "or_default")]
    tokens: u64,
}

#[derive(Deserialize)]
struct Root {
    #[serde(default, deserialize_with = "or_default")]
    guidance: Guidance,
}

#[derive(Default, Deserialize)]
struct Guidance {
    status: GuidanceStatus,
}

#[derive(Default, Deserialize, PartialEq)]
#[serde(rename_all = "lowercase")]
enum GuidanceStatus {
    Available,
    #[default]
    #[serde(other)]
    Other,
}

/// Scale the local breakdown so its rows add up to the reported input. Each
/// row ends at the rounded-down share of the running total, so rows keep their
/// shares and the last one ends at the input. `None` when there is nothing to scale.
fn split_reported(rows: &[Share], input: u64) -> Option<Vec<u64>> {
    let total: u128 = rows.iter().map(|row| u128::from(row.tokens)).sum();
    if input == 0 || total == 0 {
        return None;
    }
    let (mut seen, mut given) = (0_u128, 0_u64);
    let split = rows.iter().map(|row| {
        seen = seen.saturating_add(u128::from(row.tokens));
        let upto = seen.saturating_mul(u128::from(input)) / total;
        let upto = u64::try_from(upto).unwrap_or(u64::MAX);
        let part = upto.saturating_sub(given);
        given = upto;
        part
    });
    Some(split.collect())
}

fn health_metrics(value: &mut Value) {
    let health = Health::deserialize(&*value).unwrap_or_default();
    crate::store::context::budget_metrics(value, health.last_request_tokens);
    let Some(fields) = value.as_object_mut() else {
        return;
    };
    // The cache status belongs to turn utilization, not to request health.
    for key in [
        "prompt_cache",
        "estimated_input_tokens",
        "estimate_difference_tokens",
        "estimate_difference_percent",
    ] {
        fields.remove(key);
    }
    let rows = fields.get_mut("breakdown").and_then(Value::as_array_mut);
    if let Some(rows) = rows
        && let Some(split) = split_reported(&health.breakdown, health.last_request_tokens)
    {
        for (row, tokens) in rows.iter_mut().zip(split) {
            if let Some(row) = row.as_object_mut() {
                row.insert("tokens".into(), json!(tokens));
            }
        }
    }
    if let Some(roots) = health.roots {
        let is_ready = |root: &&Root| root.guidance.status == GuidanceStatus::Available;
        let ready = roots.iter().filter(is_ready).count();
        fields.insert("root_count".into(), json!(roots.len()));
        fields.insert("estimated_root_count".into(), json!(ready));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn usage_health_has_roots_and_no_cache_status() {
        let usage = usage_metrics(json!({"health":{
            "last_request_tokens":30,"budget_tokens":100,"reminder_tokens":75,
            "model_input_limit":200,"prompt_cache":{"kind":"provider-prompt-cache"},
            "roots":[{"path":"/a","guidance":{"status":"missing"}},
                     {"path":"/b","guidance":{"status":"available","tokens":3}}]}}));
        let health = &usage["health"];
        assert!(health.get("prompt_cache").is_none());
        assert_eq!(health["root_count"], 2);
        assert_eq!(health["estimated_root_count"], 1);
    }

    #[test]
    fn logical_breakdown_matches_the_reported_shares_seen_by_clients() {
        let fixture: Value = serde_json::from_str(include_str!(
            "../../../../../../contract/fixtures/session-health.json"
        ))
        .unwrap();
        let case = fixture["cases"]
            .as_array()
            .unwrap()
            .iter()
            .find(|row| row["name"] == "logical message sources")
            .unwrap();
        let usage = usage_metrics(json!({"health": case["recorded_health"]}));
        assert_eq!(usage["health"]["breakdown"], case["health"]["breakdown"]);
    }

    #[test]
    fn usage_health_splits_the_reported_input_by_the_local_shares() {
        let usage = usage_metrics(json!({"health":{
            "last_request_tokens":100,"budget_tokens":1000,
            "estimated_input_tokens":60,"estimate_difference_tokens":-40,
            "breakdown":[{"label":"System","tokens":10},{"label":"Messages","tokens":20},
                         {"label":"Tools","tokens":30}]}}));
        let health = &usage["health"];
        let split: Vec<_> = health["breakdown"]
            .as_array()
            .unwrap()
            .iter()
            .map(|row| row["tokens"].as_u64().unwrap())
            .collect();
        assert_eq!(split, [16, 34, 50]);
        assert!(health.get("estimated_input_tokens").is_none());
        assert!(health.get("estimate_difference_tokens").is_none());
    }
}
