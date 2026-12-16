use super::*;
use std::fmt::Write as _;

const COUNTERS: &[(&str, &str)] = &[
    ("turns_total", "turns_total"),
    ("turns_failed", "turns_failed_total"),
    ("cost_total", "turn_cost_usd_total"),
    ("duration_ms_total", "turn_duration_ms_total"),
    ("gc_count_total", "gc_count_total"),
    ("gc_time_ms_total", "gc_time_ms_total"),
    (
        "gateway_client_registrations_total",
        "gateway_client_registrations_total",
    ),
    (
        "gateway_client_releases_total",
        "gateway_client_releases_total",
    ),
    (
        "gateway_client_replacements_total",
        "gateway_client_replacements_total",
    ),
    (
        "gateway_client_leases_reaped_total",
        "gateway_client_leases_reaped_total",
    ),
];
const GAUGES: &[&str] = &[
    "sessions_tracked",
    "turns_running",
    "turns_executing",
    "turns_waiting",
    "turns_queued",
    "turn_concurrency_limit",
    "replay_events_retained",
    "env_cache_size",
    "env_memory_pressure",
    "extension_scopes",
    "extension_workers",
    "extension_processes",
    "heap_used_bytes",
    "process_rss_bytes",
    "heap_committed_bytes",
    "heap_max_bytes",
    "thread_count",
    "gateway_client_leases",
    "gateway_sse_clients",
];

pub(super) fn get<'a>(
    g: &'a Gateway,
    req: &'a Request,
    _: Params<'a>,
) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let mut data = g.services().events.metrics();
        data.entry("turn_concurrency_limit")
            .or_insert_with(|| json!(crate::turns::DEFAULT_CONCURRENCY_LIMIT));
        for (key, _) in COUNTERS {
            data.entry(*key).or_insert(json!(0));
        }
        for key in GAUGES {
            data.entry(*key).or_insert(json!(0));
        }
        for key in ["tokens_input", "tokens_output"] {
            data.entry(key).or_insert(json!(0));
        }
        for (key, count) in g.services().sessions.gauges() {
            data.insert(key.into(), json!(count));
        }
        let leases = g.leases.borrow();
        let (sse, turns) = g.services().events.hub().activity_counts();
        for (key, count) in [
            ("gateway_sse_clients", sse as u64),
            ("turns_running", turns as u64),
            ("gateway_client_leases", leases.len() as u64),
            ("gateway_client_registrations_total", leases.registrations),
            ("gateway_client_releases_total", leases.releases),
            ("gateway_client_replacements_total", leases.replacements),
            ("gateway_client_leases_reaped_total", leases.reaped),
            ("gateway_client_dead_reaped_total", leases.dead_reaped),
            ("gateway_client_duplicates_reaped_total", 0),
        ] {
            data.insert(key.into(), json!(count));
        }
        data.entry("env_memory_pressure").and_modify(|v| {
            if v == &json!(0) {
                *v = json!(false);
            }
        });
        data.entry("per_session").or_insert(json!({}));
        data.entry("auth_refresh").or_insert(json!({"breaker_open":[],"max_per_window":6,"refreshes_in_window":{},"window_ms":60000}));
        if req
            .headers
            .get("accept")
            .is_some_and(|s| s.contains("application/json"))
        {
            return Ok(Response::json(200, &Value::Object(data)));
        }
        let mut text = String::from("# TYPE vis_turn_tokens_total counter\n");
        for (k, side) in [("tokens_input", "input"), ("tokens_output", "output")] {
            let _ = writeln!(
                text,
                "vis_turn_tokens_total{{kind=\"{side}\"}} {}",
                datum(data.get(k).unwrap_or(&Value::Null))
            );
        }
        for ((key, name), kind) in COUNTERS
            .iter()
            .copied()
            .map(|series| (series, "counter"))
            .chain(GAUGES.iter().copied().map(|name| ((name, name), "gauge")))
        {
            let _ = writeln!(
                text,
                "# TYPE vis_{name} {kind}\nvis_{name} {}",
                datum(data.get(key).unwrap_or(&Value::Null))
            );
        }
        Ok(Response::bytes(
            200,
            "text/plain; version=0.0.4",
            text.into_bytes(),
        ))
    })
}

fn datum(value: &Value) -> String {
    match value {
        Value::Bool(flag) => u8::from(*flag).to_string(),
        Value::Number(number) => number.to_string(),
        Value::Null | Value::String(_) | Value::Object(_) | Value::Array(_) => "0".into(),
    }
}
