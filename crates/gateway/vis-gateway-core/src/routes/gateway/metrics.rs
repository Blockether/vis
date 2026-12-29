use super::*;
use crate::Header;
use std::fmt::Write as _;
use vis_contract::gateway::GatewayMetrics;

/// A series of the text form: its name, its kind and its value.
type Series = (&'static str, &'static str, fn(&GatewayMetrics) -> f64);

const SERIES: &[Series] = &[
    ("turns_total", "counter", |m| float(m.turns_total)),
    ("turns_failed_total", "counter", |m| float(m.turns_failed)),
    ("turn_cost_usd_total", "counter", |m| m.cost_total),
    ("turn_duration_ms_total", "counter", |m| {
        float(m.duration_ms_total)
    }),
    ("gateway_client_registrations_total", "counter", |m| {
        float(m.gateway_client_registrations_total)
    }),
    ("gateway_client_releases_total", "counter", |m| {
        float(m.gateway_client_releases_total)
    }),
    ("gateway_client_replacements_total", "counter", |m| {
        float(m.gateway_client_replacements_total)
    }),
    ("gateway_client_leases_reaped_total", "counter", |m| {
        float(m.gateway_client_leases_reaped_total)
    }),
    ("sessions_tracked", "gauge", |m| float(m.sessions_tracked)),
    ("turns_running", "gauge", |m| float(m.turns_running)),
    ("turns_executing", "gauge", |m| float(m.turns_executing)),
    ("turns_waiting", "gauge", |m| float(m.turns_waiting)),
    ("turns_queued", "gauge", |m| float(m.turns_queued)),
    ("turn_concurrency_limit", "gauge", |m| {
        float(m.turn_concurrency_limit)
    }),
    ("replay_events_retained", "gauge", |m| {
        float(m.replay_events_retained)
    }),
    ("env_cache_size", "gauge", |m| float(m.env_cache_size)),
    ("extension_scopes", "gauge", |m| float(m.extension_scopes)),
    ("extension_workers", "gauge", |m| float(m.extension_workers)),
    ("extension_processes", "gauge", |m| {
        float(m.extension_processes)
    }),
    ("gateway_client_leases", "gauge", |m| {
        float(m.gateway_client_leases)
    }),
    ("gateway_sse_clients", "gauge", |m| {
        float(m.gateway_sse_clients)
    }),
];

fn read(g: &Gateway) -> GatewayMetrics {
    let size = |n: usize| u64::try_from(n).unwrap_or(u64::MAX);
    let extensions = g.services().sessions.extension_counts();
    let (streams, running) = g.services().events.hub().activity_counts();
    let leases = g.leases.lock();
    GatewayMetrics {
        turns_running: size(running),
        env_cache_size: size(extensions.kept_guests),
        extension_scopes: size(extensions.scopes),
        extension_workers: size(extensions.workers),
        extension_processes: size(extensions.processes),
        gateway_client_leases: size(leases.len()),
        gateway_sse_clients: size(streams),
        gateway_client_registrations_total: leases.registrations,
        gateway_client_releases_total: leases.releases,
        gateway_client_replacements_total: leases.replacements,
        gateway_client_leases_reaped_total: leases.reaped,
        gateway_client_dead_reaped_total: leases.dead_reaped,
        ..g.services().events.metrics()
    }
}

pub(super) fn get<'a>(
    g: &'a Gateway,
    req: &'a Request,
    _: Params<'a>,
) -> BoxFuture<'a, Result<Response, ApiError>> {
    Box::pin(async move {
        let metrics = read(g);
        let accepts = req.headers.get(Header::Accept);
        if accepts.is_some_and(|kinds| kinds.contains("application/json")) {
            return answer(200, metrics);
        }
        let mut text = format!(
            "# TYPE vis_turn_tokens_total counter\nvis_turn_tokens_total{{kind=\"input\"}} {}\nvis_turn_tokens_total{{kind=\"output\"}} {}\n",
            metrics.tokens_input, metrics.tokens_output,
        );
        for (name, kind, value) in SERIES {
            let _ = writeln!(
                text,
                "# TYPE vis_{name} {kind}\nvis_{name} {}",
                value(&metrics)
            );
        }
        Ok(Response::bytes(
            200,
            "text/plain; version=0.0.4",
            text.into_bytes(),
        ))
    })
}

#[expect(
    clippy::cast_precision_loss,
    clippy::as_conversions,
    reason = "a count stays far below 2^53"
)]
const fn float(count: u64) -> f64 {
    count as f64
}
