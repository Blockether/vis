//! `session_order` decides how `GET /v1/sessions` sorts and pages.

use serde_json::Value;
use std::{
    collections::BTreeMap,
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicU64, Ordering::Relaxed},
    },
};
use vis_config::MemoryConfigFiles;
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request,
    ports::Readiness,
    services::{Configuration, Events, Services},
    store::{
        ArchiveFilter, Project, SessionFacts, SessionLookup, SessionRecord, Space, Store,
        StoreFuture,
    },
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};

const OLD: &str = "00000000-0000-4000-8000-000000000051";
const MID: &str = "00000000-0000-4000-8000-000000000052";
const NEW: &str = "00000000-0000-4000-8000-000000000053";

/// A session made at `created`, with its newest turn at `active`.
fn row(id: &str, title: &str, created: i64, active: i64) -> SessionFacts {
    SessionFacts {
        session: SessionRecord {
            id: id.into(),
            kind: "vis".into(),
            channel: "desktop".into(),
            runtime_id: "test-runtime".into(),
            external_id: None,
            title: Some(title.into()),
            goal: None,
            model: None,
            version: 0,
            created_at: created,
            owner_id: None,
            project_id: None,
            project_position: 0,
            space_ids: Vec::new(),
            favorite_rank: None,
            archived_at: None,
            origin: None,
            imported_from: None,
            provider: None,
            project_name: None,
            model_pref: None,
            forked_from: None,
        },
        root: None,
        last_activity_ms: active,
        answer_count: 1,
        turn_count: 1,
        is_claimed: false,
        was_failed: false,
        was_interrupted: false,
        project_epoch: 0,
        team: vis_contract::agents::TeamCounts::default(),
    }
}

struct Host;

impl Store for Host {
    fn session_list(&self, _: SessionLookup) -> StoreFuture<'_, Vec<SessionFacts>> {
        // The oldest session got the newest message: recency moves it to the top.
        Box::pin(async {
            Ok(vec![
                row(OLD, "beta", 1, 900),
                row(MID, "Alpha", 2, 200),
                row(NEW, "gamma", 3, 300),
            ])
        })
    }
    fn project_list(&self, _: Option<String>, _: ArchiveFilter) -> StoreFuture<'_, Vec<Project>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn space_list(&self, _: Option<String>, _: ArchiveFilter) -> StoreFuture<'_, Vec<Space>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn session_read_marks(&self, _: String) -> StoreFuture<'_, BTreeMap<String, i64>> {
        Box::pin(async { Ok(BTreeMap::new()) })
    }
}

fn get(order: Option<&'static str>, path: &str) -> Value {
    // The machine keeps this setting in a file. The store has only session settings.
    let files = MemoryConfigFiles::default();
    if let Some(order) = order {
        let state = format!("toggles: {{session_order: {order}}}\n");
        files
            .values
            .lock()
            .text
            .insert("/.vis/state.yml".into(), state);
    }
    call(
        Services {
            store: Arc::new(Host),
            configuration: Configuration {
                files: Arc::new(files),
                ..Configuration::default()
            },
            ..Services::default()
        },
        path,
    )
}

fn call(services: Services, path: &str) -> Value {
    let g = Gateway::with_services(
        Config {
            token: "test-token".into(),
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        services,
    );
    let mut req = Request::new("GET", path);
    req.headers.insert(Header::Protocol, "26");
    let res = ready(g.handle(req));
    let Body::Bytes(bytes) = &res.body else {
        panic!("expected JSON bytes")
    };
    let value: Value = serde_json::from_slice(bytes).unwrap();
    assert_eq!(res.status, 200, "{value}");
    value
}

fn ids(page: &Value) -> Vec<&str> {
    page["sessions"]
        .as_array()
        .unwrap()
        .iter()
        .map(|s| s["id"].as_str().unwrap())
        .collect()
}

#[test]
fn recent_is_the_default_and_puts_the_newest_message_first() {
    let page = get(None, "/v1/sessions");
    assert_eq!(ids(&page), [OLD, NEW, MID]);
    assert_eq!(page["order"], "recent");
}

// User report: on the phone a row moved between leaving a session and the tap, and the tap
// opened the wrong session. Created order keeps a row in place when its session gets a message.
#[test]
fn created_order_ignores_new_messages() {
    assert_eq!(ids(&get(Some("created"), "/v1/sessions")), [NEW, MID, OLD]);
    let search = get(Some("created"), "/v1/sessions/actions/search?q=");
    assert_eq!(ids(&search), [NEW, MID, OLD]);
    assert_eq!(search["order"], "created");
}

#[test]
fn name_order_sorts_titles_without_case_and_pages_by_name() {
    assert_eq!(ids(&get(Some("name"), "/v1/sessions")), [MID, OLD, NEW]);
    let first = get(Some("name"), "/v1/sessions?limit=1");
    assert_eq!(ids(&first), [MID]);
    let cursor = first["next_cursor"].as_str().unwrap();
    let rest = get(
        Some("name"),
        &format!("/v1/sessions?limit=1&after={cursor}"),
    );
    assert_eq!(ids(&rest), [OLD]);
}

/// Turns that start and end on other threads while the list is made.
#[derive(Default)]
struct Busy {
    hub: vis_events::Hub,
    calls: AtomicU64,
}

impl Events for Busy {
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }
    fn working(&self, _: &str) -> bool {
        self.calls
            .fetch_add(1, Relaxed)
            .wrapping_mul(0x9e37_79b9_7f4a_7c15)
            >> 63
            == 0
    }
}

struct Many;

impl Store for Many {
    fn session_list(&self, _: SessionLookup) -> StoreFuture<'_, Vec<SessionFacts>> {
        let rows = (0..200)
            .map(|n| {
                row(
                    &format!("00000000-0000-4000-8000-{n:012}"),
                    "",
                    n,
                    n * 7 % 200,
                )
            })
            .collect();
        Box::pin(async { Ok(rows) })
    }
    fn project_list(&self, _: Option<String>, _: ArchiveFilter) -> StoreFuture<'_, Vec<Project>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn space_list(&self, _: Option<String>, _: ArchiveFilter) -> StoreFuture<'_, Vec<Space>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn session_read_marks(&self, _: String) -> StoreFuture<'_, BTreeMap<String, i64>> {
        Box::pin(async { Ok(BTreeMap::new()) })
    }
}

// A sort that reads the state again for each comparison sees no order. It stopped the gateway.
#[test]
fn a_turn_that_starts_during_the_sort_does_not_stop_the_gateway() {
    let page = call(
        Services {
            store: Arc::new(Many),
            events: Arc::new(Busy::default()),
            ..Services::default()
        },
        "/v1/sessions?limit=200",
    );
    assert_eq!(ids(&page).len(), 200);
}

/// The turn of the session `MID` ends after the first look at it.
#[derive(Default)]
struct Ends {
    hub: vis_events::Hub,
    is_seen: AtomicBool,
}

impl Events for Ends {
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }
    fn working(&self, id: &str) -> bool {
        id == MID && !self.is_seen.swap(true, Relaxed)
    }
}

// The cursor must name the place that the row had in the page. The place after the end of the
// turn is below sessions that the page did not show, so the next page skipped them.
#[test]
fn a_turn_that_ends_during_the_list_hides_no_session() {
    let events = Arc::new(Ends::default());
    let page = |path: &str| {
        call(
            Services {
                store: Arc::new(Host),
                events: events.clone(),
                ..Services::default()
            },
            path,
        )
    };
    let first = page("/v1/sessions?limit=1");
    assert_eq!(ids(&first), [MID]);
    let cursor = first["next_cursor"].as_str().unwrap();
    let rest = page(&format!("/v1/sessions?after={cursor}"));
    assert_eq!(ids(&rest), [OLD, NEW, MID]);
}
