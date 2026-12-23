//! `session_order` decides how `GET /v1/sessions` sorts and pages.

use serde_json::{Value, json};
use std::{collections::BTreeMap, sync::Arc};
use vis_gateway_core::{
    Body, Config, Gateway, Ports, Request,
    ports::Readiness,
    services::Services,
    store::{
        Archive, Project, Session, SessionFacts, SessionLookup, SettingOwner, Settings, Space,
        Store, StoreFuture,
    },
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};

const OLD: &str = "00000000-0000-4000-8000-000000000051";
const MID: &str = "00000000-0000-4000-8000-000000000052";
const NEW: &str = "00000000-0000-4000-8000-000000000053";

/// A session made at `created`, with its newest turn at `active`.
fn row(id: &str, title: &str, created: i64, active: i64) -> SessionFacts {
    SessionFacts {
        session: Session {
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
        team: vis_contract::agents::TeamCounts::default(),
    }
}

struct Host(Option<&'static str>);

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
    fn project_list(&self, _: Option<String>, _: Archive) -> StoreFuture<'_, Vec<Project>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn space_list(&self, _: Option<String>, _: Archive) -> StoreFuture<'_, Vec<Space>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn session_read_marks(&self, _: String) -> StoreFuture<'_, BTreeMap<String, i64>> {
        Box::pin(async { Ok(BTreeMap::new()) })
    }
    fn settings_read(&self, owner: SettingOwner) -> StoreFuture<'_, Settings> {
        let order = self.0.filter(|_| owner == SettingOwner::Global);
        Box::pin(async move {
            Ok(order
                .map(|o| Settings::from([("session_order".into(), json!(o))]))
                .unwrap_or_default())
        })
    }
}

fn get(order: Option<&'static str>, path: &str) -> Value {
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
        Services {
            store: Arc::new(Host(order)),
            ..Services::default()
        },
    );
    let mut req = Request::new("GET", path);
    req.headers.insert("x-vis-protocol", "26");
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
