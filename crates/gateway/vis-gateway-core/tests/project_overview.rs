use serde_json::Value;
use std::collections::BTreeMap;
use std::sync::Arc;
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request,
    ports::Readiness,
    services::Services,
    store::{
        ArchiveFilter, Project, SessionFacts, SessionLookup, SessionRecord, Space, Store,
        StoreFuture,
    },
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};

const READ: &str = "00000000-0000-4000-8000-000000000041";
const UNREAD: &str = "00000000-0000-4000-8000-000000000042";

const NEW: &str = "00000000-0000-4000-8000-000000000044";
const LIVE: &str = "00000000-0000-4000-8000-000000000043";

#[derive(Default)]
struct Running(vis_events::Hub);

impl vis_gateway_core::services::Events for Running {
    fn hub(&self) -> &vis_events::Hub {
        &self.0
    }
    fn current_turn(&self, session: &str) -> Option<String> {
        (session == LIVE).then(|| "turn".into())
    }
}

struct Host;

fn stopped(id: &str) -> SessionFacts {
    SessionFacts {
        session: SessionRecord {
            id: id.into(),
            kind: "vis".into(),
            channel: "desktop".into(),
            runtime_id: "test-runtime".into(),
            external_id: None,
            title: Some("t".into()),
            goal: None,
            model: None,
            version: 0,
            created_at: 0,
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
        last_activity_ms: 0,
        answer_count: 2,
        turn_count: 2,
        is_claimed: false,
        was_failed: false,
        was_interrupted: true,
        project_epoch: 0,
        team: vis_contract::agents::TeamCounts::default(),
    }
}

impl Store for Host {
    fn session_list(&self, _: SessionLookup) -> StoreFuture<'_, Vec<SessionFacts>> {
        Box::pin(async {
            let answered = |id| SessionFacts {
                was_interrupted: false,
                ..stopped(id)
            };
            Ok(vec![
                stopped(READ),
                stopped(UNREAD),
                answered(LIVE),
                answered(NEW),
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
        Box::pin(async {
            Ok(BTreeMap::from([
                (READ.into(), 2),
                (UNREAD.into(), 1),
                (LIVE.into(), 1),
                (NEW.into(), 1),
            ]))
        })
    }
}

// Regression, user screenshot: a project header kept "2 STOPPED" after the reader
// opened both sessions. STOPPED counts only stopped sessions with unread answers.
#[test]
fn overview_counts_only_unread_sessions_as_stopped() {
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
            store: Arc::new(Host),
            events: Arc::new(Running::default()),
            ..Services::default()
        },
    );
    let mut req = Request::new("GET", "/v1/projects/overview");
    req.headers.insert(Header::Protocol, "26");
    let res = ready(g.handle(req));
    let Body::Bytes(bytes) = &res.body else {
        panic!("expected JSON bytes")
    };
    let value: Value = serde_json::from_slice(bytes).unwrap();
    assert_eq!(res.status, 200, "{value}");
    // A running session with an older unread answer shows LIVE, not NEW.
    assert_eq!(value["live_count"], 1, "{value}");
    assert_eq!(value["unread_count"], 2, "{value}");
    assert_eq!(value["projects"][0]["unread_count"], 2, "{value}");
    assert_eq!(value["stopped_count"], 1, "{value}");
    assert_eq!(value["projects"][0]["stopped_count"], 1, "{value}");
}
