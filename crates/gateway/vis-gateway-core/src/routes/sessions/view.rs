//! The answer that shows one session.

use super::{OpenSections, extensions, models, transcripts, views};
use crate::{ApiError, Gateway, Request, store::SessionFacts};
use serde::Serialize;
use std::borrow::Cow;
use vis_contract::{
    agents::TeamCounts,
    extensions::KeybindingList,
    nullable::Nullable,
    search::SessionMatch,
    sessions::{
        AttachCursor, ModelPref, ResponseControls, SessionAgent, SessionGoal, SessionModel,
        SessionOrigin, SessionResume, SessionRole, SessionSection, SessionStatus, SlashCatalog,
    },
    turns::{RequestKind, Turn, TurnCouncil},
    view::ViewRequests,
};

/// The stored record of a session and its live gateway status.
#[expect(clippy::struct_excessive_bools, reason = "each flag is a wire field")]
#[derive(Debug, Serialize)]
pub(in crate::routes) struct SessionView<'a> {
    id: &'a str,
    runtime_id: &'a str,
    channel: &'a str,
    agent_name: &'static str,
    title: Option<&'a str>,
    goal: Option<&'a SessionGoal>,
    model: Option<&'a str>,
    created_at: i64,
    project_id: Option<&'a str>,
    project_name: Option<&'a str>,
    project_position: i64,
    space_ids: &'a [String],
    favorite_rank: Option<i64>,
    archived_at: Option<i64>,
    origin: Option<&'a SessionOrigin>,
    status: SessionStatus,
    pub(super) live: bool,
    is_awaiting_input: bool,
    awaiting_input_count: usize,
    current_turn_id: Option<String>,
    turn_count: i64,
    answer_count: i64,
    was_interrupted: bool,
    was_failed: bool,
    team: TeamCounts,
    pub(super) agent: SessionAgent,
    /// Each read has another time, so the tag of a list leaves it out.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) server_time_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    model_pref: Option<Cow<'a, ModelPref>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    root: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    modified_at: Option<i64>,
    #[serde(flatten)]
    running: Running,
    /// Only the rows of a list have these two.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) unread_answers: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) is_unread: Option<bool>,
    /// Why a search row matched the query.
    #[serde(rename = "match", skip_serializing_if = "Option::is_none")]
    pub(super) found: Option<SessionMatch>,
}

pub(in crate::routes) fn soul<'a>(g: &Gateway, facts: &'a SessionFacts) -> SessionView<'a> {
    for_reader(g, facts, None)
}

pub(in crate::routes) fn for_reader<'a>(
    g: &Gateway,
    facts: &'a SessionFacts,
    reader: Option<&str>,
) -> SessionView<'a> {
    let session = &facts.session;
    let model_pref = session.model_pref.as_ref().map(|pin| {
        // An account belongs to the owner of the gateway.
        if facts.is_member() && pin.account.is_some() {
            Cow::Owned(ModelPref::new(pin.provider.clone(), pin.model.clone()))
        } else {
            Cow::Borrowed(pin)
        }
    });
    let sid = &session.id;
    let events = &g.services().events;
    let current = events.current_turn(sid);
    let awaiting = events.awaiting_count(sid);
    let turn = current
        .as_deref()
        .and_then(|id| events.running_turn(sid, id));
    let interactive = crate::store::context::interactive(&session.channel, false);
    let (id, leader) = (sid.as_str().into(), sid.as_str().into());
    SessionView {
        agent: SessionAgent::new(SessionRole::Leader, id, leader, interactive),
        id: sid,
        runtime_id: &session.runtime_id,
        channel: &session.channel,
        agent_name: "Vis",
        title: session.title.as_deref(),
        goal: session.goal.as_ref(),
        model: session.model.as_deref(),
        created_at: session.created_at,
        project_id: session.project_id.as_deref(),
        project_name: session.project_name.as_deref(),
        project_position: session.project_position,
        space_ids: if session.owner_id.as_deref().unwrap_or("local") == reader.unwrap_or("local") {
            &session.space_ids
        } else {
            &[]
        },
        favorite_rank: session.favorite_rank,
        archived_at: session.archived_at,
        origin: session.origin.as_ref(),
        status: if current.is_some() {
            SessionStatus::Running
        } else {
            SessionStatus::Idle
        },
        live: current.is_some(),
        is_awaiting_input: awaiting > 0,
        awaiting_input_count: awaiting,
        current_turn_id: current,
        turn_count: facts.turn_count,
        answer_count: facts.answer_count,
        was_interrupted: facts.was_interrupted,
        was_failed: facts.was_failed,
        team: facts.team,
        server_time_ms: Some(g.ports().clock.wall_ms()),
        model_pref,
        root: facts.root.as_deref(),
        modified_at: (facts.turn_count > 0).then_some(facts.last_activity_ms),
        running: turn.map(Running::from).unwrap_or_default(),
        unread_answers: None,
        is_unread: None,
        found: None,
    }
}

/// The running turn, as a session shows it.
#[derive(Debug, Default, Serialize)]
struct Running {
    #[serde(skip_serializing_if = "Option::is_none")]
    running_request: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    running_request_kind: Option<RequestKind>,
    #[serde(skip_serializing_if = "Nullable::is_absent")]
    running_council: Nullable<TurnCouncil>,
    #[serde(skip_serializing_if = "Option::is_none")]
    running_position: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    running_created_at: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    running_started_at: Option<u64>,
}

impl From<Turn> for Running {
    fn from(turn: Turn) -> Self {
        let mut running = Self {
            running_position: turn.position,
            running_created_at: Some(turn.created_at),
            running_started_at: turn.started_at,
            ..Self::default()
        };
        if let Nullable::Value(request) = turn.request {
            // The person reads the entry, not the request that the gateway makes of it.
            let council = turn.council.given().flatten();
            let entry = council.as_ref().map(|council| council.content.clone());
            running.running_request = Some(entry.unwrap_or(request));
            running.running_request_kind = Some(turn.request_kind);
            running.running_council = council.into();
        }
        running
    }
}

/// The sections that a client asked for.
#[derive(Default, Serialize)]
struct Sections {
    #[serde(skip_serializing_if = "Option::is_none")]
    transcript: Option<transcripts::TranscriptPage>,
    #[serde(skip_serializing_if = "Option::is_none")]
    live_views: Option<views::LiveViews>,
    #[serde(skip_serializing_if = "Option::is_none")]
    input_views: Option<ViewRequests>,
    #[serde(skip_serializing_if = "Option::is_none")]
    model_settings: Option<SessionModel>,
    #[serde(skip_serializing_if = "Option::is_none")]
    response_controls: Option<ResponseControls>,
    #[serde(skip_serializing_if = "Option::is_none")]
    slashes: Option<SlashCatalog>,
    #[serde(skip_serializing_if = "Option::is_none")]
    keybindings: Option<KeybindingList>,
    #[serde(skip_serializing_if = "Option::is_none")]
    resume: Option<SessionResume>,
    #[serde(skip_serializing_if = "Option::is_none")]
    queued_turns: Option<Vec<Turn>>,
    #[serde(skip_serializing_if = "Nullable::is_absent")]
    queue_paused: Nullable<vis_contract::turns::QueuePaused>,
    #[serde(skip_serializing_if = "Option::is_none")]
    attach: Option<AttachCursor>,
}

/// A session with the sections that the client asked for.
#[derive(Serialize)]
pub(super) struct OpenSession<'a> {
    #[serde(flatten)]
    session: SessionView<'a>,
    #[serde(flatten)]
    sections: Sections,
    /// Only the answer to a creation has it.
    #[serde(skip_serializing_if = "Nullable::is_absent")]
    pub external_id: Nullable<String>,
}

pub(super) async fn open_session<'a>(
    g: &Gateway,
    req: &Request,
    s: &'a SessionFacts,
    include: &OpenSections,
    attach: Option<AttachCursor>,
) -> Result<OpenSession<'a>, ApiError> {
    let sid = &s.session.id;
    let mut session = for_reader(g, s, req.member());
    let mut sections = queue_sections(g, s, include, attach);
    agent_context(g, &mut session.agent).await?;
    if include.has(SessionSection::Transcript) {
        let page = transcripts::transcript_page(g, req, sid, Some(20)).await?;
        sections.transcript = Some(page);
    }
    if include.has(SessionSection::LiveViews) {
        sections.live_views = Some(views::live_list(g, req, Some(sid)).await?);
    }
    if include.has(SessionSection::Model) {
        let (model, controls) = models::model_snapshot(g, s, req.method == "POST").await?;
        sections.model_settings = Some(model);
        sections.response_controls = controls;
    }
    if include.has(SessionSection::Slashes) {
        let channel = extensions::slash_channel(req)?;
        sections.slashes = Some(crate::turns::slashes::catalog(g, s, channel).await?);
    }
    if include.has(SessionSection::Keybindings) {
        let keybindings = g.services().extensions.keybindings(s).await?;
        sections.keybindings = Some(KeybindingList { keybindings });
    }
    if include.has(SessionSection::InputViews) {
        let requests = g.views().inputs(sid);
        sections.input_views = Some(ViewRequests { requests });
    }
    Ok(OpenSession {
        session,
        sections,
        external_id: Nullable::Absent,
    })
}

fn queue_sections(
    g: &Gateway,
    s: &SessionFacts,
    include: &OpenSections,
    attach: Option<AttachCursor>,
) -> Sections {
    let mut sections = Sections::default();
    if include.has(SessionSection::Queued) || include.has(SessionSection::Resume) {
        let sid = &s.session.id;
        let events = &g.services().events;
        let queued = events.queued(sid);
        let paused = events.queue_paused(sid);
        if include.has(SessionSection::Resume) {
            sections.resume = Some(SessionResume {
                cursor: attach.as_ref().map_or(0, |attach| attach.cursor),
                queued_turns: queued.clone(),
                queue_paused: paused.clone(),
                running_client_id: events.running_client(sid),
                root: s.root.clone(),
            });
        }
        if include.has(SessionSection::Queued) {
            sections.queued_turns = Some(queued);
            sections.queue_paused = paused.into();
        }
    }
    sections.attach = attach;
    sections
}

/// A child session names its parent, leader and team, so its header leads back.
async fn agent_context(g: &Gateway, agent: &mut SessionAgent) -> Result<(), ApiError> {
    let sid = agent.session_id.to_string();
    if let Some(child) = g.services().store.agent_get(sid).await? {
        agent.role = SessionRole::Subagent;
        agent.interactive = false;
        agent.parent_id = Some(child.parent_id);
        agent.leader_id = child.leader_id;
        agent.team_id = Some(child.team_id);
        agent.task = Some(child.task);
        agent.iterations_used = Some(child.iterations_used);
        agent.status = Some(child.status);
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};
    use vis_contract::agents::{Agent, AgentStatus};

    struct Child;
    impl crate::store::Store for Child {
        fn agent_get(&self, id: String) -> crate::store::StoreFuture<'_, Option<Agent>> {
            let row = (id == "child").then(|| {
                let status = AgentStatus::Completed;
                let lead = || "lead".into();
                let mut row = Agent::new(
                    id.into(),
                    lead(),
                    lead(),
                    "t1".into(),
                    "Check".into(),
                    "check".into(),
                    status,
                );
                row.iterations_used = 1;
                row
            });
            Box::pin(async move { Ok(row) })
        }
    }

    fn gateway() -> Gateway {
        use crate::{
            Config, Ports,
            ports::Readiness,
            services::Services,
            testing::{CountedIds, InlineSpawner, ManualClock},
        };
        use std::sync::Arc;
        Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store: Arc::new(Child),
                ..Services::default()
            },
        )
    }

    #[test]
    fn a_running_turn_shows_the_entry_that_started_it() {
        let turn = |council: Value| {
            let turn: Turn = serde_json::from_value(json!({
                "turn_id":"t1", "session_id":"s1", "status":"streaming", "request_kind":"user",
                "request":"Made text", "council":council, "position":2, "created_at":5
            }))
            .unwrap();
            json!(Running::from(turn))
        };
        let entry = json!({"entry_id":1,"thread_id":1,"author_session_id":"s","source":"agent","content":"Entry"});
        assert_eq!(
            turn(entry.clone()),
            json!({"running_request":"Entry","running_request_kind":"user","running_council":entry,
                "running_position":2,"running_created_at":5})
        );
        assert_eq!(turn(Value::Null)["running_request"], "Made text");
        assert_eq!(turn(Value::Null).get("running_council"), Some(&Value::Null));
        assert_eq!(json!(Running::default()), json!({}));
    }

    #[test]
    fn a_child_session_names_its_parent() {
        let g = gateway();
        let agent = |id: &str| {
            let (session, leader) = (id.into(), id.into());
            let mut agent = SessionAgent::new(SessionRole::Leader, session, leader, true);
            crate::testing::ready(agent_context(&g, &mut agent)).unwrap();
            agent
        };
        let child = agent("child");
        assert_eq!(child.role, SessionRole::Subagent);
        assert!(!child.interactive);
        assert_eq!(child.parent_id, Some("lead".into()));
        assert_eq!(child.leader_id, "lead".into());
        assert_eq!(child.team_id, Some("t1".into()));
        assert_eq!(child.status, Some(AgentStatus::Completed));
        let leader = agent("lead");
        assert_eq!(leader.role, SessionRole::Leader);
        assert_eq!(leader.parent_id, None);
    }
}
