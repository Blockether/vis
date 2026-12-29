use super::*;
use crate::{
    Config, Ports,
    ports::Readiness,
    services::{Routing, Services},
    store::{SessionRecord, SettingOwner, Settings, Space, Store, StoreFuture},
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
    turns::Turns,
};
use serde_json::json;
use std::sync::atomic::{AtomicUsize, Ordering};
use vis_contract::{
    agents::AgentTask,
    council::{CouncilMemberState, CouncilReplay, NewCouncilEntry},
    turns::{RequestKind, Turn, TurnStatus},
};

const LEADER: &str = "00000000-0000-4000-8000-000000000001";

/// The arguments of a run: each task text with a title.
fn titled<T: Into<String>>(tasks: impl IntoIterator<Item = T>) -> AgentTasks {
    let task = |task: T| AgentTask::new(task.into(), "Check".into());
    AgentTasks {
        tasks: tasks.into_iter().map(task).collect(),
    }
}

fn facts(id: String) -> SessionFacts {
    SessionFacts {
        session: SessionRecord {
            id,
            kind: "main".into(),
            channel: "tui".into(),
            runtime_id: "fixture".into(),
            external_id: None,
            title: None,
            goal: None,
            model: None,
            version: 1,
            created_at: 0,
            owner_id: None,
            project_id: None,
            project_position: 0,
            space_ids: vec!["space".into()],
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
        answer_count: 0,
        turn_count: 0,
        is_claimed: false,
        was_failed: false,
        was_interrupted: false,
        project_epoch: 0,
        team: vis_contract::agents::TeamCounts::default(),
    }
}

#[derive(Default)]
struct Scheduler {
    scope: Option<(bool, String)>,
    rows: Lock<Vec<Agent>>,
    sequence: AtomicI64,
    admitted: Lock<Vec<String>>,
    pending: Lock<BTreeSet<String>>,
    entries: Lock<BTreeMap<String, CouncilReplay>>,
    ended: AtomicUsize,
    /// Cancel every agent while a finish stops the shells.
    cancels_at_end: bool,
}

impl crate::services::ShellHost for Scheduler {
    fn work<'a>(
        &'a self,
        _: String,
        call: crate::services::WorkCall,
    ) -> ApiFuture<'a, crate::services::WorkAnswer> {
        if call == crate::services::WorkCall::OwnerEnded {
            self.ended.fetch_add(1, Ordering::SeqCst);
            if self.cancels_at_end {
                for row in self.rows.lock().iter_mut() {
                    row.status = AgentStatus::Cancelled;
                }
            }
        }
        Box::pin(async { Ok(crate::services::WorkAnswer::Ended) })
    }
}

impl Turns for Scheduler {
    fn parent_context(&self, sid: &str) -> Option<ParentContext> {
        (sid == LEADER).then(|| ParentContext {
            turn_id: "parent-turn".into(),
            activation_id: "active".into(),
            route: None,
            checkpoint: Some(ParentCheckpoint::defer(|| Some("[]".into()))),
        })
    }

    fn council_members(&self) -> Vec<council::Member> {
        let rows = self.rows.lock();
        let running = rows.iter().filter(|row| row.status == AgentStatus::Running);
        std::iter::once(LEADER)
            .chain(running.map(|row| row.session_id.as_str()))
            .map(|id| council::Member {
                session_id: id.into(),
                activation_id: "active".into(),
                state: CouncilMemberState::Running,
            })
            .collect()
    }

    fn council_turn(&self, session: SessionFacts, entry: CouncilEntry) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            if entry.content == "refuse" {
                return Ok(false);
            }
            if entry.content == "error" {
                return Err(conflict("inactive-session", "fixture admission error"));
            }
            self.admitted.lock().push(session.session.id);
            Ok(true)
        })
    }
    fn has_pending_turn<'a>(&'a self, sid: &'a str) -> ApiFuture<'a, bool> {
        Box::pin(async move { Ok(self.pending.lock().contains(sid)) })
    }
}

impl Routing for Scheduler {
    fn default_model(&self) -> ApiFuture<'_, ModelPin> {
        Box::pin(async {
            Ok(ModelPin {
                provider: "fixture".into(),
                model: "fixture".into(),
            })
        })
    }
}

impl Store for Scheduler {
    fn session_turns(&self, id: String) -> StoreFuture<'_, Vec<Turn>> {
        Box::pin(async move {
            let turn = |turn: &str, position| Turn {
                position: Some(position),
                ..Turn::new(
                    turn.into(),
                    id.as_str().into(),
                    TurnStatus::Cancelled,
                    RequestKind::User,
                    0,
                )
            };
            Ok(vec![turn("first-turn", 1), turn("parent-turn", 2)])
        })
    }
    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            let turn_count = i64::from(self.admitted.lock().contains(&id));
            let mut row = facts(id);
            row.turn_count = turn_count;
            if let Some((project, scope)) = &self.scope {
                row.session.space_ids = (!project).then(|| scope.clone()).into_iter().collect();
                row.session.project_id = project.then(|| scope.clone());
            }
            Ok(Some(row))
        })
    }

    fn settings_read(&self, _: SettingOwner) -> StoreFuture<'_, Settings> {
        Box::pin(async { Ok(Settings::new()) })
    }

    fn space_get(&self, _: String) -> StoreFuture<'_, Option<Space>> {
        Box::pin(async { Ok(None) })
    }

    fn agent_list(&self, _: String) -> StoreFuture<'_, Vec<Agent>> {
        Box::pin(async { Ok(self.rows.lock().clone()) })
    }

    fn secret_rows(&self, _: String) -> StoreFuture<'_, Vec<crate::secrets::SecretRow>> {
        Box::pin(async { Ok(Vec::new()) })
    }

    fn secret_jail(&self, _: String) -> StoreFuture<'_, bool> {
        Box::pin(async { Ok(false) })
    }

    fn agent_get(&self, id: String) -> StoreFuture<'_, Option<Agent>> {
        let rows = self.rows.lock();
        let row = rows.iter().find(|row| row.session_id.as_str() == id);
        let row = row.cloned();
        Box::pin(async move { Ok(row) })
    }

    fn agent_spawned(&self, _: String, _: String) -> StoreFuture<'_, Option<SpawnedAgent>> {
        Box::pin(async { Ok(None) })
    }

    fn agent_create(&self, spec: AgentCreate) -> StoreFuture<'_, SpawnedAgent> {
        Box::pin(async move {
            let mut rows = self.rows.lock();
            let parent = || spec.parent.as_str().into();
            let mut agent = Agent::new(
                spec.id.into(),
                parent(),
                parent(),
                spec.turn.into(),
                spec.title,
                spec.task,
                spec.status,
            );
            agent.id = AgentRef::new(rows.len() as u64 + 1);
            rows.push(agent.clone());
            let fingerprint = spec.fingerprint;
            Ok(SpawnedAgent { agent, fingerprint })
        })
    }

    fn agent_patch(&self, id: String, patch: AgentPatch) -> StoreFuture<'_, Option<Agent>> {
        Box::pin(async move {
            let mut rows = self.rows.lock();
            let row = rows.iter_mut().find(|row| row.session_id.as_str() == id);
            Ok(row.map(|row| {
                if patch.expected_status.is_none_or(|old| old == row.status) {
                    row.status = patch.status.unwrap_or(row.status);
                    row.finished_at = patch.finished_at.or(row.finished_at);
                    row.result = patch.result.or(row.result.take());
                    row.outcome = patch.outcome.or(row.outcome);
                }
                row.clone()
            }))
        })
    }

    fn agent_resume(&self, id: String, turns: u64, at: u64) -> StoreFuture<'_, Option<Agent>> {
        Box::pin(async move {
            let mut rows = self.rows.lock();
            let row = rows.iter_mut().find(|row| row.session_id.as_str() == id);
            Ok(row.map(|row| {
                row.status = AgentStatus::Queued;
                row.resumed_turns = Some(turns);
                row.resumed_at = Nullable::Value(at);
                row.clone()
            }))
        })
    }

    fn agent_task_number(&self, _: String) -> StoreFuture<'_, i64> {
        let n = self.sequence.load(Ordering::SeqCst) + 1;
        self.sequence.store(n, Ordering::SeqCst);
        Box::pin(async move { Ok(n) })
    }

    fn team_clocks(&self, _: String) -> StoreFuture<'_, Vec<TeamClock>> {
        Box::pin(async { Ok(vec![]) })
    }

    fn agent_answer(&self, _: String, _: u64) -> StoreFuture<'_, Option<Vec<Block>>> {
        Box::pin(async { Ok(None) })
    }

    fn council_replay(&self, _: String, key: String) -> StoreFuture<'_, Option<CouncilReplay>> {
        Box::pin(async move { Ok(self.entries.lock().get(&key).cloned()) })
    }

    fn council_insert(
        &self,
        p: NewCouncilEntry,
        ping: Vec<String>,
        _: bool,
    ) -> StoreFuture<'_, CouncilReplay> {
        Box::pin(async move {
            let mut entries = self.entries.lock();
            let record = CouncilReplay {
                fingerprint: p.fingerprint,
                inserted: true,
                entry: serde_json::from_value(json!({
                    "entry_id":entries.len()+1, "thread_id":entries.len()+1, "space_id":p.space_id,
                    "author_session_id":p.author_session_id, "content":p.content, "created_at":0,
                    "source":p.source, "ping":ping,
                }))
                .unwrap(),
            };
            entries.insert(p.idempotency_key, record.clone());
            Ok(record)
        })
    }

    fn council_get(&self, _: u64) -> StoreFuture<'_, Option<CouncilEntry>> {
        Box::pin(async { Ok(None) })
    }

    fn council_unavailable(&self, _: u64, _: String) -> StoreFuture<'_, ()> {
        Box::pin(async { Ok(()) })
    }
}

fn gateway(scheduler: Arc<Scheduler>) -> Gateway {
    Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: scheduler.clone(),
            turns: scheduler.clone(),
            shell: scheduler.clone(),
            routing: scheduler,
            ..Services::default()
        },
    )
}

#[test]
fn explicit_space_id_never_selects_a_local_council() {
    let id = "space:0123456789abcdef0123456789abcdef";
    let gw = gateway(Arc::default());
    assert_eq!(
        ready(council::space(&gw, LEADER, None, None)).unwrap(),
        "space"
    );
    assert!(ready(council::space(&gw, LEADER, Some(id), None)).is_err());
    for project in [false, true] {
        let gw = gateway(Arc::new(Scheduler {
            scope: Some((project, id.into())),
            ..Default::default()
        }));
        for requested in [None, Some(id)] {
            assert!(ready(council::space(&gw, LEADER, requested, None)).is_err());
        }
    }
}

#[test]
fn run_rejects_controls_before_creating_any_child() {
    let scheduler = Arc::<Scheduler>::default();
    let gw = gateway(scheduler.clone());
    let parent = facts(LEADER.into());
    let error = ready(run(
        &gw,
        &parent,
        titled(["first", "\u{1b}[31mboom\u{1b}[0m"]),
    ))
    .unwrap_err();
    assert!(error.message().contains("contains controls"), "{error:?}");
    assert!(scheduler.rows.lock().is_empty());
    assert!(scheduler.admitted.lock().is_empty());
    ready(run(&gw, &parent, titled(["boom"]))).unwrap();
    assert_eq!(scheduler.admitted.lock().len(), 1);
}

#[test]
fn refused_promotion_fails_and_leaves_the_slot_for_the_next_sibling() {
    for (task, message) in [
        ("refuse", "Council could not start"),
        ("error", "fixture admission error"),
    ] {
        assert_promotion_failure(task, message);
    }
}

fn assert_promotion_failure(task: &str, message: &str) {
    let scheduler = Arc::<Scheduler>::default();
    let gw = gateway(scheduler.clone());
    let parent = facts(LEADER.into());
    let batch = ready(run(
        &gw,
        &parent,
        titled(["1", "2", "3", "4", "5", "6", "7", "8", task, "next"]),
    ))
    .unwrap();
    let rows = scheduler.rows.lock();
    assert_eq!(rows[8].status, AgentStatus::Waiting);
    assert_eq!(rows[9].status, AgentStatus::Waiting);
    let first = rows[0].session_id.to_string();
    drop(rows);
    ready(scheduler.agent_patch(first, AgentStatus::Completed.into())).unwrap();
    ready(advance_waiting(&gw, LEADER)).unwrap();
    let rows = scheduler.rows.lock();
    assert_eq!(rows[8].status, AgentStatus::Failed);
    assert_eq!(rows[9].status, AgentStatus::Queued);
    assert_eq!(
        scheduler.admitted.lock().last().unwrap(),
        rows[9].session_id.as_str()
    );
    let task = batch[8].id.to_string();
    let result = ready(guest_task(&gw, LEADER, "active", &task, GuestTask::Await)).unwrap();
    let result = json!(result);
    assert_eq!(result["state"], "done");
    assert_eq!(result["value"]["error"]["code"], "not_started");
    assert!(
        result["value"]["error"]["message"]
            .as_str()
            .unwrap()
            .contains(message)
    );
}

#[test]
fn a_new_leader_activation_recovers_orphans_without_touching_admitted_turns() {
    let scheduler = Arc::<Scheduler>::default();
    let gw = gateway(scheduler.clone());
    let parent = facts(LEADER.into());
    let batch = ready(run(
        &gw,
        &parent,
        titled(["before publish", "after publish", "pending", "admitted"]),
    ))
    .unwrap();
    let child = |index: usize| batch[index].session_id.to_string();
    // Leave one orphan at each boundary, and two real turns to preserve.
    scheduler
        .entries
        .lock()
        .remove(&format!("agent-task:{}:null", child(0)));
    scheduler.admitted.lock().retain(|id| id == &child(3));
    scheduler.pending.lock().insert(child(2));
    ready(recover_queued(&gw, LEADER)).unwrap();
    let rows = scheduler.rows.lock();
    assert_eq!(rows[0].status, AgentStatus::Failed);
    assert_eq!(rows[1].status, AgentStatus::Failed);
    assert_eq!(rows[2].status, AgentStatus::Queued);
    assert_eq!(rows[3].status, AgentStatus::Queued);
}

#[test]
fn a_second_run_adds_a_child_to_the_active_team() {
    let scheduler = Arc::<Scheduler>::default();
    let gw = gateway(scheduler.clone());
    let parent = facts(LEADER.into());
    let first = ready(run(&gw, &parent, titled(["first"]))).unwrap();
    let next = ready(run(&gw, &parent, titled(["next"]))).unwrap();
    assert_ne!(first[0].session_id, next[0].session_id);
    assert_eq!(
        (first[0].id.to_string(), next[0].id.to_string()),
        ("a1".into(), "a2".into())
    );
    let rows = scheduler.rows.lock();
    assert_eq!(rows.len(), 2);
    assert!(rows.iter().all(|row| row.team_id == "parent-turn".into()));
    assert_eq!(scheduler.admitted.lock().len(), 2);
}

#[test]
fn a_ping_continues_a_failed_child_under_the_same_task_id() {
    let scheduler = Arc::<Scheduler>::default();
    let gw = gateway(scheduler.clone());
    let batch = ready(run(&gw, &facts(LEADER.into()), titled(["first"]))).unwrap();
    let child = batch[0].session_id.to_string();
    ready(scheduler.agent_patch(child.clone(), AgentStatus::Failed.into())).unwrap();
    let mut message = Message::new("continue".into(), Some("active".into()));
    message.ping = Some(PingTarget::List(vec![child.clone()]));
    let entry = ready(council::publish(&gw, LEADER, message)).unwrap();
    assert_eq!(
        json!(entry.tasks),
        json!([{"id":"a1","session_id":child}]),
        "{entry:?}"
    );
    assert_eq!(scheduler.rows.lock()[0].status, AgentStatus::Queued);
    assert_eq!(scheduler.admitted.lock().len(), 2);
}

#[test]
fn ending_a_task_wakes_its_waiter() {
    let scheduler = Arc::<Scheduler>::default();
    let gw = gateway(scheduler.clone());
    let batch = ready(run(&gw, &facts(LEADER.into()), titled(["first"]))).unwrap();
    let task = &batch[0].id.to_string();
    let running = ready(guest_task(&gw, LEADER, "active", task, GuestTask::Inspect)).unwrap();
    let running = json!(running);
    assert_eq!(running["state"], "running");
    assert_eq!(running["snapshot"]["status"], "queued", "{running}");
    let mut woken = std::pin::pin!(gw.team().woken(gw.team().generation()));
    let mut cx = std::task::Context::from_waker(std::task::Waker::noop());
    assert!(woken.as_mut().poll(&mut cx).is_pending());
    let child = batch[0].session_id.to_string();
    ready(scheduler.agent_patch(child, AgentStatus::Failed.into())).unwrap();
    let row = scheduler.rows.lock()[0].clone();
    ready(settle_attempts(&gw, &row)).unwrap();
    assert!(woken.as_mut().poll(&mut cx).is_ready());
    let ended = ready(guest_task(&gw, LEADER, "active", task, GuestTask::Inspect)).unwrap();
    let ended = json!(ended);
    assert_eq!(ended["state"], "done", "{ended}");
    assert_eq!(ended["snapshot"]["status"], "failed", "{ended}");
    assert!(!ready(cancel_task(&gw, LEADER, "active", task)).unwrap());
}

#[test]
fn a_task_names_the_cancelled_leader_turn_that_ended_it() {
    let scheduler = Arc::<Scheduler>::default();
    let gw = gateway(scheduler.clone());
    let batch = ready(run(&gw, &facts(LEADER.into()), titled(["first"]))).unwrap();
    let task = &batch[0].id.to_string();
    assert_eq!(ready(cancelled_turn(&gw, LEADER, task)).unwrap(), None);
    let child = batch[0].session_id.to_string();
    ready(scheduler.agent_patch(child, AgentStatus::Cancelled.into())).unwrap();
    let turn = ready(cancelled_turn(&gw, LEADER, task)).unwrap();
    assert_eq!(turn.as_deref(), Some("t2"));
}

#[test]
fn run_returns_a_failed_attempt_when_the_first_dispatch_is_refused() {
    let scheduler = Arc::<Scheduler>::default();
    let gw = gateway(scheduler.clone());
    let batch = ready(run(&gw, &facts(LEADER.into()), titled(["refuse", "next"]))).unwrap();
    let result = ready(guest_task(
        &gw,
        LEADER,
        "active",
        &batch[0].id.to_string(),
        GuestTask::Await,
    ))
    .unwrap();
    let result = json!(result);
    assert_eq!(result["value"]["status"], "failed");
    assert_eq!(result["state"], "done");
    assert_eq!(scheduler.admitted.lock().len(), 1);
}

/// Keeps the agents of each team event.
#[derive(Default)]
struct TeamEvents {
    hub: vis_events::Hub,
    seen: Lock<Vec<Value>>,
}

impl crate::services::Events for TeamEvents {
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }
    fn publish_view<'a>(
        &'a self,
        _: Option<&'a str>,
        _: u64,
        event: vis_events::Payload,
        _: bool,
    ) -> ApiFuture<'a, ()> {
        if let vis_events::Payload::SessionTeamUpdated(team) = event {
            self.seen.lock().push(json!(team.agents.first()));
        }
        Box::pin(async { Ok(()) })
    }
}

fn only_child(status: AgentStatus) -> Agent {
    let mut row = Agent::new(
        "child".into(),
        LEADER.into(),
        LEADER.into(),
        "t1".into(),
        "Check".into(),
        "check".into(),
        status,
    );
    row.iterations_used = 1;
    row.id = AgentRef::new(1);
    row
}

/// One running subagent, the events that its team gets, and the clock.
fn asking() -> (Gateway, Arc<TeamEvents>, Arc<ManualClock>) {
    let scheduler = Arc::<Scheduler>::default();
    scheduler.rows.lock().push(only_child(AgentStatus::Running));
    let events = Arc::<TeamEvents>::default();
    let clock = Arc::<ManualClock>::default();
    let gw = Gateway::with_services(
        Config::default(),
        Ports {
            clock: clock.clone(),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: scheduler.clone(),
            turns: scheduler.clone(),
            routing: scheduler,
            events: events.clone(),
            ..Services::default()
        },
    );
    (gw, events, clock)
}

#[test]
fn the_team_sees_a_question_while_it_is_open() {
    let (gw, events, clock) = asking();
    let args = AgentQuestion {
        reply_timeout: Some(1.0),
        ..AgentQuestion::new("Which port?".into())
    };
    let mut question = Box::pin(ask(&gw, "child", "active", args, &|_| ()));
    let mut context = std::task::Context::from_waker(std::task::Waker::noop());
    let early = question.as_mut().poll(&mut context);
    assert!(early.is_pending(), "{early:?}");
    let first = events.seen.lock().last().cloned().unwrap();
    assert_eq!(first["question"], "Which port?");
    assert_eq!(first["question_entry_id"], 1);

    clock.advance(1000);
    assert_eq!(ready(question).unwrap(), None);
    let last = events.seen.lock().last().cloned().unwrap();
    assert_eq!(last["session_id"], "child");
    assert!(last.get("question").is_none() && last.get("question_entry_id").is_none());
}

#[test]
fn a_dropped_question_leaves_the_team_row() {
    let (gw, _, _) = asking();
    let args = AgentQuestion::new("Which port?".into());
    let mut question = Box::pin(ask(&gw, "child", "active", args, &|_| ()));
    let mut context = std::task::Context::from_waker(std::task::Waker::noop());
    assert!(question.as_mut().poll(&mut context).is_pending());
    drop(question);
    let (rows, _) = ready(team_frame(&gw, LEADER)).unwrap();
    assert!(rows[0].question.is_none());
}

#[test]
fn a_leader_runs_as_many_children_as_the_contract_allows() {
    let root = vis_testkit::current_workspace().unwrap();
    let schema: Value =
        serde_json::from_slice(&std::fs::read(root.join("contract/schema/agents.json")).unwrap())
            .unwrap();
    let limit = usize::try_from(schema["x-vis-max-active-children"].as_u64().unwrap()).unwrap();
    let scheduler = Arc::<Scheduler>::default();
    let gw = gateway(scheduler.clone());
    let tasks: Vec<_> = (0..=limit).map(|n| format!("task {n}")).collect();
    ready(run(&gw, &facts(LEADER.into()), titled(tasks))).unwrap();
    let rows = scheduler.rows.lock();
    assert_eq!(
        rows.iter()
            .filter(|row| row.status == AgentStatus::Queued)
            .count(),
        limit
    );
    assert_eq!(rows[limit].status, AgentStatus::Waiting);
}

#[test]
fn a_late_finish_keeps_the_follow_up() {
    let scheduler = Arc::<Scheduler>::default();
    let gw = gateway(scheduler.clone());
    let batch = ready(run(&gw, &facts(LEADER.into()), titled(["first"]))).unwrap();
    let id = batch[0].session_id.to_string();
    let previous = scheduler.rows.lock()[0].clone();
    ready(scheduler.agent_patch(id.clone(), AgentStatus::Cancelled.into())).unwrap();
    ready(scheduler.agent_resume(id.clone(), 1, 2000)).unwrap();
    ready(finish(&gw, &id, &previous, AgentStatus::Cancelled, 100)).unwrap();
    let row = scheduler.rows.lock()[0].clone();
    assert_eq!(row.status, AgentStatus::Queued, "{row:?}");
    assert!(row.finished_at.is_none(), "{row:?}");
    assert_eq!(scheduler.ended.load(Ordering::SeqCst), 0);
}

#[test]
fn a_cancel_during_a_finish_is_kept() {
    let scheduler = Arc::new(Scheduler {
        cancels_at_end: true,
        ..Default::default()
    });
    let gw = gateway(scheduler.clone());
    let batch = ready(run(&gw, &facts(LEADER.into()), titled(["first"]))).unwrap();
    let id = batch[0].session_id.as_str();
    let previous = scheduler.rows.lock()[0].clone();
    ready(finish(&gw, id, &previous, AgentStatus::Completed, 100)).unwrap();
    let row = scheduler.rows.lock()[0].clone();
    assert_eq!(row.status, AgentStatus::Cancelled, "{row:?}");
    assert!(row.finished_at.is_some(), "{row:?}");
}

type Act = Box<dyn FnOnce() + Send>;

/// Another thread acts before the first event is sent.
#[derive(Default)]
struct Slow {
    hub: vis_events::Hub,
    act: Lock<Option<Act>>,
    states: Lock<Vec<(vis_events::Kind, Value)>>,
}

impl crate::services::Events for Slow {
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }
    fn publish_view<'a>(
        &'a self,
        _: Option<&'a str>,
        _: u64,
        event: vis_events::Payload,
        _: bool,
    ) -> ApiFuture<'a, ()> {
        if let Some(act) = self.act.take() {
            act();
        }
        let body = json!(event);
        if let Some(task) = body.get("task") {
            let state = task["state"].clone();
            self.states.lock().push((event.kind(), state));
        }
        Box::pin(async { Ok(()) })
    }
}

// A client adds the row on `task.started` and removes it on `task.ended`. In the other order the
// row stayed until a reload.
#[test]
fn a_child_that_ends_before_its_start_is_sent_still_ends_last() {
    let scheduler = Arc::<Scheduler>::default();
    let row = only_child(AgentStatus::Completed);
    scheduler.rows.lock().push(row.clone());
    let events = Arc::<Slow>::default();
    let gw = Arc::new(Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: scheduler.clone(),
            turns: scheduler.clone(),
            routing: scheduler,
            events: events.clone(),
            ..Services::default()
        },
    ));
    let (other, ended) = (gw.clone(), row.clone());
    events.act.set(Some(Box::new(move || {
        ready(settle_attempts(&other, &ended)).unwrap();
    })));
    ready(follow_up(&gw, LEADER, &row)).unwrap();
    let states = events.states.take();
    assert_eq!(
        states.last(),
        Some(&(vis_events::Kind::TaskEnded, json!("done"))),
        "{states:?}"
    );
}
