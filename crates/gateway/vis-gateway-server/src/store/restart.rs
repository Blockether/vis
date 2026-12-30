//! Durable launch data and settled model input for native turn recovery.

use super::*;
use crate::discovery::has_live_owner;
use serde::{Deserialize, Serialize};
use vis_engine::{driver::Run, queue::Turn, transcript::Step};
use vis_gateway_core::turns::Submission;
use vis_llm_providers::canonical::{ReplayMarks, Route};

pub(crate) struct Checkpoint {
    pub turn: Turn,
    input: Submission,
    pub route: Option<Route>,
    clean: bool,
    resumes: u64,
    crashes: u64,
}

/// The format of the saved row below.
const FORMAT: u64 = 1;

/// The payload of a pending turn in the store.
#[derive(Deserialize, Serialize)]
struct Saved<T, I, R> {
    format: u64,
    turn: T,
    input: I,
    route: Option<R>,
    clean: bool,
    resumes: u64,
    crashes: u64,
}

impl Checkpoint {
    pub(crate) fn initial(turn: &Turn, route: Option<Route>) -> Self {
        Self {
            turn: turn.clone(),
            input: turn.input.clone(),
            route,
            clean: false,
            resumes: 0,
            crashes: 0,
        }
    }

    fn encode(&self) -> db::Result<String> {
        Ok(vis_codec::json::to_string(&Saved {
            format: FORMAT,
            turn: &self.turn,
            input: &self.input,
            route: self.route.as_ref(),
            clean: self.clean,
            resumes: self.resumes,
            crashes: self.crashes,
        })?)
    }

    pub(super) fn pending(&self) -> db::Result<db::PendingTurnInput> {
        Ok(db::PendingTurnInput {
            turn_id: self.turn.turn_id.clone(),
            payload: self.encode()?,
        })
    }

    fn read(row: &db::PendingTurn) -> Option<Self> {
        let saved: Saved<Turn, Submission, Route> = serde_json::from_str(&row.payload).ok()?;
        let mut turn = saved.turn;
        if saved.format != FORMAT
            || turn.turn_id != row.turn_id
            || turn.session_id != row.session_id
        {
            return None;
        }
        turn.input = saved.input.clone();
        Some(Self {
            input: saved.input,
            turn,
            route: saved.route,
            clean: saved.clean,
            resumes: saved.resumes,
            crashes: saved.crashes,
        })
    }
}

pub(crate) struct Recovered {
    pub checkpoint: Checkpoint,
    pub state_id: String,
    pub replay: Replay,
}

/// What the stopped run of a turn left.
#[derive(Default)]
pub(crate) struct Replay {
    pub steps: Vec<Step>,
    /// The steps without a saved model call, in the gaps and after the last saved step.
    pub unfinished: Vec<db::ReplayIteration>,
}

/// A step as the next process reads it.
#[derive(Serialize)]
struct ReplayRow<'a> {
    #[serde(flatten)]
    step: &'a Step,
    replay_marks: Vec<ReplayMarks>,
}

/// Write the replay row of `step`. Its messages lose the transient facts of this process.
fn replay_text(step: &mut Step) -> db::Result<String> {
    // The routing trace is a log. It goes to the log files, not into the replay row.
    let routing_trace = std::mem::take(&mut step.routing_trace);
    step.input
        .retain(|message| message.parts.context_iteration().is_none());
    // Save marks in replay order.
    let messages = step
        .input
        .iter()
        .chain([&step.assistant])
        .chain(&step.follow_up);
    let row = vis_codec::json::to_string(&ReplayRow {
        replay_marks: messages.map(|m| m.parts.replay_marks()).collect(),
        step,
    });
    step.routing_trace = routing_trace;
    Ok(row?)
}

pub(super) fn replay_step(run: &Run, step: &mut Step) -> db::Result<db::ReplayStep> {
    Ok(db::ReplayStep {
        session: run.session_id.clone(),
        state: run_state(run),
        position: step.position,
        content: db::PackedJson::from_text(replay_text(step)?),
    })
}

/// The marks of the messages, beside the fields of the step.
#[derive(Deserialize)]
struct Marks {
    #[serde(default, deserialize_with = "marks")]
    replay_marks: Option<Vec<ReplayMarks>>,
}

/// Marks that are there but are no list are an error, also null.
fn marks<'de, D: serde::Deserializer<'de>>(from: D) -> Result<Option<Vec<ReplayMarks>>, D::Error> {
    Vec::deserialize(from).map(Some)
}

fn recover_step(body: &str) -> db::Result<Step> {
    let mut step = serde_json::from_str::<Step>(body)?;
    if let Some(marks) = serde_json::from_str::<Marks>(body)?.replay_marks {
        if marks.len() != step.input.len() + 1 + step.follow_up.len() {
            return Err(db::Error::Invalid(
                "Replay marks do not match the saved messages.",
            ));
        }
        let messages = step
            .input
            .iter_mut()
            .chain([&mut step.assistant])
            .chain(&mut step.follow_up);
        for (message, marks) in messages.zip(marks) {
            message.parts.restore_marks(marks);
        }
    }
    Ok(step)
}

/// The saved steps of a run, or `None` when the stored data cannot be replayed.
///
/// A store error stays an error. A step that is missing, unreadable or short of the
/// recorded step count only means this turn has no replayable history.
fn replay_steps(
    db: &dyn db::Store,
    sid: &str,
    tid: &str,
    state: &db::TurnStateId,
    expected: i64,
) -> db::Result<Option<Replay>> {
    let mut steps = Vec::new();
    let saved = match db.extension_aggregate_list(&db::AggregateFilter::parked_steps(sid, state)) {
        Ok(saved) => saved,
        Err(db::Error::Codec(_)) => return Ok(None),
        Err(error) => return Err(error),
    };
    for item in saved {
        let Some(body) = item.content else {
            return Ok(None);
        };
        let key = item.key.text().and_then(|key| key.parse::<u64>().ok());
        match recover_step(&body) {
            Ok(step) if key == Some(step.position) => steps.push(step),
            _ => return Ok(None),
        }
    }
    steps.sort_unstable_by_key(|step| step.position);
    if i64::try_from(steps.len()) != Ok(expected) {
        return Ok(None);
    }
    // Each position has a saved step or the view of a step that did not finish.
    let unfinished = delivered::unfinished(db, sid, tid, &steps)?;
    let mut positions: Vec<_> = steps
        .iter()
        .map(|step| step.position)
        .chain(
            unfinished
                .iter()
                .map(|step| step.position.max(0).unsigned_abs()),
        )
        .collect();
    positions.sort_unstable();
    let complete = positions
        .into_iter()
        .zip(1_u64..)
        .all(|(position, expected)| position == expected);
    Ok(complete.then_some(Replay { steps, unfinished }))
}

pub(super) fn park(db: &dyn db::Store, run: &Run, clean: bool) -> db::Result<bool> {
    let Some(row) = db.parked_run(&run.turn_id)? else {
        return Ok(false);
    };
    if row.owner.owner_pid != Some(i64::from(std::process::id()))
        || row.session_id != run.session_id
    {
        return Ok(false);
    }
    let Some(mut checkpoint) = Checkpoint::read(&row) else {
        return Ok(false);
    };
    checkpoint.clean = clean;
    checkpoint.crashes = 0;
    db.swap_parked_run(&row, &run_state(run), row.owner, &checkpoint.encode()?)
}

impl NativeStore {
    pub(crate) fn pending_turns(&self) -> StoreFuture<'_, db::PendingTurns> {
        self.call(|w| w.db.list_pending_turns())
    }

    /// Keep the store busy until `wait` gets a message or its sender is gone.
    #[cfg(all(test, feature = "identity-bootstrap"))]
    pub(crate) fn pause(&self, wait: std::sync::mpsc::Receiver<()>) -> StoreFuture<'_, ()> {
        self.call(move |_| {
            let _ = wait.recv();
            Ok(())
        })
    }

    /// Give the pending turns to a process that is gone, as after a real restart.
    #[cfg(test)]
    pub(crate) fn disown_pending_turns(&self) -> StoreFuture<'_, ()> {
        self.give_pending_turns(db::PendingOwner {
            owner_pid: Some(4_000_000),
            owner_started_at: None,
        })
    }

    #[cfg(test)]
    pub(crate) fn give_pending_turns(&self, owner: db::PendingOwner) -> StoreFuture<'_, ()> {
        self.call(move |w| {
            for row in w.db.list_pending_turns()?.turns {
                if let Some(state) = w.db.turn_states(&row.turn_id)?.pop() {
                    w.db.swap_parked_run(&row, &state.state_id, owner, &row.payload)?;
                }
            }
            Ok(())
        })
    }

    pub(crate) fn resume_turn(
        &self,
        row: db::PendingTurn,
        owner: db::PendingOwner,
        cutoff: Option<u64>,
    ) -> StoreFuture<'_, Option<Recovered>> {
        self.call(move |w| {
            if has_live_owner(row.owner) {
                return Ok(None);
            };
            let tid = &row.turn_id;
            let sid = &row.session_id;
            let Some(mut checkpoint) = Checkpoint::read(&row) else {
                // A checkpoint Vis cannot read cannot resume. Settle its turn so the
                // damaged row does not block this turn or the rest of the start.
                glog!(session = sid; "Cannot read the turn checkpoint: {tid}");
                let newest = w.db.turn_states(tid)?.pop().map(|state| state.state_id);
                w.db.abandon_parked_run(&row, newest.as_ref())?;
                return Ok(None);
            };
            let mut versions = w.db.turn_states(tid)?.into_iter();
            let initial = versions.next();
            let stored = w.db.session_turn(sid, tid)?;
            let Some((initial, stored)) = initial.zip(stored) else {
                w.db.abandon_parked_run(&row, None)?;
                return Ok(None);
            };
            if versions.next().is_some() || stored.meta.status != db::TurnStatus::Running {
                w.db.abandon_parked_run(&row, Some(&initial.state_id))?;
                return Ok(None);
            }
            let newer =
                w.db.session_turns_meta(sid)?
                    .iter()
                    .any(|turn| turn.position > stored.meta.position);
            let expired = cutoff
                .zip(checkpoint.turn.started_at)
                .is_some_and(|(cutoff, start)| start <= cutoff);
            if newer || expired || checkpoint.crashes >= 3 {
                w.db.abandon_parked_run(&row, Some(&initial.state_id))?;
                return Ok(None);
            }
            // TurnState counts placeholder rows for interrupted steps too.
            // The running turn counts only saved calls. Replay checks gaps separately.
            let replay = replay_steps(&*w.db, sid, tid, &initial.state_id, stored.iteration_count)?;
            let Some(replay) = replay else {
                // The saved steps are damaged, so this turn cannot resume with its own
                // history. Interrupt it instead of stopping every later turn.
                glog!(session = sid; "Cannot replay the turn steps: {tid}");
                w.db.abandon_parked_run(&row, Some(&initial.state_id))?;
                return Ok(None);
            };
            checkpoint.turn.position = u64::try_from(stored.meta.position).ok();
            checkpoint.clean = false;
            checkpoint.resumes = checkpoint.resumes.saturating_add(1);
            checkpoint.crashes = checkpoint.crashes.saturating_add(1);
            if !w
                .db
                .swap_parked_run(&row, &initial.state_id, owner, &checkpoint.encode()?)?
            {
                return Ok(None);
            }
            Ok(Some(Recovered {
                checkpoint,
                replay,
                state_id: initial.state_id.into_string(),
            }))
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_engine::{
        context::{SHELL_UPDATE_HEADER, ShellSync},
        transcript::text_message,
    };
    use vis_llm_providers::canonical::{Message, ModelFallback, Role};

    #[tokio::test]
    async fn resume_keeps_pressure_and_drops_live_session_fields() {
        let home = super::super::tests::Shadow::new();
        let path = home.0.join("db").to_string_lossy().into_owned();
        let (store, opened, worker) = NativeStore::start(path.clone(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let run = parked(&store, 0, false).await;
        let sid = run.session_id.clone();
        let measurement = vis_contract::context::Utilization {
            latest_measured_input_tokens: Some(42_000),
            ..Default::default()
        };
        assert!(store.save_pressure(run, measurement.clone()).await.unwrap());
        let facts = super::super::context::linux_facts();
        store.set_session_public(&sid, facts.clone());
        let shells = super::super::context::shell_tests::sample("old", "make");
        store.set_session_shells(&sid, &shells);
        let live = store.session_context(sid.clone()).await.unwrap().unwrap();
        assert_eq!(live.session_env, facts.env);
        assert_eq!(live.session_shells, shells.rows);
        drop(store);
        worker.join().unwrap();

        let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let row = store.pending_turns().await.unwrap().turns.remove(0);
        let owner = db::PendingOwner {
            owner_pid: Some(i64::from(std::process::id())),
            owner_started_at: None,
        };
        assert!(store.resume_turn(row, owner, None).await.unwrap().is_some());
        let resumed = store.session_context(sid).await.unwrap().unwrap();
        assert_eq!(resumed.session_env, None);
        assert!(resumed.session_shells.is_empty());
        assert_eq!(resumed.session_utilization, Some(measurement));
        drop(store);
        worker.join().unwrap();
    }

    #[tokio::test]
    async fn recovers_exact_provider_steps_from_a_reopened_store() {
        let home = super::super::tests::Shadow::new();
        let path = home.0.join("db").to_string_lossy().into_owned();
        let (store, opened, worker) = NativeStore::start(path.clone(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let run = store
            .call(|w| {
                let sid = w.db.session_create(&db::NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })?;
                let tid = "turn".to_owned();
                let mut turn: Turn = serde_json::from_value(json!({
                    "session_id":sid,"turn_id":tid,"status":"streaming","request_kind":"user",
                    "created_at":1,"started_at":1,"request":"Question"
                }))?;
                turn.input.request = "Question".into();
                let claim = w.db.claim_recoverable_turn(
                    &db::NewTurn {
                        id: Some(tid.clone()),
                        session_id: sid.clone(),
                        user_request: Some(turn.input.request.clone()),
                        status: Some(db::TurnStatus::Running),
                        ..Default::default()
                    },
                    &Default::default(),
                    None,
                    Some(&Checkpoint::initial(&turn, None).pending()?),
                )?;
                Ok(Run {
                    session_id: sid,
                    turn_id: tid,
                    run_id: claim.state_id.into_string(),
                })
            })
            .await
            .unwrap();
        let mut steps: Vec<Step> = (1..=2).map(|position| serde_json::from_value(json!({
            "position":position,"turn_position":1,
            "assistant":text_message(Role::Assistant,format!("step {position}")),
            "input":[text_message(Role::User, format!("Context {position}: ").repeat(1024))],
            "forms":[],"follow_up":[text_message(Role::User,"Continue")],
            "result_delta":"delta","assistant_prose":"prose","duration_ms":12,"model_duration_ms":34,
        })).unwrap()).collect();
        use vis_llm_providers::canonical::MessageKind;
        steps[0].input[0].parts.mark_kind(MessageKind::UserRequest);
        steps[1].input[0]
            .parts
            .mark_kind(MessageKind::CouncilMessage);
        for step in &mut steps {
            step.assistant
                .parts
                .mark_kind(MessageKind::AssistantResponse);
            step.follow_up[0]
                .parts
                .mark_kind(MessageKind::RuntimeNotice);
        }
        for step in &steps {
            assert!(
                store
                    .turn_record(
                        run.clone().into(),
                        vis_engine::driver::Record::Step(Box::new(step.clone())),
                        None,
                        None,
                        None,
                        None
                    )
                    .await
                    .unwrap()
                    .0
            );
        }
        drop(store);
        worker.join().unwrap();

        let (reopened, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let row = reopened.pending_turns().await.unwrap().turns.remove(0);
        let got = reopened
            .resume_turn(
                row,
                db::PendingOwner {
                    owner_pid: Some(i64::from(std::process::id())),
                    owner_started_at: None,
                },
                None,
            )
            .await
            .unwrap()
            .unwrap();
        assert_eq!(got.replay.steps, steps);
        let other = Route {
            provider: "other".into(),
            model: "fallback".into(),
        };
        for (resumed, original) in got.replay.steps.iter().zip(&steps) {
            assert_eq!(
                resumed.replay(Some(&other), None),
                original.replay(Some(&other), None)
            );
            assert_eq!(
                serde_json::to_vec(&resumed.replay(None, None)).unwrap(),
                serde_json::to_vec(&original.replay(None, None)).unwrap()
            );
        }
        drop(reopened);
        worker.join().unwrap();
    }

    /// A session with one parked turn, its checkpoint and `steps` saved model steps.
    /// `damaged` writes the checkpoint payload Vis cannot read.
    async fn parked(store: &NativeStore, steps: usize, damaged: bool) -> Run {
        let run = store
            .call(move |w| {
                let sid = w.db.session_create(&db::NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })?;
                let tid = format!("turn-{sid}");
                let mut turn: Turn = serde_json::from_value(json!({
                    "session_id":sid,"turn_id":tid,"status":"streaming","request_kind":"user",
                    "created_at":1,"started_at":1,"request":"Question"
                }))?;
                turn.input.request = "Question".into();
                let mut pending = Checkpoint::initial(&turn, None).pending()?;
                if damaged {
                    pending.payload = "null".into();
                }
                let claim = w.db.claim_recoverable_turn(
                    &db::NewTurn {
                        id: Some(tid.clone()),
                        session_id: sid.clone(),
                        user_request: Some(turn.input.request.clone()),
                        status: Some(db::TurnStatus::Running),
                        ..Default::default()
                    },
                    &Default::default(),
                    None,
                    Some(&pending),
                )?;
                Ok(Run {
                    session_id: sid,
                    turn_id: tid,
                    run_id: claim.state_id.into_string(),
                })
            })
            .await
            .unwrap();
        for position in 1..=steps {
            let step: Step = serde_json::from_value(json!({
                "position":position,"turn_position":1,
                "assistant":text_message(Role::Assistant,format!("step {position}")),
                "input":[text_message(Role::User,"Context")],
                "forms":[],"follow_up":[text_message(Role::User,"Continue")],
            }))
            .unwrap();
            assert!(
                store
                    .turn_record(
                        run.clone().into(),
                        vis_engine::driver::Record::Step(Box::new(step)),
                        None,
                        None,
                        None,
                        None
                    )
                    .await
                    .unwrap()
                    .0
            );
        }
        run
    }

    /// Remove the saved steps of `run` and, when `corrupt`, leave one step Vis cannot read.
    async fn damage(store: &NativeStore, run: &Run, corrupt: bool) {
        let run = run.clone();
        store
            .call(move |w| {
                let Some(state) = w.db.turn_states(&run.turn_id)?.into_iter().next() else {
                    return Ok(());
                };
                w.db.extension_aggregate_delete(&db::AggregateFilter::parked_steps(
                    &run.session_id,
                    &state.state_id,
                ))?;
                if corrupt {
                    w.db.extension_aggregate_put(&db::NewAggregate {
                        kind: db::AggregateKind::ParkedStep,
                        key: db::AggregateKey::Text("1".into()),
                        index: None,
                        content: Some(r#""not a step""#.into()),
                        session: Some(run.session_id.clone()),
                        turn_state: Some(state.state_id.clone()),
                    })?;
                }
                Ok(())
            })
            .await
            .unwrap();
    }

    /// The turn status and the number of saved steps left by a damaged `run`.
    async fn settled(store: &NativeStore, run: &Run) -> (Option<db::TurnStatus>, usize) {
        let run = run.clone();
        store
            .call(move |w| {
                let status =
                    w.db.session_turn(&run.session_id, &run.turn_id)?
                        .map(|turn| turn.meta.status);
                let steps = match w.db.turn_states(&run.turn_id)?.into_iter().next() {
                    Some(state) => {
                        w.db.extension_aggregate_list(&db::AggregateFilter::parked_steps(
                            &run.session_id,
                            &state.state_id,
                        ))?
                        .len()
                    }
                    None => 0,
                };
                Ok((status, steps))
            })
            .await
            .unwrap()
    }

    #[tokio::test]
    async fn a_damaged_turn_does_not_stop_the_turns_that_can_resume() {
        let home = super::super::tests::Shadow::new();
        let path = home.0.join("db").to_string_lossy().into_owned();
        let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let good = parked(&store, 1, false).await;
        let missing = parked(&store, 1, false).await;
        let corrupt = parked(&store, 1, false).await;
        let unreadable = parked(&store, 0, true).await;
        damage(&store, &missing, false).await;
        damage(&store, &corrupt, true).await;

        // The start scans every pending row. One damaged turn must not stop the scan.
        let owner = db::PendingOwner {
            owner_pid: Some(i64::from(std::process::id())),
            owner_started_at: None,
        };
        let mut resumed = Vec::new();
        for row in store.pending_turns().await.unwrap().turns {
            let tid = row.turn_id.clone();
            if let Some(got) = store.resume_turn(row, owner, None).await.unwrap() {
                assert_eq!(got.replay.steps.len(), 1);
                resumed.push(tid);
            }
        }
        assert_eq!(resumed, vec![good.turn_id.clone()]);
        for run in [&missing, &corrupt, &unreadable] {
            assert_eq!(
                settled(&store, run).await,
                (Some(db::TurnStatus::Interrupted), 0),
                "{}",
                run.turn_id
            );
        }
        let left: Vec<String> = store
            .pending_turns()
            .await
            .unwrap()
            .turns
            .into_iter()
            .map(|row| row.turn_id)
            .collect();
        assert_eq!(left, vec![good.turn_id.clone()]);
        drop(store);
        worker.join().unwrap();
    }

    #[tokio::test]
    async fn resumes_after_an_interrupted_step_between_saved_calls() {
        use vis_contract::{
            ids::StepId,
            steps::{Step as ShownStep, StepStatus},
        };
        let home = super::super::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let run = parked(&store, 1, false).await;
        let tid = run.turn_id.clone();
        store
            .call(move |w| {
                let step = ShownStep::new(
                    StepId::at(&tid, 2),
                    2,
                    1,
                    StepStatus::Interrupted,
                    Vec::new(),
                );
                w.db.step_put(&tid, None, &db::PackedStep::new(&step.into())?)?;
                Ok(())
            })
            .await
            .unwrap();
        let third = routed(3, "account");
        assert!(
            store
                .turn_record(
                    run.into(),
                    vis_engine::driver::Record::Step(Box::new(third.clone())),
                    None,
                    None,
                    None,
                    None
                )
                .await
                .unwrap()
                .0
        );
        let row = store.pending_turns().await.unwrap().turns.remove(0);
        let resumed = store
            .resume_turn(
                row,
                db::PendingOwner {
                    owner_pid: Some(i64::from(std::process::id())),
                    owner_started_at: None,
                },
                None,
            )
            .await
            .unwrap()
            .expect("An interrupted step has no saved model call");
        let replay = resumed.replay;
        assert_eq!(replay.steps.len(), 2);
        assert_eq!(replay.steps[0].position, 1);
        assert_eq!(replay.steps[1], third);
        assert_eq!(replay.unfinished.len(), 1);
        assert_eq!(replay.unfinished[0].position, 2);
        drop(store);
        worker.join().unwrap();
    }

    #[tokio::test]
    async fn rejects_duplicate_and_missing_step_positions() {
        let home = super::super::tests::Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let run = parked(&store, 3, false).await;
        store
            .call(move |w| {
                let state = run_state(&run);
                let filter = db::AggregateFilter::parked_steps(&run.session_id, &state);
                let rows = w.db.extension_aggregate_list(&filter)?;
                let second = rows.into_iter().find(|r| r.key.text() == Some("2"));
                let second = second.unwrap();
                let mut step: Value = serde_json::from_str(&second.content.unwrap())?;
                step["position"] = json!(3);
                w.db.extension_aggregate_put(&db::NewAggregate {
                    kind: db::AggregateKind::ParkedStep,
                    key: db::AggregateKey::Text("2".into()),
                    index: None,
                    content: Some(step.to_string()),
                    session: second.session,
                    turn_state: second.turn_state,
                })?;
                assert!(
                    replay_steps(&*w.db, &run.session_id, &run.turn_id, &run_state(&run), 3)?
                        .is_none()
                );
                Ok(())
            })
            .await
            .unwrap();
        drop(store);
        worker.join().unwrap();
    }

    struct IgnoreHandoff;

    impl vis_gateway_core::turns::Handoff for IgnoreHandoff {
        fn guarded(&self, work: &mut dyn FnMut()) {
            work();
        }

        fn publish(
            &self,
            _: String,
            _: Vec<vis_gateway_core::turns::CopyFile>,
        ) -> vis_codec::future::BoxFuture<'_, ()> {
            Box::pin(std::future::ready(()))
        }
    }

    #[tokio::test]
    async fn an_expired_shared_turn_does_not_hold_owner_work() {
        check_expired_turn_queue(true).await;
    }

    #[tokio::test]
    async fn an_expired_owner_turn_still_holds_owner_work() {
        check_expired_turn_queue(false).await;
    }

    async fn check_expired_turn_queue(shared: bool) {
        use vis_engine::queue::{Admission, SessionQueue};
        use vis_gateway_core::turns::Sharing;

        let home = super::super::tests::Shadow::new();
        let path = home.0.join("db").to_string_lossy().into_owned();
        let (store, opened, worker) = NativeStore::start(path.clone(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let sid = store
            .call(|w| {
                w.db.session_create(&db::NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })
            })
            .await
            .unwrap();
        let owner = db::PendingOwner {
            owner_pid: Some(i64::from(std::process::id())),
            owner_started_at: None,
        };
        let mut queue = SessionQueue::new(sid.clone());
        let active = queue
            .submit(Admission {
                turn_id: "active".into(),
                now: 1,
                input: Submission {
                    request: "First request".into(),
                    sharing: shared.then(|| {
                        Sharing::new("space".into(), 1, std::sync::Arc::new(IgnoreHandoff))
                    }),
                    ..Default::default()
                },
                previews: Default::default(),
            })
            .unwrap()
            .turn;
        let claim = store
            .save_queue(
                sid.clone(),
                &queue,
                Some(Checkpoint::initial(&active, None)),
                Vec::new(),
                owner,
                None,
            )
            .await
            .unwrap()
            .unwrap();
        let queued = queue
            .submit(Admission {
                turn_id: "owner-next".into(),
                now: 2,
                input: Submission {
                    request: "Next request".into(),
                    ..Default::default()
                },
                previews: Default::default(),
            })
            .unwrap()
            .turn;
        assert_eq!(queued.status, Status::Queued);
        store
            .save_queue(sid.clone(), &queue, None, Vec::new(), owner, None)
            .await
            .unwrap();
        store.disown_pending_turns().await.unwrap();
        drop(store);
        worker.join().unwrap();

        let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let row = store
            .pending_turns()
            .await
            .unwrap()
            .turns
            .into_iter()
            .find(|row| row.kind == db::PendingKind::Parked)
            .unwrap();
        assert!(
            store
                .resume_turn(row, owner, Some(2))
                .await
                .unwrap()
                .is_none()
        );
        let run = Run {
            session_id: sid.clone(),
            turn_id: active.turn_id,
            run_id: claim.state_id.into_string(),
        };
        assert_eq!(
            settled(&store, &run).await.0,
            Some(db::TurnStatus::Interrupted)
        );
        let (turns, hold) = store.load_queue(sid.clone()).await.unwrap();
        assert_eq!(turns.len(), 1);
        assert_eq!(turns[0].turn_id, queued.turn_id);
        assert_eq!(
            hold.as_ref().map(|hold| hold.reason),
            (!shared).then_some(vis_contract::turns::QueuePauseReason::TurnInterrupted)
        );
        let mut restored = SessionQueue::new(sid);
        restored.restore(turns, hold);
        assert_eq!(
            restored.drain_idle(2).launch,
            shared.then_some(queued.turn_id)
        );
        drop(store);
        worker.join().unwrap();
    }

    #[tokio::test]
    async fn an_expired_row_that_another_owner_took_is_left_alone() {
        check_takeover(false, Some(2)).await;
    }

    #[tokio::test]
    async fn a_damaged_row_that_another_owner_took_is_left_alone() {
        check_takeover(true, None).await;
    }

    async fn check_takeover(damaged: bool, cutoff: Option<u64>) {
        let home = super::super::tests::Shadow::new();
        let path = home.0.join("db").to_string_lossy().into_owned();
        let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let run = parked(&store, 1, damaged).await;
        let stale = store.pending_turns().await.unwrap().turns.remove(0);
        let state = store
            .call({
                let run = run.clone();
                move |w| Ok(w.db.turn_states(&run.turn_id)?.pop().unwrap().state_id)
            })
            .await
            .unwrap();
        // Another gateway takes the row over between the listing and the resume. Its
        // process is gone again, so the stale row is the one that reaches the resume.
        let taken = db::PendingOwner {
            owner_pid: Some(4_000_000),
            owner_started_at: None,
        };
        assert!(
            store
                .call({
                    let stale = stale.clone();
                    move |w| w.db.swap_parked_run(&stale, &state, taken, "null")
                })
                .await
                .unwrap()
        );
        let resumed = store
            .resume_turn(
                stale,
                db::PendingOwner {
                    owner_pid: Some(i64::from(std::process::id())),
                    owner_started_at: None,
                },
                cutoff,
            )
            .await
            .unwrap();
        assert!(resumed.is_none());
        let mut left = store.pending_turns().await.unwrap().turns;
        assert_eq!(left.len(), 1);
        assert_eq!(left.remove(0).owner, taken);
        drop(store);
        worker.join().unwrap();
    }

    /// A routed step written on account `account`.
    fn routed(position: u64, account: &str) -> Step {
        serde_json::from_value(json!({
            "position":position,"turn_position":1,
            "assistant":text_message(Role::Assistant,format!("step {position}")),
            "input":[text_message(Role::User,"Context")],
            "forms":[],"follow_up":[text_message(Role::User,"Continue")],
            "selected_route":{"provider":"openai-codex","model":"astra"},
            "account":account,
        }))
        .unwrap()
    }

    /// The account of the session's last route.
    async fn account(store: &NativeStore, run: &Run) -> Option<String> {
        let sid = run.session_id.clone();
        store
            .session_last_route(sid)
            .await
            .unwrap()
            .unwrap()
            .account
    }

    #[tokio::test]
    async fn a_turn_cut_by_a_restart_keeps_the_account_of_its_first_step() {
        let home = super::super::tests::Shadow::new();
        let path = home.0.join("db").to_string_lossy().into_owned();
        let (store, opened, worker) = NativeStore::start(path.clone(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let run = parked(&store, 0, false).await;
        let step = vis_engine::driver::Record::Step(Box::new(routed(1, "acct-b")));
        assert!(
            store
                .turn_record(run.clone().into(), step, None, None, None, None)
                .await
                .unwrap()
                .0
        );
        drop(store);
        worker.join().unwrap();

        // The gateway restarts before the turn ends: the row already names the account.
        let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        assert_eq!(account(&store, &run).await.as_deref(), Some("acct-b"));
        // A later step on another account and the end of the turn keep the first account.
        let step = vis_engine::driver::Record::Step(Box::new(routed(2, "acct-c")));
        store
            .turn_record(run.clone().into(), step, None, None, None, None)
            .await
            .unwrap();
        let end = vis_engine::driver::Record::End {
            outcome: vis_engine::reducer::Outcome {
                status: vis_contract::turns::TurnSettledStatus::Completed,
                content: vec![],
                error: None,
                iteration_count: 2,
            },
            completed_at: 2,
        };
        store
            .turn_record(run.clone().into(), end, None, None, None, None)
            .await
            .unwrap();
        assert_eq!(account(&store, &run).await.as_deref(), Some("acct-b"));
        drop(store);
        worker.join().unwrap();
    }

    #[test]
    fn a_replay_row_is_written_without_a_tree_of_the_step() {
        let mut step: Step = serde_json::from_value(json!({
            "position": 1, "error": null, "follow_up": [],
            "assistant": Message::new(Role::Assistant, Vec::new()),
            "input": vec![text_message(Role::User, "Do it."); 40],
            "forms": vec![json!({
                "call": {"id": "c", "name": "eval", "input": {"code": "1"}}, "code": "1",
                "started_at": 1, "finished_at": 2,
                "result": {"stdout": "x".repeat(500), "error": null, "fatal": false, "attachments": []},
            }); 40],
        }))
        .unwrap();
        let (row, used) = vis_testkit::heap::used(|| replay_text(&mut step).unwrap());
        assert_eq!(recover_step(&row).unwrap(), step);
        // The marks, and a text that doubles until the row fits. A tree needs over 1000 requests.
        assert!(used.requests < 30, "{used:?}");
        assert!(used.bytes < 4 * row.len(), "{used:?} for {}", row.len());
    }

    #[test]
    fn recovery_drops_old_shell_updates_and_starts_with_an_empty_baseline() {
        let normal = text_message(
            Role::User,
            format!("{SHELL_UPDATE_HEADER}literal user text"),
        );
        let mut step: Step = serde_json::from_value(json!({
            "position": 1,
            "assistant": Message::new(Role::Assistant, Vec::new()),
            "forms": [], "follow_up": [],
            "input": [text_message(Role::User,"Shell · p1: running"),normal.clone()],
        }))
        .unwrap();
        let read = recover_step(&json!(step).to_string()).unwrap();
        assert_eq!(read.input[1], normal);
        step.input[0].parts.mark_context(1);
        let normal = normal.with_kind(vis_llm_providers::canonical::MessageKind::UserRequest);
        step.input[1] = normal.clone();
        let switch = ModelFallback {
            declined: Vec::new(),
            from: "a".into(),
            to: "b".into(),
            category: None,
        };
        step.routing_trace = vec![(&switch).into()];
        let row = replay_text(&mut step).unwrap();
        assert_eq!(step.routing_trace.len(), 1);
        let step = recover_step(&row).unwrap();
        assert_eq!(step.routing_trace, Vec::new());
        let mut row: Value = serde_json::from_str(&row).unwrap();
        row["replay_marks"] = json!([]);
        assert!(recover_step(&row.to_string()).is_err());
        assert_eq!(step.replay(None, None).first(), Some(&normal));
        assert_eq!(step.input, vec![normal]);
        assert_eq!(
            ShellSync::new(true)
                .prepare(1, 1, None, Default::default())
                .as_deref(),
            Some("Shell · none running")
        );
    }
}
