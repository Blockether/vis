//! Durable launch data and settled model input for native turn recovery.

use super::*;
use crate::discovery::pid_alive;
use vis_engine::{
    driver::Run,
    queue::{Submission, Turn},
    transcript::Step,
};
use vis_providers::canonical::Route;

const OWNER: &str = "com.blockether.vis.internal.gateway.restart";
const ITERATION: &str = "rust-model-step";

pub(crate) struct Checkpoint {
    pub turn: Turn,
    input: Submission,
    pub route: Option<Route>,
    clean: bool,
    publisher_parked: bool,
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
            publisher_parked: false,
            resumes: 0,
            crashes: 0,
        }
    }

    fn encode(&self) -> Value {
        json!({"format":1,"turn":self.turn,"input":self.input,
            "route":self.route,"clean":self.clean,"publisher_parked":self.publisher_parked,
            "resumes":self.resumes,"crashes":self.crashes})
    }

    pub(super) fn pending(&self) -> db::PendingTurnInput {
        db::PendingTurnInput {
            turn_id: self.turn.turn_id.clone(),
            payload: self.encode(),
        }
    }

    fn read(row: &db::PendingTurn) -> Option<Self> {
        let mut body = row.payload.clone();
        if body["format"] != 1 {
            return None;
        }
        let mut turn: Turn = serde_json::from_value(body["turn"].take()).ok()?;
        if turn.turn_id != row.turn_id || turn.session_id != row.session_id {
            return None;
        }
        turn.input = serde_json::from_value(body["input"].take()).ok()?;
        Some(Self {
            input: turn.input.clone(),
            turn,
            route: serde_json::from_value(body["route"].take()).ok()?,
            clean: body["clean"].as_bool()?,
            publisher_parked: body
                .get("publisher_parked")
                .and_then(Value::as_bool)
                .unwrap_or(false),
            resumes: body["resumes"].as_u64()?,
            crashes: body["crashes"].as_u64()?,
        })
    }
}

pub(crate) struct Recovered {
    pub checkpoint: Checkpoint,
    pub state_id: String,
    pub steps: Vec<Step>,
}

pub(super) fn replay_step(run: &Run, step: &Step) -> db::Result<db::NewAggregate> {
    // The routing trace is a log. It goes to the log files, not into the replay row.
    let mut row = serde_json::to_value(step)?;
    if let Some(fields) = row.as_object_mut() {
        fields.remove("routing_trace");
    }
    Ok(db::NewAggregate {
        extension_id: OWNER.into(),
        aggregate_key: json!(step.position.to_string()),
        kind: json!(ITERATION),
        index_data: None,
        content: Some(row),
        scope: db::AggregateScope {
            session_soul_id: Some(run.session_id.clone()),
            session_turn_state_id: Some(run.run_id.clone()),
            ..Default::default()
        },
    })
}

fn recover_step(body: Value) -> db::Result<Step> {
    let mut step = serde_json::from_value::<Step>(body)?;
    step.clear_shell_input();
    Ok(step)
}

pub(super) fn replay_filter(sid: &str, state: &str) -> db::AggregateFilter {
    db::AggregateFilter {
        extension_id: Some(OWNER.into()),
        kind: Some(json!(ITERATION)),
        scope: db::AggregateScope {
            session_soul_id: Some(sid.into()),
            session_turn_state_id: Some(state.into()),
            ..Default::default()
        },
        limit: Some(-1),
        ..Default::default()
    }
}

pub(super) fn forget(db: &dyn db::Store, sid: &str, id: &str, state: &str) -> db::Result<()> {
    db.delete_pending_turn(id)?;
    db.extension_aggregate_delete(&replay_filter(sid, state))?;
    Ok(())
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
    checkpoint.publisher_parked = true;
    checkpoint.crashes = 0;
    db.swap_parked_run(&row, &run.run_id, row.owner, &checkpoint.encode())
}

impl NativeStore {
    pub(crate) fn publisher_parked(&self, sid: String, tid: String) -> StoreFuture<'_, bool> {
        self.call(move |w| {
            let Some(row) = w.db.parked_run(&tid)?.filter(|row| row.session_id == sid) else {
                return Ok(false);
            };
            Ok(Checkpoint::read(&row).is_some_and(|checkpoint| checkpoint.publisher_parked))
        })
    }

    pub(crate) fn pending_turns(&self) -> StoreFuture<'_, db::PendingTurns> {
        self.call(|w| w.db.list_pending_turns())
    }

    pub(crate) fn resume_turn(
        &self,
        row: db::PendingTurn,
        owner: db::PendingOwner,
        cutoff: Option<u64>,
    ) -> StoreFuture<'_, Option<Recovered>> {
        self.call(move |w| {
            if row.owner.owner_pid.is_some_and(pid_alive) {
                return Ok(None);
            };
            let Some(mut checkpoint) = Checkpoint::read(&row) else {
                return Ok(None);
            };
            let tid = &row.turn_id;
            let sid = &row.session_id;
            let mut versions = w.db.turn_states(tid)?.into_iter();
            let initial = versions.next();
            let stored = w.db.session_turn(sid, tid)?;
            let Some((initial, stored)) = initial.zip(stored) else {
                w.db.delete_pending_turn(tid)?;
                return Ok(None);
            };
            if versions.next().is_some() || stored.meta.status != db::TurnStatus::Running {
                forget(&*w.db, sid, tid, &initial.state_id)?;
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
                forget(&*w.db, sid, tid, &initial.state_id)?;
                w.db.interrupt_abandoned_run(sid, tid, &initial.state_id)?;
                return Ok(None);
            }
            let mut steps = Vec::new();
            for item in
                w.db.extension_aggregate_list(&replay_filter(sid, &initial.state_id))?
            {
                let Some(body) = item.content else {
                    return Err(db::Error::Invalid("Missing model replay data."));
                };
                steps.push(recover_step(body)?);
            }
            steps.sort_unstable_by_key(|step| step.position);
            if steps.len() as i64 != initial.iteration_count {
                return Err(db::Error::Invalid("Incomplete model replay data."));
            }
            checkpoint.turn.position = u64::try_from(stored.meta.position).ok();
            checkpoint.clean = false;
            checkpoint.publisher_parked = false;
            checkpoint.resumes = checkpoint.resumes.saturating_add(1);
            checkpoint.crashes = checkpoint.crashes.saturating_add(1);
            if !w
                .db
                .swap_parked_run(&row, &initial.state_id, owner, &checkpoint.encode())?
            {
                return Ok(None);
            }
            w.db.turn_merge_ctx(
                tid,
                &initial.state_id,
                [("session_shells".into(), json!({}))].into_iter().collect(),
            )?;
            Ok(Some(Recovered {
                checkpoint,
                steps,
                state_id: initial.state_id,
            }))
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_engine::{
        context::{SHELL_UPDATE_HEADER, shell_update},
        transcript::text_message,
    };
    use vis_providers::canonical::{Message, Role};

    #[test]
    fn recovery_drops_old_shell_updates_and_starts_with_an_empty_baseline() {
        let notice = format!(
            "{SHELL_UPDATE_HEADER}session[\"shells\"][\"t1\"] = {{}}\nShell finished (output data): old exit"
        );
        let normal = text_message(Role::User, "Queued request");
        let step = recover_step(json!({
            "position": 1,
            "assistant": Message::new(Role::Assistant, Vec::new()),
            "forms": [], "follow_up": [],
            "input": [text_message(Role::User, notice), normal.clone()],
        }))
        .unwrap();
        assert_eq!(step.replay(None, None).first(), Some(&normal));
        assert_eq!(step.input, vec![normal]);
        assert_eq!(
            shell_update(&Default::default(), false, true).as_deref(),
            Some("Shell context update:\nsession[\"shells\"] = {}")
        );
    }
}
