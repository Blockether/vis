//! A drain can park plain text before the first durable model step.
use super::{BrowserTurns, store};
use crate::{SqliteStore, ports::BrowserClock, sqlite::statement};
use serde_json::{Value, json};
use vis_core::{
    ApiError,
    ports::Clock,
    store::{StoreError::Failed, StoreResult},
    turns::Drain,
};
use vis_engine::{
    driver::{Record, Run, RunError},
    queue::{Event, Status, Turn},
    reducer::Outcome,
};

const FORMAT: &str = "browser-text-park-1";
const MAX_AGE_MS: u64 = 8 * 60 * 60 * 1000;
const SAFE: &str = "r.version=0 AND r.status='running' AND o.archived_at IS NULL
    AND o.goal IS NULL AND o.parent_state_id IS NULL AND q.council_entry_id IS NULL
    AND NOT EXISTS (SELECT 1 FROM session_turn_iteration i WHERE i.session_turn_state_id=r.id)
    AND NOT EXISTS (SELECT 1 FROM session_turn_state t WHERE t.session_turn_soul_id=q.id AND t.version>0)";

pub(super) fn plain(turn: &Turn) -> bool {
    turn.status == Status::Streaming
        && turn.request_kind == "user"
        && turn.cancelling_at.is_none()
        && turn.council_entry_id.is_none()
        && !turn.input.request.trim_start().starts_with('/')
        && turn.input.attachments.is_empty()
        && turn.input.comments.is_empty()
        && turn.input.extra_body.is_none()
        && turn.input.workspace.is_none()
        && turn.input.turn_features.is_none()
}

pub(super) async fn park(
    store: &SqliteStore,
    run: &Run,
    turn: &Turn,
    profile: &str,
) -> StoreResult<bool> {
    let payload =
        store::document(json!({"format":FORMAT,"profile":profile,"turn":turn,"input":turn.input}));
    let rows = store.queries(&[statement(&format!("INSERT INTO gateway_pending_turn(turn_id,session_id,kind,position,payload,updated_at)
        SELECT q.id,o.id,'parked',q.position,vis_pack_doc(?3),?4 FROM session_turn_state r
        JOIN session_turn_soul q ON q.id=r.session_turn_soul_id
        JOIN session_state st ON st.id=q.session_state_id JOIN session_soul o ON o.id=st.session_soul_id
        WHERE o.id=?1 AND q.id=?2 AND {SAFE} RETURNING turn_id"),
        json!([run.session_id,run.turn_id,payload,BrowserClock.wall_ms()]))]).await?;
    Ok(rows[0][0]["turn_id"].is_string())
}

async fn bookmarks(store: &SqliteStore, profile: &str) -> StoreResult<Vec<Turn>> {
    let rows = store
        .queries(&[statement(
            &format!(
                "SELECT p.session_id sid,p.turn_id tid,vis_doc(p.payload) doc
        FROM gateway_pending_turn p JOIN session_turn_state r ON r.session_turn_soul_id=p.turn_id
        JOIN session_turn_soul q ON q.id=p.turn_id JOIN session_state st ON st.id=q.session_state_id
        JOIN session_soul o ON o.id=st.session_soul_id AND o.id=p.session_id
        WHERE p.kind='parked' AND p.owner_pid IS NULL AND p.updated_at>=?1 AND {SAFE}"
            ),
            json!([BrowserClock.wall_ms().saturating_sub(MAX_AGE_MS)]),
        )])
        .await?;
    let turns = rows[0]
        .as_array()
        .ok_or(Failed)?
        .iter()
        .filter_map(|row| {
            let mut doc: Value = serde_json::from_str(row["doc"].as_str()?).ok()?;
            let payload = &mut doc["value"];
            if payload["format"] != FORMAT || payload["profile"] != profile {
                return None;
            }
            let mut turn: Turn = serde_json::from_value(payload["turn"].take()).ok()?;
            turn.input = serde_json::from_value(payload["input"].take()).ok()?;
            (row["sid"] == turn.session_id && row["tid"] == turn.turn_id && plain(&turn))
                .then_some(turn)
        })
        .collect();
    Ok(turns)
}

impl BrowserTurns {
    pub(super) async fn save_bookmark(&self, run: &Run, iterations: u64) -> Result<(), RunError> {
        let error = |_| RunError::Store("Cannot park the browser turn".into());
        if iterations == 0
            && let Some(profile) = self.profile()
        {
            let slot = self.slot(&run.session_id);
            let state = slot.lock().await;
            if let Some(turn) = state.queue.get(&run.turn_id).filter(|turn| plain(turn))
                && park(&self.0.store, run, turn, profile)
                    .await
                    .map_err(error)?
            {
                self.0.parked.set(self.0.parked.get() + 1);
                return Ok(());
            }
        }
        // If a step or a goal was saved during drain, do not replay its effects.
        let outcome = Outcome {
            status: Status::Cancelled,
            content: vec![],
            iteration_count: iterations,
            error: None,
        };
        let record = Record::End {
            outcome,
            completed_at: BrowserClock.wall_ms(),
        };
        if !store::record(&self.0, run, record, &Value::Null, None, Vec::new())
            .await
            .map_err(error)?
        {
            return Err(RunError::StaleRun);
        }
        self.publish(
            &run.session_id,
            Event::new(
                "turn.cancelled",
                json!({
                    "turn_id":run.turn_id,"status":"cancelled","reason":"shutdown"
                }),
            ),
        )
        .await
        .map_err(|_| RunError::Events("Cannot publish the cancelled browser turn".into()))
    }

    async fn wait_idle(&self, timeout_ms: u64) -> usize {
        let deadline = BrowserClock.monotonic_ms().saturating_add(timeout_ms);
        loop {
            let count = self.outstanding();
            let left = deadline.saturating_sub(BrowserClock.monotonic_ms());
            if count == 0 || left == 0 {
                return count;
            }
            BrowserClock.sleep(left.min(25)).await;
        }
    }

    pub(super) async fn drain_turns(&self, timeout: u64, grace: u64) -> Drain {
        self.0.draining.set(true);
        let forced = self.wait_idle(timeout).await;
        if forced > 0 {
            self.0.forcing.set(true);
            for run in self.0.running.borrow().values() {
                run.interrupt();
            }
        }
        let running = self.wait_idle(grace).await;
        Drain {
            parked: self.0.parked.get(),
            forced,
            running,
        }
    }

    pub(super) async fn restore_turns(&self) -> Result<(), ApiError> {
        let turns = match self.profile() {
            Some(profile) => bookmarks(&self.0.store, profile).await?,
            None => Vec::new(),
        };
        let keep = json!(turns.iter().map(|turn| &turn.turn_id).collect::<Vec<_>>()).to_string();
        // If boot stops before the state commit, the next boot finds the terminal row.
        for (sid, tid) in store::orphans(&self.0.store, &keep).await? {
            self.0
                .events
                .interrupt_orphan(&sid, &tid)
                .await
                .map_err(|_| super::failed())?;
        }
        // Claim the bookmarks before provider I/O.
        store::recover(&self.0.store, &keep).await?;
        for turn in turns {
            let sid = turn.session_id.clone();
            let slot = self.slot(&sid);
            let mut state = slot.lock().await;
            self.load_queue(&sid, &mut state).await?;
            let id = turn.turn_id.clone();
            if state.queue.restore_running(turn) {
                let _ = self.launch_next(&sid, &slot, &mut state, Some(id), true);
            }
        }
        Ok(())
    }
}
