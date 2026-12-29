//! Drain the host and resume its stored model turns after restart.

use super::*;
use crate::discovery::pid_alive;
use crate::store::{restart::Replay, turns::stored_step};
use std::collections::BTreeSet;
use std::sync::atomic::Ordering;
use vis_engine::transcript::Step;
use vis_store::{PendingKind, PendingTurn};

impl NativeTurns {
    /// Wait until no turn runs and each ended one is settled. Returns how many are left.
    async fn wait_until_idle(&self, duration: u64) -> usize {
        let clock = &self.0.clock;
        let deadline = clock.monotonic_ms().saturating_add(duration);
        let idle = self.0.runs.lock().idle.clone();
        loop {
            // Listen before the count: the last run can end between the two.
            let mut told = std::pin::pin!(idle.notified());
            told.as_mut().enable();
            let running = self.0.runs.lock().unsettled();
            let left = deadline.saturating_sub(clock.monotonic_ms());
            if running == 0 || left == 0 {
                return running;
            }
            tokio::select! {
                () = told => (),
                () = clock.sleep(left) => (),
            }
        }
    }

    /// A task that still runs can start another one before it stops.
    pub(super) async fn stop_tasks(&self) {
        loop {
            let mut tasks = self.0.tasks.take();
            if tasks.is_empty() {
                return;
            }
            tasks.shutdown().await;
        }
    }

    pub(super) async fn drain_turns(&self, timeout: u64, grace: u64) -> Result<Drain, ApiError> {
        self.0.runs.lock().draining = true;
        self.wait_until_idle(timeout).await;
        for warmer in self.0.warmers.lock().values() {
            warmer.disarm();
        }
        let forced = {
            let mut runs = self.0.runs.lock();
            let forced = runs.running();
            runs.force_park |= forced != 0;
            for run in runs.active.values() {
                run.cancel.force_park();
            }
            forced
        };
        let running = self.wait_until_idle(grace).await;
        Ok(Drain {
            parked: self.0.runs.lock().parked,
            forced,
            running,
        })
    }

    /// Go on with the work of the last gateway. A client sees each saved queue and its pause at
    /// once. The turns need the keys and the tools of the login shell, so only they wait for it.
    pub(super) async fn restore_turns(&self) -> Result<(), ApiError> {
        if !login::is_pending() {
            return self.recover().await;
        }
        self.load_saved().await?;
        let host = Arc::downgrade(&self.0);
        self.0.tasks.lock().spawn(async move {
            login::ready().await;
            // A gateway that ends opens the wait too. The next one starts these turns.
            let Some(this) = host.upgrade().map(Self).filter(|this| !this.draining()) else {
                return;
            };
            if let Some(gateway) = this.gateway() {
                gateway.services().providers.ready().await;
            }
            if let Err(error) = this.recover().await {
                glog!("Cannot restore pending turns: {error:?}");
            }
            let ids: Vec<_> = this.0.sessions.lock().keys().cloned().collect();
            for sid in ids {
                this.start_queued(&sid, false).await;
            }
        });
        Ok(())
    }

    /// Start the first message of a queue that waited. One that cannot start stops no other.
    async fn start_queued(&self, sid: &str, is_new_owner: bool) {
        if let Err(error) = self.drain_queue(sid, is_new_owner).await {
            glog!(session = sid; "Cannot start a queued turn: {error:?}");
        }
    }

    /// A new owner also saves a queue that starts nothing, so that its rows name this process.
    async fn drain_queue(&self, sid: &str, is_new_owner: bool) -> Result<(), ApiError> {
        let state = self.session(sid);
        let mut slot = state.lock().await;
        if !slot.loaded || slot.queue.running().is_some() || slot.queue.queued().next().is_none() {
            return Ok(());
        }
        let facts = self.0.store.session_get(sid.to_owned()).await?;
        let Some(facts) = facts else {
            return Ok(());
        };
        if !has_seat(&facts) {
            glog!(session = sid; "The person of this session has no access. Its work stays stopped.");
            return Ok(());
        }
        let mut queue = slot.queue.clone();
        queue.set_draining(self.draining());
        let effects = queue.drain_idle(self.wall_ms());
        if !is_new_owner && effects.launch.is_none() && effects.events.is_empty() {
            return Ok(());
        }
        self.transition(&mut slot, queue, effects, &facts, state.clone())
            .await?;
        Ok(())
    }

    async fn recover(&self) -> Result<(), ApiError> {
        self.load_pending().await?;
        if self.0.waiting_for_owner.load(Ordering::SeqCst) {
            let host = Arc::downgrade(&self.0);
            self.0.tasks.lock().spawn(async move {
                loop {
                    tokio::time::sleep(std::time::Duration::from_secs(1)).await;
                    let Some(inner) = host.upgrade() else { return };
                    let this = Self(inner);
                    if this.draining() || !this.0.waiting_for_owner.load(Ordering::SeqCst) {
                        return;
                    }
                    if let Err(error) = this.load_pending().await {
                        glog!("Cannot retry turn recovery: {error:?}");
                    }
                }
            });
        }
        Ok(())
    }

    /// End each child whose gateway died between the end of its turn and the end of its agent.
    /// Its leader gets the slot back.
    async fn end_left_children(&self) -> Result<(), ApiError> {
        let Some(gw) = self.gateway() else {
            return Ok(());
        };
        for left in crate::store::agents::of_ended_turns(&self.0.store).await? {
            let child: Agent = left.agent.into();
            let sid = child.session_id.as_str();
            glog!(session = sid; "The agent ends now. Its last turn ended before this start.");
            // One child that cannot end does not stop the start.
            if let Err(error) = agents::finish(&gw, sid, &child, left.status, left.ended_at).await {
                glog!(session = sid; "Subagent finish failed: {error:?}");
            }
        }
        Ok(())
    }

    /// Read the saved queues. Gives the saved work without the sessions that another live
    /// gateway still has.
    async fn load_saved(&self) -> Result<Vec<PendingTurn>, ApiError> {
        let saved = self.0.store.pending_turns().await?;
        let mut turns = saved.turns;
        let is_foreign = |row: &PendingTurn| {
            row.owner != self.0.owner && row.owner.owner_pid.is_some_and(pid_alive)
        };
        let live_foreign: BTreeSet<_> = turns
            .iter()
            .filter(|row| is_foreign(row))
            .map(|row| row.session_id.clone())
            .collect();
        self.0
            .waiting_for_owner
            .store(!live_foreign.is_empty(), Ordering::SeqCst);
        turns.retain(|row| !live_foreign.contains(&row.session_id));
        let mut sessions: BTreeSet<_> = saved.holds.into_keys().collect();
        sessions.retain(|sid| !live_foreign.contains(sid));
        sessions.extend(turns.iter().map(|row| row.session_id.clone()));
        for sid in sessions {
            let state = self.session(&sid);
            let mut slot = state.lock().await;
            self.load(&mut slot, &sid).await?;
            slot.resumes = slot.queue.running().is_none()
                && turns.iter().any(|row| {
                    row.session_id == sid
                        && row.kind == PendingKind::Parked
                        && row.owner != self.0.owner
                });
        }
        Ok(turns)
    }

    async fn load_pending(&self) -> Result<(), ApiError> {
        let saved = self.load_saved().await?;
        let cutoff = self.resume_cutoff().await;
        let mut queued = BTreeMap::<_, bool>::new();
        for row in saved {
            // Hold the claim until the resumed turn is active.
            let claimed = self.claim();
            if claimed.is_none() {
                continue;
            }
            let sid = row.session_id.clone();
            if row.kind == PendingKind::Queued {
                *queued.entry(sid).or_default() |= row.owner != self.0.owner;
                continue;
            }
            if row.owner == self.0.owner {
                continue;
            }
            let state = self.session(&sid);
            let mut slot = state.lock().await;
            slot.resumes = false;
            if slot.queue.running().is_some() {
                continue;
            }
            let Some(facts) = self.0.store.session_get(sid.clone()).await? else {
                continue;
            };
            if !has_seat(&facts) {
                glog!(session = sid; "The person of this session has no access. Its work stays stopped.");
                continue;
            }
            if let Some(recovered) = self.0.store.resume_turn(row, self.0.owner, cutoff).await? {
                let turn = recovered.checkpoint.turn;
                if !slot.queue.restore_running(turn.clone()) {
                    continue;
                }
                let facts = turn_facts(&facts, &turn).unwrap_or(facts);
                let mut execution = self
                    .0
                    .factories
                    .build(&facts, &turn, self.warmer(&sid))
                    .await?;
                execution.route = recovered.checkpoint.route;
                self.launch(
                    facts,
                    state.clone(),
                    turn,
                    recovered.state_id,
                    execution,
                    Some(recovered.replay),
                );
            }
        }
        if !self.0.waiting_for_owner.load(Ordering::SeqCst) {
            // After the loop above: a parked turn that cannot go on ends there.
            self.end_left_children().await?;
        }
        for (sid, is_new_owner) in queued {
            self.start_queued(&sid, is_new_owner).await;
        }
        Ok(())
    }

    /// The steps of the stopped run in order. A step without a saved model call keeps the
    /// messages that it received and the calls that the stop cut.
    pub(super) async fn resumed_steps(
        &self,
        run: &Run,
        turn: u64,
        replay: Replay,
        tool: Option<&str>,
        source_key: &str,
        accepts_audio: &(dyn Fn(&str) -> bool + Sync),
    ) -> Vec<Step> {
        let mut steps = replay.steps;
        for mut step in replay.unfinished {
            let mut input = Vec::with_capacity(step.user_input.len());
            for row in std::mem::take(&mut step.user_input) {
                let id = row.queued_turn_id.as_str();
                let files = self
                    .0
                    .store
                    .sent_files(run.session_id.clone(), id.to_owned())
                    .await
                    .unwrap_or_else(|error| {
                        glog!(session = run.session_id; "Cannot read the files of message {id}: {error:?}");
                        Vec::new()
                    });
                input.push(
                    self.sent_message(
                        run,
                        id,
                        &crate::store::turns::authors::framed(row.author.as_ref(), &row.request),
                        files,
                        accepts_audio,
                    )
                    .await,
                );
            }
            if step.forms.is_empty() {
                // The model writes this text again.
                step.assistant_prose = None;
            }
            steps.push(stored_step(step, turn, tool, source_key, input));
        }
        steps.sort_by_key(|step| step.position);
        steps
    }

    async fn resume_cutoff(&self) -> Option<u64> {
        let gw = self.gateway()?;
        let config = &gw.services().configuration;
        let mut paths = config.paths.clone();
        paths.root = None;
        let raw = vis_config::Config::read(
            config.files.clone(),
            paths,
            vis_config::ConfigSources::default(),
        )
        .await
        .ok()
        .map(|config| config.global_raw());
        let settings: Settings = raw.map(foreign::view).unwrap_or_default();
        let hours = match settings.toggles.turn_resume_limit.as_deref() {
            Some("no limit") => return None,
            Some("1 hour") => 1,
            Some("4 hours") => 4,
            Some("24 hours") => 24,
            _ => 8,
        };
        self.wall_ms().checked_sub(hours * 3_600_000)
    }
}

/// The setting that limits which turns resume after a restart.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Settings {
    #[serde(deserialize_with = "foreign::object")]
    toggles: Toggles,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Toggles {
    #[serde(deserialize_with = "foreign::filled")]
    turn_resume_limit: Option<String>,
}

/// Whether the host gave the folder of this session to its member. The owner needs none.
pub(super) fn has_seat(facts: &SessionFacts) -> bool {
    if !crate::host::project_work::current(facts) {
        return false;
    }
    #[cfg(feature = "identity-bootstrap")]
    let belongs = crate::host::runtime::member::belongs;
    #[cfg(not(feature = "identity-bootstrap"))]
    let belongs = |_: &str, _: &str| false;
    let folder = facts.root.as_deref().zip(facts.session.owner_id.as_deref());
    !facts.is_member() || folder.is_some_and(|(root, owner)| belongs(root, owner))
}
