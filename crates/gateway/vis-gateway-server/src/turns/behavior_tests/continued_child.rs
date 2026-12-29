//! A leader continues a child that ended or that it cancelled.
use super::*;
use std::sync::atomic::Ordering;

/// A leader in a running turn, and one child of it.
struct Team {
    h: Harness,
    script: Arc<Script>,
    leader: String,
    turn: String,
    child: String,
}

impl Team {
    async fn start(home: &Home, script: Script) -> Self {
        let script = Arc::new(script);
        let (h, child) = team(home, &script).await;
        let agent = h.store.agent_get(child.clone()).await.unwrap().unwrap();
        let leader = agent.leader_id.to_string();
        script.hold("Done.");
        let turn = h.submit(&leader, json!({"request":"Lead."})).await;
        h.until(async || script.calls.lock().len() == 1).await;
        Self {
            turn: turn["turn_id"].as_str().unwrap().into(),
            h,
            script,
            leader,
            child,
        }
    }

    /// Start a turn of the child and wait for its model call.
    async fn work(&self) -> String {
        let calls = self.script.calls.lock().len();
        let turn = self
            .h
            .submit(&self.child, json!({"request":"Check."}))
            .await;
        self.h
            .until(async || self.script.calls.lock().len() > calls)
            .await;
        turn["turn_id"].as_str().unwrap().into()
    }

    async fn council(&self, name: &str, args: Value) -> Value {
        vis_gateway_core::testing::host_call(&self.h.gateway, &self.leader, &self.turn, name, args)
            .await
            .unwrap()
    }

    async fn ping(&self) -> Value {
        let args = json!({"content":"Check again.","ping":[self.child]});
        self.council("council.publish", args).await
    }

    async fn row(&self) -> Agent {
        let row = self.h.store.agent_get(self.child.clone()).await;
        row.unwrap().unwrap()
    }

    /// Wait until the child completed its work after the third model call of the team.
    async fn followed_up(&self) {
        self.h
            .until(async || {
                let row = self.row().await;
                let done = row.status == AgentStatus::Completed && row.finished_at.is_some();
                done && self.script.calls.lock().len() == 3
            })
            .await;
    }

    /// Mark the running turn of the child as cancelled, but do not stop it yet.
    async fn mark_cancelled(&self, slot: &mut Session, turn: &str) -> Arc<Cancel> {
        slot.queue.cancel_turn(turn, 1_000).unwrap();
        self.h
            .store
            .agent_patch(self.child.clone(), AgentStatus::Cancelled.into())
            .await
            .unwrap();
        slot.live.as_ref().unwrap().1.clone()
    }

    async fn stop(self) {
        self.script.reply("Done.");
        self.script.release.notify_waiters();
        self.h
            .until(async || status(&self.h, &self.leader, &self.turn).await == "completed")
            .await;
        self.h.stop().await;
    }
}

#[test]
fn a_ping_before_the_cancelled_turn_settles_starts_the_next_turn() {
    run(async {
        let home = Home::new();
        let t = Team::start(&home, Script::default()).await;
        t.script.hold("Old.");
        t.script.reply("Checked again.");
        let old = t.work().await;
        let state = t.h.turns.session(&t.child);
        let cancel = t.mark_cancelled(&mut *state.lock().await, &old).await;
        // The run leaves Council before it settles.
        t.h.turns
            .0
            .runs
            .lock()
            .active
            .get_mut(&t.child)
            .unwrap()
            .council = None;
        let entry = t.ping().await;
        assert_eq!(entry["tasks"][0]["session_id"], t.child.as_str(), "{entry}");
        cancel.stop();
        t.followed_up().await;
        assert_eq!(status(&t.h, &t.child, &old).await, "cancelled");
        t.stop().await;
    });
}

#[test]
fn a_ping_after_the_cancelled_turn_settles_survives_its_late_finish() {
    run(async {
        let home = Home::new();
        let t = Team::start(&home, Script::default()).await;
        t.script.hold("Old.");
        t.script.reply("Checked again.");
        t.work().await;
        t.h.host.hold_end.store(true, Ordering::SeqCst);
        t.council("council.cancel", json!({"task":t.child})).await;
        // The queue of the child is settled, and the end of its agent waits.
        t.h.until(async || !t.h.host.hold_end.load(Ordering::SeqCst))
            .await;
        let entry = t.ping().await;
        assert_eq!(entry["tasks"][0]["session_id"], t.child.as_str(), "{entry}");
        t.followed_up().await;
        t.h.host.end.notify_one();
        tokio::time::sleep(Duration::from_millis(50)).await;
        t.followed_up().await;
        t.stop().await;
    });
}

/// A tool that needs time to stop.
#[derive(Default)]
struct SlowStop {
    started: AtomicBool,
    release: Notify,
}
impl Tools for SlowStop {
    fn run(&self, _: Invocation) -> BoxFuture<'_, ToolResult> {
        Box::pin(async { ToolResult::default() })
    }
    fn run_cancellable<'a>(
        &'a self,
        _: Invocation,
        _: &'a Cancel,
    ) -> BoxFuture<'a, Option<ToolResult>> {
        Box::pin(async {
            if !self.started.swap(true, Ordering::SeqCst) {
                self.release.notified().await;
            }
            Some(ToolResult::default())
        })
    }
}

fn slow(tools: &Arc<SlowStop>) -> Script {
    Script {
        tools: Some(tools.clone()),
        tool_output: Some(String::new()),
        ..Default::default()
    }
}

#[test]
fn a_ping_while_the_cancelled_tool_stops_starts_the_next_turn() {
    run(async {
        let home = Home::new();
        let tools = Arc::new(SlowStop::default());
        let t = Team::start(&home, slow(&tools)).await;
        t.script.call("wait()");
        t.script.reply("Checked again.");
        t.work().await;
        t.h.until(async || tools.started.load(Ordering::SeqCst))
            .await;
        t.council("council.cancel", json!({"task":t.child})).await;
        let entry = t.ping().await;
        assert_eq!(entry["tasks"][0]["session_id"], t.child.as_str(), "{entry}");
        tools.release.notify_one();
        t.followed_up().await;
        t.stop().await;
    });
}

impl Team {
    /// Move the leader to a new folder with a project of its own.
    async fn move_leader(&self, home: &Home) -> (Option<String>, Option<String>) {
        let root = home.0.join("moved").to_string_lossy().into_owned();
        let store = &self.h.store;
        let project = store
            .project_ensure(None, root.clone(), "Moved".into())
            .await
            .unwrap();
        store
            .session_change_root(self.leader.clone(), root.clone())
            .await
            .unwrap();
        (Some(root), Some(project.id))
    }

    /// The root and the project of a session.
    async fn scope(&self, sid: &str) -> (Option<String>, Option<String>) {
        let facts = self.h.store.session_scope(sid.into()).await;
        let facts = facts.unwrap().unwrap();
        (facts.root, facts.project_id)
    }

    fn last_scope(&self) -> (Option<String>, Option<String>) {
        self.script.scopes.lock().last().cloned().unwrap()
    }

    async fn completed(&self) {
        self.h
            .until(async || {
                let row = self.row().await;
                row.status == AgentStatus::Completed && row.finished_at.is_some()
            })
            .await;
    }

    fn releases(&self) -> usize {
        let released = self.h.host.released.lock();
        released.iter().filter(|id| **id == self.child).count()
    }
}

#[test]
fn a_waiting_follow_up_starts_in_the_new_root_of_the_leader() {
    run(async {
        let home = Home::new();
        let tools = Arc::new(SlowStop::default());
        let t = Team::start(&home, slow(&tools)).await;
        t.script.call("wait()");
        t.script.reply("Checked again.");
        t.work().await;
        t.h.until(async || tools.started.load(Ordering::SeqCst))
            .await;
        t.council("council.cancel", json!({"task":t.child})).await;
        t.ping().await;
        let moved = t.move_leader(&home).await;
        tools.release.notify_one();
        t.followed_up().await;
        assert_eq!(t.last_scope(), moved);
        assert_eq!(t.scope(&t.child).await, moved);
        t.stop().await;
    });
}

#[test]
fn a_message_of_a_person_starts_the_child_in_the_new_root() {
    run(async {
        let home = Home::new();
        let t = Team::start(&home, Script::default()).await;
        let moved = t.move_leader(&home).await;
        t.script.reply("Checked.");
        t.work().await;
        t.completed().await;
        assert_eq!(t.last_scope(), moved);
        assert_eq!(t.scope(&t.child).await, moved);
        // The move releases the host of the old root, and so does the end of the child.
        assert_eq!(t.releases(), 2);
        t.stop().await;
    });
}

#[test]
fn a_working_child_keeps_its_root_when_the_leader_moves() {
    run(async {
        let home = Home::new();
        let tools = Arc::new(SlowStop::default());
        let t = Team::start(&home, slow(&tools)).await;
        let before = t.scope(&t.child).await;
        t.script.call("wait()");
        t.script.reply("Checked.");
        t.work().await;
        t.h.until(async || tools.started.load(Ordering::SeqCst))
            .await;
        t.move_leader(&home).await;
        tools.release.notify_one();
        t.followed_up().await;
        assert_eq!(t.last_scope(), before);
        assert_eq!(t.scope(&t.child).await, before);
        t.stop().await;
    });
}

#[test]
fn a_child_in_the_root_of_its_leader_is_not_moved() {
    run(async {
        let home = Home::new();
        let t = Team::start(&home, Script::default()).await;
        let before = t.scope(&t.leader).await;
        t.script.reply("Checked.");
        t.work().await;
        t.completed().await;
        t.script.reply("Checked again.");
        t.ping().await;
        t.followed_up().await;
        assert_eq!(t.last_scope(), before);
        assert_eq!(t.releases(), 2);
        t.stop().await;
    });
}

#[test]
fn a_ping_after_the_leader_moved_continues_the_child_in_the_new_root() {
    run(async {
        let home = Home::new();
        let t = Team::start(&home, Script::default()).await;
        t.script.reply("Checked.");
        t.work().await;
        t.completed().await;
        let moved = t.move_leader(&home).await;
        t.script.reply("Checked again.");
        let entry = t.ping().await;
        assert_eq!(entry["tasks"][0]["session_id"], t.child.as_str(), "{entry}");
        t.followed_up().await;
        assert_eq!(t.last_scope(), moved);
        t.stop().await;
    });
}

/// The team, whose child has stored its turn. The end of its agent row waits for `end`.
async fn ending(home: &Home) -> Team {
    let t = Team::start(home, Script::default()).await;
    t.h.host.hold_end.store(true, Ordering::SeqCst);
    t.script.reply("Checked.");
    let turn = t.work().await;
    t.h.until(async || !t.h.host.hold_end.load(Ordering::SeqCst))
        .await;
    assert_eq!(status(&t.h, &t.child, &turn).await, "completed");
    assert_eq!(t.row().await.status, AgentStatus::Running);
    t
}

#[test]
fn a_stop_waits_until_the_agent_of_an_ended_child_has_ended() {
    run(async {
        let home = Home::new();
        let t = ending(&home).await;
        let (stopped, ()) = tokio::join!(t.h.turns.shutdown(), async {
            // The turn of the leader parks. Only the end of the child is left.
            t.h.until(async || t.h.turns.running_count() == 0).await;
            t.h.host.end.notify_one();
        });
        stopped.unwrap();
        assert_eq!(t.row().await.status, AgentStatus::Completed);
        t.h.stop().await;
    });
}

#[test]
fn a_start_ends_the_agent_of_a_child_whose_turn_ended_before_a_crash() {
    run(async {
        let home = Home::new();
        let t = ending(&home).await;
        let (leader, child) = (t.leader.clone(), t.child.clone());
        // A crash cuts each task where it stands.
        t.h.turns.stop_tasks().await;
        t.h.turns.0.runs.lock().active.clear();
        t.h.stop().await;

        const LATE: u64 = 1 << 50;
        let script = Arc::new(Script::default());
        let factories = Scripted {
            script: script.clone(),
            titles: false,
        };
        let h = Harness::start(&home, factories, "{}").await;
        h.clock.0.store(LATE, Ordering::SeqCst);
        Turns::restore(&h.turns).await.unwrap();
        let row = h.store.agent_get(child).await.unwrap().unwrap();
        assert_eq!(row.status, AgentStatus::Completed);
        assert_eq!(row.result.as_deref(), Some("Checked."));
        // The time without a gateway is no work of the child.
        assert!(row.finished_at.unwrap() < LATE, "{row:?}");
        let team = h.store.session_get(leader).await.unwrap().unwrap().team;
        assert_eq!((team.active, team.total), (0, 1));
        h.stop().await;
    });
}
