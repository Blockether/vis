//! Each fact is known only from its last visible receipt.
use vis_contract::{
    context::{AppNote, AppNoteKind, Shell},
    shell::Interpreter,
};
use vis_engine::{
    context::ContextSync,
    fold::{Intent, Ledger},
};
use vis_gateway_core::services::ShellUpdate;

#[test]
fn mixed_receipts_survive_retries_and_fold_replacements() {
    for steps in [8, 19, 64, 10_000] {
        exercise(steps);
    }
}

fn make() -> Shell {
    Shell {
        command: "make".into(),
        shell: Interpreter::Bash,
        started_at: 0,
        uptime_ms: 0,
        idle_ms: 30_000,
        new_bytes: 0,
        is_tty: false,
    }
}

fn exercise(steps: u64) {
    let mut sync = ContextSync::new(false);
    let ledger = Ledger::default();
    let mut receipts: [Vec<(u64, bool)>; 3] = Default::default();
    let mut hidden = 0..=0;
    let mut was_running = false;
    let cadence = (steps / 32).max(4);

    for i in 1..=steps {
        if i.is_multiple_of(cadence) {
            hidden = i - 3..=i - 1;
            ledger.replace(vec![Intent {
                compaction: None,
                issued_turn: 7,
                issued_iteration: Some(i),
                gist: None,
                turns: Default::default(),
                scopes: hidden.clone().map(|n| format!("t7/i{n}")).collect(),
            }]);
        }
        let visible = receipts.each_ref().map(|log| {
            log.iter()
                .rev()
                .find(|(n, _)| !hidden.contains(n))
                .is_some_and(|(_, present)| *present)
        });

        let running = (i - 1) % 6 < 3;
        let goal = (i - 1) % 10 < 6;
        let note = (i - 1) % 14 < 8;
        let finished = was_running && !running;
        was_running = running;
        let mut sample = ShellUpdate::default();
        if running {
            sample.shells.rows.insert("p1".into(), make());
        }
        if finished {
            sample.finished.insert("p1".into(), Some(0));
        }
        sync.replace_apps(if note {
            vec![AppNote::new(AppNoteKind::App, "a".into(), "review".into())]
        } else {
            vec![]
        });

        let mut lines = Vec::new();
        if finished {
            lines.push("Shell · p1: finished · exit 0");
        } else if running != visible[0] {
            lines.push(if running {
                "Shell · p1: make · idle 30s"
            } else {
                "Shell · p1: removed"
            });
        }
        if goal && !visible[1] {
            lines.push("Goal: active");
        }
        if note && !visible[2] {
            lines.push("App · a: \"review\"");
        }
        if !goal && visible[1] {
            lines.push("Goal cleared");
        }
        if !note && visible[2] {
            lines.push("App · a: removed");
        }

        let expected = (!lines.is_empty()).then(|| lines.join("\n"));
        let prepare = |sync: &mut ContextSync| {
            sync.prepare(
                7,
                i,
                Some(&ledger),
                goal.then_some(vis_engine::context::GoalNote {
                    status: vis_engine::goal::Status::Active,
                    objective: None,
                }),
                sample.clone(),
            )
        };
        assert_eq!(prepare(&mut sync), expected, "step {i}");
        assert!(sync.confirm(i + 1, |_| true).is_none());
        assert!(sync.confirm(i, |_| false).is_none());
        assert_eq!(prepare(&mut sync), expected, "retry {i}");

        let mut included = false;
        let ack = sync.confirm(i, |text| {
            assert_eq!(Some(text), expected.as_deref());
            included = true;
            true
        });
        assert_eq!(included, expected.is_some(), "step {i}");
        assert_eq!(ack.is_some(), finished || running != visible[0]);
        if let Some(ack) = ack {
            assert_eq!(ack.finished, sample.finished);
            assert_eq!(ack.shells, sample.shells);
        }
        assert!(sync.confirm(i, |_| true).is_none());
        for (k, present) in [running, goal, note].into_iter().enumerate() {
            if present != visible[k] {
                receipts[k].push((i, present));
            }
        }
    }
}
