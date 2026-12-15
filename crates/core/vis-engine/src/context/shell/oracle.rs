//! Independent black-box replay for generated, delimiter-free commands only.
//! Production never parses prompt text. Here we test exactly what a reader gets.
use super::{Ledger, ShellSync, ShellUpdate};
use crate::fold::Intent;
use serde_json::json;
use std::collections::{BTreeMap, BTreeSet};

type Model = BTreeMap<String, (String, u64)>;

fn replay(model: &mut Model, line: &str) {
    let body = line.strip_prefix("Shell · ").unwrap();
    if body == "none running" {
        model.clear();
        return;
    }
    let body = if let Some(full) = body.strip_prefix("running: ") {
        model.clear();
        full
    } else {
        body
    };
    for item in body.split("; ") {
        let (id, info) = item.split_once(": ").unwrap();
        if info == "removed" || info.starts_with("finished") {
            model.remove(id);
            continue;
        }
        let row = model.entry(id.to_owned()).or_default();
        for field in info.split(" · ") {
            if let Some(n) = field.strip_prefix("idle ") {
                row.1 = n.strip_suffix('s').unwrap().parse().unwrap();
            } else if field == "active" {
                row.1 = 0;
            } else {
                row.0 = field.to_owned();
            }
        }
    }
}

fn hide(ledger: &Ledger, steps: &BTreeSet<u64>) {
    ledger.replace(vec![Intent {
        issued_turn: 4,
        issued_iteration: None,
        gist: Some("shell state is not encoded here".into()),
        turns: BTreeSet::new(),
        scopes: steps.iter().map(|n| format!("t4/i{n}")).collect(),
    }]);
}

fn sample(rows: &Model) -> ShellUpdate {
    ShellUpdate {
        shells: rows
            .iter()
            .map(|(id, (command, idle))| (id.clone(), json!({"command":command,"idle_s":idle})))
            .collect(),
        ..Default::default()
    }
}

fn deliver(sync: &mut ShellSync, ledger: &Ledger, i: u64, update: ShellUpdate) -> Option<String> {
    let line = sync.prepare(4, i, Some(ledger), update)?;
    assert!(sync.confirm(i, |s| s == line).is_some());
    Some(line)
}

#[test]
fn repair_only_the_missing_command_and_never_resend_an_exit() {
    let mut sync = ShellSync::new(false);
    let ledger = Ledger::default();
    let mut current = Model::new();
    for n in 1..=5 {
        current.insert(format!("t{n}"), (format!("job {n}"), 0));
        deliver(&mut sync, &ledger, n, sample(&current)).unwrap();
    }
    current.get_mut("t1").unwrap().1 = 60;
    deliver(&mut sync, &ledger, 6, sample(&current)).unwrap();
    hide(&ledger, &[1].into());
    assert_eq!(
        deliver(&mut sync, &ledger, 7, sample(&current)).unwrap(),
        "Shell · t1: job 1"
    );
    hide(&ledger, &[6].into());
    assert_eq!(
        deliver(&mut sync, &ledger, 8, sample(&current)).unwrap(),
        "Shell · t1: idle 60s"
    );
    current.remove("t1");
    let mut update = sample(&current);
    update.finished.insert("t1".into(), json!({"exit":0}));
    let line = sync.prepare(4, 9, Some(&ledger), update.clone()).unwrap();
    assert!(sync.confirm(8, |_| true).is_none());
    assert!(sync.confirm(9, |_| false).is_none());
    assert_eq!(deliver(&mut sync, &ledger, 9, update).unwrap(), line);
    hide(&ledger, &[6, 9].into());
    assert_eq!(
        deliver(&mut sync, &ledger, 10, sample(&current)).unwrap(),
        "Shell · t1: removed"
    );
    assert_eq!(deliver(&mut sync, &ledger, 11, sample(&current)), None);
}

fn exercise(seed: u64, steps: u64) {
    let mut sync = ShellSync::new(false);
    let ledger = Ledger::default();
    let mut current = Model::new();
    let mut visible = Model::new();
    let mut history: Vec<(u64, String)> = Vec::new();
    let mut hidden = BTreeSet::new();
    let mut rnd = seed;
    for n in 1..=steps {
        rnd = rnd.wrapping_mul(6364136223846793005).wrapping_add(1);
        let pick = rnd >> 32;
        if n > 1 && (n % 127 == 0 || (steps < 100 && n % 4 == 0)) {
            let end = 1 + pick % (n - 1);
            hidden.extend(end.saturating_sub(pick % 9).max(1)..=end);
            hide(&ledger, &hidden);
            visible.clear();
            for (step, line) in &history {
                if !hidden.contains(step) {
                    replay(&mut visible, line);
                }
            }
        }
        let id = format!("t{}", pick % 8);
        match pick / 8 % 10 {
            0 => {
                current.remove(&id);
            }
            1..=3 => {
                current.insert(
                    id,
                    (
                        format!("job {id_suffix}", id_suffix = pick % 8),
                        [0, 30, 60, 120][(pick / 80 % 4) as usize],
                    ),
                );
            }
            4 if n % 31 == 0 => current.clear(),
            _ => (),
        }
        let line = deliver(&mut sync, &ledger, n, sample(&current));
        assert_eq!(line.is_none(), visible == current, "seed {seed}, step {n}");
        if let Some(line) = line {
            replay(&mut visible, &line);
            history.push((n, line));
        }
        assert_eq!(visible, current, "seed {seed}, step {n}");
    }
    assert_eq!(sync.frames.len(), history.len());
}

#[test]
fn short_and_long_histories_match_independent_prompt_replay() {
    for seed in 0..1000 {
        exercise(seed, 12 + seed % 19);
    }
    exercise(437, 10_000);
}

#[test]
fn sparse_history_costs_and_fold_repair_size() {
    use std::time::Instant;
    for steps in [20, 10_000] {
        let mut sync = ShellSync::new(false);
        let ledger = Ledger::default();
        let mut current: Model = (1..=5)
            .map(|id| (format!("t{id}"), (format!("cargo test -p package-{id}"), 0)))
            .collect();
        deliver(&mut sync, &ledger, 1, sample(&current)).unwrap();
        for n in 2..=steps {
            current.get_mut("t1").unwrap().1 = if n % 2 == 0 { 60 } else { 30 };
            deliver(&mut sync, &ledger, n, sample(&current)).unwrap();
        }
        let warm: Vec<_> = (0..1000).map(|_| sample(&current)).collect();
        let start = Instant::now();
        for update in warm {
            assert!(deliver(&mut sync, &ledger, steps + 1, update).is_none());
        }
        let tick = start.elapsed() / 1000;
        assert_eq!(sync.frames.len(), steps as usize);
        hide(&ledger, &[steps].into());
        let input = sample(&current);
        let start = Instant::now();
        let repair = deliver(&mut sync, &ledger, steps + 1, input).unwrap();
        let elapsed = start.elapsed();
        let full = deliver(
            &mut ShellSync::new(true),
            &ledger,
            steps + 1,
            sample(&current),
        )
        .unwrap();
        assert_eq!(repair, "Shell · t1: idle 60s");
        assert!(repair.len() * 5 < full.len());
        println!(
            "{steps} frames: warm {tick:?}, repair {elapsed:?}, bytes {} vs {}",
            repair.len(),
            full.len()
        );
    }
}
