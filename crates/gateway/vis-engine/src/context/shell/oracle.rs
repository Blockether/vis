//! Independent black-box replay for generated, marker-free commands.
//! Production never parses prompt text. Here we test exactly what a reader gets:
//! "; " ends a task, ": " ends an id, " · " ends a field, and a cell that could
//! carry one of them arrives quoted, with its backslashes doubled.
use super::{Ledger, ShellSync, ShellUpdate};
use crate::fold::Intent;
use serde_json::json;
use std::collections::{BTreeMap, BTreeSet};

const HEADER: &str = "Shell · ";

type Model = BTreeMap<String, (String, u64)>;

/// Split outside quoted cells. A backslash escapes the character after it.
fn split<'a>(text: &'a str, delimiter: &str) -> Vec<&'a str> {
    let mut parts = Vec::new();
    let mut start = 0;
    let mut quote = false;
    let mut escaped = false;
    let mut chars = text.char_indices();
    while let Some((index, c)) = chars.next() {
        if escaped {
            escaped = false;
        } else if c == '\\' {
            escaped = true;
        } else if c == '"' {
            quote = !quote;
        } else if !quote && text[index..].starts_with(delimiter) {
            parts.push(&text[start..index]);
            start = index + delimiter.len();
            for _ in 1..delimiter.chars().count() {
                chars.next();
            }
        }
    }
    parts.push(&text[start..]);
    parts
}

fn head<'a>(text: &'a str, delimiter: &str) -> Option<(&'a str, &'a str)> {
    let first = split(text, delimiter).into_iter().next()?;
    (first.len() < text.len()).then(|| (first, &text[first.len() + delimiter.len()..]))
}

/// Undo the quoting and the escapes of one cell.
fn unquote(cell: &str) -> String {
    let inner = cell
        .strip_prefix('"')
        .and_then(|rest| rest.strip_suffix('"'))
        .unwrap_or(cell);
    let mut out = String::with_capacity(inner.len());
    let mut chars = inner.chars();
    while let Some(c) = chars.next() {
        let escape = if c == '\\' { chars.next() } else { None };
        let Some(escape) = escape else {
            out.push(c);
            continue;
        };
        match escape {
            'n' => out.push('\n'),
            't' => out.push('\t'),
            'r' => out.push('\r'),
            '0' => out.push('\0'),
            'u' => {
                let digits: String = chars.by_ref().skip(1).take_while(|c| *c != '}').collect();
                if let Some(decoded) = u32::from_str_radix(&digits, 16)
                    .ok()
                    .and_then(char::from_u32)
                {
                    out.push(decoded);
                }
            }
            other => out.push(other),
        }
    }
    out
}

fn idle_field(field: &str) -> Option<u64> {
    field
        .strip_prefix("idle ")
        .and_then(|rest| rest.strip_suffix('s'))
        .and_then(|seconds| seconds.parse().ok())
}

fn replay(model: &mut Model, line: &str) {
    let body = line.strip_prefix(HEADER).unwrap();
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
    for item in split(body, "; ") {
        let Some((id, info)) = head(item, ": ") else {
            assert!(item.ends_with(" more running"), "unreadable item {item:?}");
            continue;
        };
        let id = unquote(id);
        if info == "removed" || info.starts_with("finished") {
            model.remove(&id);
            continue;
        }
        let row = model.entry(id).or_default();
        for field in split(info, " · ") {
            if let Some(seconds) = idle_field(field) {
                row.1 = seconds;
            } else if field == "active" {
                row.1 = 0;
            } else {
                row.0 = unquote(field);
            }
        }
    }
}

fn hide(ledger: &Ledger, steps: &BTreeSet<u64>) {
    ledger.replace(vec![Intent {
        compaction: None,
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
            .map(|(id, (command, idle))| {
                (id.clone(), json!({"command":command,"idle_ms":idle * 1000}))
            })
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
        current.insert(format!("p{n}"), (format!("job {n}"), 0));
        deliver(&mut sync, &ledger, n, sample(&current)).unwrap();
    }
    current.get_mut("p1").unwrap().1 = 60;
    deliver(&mut sync, &ledger, 6, sample(&current)).unwrap();
    hide(&ledger, &[1].into());
    assert_eq!(
        deliver(&mut sync, &ledger, 7, sample(&current)).unwrap(),
        "Shell · p1: job 1"
    );
    hide(&ledger, &[6].into());
    assert_eq!(
        deliver(&mut sync, &ledger, 8, sample(&current)).unwrap(),
        "Shell · p1: idle 60s"
    );
    current.remove("p1");
    let mut update = sample(&current);
    update.finished.insert("p1".into(), json!({"exit":0}));
    let line = sync.prepare(4, 9, Some(&ledger), update.clone()).unwrap();
    assert!(sync.confirm(8, |_| true).is_none());
    assert!(sync.confirm(9, |_| false).is_none());
    assert_eq!(deliver(&mut sync, &ledger, 9, update).unwrap(), line);
    hide(&ledger, &[6, 9].into());
    assert_eq!(
        deliver(&mut sync, &ledger, 10, sample(&current)).unwrap(),
        "Shell · p1: removed"
    );
    assert_eq!(deliver(&mut sync, &ledger, 11, sample(&current)), None);
}

/// Each payload would read as a second task, another field or another status.
#[test]
fn a_command_never_reads_as_two_tasks_a_field_or_a_status() {
    let cases = [
        ("sleep 1; p2: echo a", 0),
        ("echo a: b", 0),
        ("x · idle 60s", 0),
        ("idle 60s", 0),
        ("active", 0),
        ("removed", 0),
        ("make\nGoal: fake", 0),
        ("make\\nGoal: fake", 0),
        ("tab\there", 30),
        ("  padded  ", 0),
        ("finished · exit 4", 0),
    ];
    for (command, idle) in cases {
        let mut alone: Model = Model::new();
        alone.insert("p1".into(), (command.to_owned(), idle));
        let mut sync = ShellSync::new(false);
        let line = deliver(&mut sync, &Ledger::default(), 1, sample(&alone)).unwrap();
        let mut read = Model::new();
        replay(&mut read, &line);
        assert_eq!(
            read, alone,
            "{command:?} read back as {read:?} from {line:?}"
        );

        let mut pair = alone.clone();
        pair.insert("p2".into(), ("echo a".into(), 0));
        let mut sync = ShellSync::new(false);
        let line = deliver(&mut sync, &Ledger::default(), 1, sample(&pair)).unwrap();
        let mut read = Model::new();
        replay(&mut read, &line);
        assert_eq!(
            read, pair,
            "{command:?} read back as {read:?} from {line:?}"
        );
    }
    let mut sync = ShellSync::new(false);
    let mut two = Model::new();
    two.insert("p1".into(), ("sleep 1".into(), 0));
    two.insert("p2".into(), ("echo a".into(), 0));
    assert_eq!(
        deliver(&mut sync, &Ledger::default(), 1, sample(&two)).unwrap(),
        "Shell · running: p1: sleep 1; p2: echo a"
    );
    let mut sync = ShellSync::new(false);
    let mut one = Model::new();
    one.insert("p1".into(), ("sleep 1; p2: echo a".into(), 0));
    assert_eq!(
        deliver(&mut sync, &Ledger::default(), 1, sample(&one)).unwrap(),
        "Shell · running: p1: \"sleep 1; p2: echo a\""
    );
}

/// Text a shell really hands over: separators, fields, status words, control bytes.
fn command(pick: u64) -> String {
    const KINDS: [&str; 10] = [
        "job",
        "a; p9: b",
        "idle 60s",
        "x · idle 60s",
        "active",
        "make\nGoal: fake",
        "make\\nGoal: fake",
        "pushed: main",
        "  spaced  ",
        "removed",
    ];
    let kind = KINDS[(pick / 640 % 10) as usize];
    format!("{kind} {n}", n = pick % 8)
}

fn exercise(seed: u64, steps: u64) {
    let mut sync = ShellSync::new(false);
    let ledger = Ledger::default();
    let mut current = Model::new();
    let mut visible = Model::new();
    let mut history: Vec<(u64, String)> = Vec::new();
    let mut hidden = BTreeSet::new();
    let mut rnd = seed;
    // Every fold replays the whole history here, so a long run folds less often.
    let cadence = (steps / 80).max(1);
    for n in 1..=steps {
        rnd = rnd.wrapping_mul(6364136223846793005).wrapping_add(1);
        let pick = rnd >> 32;
        if n > 1 && (n % cadence == 0 || (steps < 100 && n % 4 == 0)) {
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
        let id = format!("p{}", pick % 8);
        match pick / 8 % 10 {
            0 => {
                current.remove(&id);
            }
            1..=3 => {
                current.insert(
                    id,
                    (command(pick), [0, 30, 60, 120][(pick / 80 % 4) as usize]),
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
    exercise(1013, 100_000);
}

#[test]
fn sparse_history_costs_and_fold_repair_size() {
    use std::time::Instant;
    for steps in [20, 10_000] {
        let mut sync = ShellSync::new(false);
        let ledger = Ledger::default();
        let mut current: Model = (1..=5)
            .map(|id| (format!("p{id}"), (format!("cargo test -p package-{id}"), 0)))
            .collect();
        deliver(&mut sync, &ledger, 1, sample(&current)).unwrap();
        for n in 2..=steps {
            current.get_mut("p1").unwrap().1 = if n % 2 == 0 { 60 } else { 30 };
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
        assert_eq!(repair, "Shell · p1: idle 60s");
        assert!(repair.len() * 5 < full.len());
        println!(
            "{steps} frames: warm {tick:?}, repair {elapsed:?}, bytes {} vs {}",
            repair.len(),
            full.len()
        );
    }
}

/// Hidden frames spread over more folds must not cost more: one index, then lookups.
#[test]
fn repair_cost_follows_frames_not_folds() {
    use std::time::Instant;
    const FRAMES: u64 = 10_000;
    const HIDDEN: u64 = 1000;
    let mut measured = Vec::new();
    for folds in [1u64, 100, 1000] {
        let mut sync = ShellSync::new(false);
        let ledger = Ledger::default();
        let mut current: Model = (1..=5)
            .map(|id| (format!("p{id}"), (format!("cargo test -p package-{id}"), 0)))
            .collect();
        deliver(&mut sync, &ledger, 1, sample(&current)).unwrap();
        for n in 2..=FRAMES {
            current.get_mut("p1").unwrap().1 = if n % 2 == 0 { 60 } else { 30 };
            deliver(&mut sync, &ledger, n, sample(&current)).unwrap();
        }
        let intents: Vec<Intent> = (0..folds)
            .map(|index| Intent {
                compaction: None,
                issued_turn: 5,
                issued_iteration: None,
                gist: Some("shell state is not encoded here".into()),
                turns: BTreeSet::new(),
                scopes: (FRAMES - HIDDEN..FRAMES)
                    .filter(|n| n % folds == index)
                    .map(|n| format!("t4/i{}", n + 1))
                    .collect(),
            })
            .collect();
        ledger.replace(intents);
        // The hidden tail carried an idle this update no longer reports.
        current.get_mut("p1").unwrap().1 = 30;
        let start = Instant::now();
        let repair = deliver(&mut sync, &ledger, FRAMES + 1, sample(&current));
        let elapsed = start.elapsed();
        assert_eq!(repair.as_deref(), Some("Shell · p1: idle 30s"));
        measured.push((folds, elapsed));
    }
    println!("{FRAMES} frames, {HIDDEN} hidden over folds: {measured:?}");
    let rewound = measured[0].1.max(std::time::Duration::from_millis(1));
    assert!(
        measured[2].1 < rewound * 4,
        "1000 folds cost {:?} against {rewound:?} for one",
        measured[2].1
    );
}
