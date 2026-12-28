//! Percentiles, the table of a run and the comparison of two runs.

use std::collections::{BTreeMap, BTreeSet};
use std::io;

use serde::{Deserialize, Serialize};

/// The numbers of one repeat of one cell.
pub(super) type Metrics = BTreeMap<String, f64>;

/// The file of a run.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(super) struct Run {
    /// The version of the workload.
    pub(super) version: u64,
    pub(super) machine: String,
    pub(super) seed: u64,
    pub(super) window_ms: u64,
    pub(super) build: String,
    pub(super) profile: Option<String>,
    pub(super) commit: String,
    pub(super) date: String,
    /// The load average before each repeat.
    pub(super) load_before: Vec<f64>,
    pub(super) cells: Cells,
}

/// The repeats of each cell.
pub(super) type Cells = BTreeMap<String, Repeats>;

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub(super) struct Repeats {
    pub(super) runs: Vec<Repeat>,
}

/// One repeat of one cell.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(super) struct Repeat {
    /// Whether other programs were quiet.
    valid: bool,
    /// The cores that other programs used.
    foreign_cores: f64,
    metrics: Metrics,
}

/// A smaller difference comes from the timer and the scheduler.
const FLOOR_MS: f64 = 0.2;
/// The fewest valid repeats on each side that can show a change.
const MIN_RUNS: usize = 4;

/// Add the percentiles of `samples` in ms.
pub(super) fn percentiles(metrics: &mut Metrics, name: &str, mut samples: Vec<f64>) {
    samples.sort_unstable_by(f64::total_cmp);
    for (label, share) in [("p50", 50), ("p95", 95), ("p99", 99), ("max", 100)] {
        let rank = samples.len().saturating_mul(share).div_ceil(100);
        if let Some(value) = rank.checked_sub(1).and_then(|index| samples.get(index)) {
            metrics.insert(format!("{name}_ms.{label}"), round(*value));
        }
    }
}

pub(super) fn round(value: f64) -> f64 {
    (value * 1000.0).round() / 1000.0
}

/// The median and the range of the valid repeats of one metric.
#[derive(Clone, Copy, Debug, PartialEq)]
struct Spread {
    low: f64,
    median: f64,
    high: f64,
    runs: usize,
}

impl Repeats {
    pub(super) fn valid(&self) -> impl Iterator<Item = &Repeat> {
        self.runs.iter().filter(|run| run.valid)
    }
}

fn spread(cell: &Repeats, metric: &str) -> Option<Spread> {
    let values = cell.valid().filter_map(|run| run.metrics.get(metric));
    let mut values: Vec<f64> = values.copied().collect();
    values.sort_unstable_by(f64::total_cmp);
    let middle = values.len() / 2;
    let high = *values.get(middle)?;
    let median = if values.len().is_multiple_of(2) {
        f64::midpoint(*values.get(middle.checked_sub(1)?)?, high)
    } else {
        high
    };
    Some(Spread {
        low: *values.first()?,
        median,
        high: *values.last()?,
        runs: values.len(),
    })
}

impl Spread {
    /// A change is clear when no repeat of one side lies in the range of the other.
    fn verdict(self, new: Self, floor: f64) -> &'static str {
        if self.runs.min(new.runs) < MIN_RUNS {
            "too few valid runs"
        } else if (new.median - self.median).abs() < floor {
            "no clear change"
        } else if new.high < self.low {
            "lower"
        } else if new.low > self.high {
            "higher"
        } else {
            "no clear change"
        }
    }

    fn text(self) -> String {
        format!("{:.1} [{:.1}, {:.1}]", self.median, self.low, self.high)
    }
}

/// The columns of the short table: the title and the metric.
const COLUMNS: [(&str, &str); 10] = [
    ("probe p50", "probe_ms.p50"),
    ("probe p99", "probe_ms.p99"),
    ("probe max", "probe_ms.max"),
    ("list p95", "list_ms.p95"),
    ("text p50", "text_ms.p50"),
    ("text p99", "text_ms.p99"),
    ("turn+ p50", "turn_extra_ms.p50"),
    ("store wait", "store.work.wait_ms.mean"),
    ("main cpu", "cpu.main"),
    ("store cpu", "cpu.store"),
];

/// The medians of a run as text.
pub(super) fn table(run: &Run) -> String {
    let mut out = format!("{:<14}{:>6}", "cell", "valid");
    for (title, _) in COLUMNS {
        out.push_str(&format!("{title:>11}"));
    }
    for (name, cell) in &run.cells {
        let valid = cell.valid().count();
        out.push_str(&format!("\n{name:<14}{valid:>4}/{}", cell.runs.len()));
        for (_, metric) in COLUMNS {
            let value = spread(cell, metric).map_or_else(
                || "-".into(),
                |s| {
                    format!(
                        "{:.*}",
                        if metric.starts_with("cpu") { 3 } else { 1 },
                        s.median
                    )
                },
            );
            out.push_str(&format!("{value:>11}"));
        }
    }
    out
}

/// Say for each metric if `new` differs from `old` by more than the spread of the repeats.
pub(super) fn compare(old: &Run, new: &Run) -> io::Result<String> {
    let number = |key, old: u64, new: u64| (key, old.to_string(), new.to_string());
    for (key, old, new) in [
        number("version", old.version, new.version),
        ("machine", old.machine.clone(), new.machine.clone()),
        number("seed", old.seed, new.seed),
        number("window_ms", old.window_ms, new.window_ms),
    ] {
        if old != new {
            let text = format!("The runs differ in {key}: {old} and {new}.");
            return Err(io::Error::other(text));
        }
    }
    let side = |run: &Run| format!("{} {}", run.commit, run.profile.as_deref().unwrap_or("?"));
    let mut out = format!(
        "median [lowest, highest] of the valid repeats\nold: {}\nnew: {}",
        side(old),
        side(new)
    );
    for (name, cell) in &old.cells {
        let Some(other) = new.cells.get(name) else {
            continue;
        };
        out.push_str(&format!("\n\n{name}"));
        for metric in names(cell) {
            let (Some(a), Some(b)) = (spread(cell, metric), spread(other, metric)) else {
                continue;
            };
            let floor = if metric.contains("_ms") {
                FLOOR_MS
            } else {
                0.01
            };
            let verdict = a.verdict(b, floor);
            let (a, b) = (a.text(), b.text());
            out.push_str(&format!("\n  {metric:<20}{a:>26}  ->{b:>26}  {verdict}"));
        }
    }
    Ok(out)
}

/// The metrics of all repeats.
fn names(cell: &Repeats) -> BTreeSet<&String> {
    let runs = cell.runs.iter();
    runs.flat_map(|run| run.metrics.keys()).collect()
}

pub(super) fn row(valid: bool, foreign: f64, metrics: Metrics) -> Repeat {
    Repeat {
        valid,
        foreign_cores: round(foreign),
        metrics,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn run(values: &[f64]) -> Run {
        let runs = values
            .iter()
            .map(|v| row(*v >= 0.0, 0.0, Metrics::from([("x_ms.p50".into(), *v)])))
            .collect();
        let text = r#"{"version":1,"machine":"m","seed":1,"window_ms":1000,"build":"b",
            "profile":null,"commit":"c","date":"d","load_before":[3.67],"cells":{}}"#;
        let mut run: Run = serde_json::from_str(text).unwrap();
        run.cells.insert("mixed.20".into(), Repeats { runs });
        run
    }

    #[test]
    fn percentiles_use_the_nearest_rank() {
        let mut metrics = Metrics::new();
        percentiles(&mut metrics, "x", (1..=100).map(f64::from).collect());
        assert_eq!(metrics["x_ms.p50"], 50.0);
        assert_eq!(metrics["x_ms.p99"], 99.0);
        assert_eq!(metrics["x_ms.max"], 100.0);
        percentiles(&mut metrics, "none", Vec::new());
        assert!(!metrics.contains_key("none_ms.p50"));
    }

    #[test]
    fn a_change_is_clear_only_outside_the_spread() {
        let old = run(&[10.0, 11.0, 12.0, 13.0, 14.0]);
        let says = |new: &[f64], text: &str| {
            let report = compare(&old, &run(new)).unwrap();
            assert!(report.ends_with(text), "{report}");
        };
        says(&[5.0, 6.0, 7.0, 8.0, 9.0], "lower");
        says(&[5.0, 6.0, 7.0, 8.0, 10.5], "no clear change");
        says(&[20.0, 21.0, 22.0, 23.0, 24.0], "higher");
        // An invalid repeat does not count.
        says(&[5.0, 6.0, 7.0, -1.0, -1.0], "too few valid runs");
        let mut other = old.clone();
        other.version = 2;
        assert!(compare(&old, &other).is_err());
    }
}
