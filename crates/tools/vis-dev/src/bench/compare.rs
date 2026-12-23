//! Compare a gateway with an older one on the same host.
//!
//! Both run in turns, so that a busy runner slows both. One slow comparison can
//! still be noise: a metric fails only when a second comparison confirms it.

use std::collections::BTreeMap;
use std::fs;
use std::io;
use std::path::Path;

use serde_json::{Value, json};

use super::{Options, Report, build_id, measure, round, say};
use crate::bench::http::at;

/// Runs of each binary in one comparison.
const ROUNDS: usize = 3;
/// A metric is slower when its best p50 is above this ratio of the older one.
const RATIO: f64 = 1.5;
/// Ignore a smaller difference: the timer and the scheduler cause it.
const FLOOR_MS: f64 = 0.5;

#[derive(Debug)]
struct Limits {
    p50_ms: BTreeMap<String, f64>,
    /// Larger ratios for a slowdown that a change makes on purpose.
    ratio: BTreeMap<String, f64>,
}

impl Limits {
    fn parse(value: &Value) -> Self {
        let map = |key| {
            let rows = at(value, key).as_object().into_iter().flatten();
            rows.filter_map(|(name, limit)| Some((name.clone(), limit.as_f64()?)))
                .collect()
        };
        Self {
            p50_ms: map("p50_ms"),
            ratio: map("ratio"),
        }
    }

    fn slower(&self, name: &str, pair: Pair) -> bool {
        let ratio = self.ratio.get(name).copied().unwrap_or(RATIO);
        pair.new > pair.old * ratio && pair.new - pair.old > FLOOR_MS
    }
}

/// The best p50 of each binary, in milliseconds.
#[derive(Clone, Copy, Debug, PartialEq)]
struct Pair {
    old: f64,
    new: f64,
}

type Pairs = BTreeMap<String, Pair>;

/// Why a comparison stopped.
#[derive(Debug)]
enum Stop {
    /// The older gateway does not run with this bench, for example after a protocol change.
    Older(io::Error),
    Newer(io::Error),
}

/// The best p50 over all rounds. Noise only adds time, so the lowest is the most exact.
fn best(reports: &[Report], name: &str) -> Option<f64> {
    reports
        .iter()
        .filter_map(|report| at(report.0.get(name)?, "p50").as_f64())
        .min_by(f64::total_cmp)
}

fn pairs(limits: &Limits, old: &[Report], new: &[Report]) -> Pairs {
    limits
        .p50_ms
        .keys()
        .filter_map(|name| {
            let pair = Pair {
                old: best(old, name)?,
                new: best(new, name)?,
            };
            Some((name.clone(), pair))
        })
        .collect()
}

fn rounds(options: &Options, baseline: &Path, limits: &Limits) -> Result<Pairs, Stop> {
    let (mut old, mut new) = (Vec::new(), Vec::new());
    for round in 0..ROUNDS {
        // Change the order, so that neither binary always runs first.
        for older in [round % 2 == 0, round % 2 != 0] {
            if older {
                old.push(measure(options, baseline).map_err(Stop::Older)?);
            } else {
                new.push(measure(options, &options.vis).map_err(Stop::Newer)?);
            }
        }
    }
    Ok(pairs(limits, &old, &new))
}

fn slower(limits: &Limits, pairs: &Pairs) -> Vec<String> {
    pairs
        .iter()
        .filter(|(name, pair)| limits.slower(name, **pair))
        .map(|(name, _)| name.clone())
        .collect()
}

fn rows(pairs: &Pairs) -> Value {
    pairs
        .iter()
        .map(|(name, pair)| {
            let row =
                json!({"old": pair.old, "new": pair.new, "ratio": round(pair.new / pair.old)});
            (name.clone(), row)
        })
        .collect::<serde_json::Map<_, _>>()
        .into()
}

pub(super) fn run(
    options: &Options,
    baseline: &Path,
    limits: &Path,
    output: &mut Value,
) -> io::Result<()> {
    let limits: Value = serde_json::from_slice(&fs::read(limits)?).map_err(io::Error::other)?;
    let limits = Limits::parse(&limits);
    let mut comparisons = Vec::new();
    let mut failed: Option<Vec<String>> = None;
    for _ in 0..2 {
        let found = match rounds(options, baseline, &limits) {
            Ok(found) => found,
            Err(Stop::Newer(error)) => return Err(error),
            Err(Stop::Older(error)) => {
                // Only the absolute limits apply then.
                say(format_args!(
                    "::warning::bench: the older gateway did not run, no comparison: {error}"
                ));
                return Ok(());
            }
        };
        for (name, pair) in &found {
            say(format_args!(
                "{name:<34} {:>9.3} ms -> {:>9.3} ms  x{:.2}",
                pair.old,
                pair.new,
                pair.new / pair.old
            ));
        }
        comparisons.push(rows(&found));
        let now = slower(&limits, &found);
        let both = match failed {
            Some(before) => now.into_iter().filter(|n| before.contains(n)).collect(),
            None => now,
        };
        let done = both.is_empty();
        failed = Some(both);
        if done {
            break;
        }
    }
    if let Some(output) = output.as_object_mut() {
        output.insert(
            "comparison".into(),
            json!({"build": build_id(baseline), "runs": comparisons}),
        );
    }
    let failed = failed.unwrap_or_default();
    if failed.is_empty() {
        say(format_args!("bench: not slower than the older gateway"));
        return Ok(());
    }
    Err(io::Error::other(format!(
        "bench: slower than the older gateway in two comparisons: {}. \
         Raise `ratio` in tools/bench/thresholds.json for a slowdown on purpose.",
        failed.join(", ")
    )))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn limits() -> Limits {
        Limits::parse(&json!({
            "p50_ms": {"read": 50, "turn": 300, "gone": 5},
            "ratio": {"turn": 3.0}
        }))
    }

    fn report(read: f64, turn: f64) -> Report {
        Report(BTreeMap::from([
            ("read".to_owned(), json!({"p50": read})),
            ("turn".to_owned(), json!({"p50": turn})),
        ]))
    }

    #[test]
    fn the_best_round_of_each_binary_counts() {
        let found = pairs(
            &limits(),
            &[report(9.0, 10.0), report(2.0, 12.0)],
            &[report(2.5, 40.0), report(8.0, 20.0)],
        );
        assert_eq!(found["read"], Pair { old: 2.0, new: 2.5 });
        assert_eq!(
            found["turn"],
            Pair {
                old: 10.0,
                new: 20.0
            }
        );
        assert!(!found.contains_key("gone"));
        assert!(slower(&limits(), &found).is_empty());
    }

    #[test]
    fn a_metric_is_slower_above_its_ratio_and_the_floor() {
        let limits = limits();
        assert!(limits.slower("read", Pair { old: 2.0, new: 3.1 }));
        assert!(!limits.slower("read", Pair { old: 2.0, new: 2.9 }));
        assert!(!limits.slower("read", Pair { old: 0.1, new: 0.4 }));
        assert!(!limits.slower(
            "turn",
            Pair {
                old: 10.0,
                new: 29.0
            }
        ));
        assert!(limits.slower(
            "turn",
            Pair {
                old: 10.0,
                new: 31.0
            }
        ));
    }
}
