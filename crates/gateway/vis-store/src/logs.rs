//! Log files beside the store. The store database keeps no log rows.
//!
//! The model routing trace of a session goes to `<logs>/<YYYY-MM-DD>/routing/<session>.jsonl`:
//! one JSON object for each event, appended, with the UTC date of the event.
//! Log maintenance deletes old files, so a reader must accept a missing file.

use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};
use std::fs::{self, OpenOptions};
use std::io::{self, BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use vis_contract::routing::RoutingEvent;

/// The folder of the routing trace files in a dated log folder.
pub const ROUTING: &str = "routing";

/// One routing event of one model step.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct RoutingLine {
    pub at_ms: i64,
    pub session_id: String,
    pub turn_id: String,
    pub iteration_id: String,
    pub position: i64,
    pub event: RoutingEvent,
}

/// The UTC date `YYYY-MM-DD` of a Unix time in milliseconds.
pub fn utc_date(ms: i64) -> String {
    // Civil date from days since 1970-01-01 (H. Hinnant, public domain). The
    // operands are in range for each Unix time in milliseconds.
    let z = ms.div_euclid(86_400_000).saturating_add(719_468);
    let era = z.div_euclid(146_097);
    let doe = z.rem_euclid(146_097);
    let yoe = doe
        .saturating_sub(doe.div_euclid(1460))
        .saturating_add(doe.div_euclid(36_524))
        .saturating_sub(doe.div_euclid(146_096))
        .div_euclid(365);
    let doy = doe.saturating_sub(
        yoe.saturating_mul(365)
            .saturating_add(yoe.div_euclid(4))
            .saturating_sub(yoe.div_euclid(100)),
    );
    let mp = doy.saturating_mul(5).saturating_add(2).div_euclid(153);
    let day = doy
        .saturating_sub(mp.saturating_mul(153).saturating_add(2).div_euclid(5))
        .saturating_add(1);
    let month = if mp < 10 {
        mp.saturating_add(3)
    } else {
        mp.saturating_sub(9)
    };
    let year = yoe
        .saturating_add(era.saturating_mul(400))
        .saturating_add(i64::from(month <= 2));
    format!("{year:04}-{month:02}-{day:02}")
}

/// A dated log folder name: `YYYY-MM-DD`.
pub fn is_date(name: &str) -> bool {
    let bytes = name.as_bytes();
    bytes.len() == 10
        && bytes.iter().enumerate().all(|(i, b)| match i {
            4 | 7 => *b == b'-',
            _ => b.is_ascii_digit(),
        })
}

/// A session ID can name a file: no separator, no dot path, no control character.
pub fn safe_name(name: &str) -> bool {
    !name.is_empty()
        && name.len() <= 128
        && name != "."
        && name != ".."
        && name
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, '-' | '_' | '.'))
}

fn routing_file(root: &Path, date: &str, session: &str) -> Option<PathBuf> {
    (is_date(date) && safe_name(session)).then(|| {
        root.join(date)
            .join(ROUTING)
            .join(format!("{session}.jsonl"))
    })
}

/// Append the lines to the routing file of their session and date.
pub fn append_routing(root: &Path, lines: &[RoutingLine]) -> io::Result<()> {
    let mut files = BTreeMap::<PathBuf, Vec<u8>>::new();
    for line in lines {
        let Some(path) = routing_file(root, &utc_date(line.at_ms), &line.session_id) else {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "The session ID cannot name a log file.",
            ));
        };
        let text = files.entry(path).or_default();
        vis_codec::json::append(text, line)?;
        text.push(b'\n');
    }
    for (path, text) in files {
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent)?;
        }
        let mut file = OpenOptions::new().create(true).append(true).open(&path)?;
        file.write_all(&text)?;
        file.sync_data()?;
    }
    Ok(())
}

/// The routing files of one session, oldest date first.
pub fn routing_files(root: &Path, session: &str) -> Vec<PathBuf> {
    let mut dates: Vec<String> = fs::read_dir(root)
        .into_iter()
        .flatten()
        .filter_map(Result::ok)
        .filter_map(|row| row.file_name().into_string().ok())
        .filter(|name| is_date(name))
        .collect();
    dates.sort();
    dates
        .iter()
        .filter_map(|date| routing_file(root, date, session))
        .filter(|path| path.is_file())
        .collect()
}

/// The routing events of the given steps of one session, in event order.
/// A missing or damaged line gives no event.
pub fn read_routing(
    root: &Path,
    session: &str,
    iterations: &BTreeSet<String>,
) -> BTreeMap<String, Vec<RoutingEvent>> {
    let mut found = BTreeMap::<String, Vec<(i64, RoutingEvent)>>::new();
    if iterations.is_empty() {
        return BTreeMap::new();
    }
    for path in routing_files(root, session) {
        let Ok(file) = fs::File::open(&path) else {
            continue;
        };
        for line in BufReader::new(file).lines().map_while(Result::ok) {
            let Ok(row) = serde_json::from_str::<RoutingLine>(&line) else {
                continue;
            };
            if iterations.contains(&row.iteration_id) {
                found
                    .entry(row.iteration_id)
                    .or_default()
                    .push((row.position, row.event));
            }
        }
    }
    found
        .into_iter()
        .map(|(id, mut events)| {
            events.sort_by_key(|(position, _)| *position);
            (id, events.into_iter().map(|(_, event)| event).collect())
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_contract::routing::{RoutingKind, RoutingReason};

    #[test]
    fn dates_are_utc_civil_dates() {
        for (millis, expected) in [
            (0, "1970-01-01"),
            (951_782_400_000, "2000-02-29"),
            (1_796_601_600_000 - 1, "2026-12-06"),
            (1_796_601_600_000, "2026-12-07"),
        ] {
            assert_eq!(utc_date(millis), expected, "{millis}");
        }
        assert!(is_date("2026-12-07"));
        assert!(!is_date("2026-12-7x"));
    }

    #[test]
    fn routing_lines_round_trip_by_step_and_refuse_a_path_name() {
        let root = std::env::temp_dir().join(format!(
            "vis-routing-log-{}-{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map_or(0, |time| time.as_nanos())
        ));
        let line = |iteration: &str, position, at_ms| RoutingLine {
            at_ms,
            session_id: "s1".into(),
            turn_id: "t1".into(),
            iteration_id: iteration.into(),
            position,
            event: RoutingEvent::new(
                RoutingKind::ProviderFallback,
                RoutingReason::TransientError,
                format!("from-{position}"),
                "to".into(),
            ),
        };
        append_routing(&root, &[line("i1", 1, 1_796_601_600_000), line("i2", 0, 0)]).unwrap();
        append_routing(&root, &[line("i1", 0, 1_796_601_599_000)]).unwrap();
        let wanted = ["i1".to_owned()].into_iter().collect();
        let events = read_routing(&root, "s1", &wanted);
        let files = routing_files(&root, "s1");
        let mut bad = line("i1", 0, 0);
        bad.session_id = "../x".into();
        let refused = append_routing(&root, &[bad]);
        let _ = fs::remove_dir_all(&root);
        assert_eq!(files.len(), 3);
        assert!(files[2].ends_with("2026-12-07/routing/s1.jsonl"));
        assert_eq!(events.len(), 1);
        assert_eq!(events["i1"][0].from_model, "from-0");
        assert_eq!(events["i1"][1].from_model, "from-1");
        assert!(refused.is_err());
    }
}
