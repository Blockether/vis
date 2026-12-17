//! Offline Proptest 1.11.0 (alloc), ChaCha [42; 32], Vec(0..10, 12..49).
//! Compare each prefix with an ordered list, recomputing wire sizes from scratch.
use super::{Event, Kind, Limits, Session, Value, json};
use std::rc::Rc;

#[derive(Default)]
struct Log {
    rows: Vec<(u8, Value)>,
    floor: u64,
    head: u64,
}

fn size(row: &Value) -> usize {
    // The only non-ASCII scalar in this corpus is escaped on the wire.
    serde_json::to_string(row)
        .unwrap()
        .replace('é', r"\u00e9")
        .len()
}

impl Log {
    fn bytes(&self) -> usize {
        self.rows.iter().map(|(_, row)| size(row)).sum()
    }

    fn trim(&mut self, count: usize, bytes: usize) {
        while self.rows.len() > count || self.bytes() > bytes {
            self.floor = self.rows.remove(0).1["seq"].as_u64().unwrap();
        }
        if self.rows.is_empty() {
            self.floor = self.head;
        }
    }

    fn publish(&mut self, session: &mut Session, op: u8, limits: Limits) {
        self.head += 1;
        let kind = match op {
            0 | 9 => Kind::SessionTitleUpdated,
            3 | 6 => Kind::TurnProgress,
            4 | 5 => Kind::BlockActivity,
            _ => unreachable!(),
        };
        let mut fields = crate::Fields::new();
        match op {
            0 | 9 => {
                fields.insert(
                    "title".into(),
                    json!(if op == 9 { "é".repeat(55) } else { "x".into() }),
                );
            }
            6 => {
                fields.insert("silent_ms".into(), json!(1));
            }
            _ => {
                fields.insert("turn_id".into(), json!("T"));
                if op != 3 {
                    fields.insert("iteration".into(), json!(1));
                    fields.insert("form_index".into(), json!(op - 4));
                }
            }
        }
        let event = Rc::new(Event::new(kind, "A", self.head, 1, fields));
        session.accept(event.clone(), matches!(op, 0 | 9), limits);
        if op == 6 {
            return;
        } // A transient clock tick advances only the head.
        if matches!(op, 3..=5) {
            self.rows.retain(|(key, _)| *key != op);
        }
        self.rows.push((op, event.as_wire().clone()));
        self.trim(limits.ring_count, limits.ring_bytes);
    }

    fn pages(&self, session: &Session, limits: Limits) {
        let mut after = 0;
        if self.floor > 0 {
            let gap = session.since("A", 0, 1, limits);
            assert_eq!(gap.cursor, self.floor);
            assert_eq!(gap.events.len(), 1);
            assert_eq!(gap.events[0]["seq"], self.floor);
            assert_eq!(gap.events[0]["type"], Kind::EventElided.name());
            after = self.floor;
        }
        let mut remaining = self.rows.as_slice();
        loop {
            let page = session.since("A", i64::try_from(after).unwrap(), 1, limits);
            let mut budget = limits.page_bytes;
            let mut expected = Vec::new();
            for (_, row) in remaining.iter().take(limits.page_count) {
                let cost = size(row);
                assert!(cost <= limits.page_bytes);
                if cost > budget {
                    break;
                }
                budget -= cost;
                expected.push(row.clone());
            }
            assert_eq!(page.events, expected);
            remaining = &remaining[expected.len()..];
            if remaining.is_empty() {
                assert_eq!(page.cursor, self.head);
                break;
            }
            assert!(page.cursor > after);
            assert_eq!(page.cursor, expected.last().unwrap()["seq"]);
            after = page.cursor;
        }
    }
}

#[test]
fn replay_generated_prefixes() {
    let traces = include_str!("../../tests/fixtures/replay.txt");
    assert_eq!(traces.lines().count(), 128);
    for (count, bytes) in [(4, 2048), (16, 720)] {
        let limits = Limits {
            ring_count: count,
            ring_bytes: bytes,
            page_count: 3,
            page_bytes: 450,
            ..Limits::default()
        };
        for trace in traces.lines() {
            assert!((12..=48).contains(&trace.len()));
            let mut session = Session::seeded(0);
            let mut log = Log::default();
            for digit in trace.bytes() {
                match digit {
                    b'1' => log.pages(
                        &session,
                        Limits {
                            page_count: 1,
                            ..limits
                        },
                    ),
                    b'8' => log.pages(
                        &session,
                        Limits {
                            page_count: 2,
                            ..limits
                        },
                    ),
                    b'2' | b'7' => {
                        let needed = if digit == b'2' { usize::MAX } else { 130 };
                        let before = log.bytes();
                        log.trim(count, before.saturating_sub(needed));
                        assert_eq!(session.discard_replay(needed), before - log.bytes());
                    }
                    _ => log.publish(&mut session, digit - b'0', limits),
                }
                assert_eq!((session.head, session.floor), (log.head, log.floor));
                assert_eq!(session.retained_count(), log.rows.len());
                assert_eq!(session.ring_bytes(), log.bytes());
                log.pages(&session, limits);
            }
        }
    }
}

// Proptest shrank Vec(0..3, 0..49) in isolation. Replay every candidate on
// the real ring, changing only the returned cursor to simulate a skipped page.
fn skips_row(trace: &str) -> bool {
    let limits = Limits {
        page_count: 1,
        ..Limits::default()
    };
    let mut session = Session::seeded(0);
    for op in trace.bytes() {
        match op {
            b'0' => session.accept(
                Rc::new(Event::new(
                    Kind::SessionTitleUpdated,
                    "A",
                    session.head + 1,
                    1,
                    crate::Fields::new(),
                )),
                true,
                limits,
            ),
            b'1' => {
                let mut page = session.since("A", i64::try_from(session.floor).unwrap(), 1, limits);
                let expected = page
                    .events
                    .first()
                    .map_or(session.head, |v| v["seq"].as_u64().unwrap());
                assert_eq!(page.cursor, expected);
                page.cursor = session.head;
                if page.cursor != expected {
                    return true;
                }
            }
            b'2' => {
                session.discard_replay(usize::MAX);
            }
            _ => unreachable!(),
        }
    }
    false
}

#[test]
fn shrink_cursor_jump() {
    let candidates = include_str!("../../tests/fixtures/shrink.txt");
    assert_eq!(candidates.lines().count(), 23);
    for line in candidates.lines() {
        let (failed, trace) = line.split_once(':').unwrap();
        assert_eq!(u8::from(skips_row(trace)).to_string(), failed, "{line}");
    }
    assert_eq!(candidates.lines().last(), Some("1:001"));
    for shorter in ["01", "00"] {
        assert!(!skips_row(shorter));
    }
}
