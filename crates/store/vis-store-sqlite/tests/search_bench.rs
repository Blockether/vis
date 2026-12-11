//! Session search latency on a large store. Run: cargo test --release --test search_bench -- --ignored --nocapture
use std::time::Instant;
use vis_store::*;
use vis_store_sqlite::SqliteStore;

const SESSIONS: usize = 200;
const TURNS: usize = 200;
const ROUNDS: usize = 31;

fn median_ms(db: &SqliteStore, query: &str) -> (f64, f64, f64, usize) {
    let mut found = 0;
    let mut times: Vec<f64> = (0..ROUNDS)
        .map(|_| {
            let start = Instant::now();
            found = db.session_search(Some("api"), query, None).unwrap().len();
            start.elapsed().as_secs_f64() * 1e3
        })
        .collect();
    times.sort_by(f64::total_cmp);
    (times[ROUNDS / 2], times[0], times[ROUNDS - 1], found)
}

#[test]
#[ignore = "benchmark"]
fn session_search_latency() {
    let db = SqliteStore::memory().unwrap();
    for s in 0..SESSIONS {
        let sid = db
            .session_create(&NewSession {
                root: "/work".into(),
                channel: Some("api".into()),
                title: Some(format!("Session {s}")),
                ..Default::default()
            })
            .unwrap();
        for t in 0..TURNS {
            let rare = if t == TURNS / 2 && s % 4 == 0 { " zebracorn" } else { "" };
            let tid = db
                .turn_create(&NewTurn {
                    session_id: sid.clone(),
                    user_request: Some(format!("Please check the report {t} of session {s}{rare}.")),
                    ..Default::default()
                })
                .unwrap();
            db.iteration_append(&NewIteration {
                turn_id: tid,
                assistant_prose: Some(format!("The report {t} lists the result and the next step{rare}.")),
                ..Default::default()
            })
            .unwrap();
        }
    }
    for query in ["zebracorn", "report"] {
        let (median, min, max, found) = median_ms(&db, query);
        println!("BENCH {{\"query\":\"{query}\",\"median_ms\":{median:.2},\"min_ms\":{min:.2},\"max_ms\":{max:.2},\"sessions\":{found}}}");
    }
}
