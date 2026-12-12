//! Search latency on a large store. Run:
//! cargo test --release -p vis-store-sqlite --test search_bench -- --ignored --nocapture
use std::time::Instant;
use vis_store::*;
use vis_store_sqlite::SqliteStore;

const WARM: usize = 5;

fn samples_count() -> usize {
    std::env::var("BENCH_SAMPLES")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(101)
}

fn sample<T>(mut run: impl FnMut() -> T) -> (Vec<f64>, T) {
    for _ in 0..WARM {
        run();
    }
    let mut last = None;
    let times = (0..samples_count())
        .map(|_| {
            let start = Instant::now();
            last = Some(run());
            start.elapsed().as_secs_f64() * 1e3
        })
        .collect();
    (times, last.unwrap())
}

fn report<T: std::fmt::Debug>(name: &str, (times, found): &(Vec<f64>, T)) {
    let list = times
        .iter()
        .map(|t| format!("{t:.3}"))
        .collect::<Vec<_>>()
        .join(",");
    println!("BENCH {name} found={found:?} samples={list}");
}

fn session(db: &SqliteStore, s: usize, turns: usize) -> String {
    let sid = db
        .session_create(&NewSession {
            root: "/work".into(),
            channel: Some("api".into()),
            title: Some(format!("Session {s}")),
            ..Default::default()
        })
        .unwrap();
    for t in 0..turns {
        let rare = if t % 100 == 37 { " needle" } else { "" };
        let tid = db
            .turn_create(&NewTurn {
                session_id: sid.clone(),
                user_request: Some(format!("Please check the report {t} of session {s}{rare}.")),
                ..Default::default()
            })
            .unwrap();
        db.iteration_append(&NewIteration {
            turn_id: tid,
            code: format!("print(read('report-{t}.txt'))"),
            forms: vec![serde_json::json!({"code": format!("print(read('report-{t}.txt'))"), "stdout": format!("line one of report {t}\nline two with more words about the build and its result\n")})],
            thinking: Some(format!("I should read report {t} and then summarize the findings for the person.")),
            assistant_prose: Some(format!("The report {t} lists the result and the next step{rare}.")),
            ..Default::default()
        })
        .unwrap();
    }
    sid
}

#[test]
#[ignore = "benchmark"]
fn search_latency() {
    let db = SqliteStore::memory().unwrap();
    let big = session(&db, 0, 2000);
    for s in 1..50 {
        session(&db, s, 40);
    }
    for query in ["needle", "report"] {
        let samples = sample(|| db.session_search(Some("api"), query, None).unwrap().len());
        report(&format!("global:{query}"), &samples);
    }
    let big_id = big.clone();
    for query in ["needle", "report"] {
        let samples = sample(|| {
            db.transcript_search(&big_id, query, FindMode::default(), 0, 50)
                .unwrap()
                .total
        });
        report(&format!("find:{query}"), &samples);
    }
}
