//! `council.owners` and `ping={"paths": [...]}` name the sessions whose Review journal changed a path.
#![cfg(unix)]

use super::*;
use crate::review::{
    Review,
    journal::{Step, named_paths},
};
use std::cell::RefCell;
use vis_engine::driver;
use vis_gateway_core::council::{Host, Member};
use vis_llm_providers::{canonical, ports::LocalFuture};

struct NoModel;
impl driver::Provider for NoModel {
    fn request(
        &self,
        _: driver::CallRequest,
    ) -> LocalFuture<
        '_,
        Result<std::pin::Pin<Box<dyn driver::ProviderStream>>, canonical::StreamFailure>,
    > {
        Box::pin(async {
            Err(canonical::StreamFailure {
                code: Some("invalid_request".into()),
                message: "Owners never call a model.".into(),
                status: Some(400),
                reached_output: false,
            })
        })
    }
}

#[derive(Default)]
struct Active(RefCell<Vec<Member>>);
impl Host for Active {}
impl vis_gateway_core::turns::Turns for Active {
    fn council_members(&self) -> Vec<Member> {
        self.0.borrow().clone()
    }
}

/// Record one owned Review step of `sid` that writes `text` to `path`.
/// Journals block on their own runtime, so the step runs off the test runtime, as in the host.
fn change(journals: &Path, root: &Path, sid: &str, path: &str, text: &str) {
    let (journals, root) = (journals.to_owned(), root.to_owned());
    let (sid, path, text) = (sid.to_owned(), path.to_owned(), text.to_owned());
    std::thread::spawn(move || {
        let step = Step::begin(
            &journals,
            &root,
            sid,
            None,
            "Block".into(),
            named_paths(&path),
        )
        .unwrap();
        std::fs::write(root.join(&path), text).unwrap();
        step.finish().unwrap();
    })
    .join()
    .unwrap();
}

async fn publish(g: &Gateway, sid: &str, mut body: Value, status: u16) -> Value {
    body["activation_id"] = format!("act-{sid}").into();
    let path = format!("/v1/sessions/{sid}/council/entries");
    call(
        g,
        "POST",
        &path,
        body,
        status,
        (status == 200).then_some("council_entry"),
    )
    .await
}

#[tokio::test]
async fn a_path_ping_reaches_the_sessions_that_changed_the_path() {
    let home = Shadow::new();
    let root = home.0.join("project");
    let journals = home.0.join("review");
    std::fs::create_dir(&root).unwrap();
    std::fs::create_dir(&journals).unwrap();
    std::fs::write(root.join("a.txt"), "a\n").unwrap();
    std::fs::write(root.join("b.txt"), "b\n").unwrap();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let store = Rc::new(store);
    let host = Rc::new(Active::default());
    let g = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Rc::new(ManualClock::new(1_750_000_000_000)),
            random: Rc::new(CountedIds::default()),
            spawner: Rc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: store.clone(),
            council: host.clone(),
            turns: host.clone(),
            routing: Rc::new(TestRouting),
            review: Some(Rc::new(Review {
                home: journals.clone(),
                provider: Rc::new(NoModel),
            })),
            ..Default::default()
        },
    );
    let mut ids = Vec::new();
    for number in 0..3 {
        let body = json!({"title":format!("Lead {number}"),"root":root,"channel":"tui","runtime_id":"python"});
        let session = call(&g, "POST", "/v1/sessions", body, 201, None).await;
        let id = session["id"].as_str().unwrap().to_owned();
        host.0.borrow_mut().push(Member {
            session_id: id.clone(),
            activation_id: format!("act-{id}"),
            state: "running",
        });
        ids.push(id);
    }
    change(&journals, &root, &ids[1], "a.txt", "one\n");
    change(&journals, &root, &ids[2], "b.txt", "two\n");

    let path = format!("/v1/sessions/{}/council/owners", ids[0]);
    let owners = call(
        &g,
        "POST",
        &path,
        json!({"paths":["a.txt","c.txt"]}),
        200,
        Some("council_owners"),
    )
    .await;
    let rows: Vec<_> = owners
        .as_array()
        .unwrap()
        .iter()
        .map(|row| {
            (
                row["session_id"].clone(),
                row["source"].clone(),
                row["paths"].clone(),
            )
        })
        .collect();
    assert_eq!(
        rows,
        [
            (json!(ids[1]), json!("journal"), json!(["a.txt"])),
            (Value::Null, json!("unknown"), json!(["c.txt"])),
        ],
        "{owners}"
    );

    let entry = publish(
        &g,
        &ids[0],
        json!({"content":"Check a.txt","ping":{"paths":["a.txt"]}}),
        200,
    )
    .await;
    assert_eq!(entry["ping"], json!([ids[1]]), "{entry}");
    // The author's own change pings nobody: it must name the sessions instead.
    publish(
        &g,
        &ids[1],
        json!({"content":"Mine","ping":{"paths":["a.txt"]}}),
        409,
    )
    .await;
    drop(g);
    drop(store);
    worker.join().unwrap();
}
