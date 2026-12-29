//! The summary of an app, as `view.open` and the list of the views send it.

use serde_json::json;
use vis_contract::view::{Component, ComponentParagraph, LiveView, LiveViewSummary};
use vis_testkit::heap::{Counting, used};

#[global_allocator]
static HEAP: Counting = Counting;

/// An app with each key that a view can have.
fn app(nodes: usize) -> LiveView {
    let thread = json!({"type":"thread","id":"n","draft":"Later.",
        "messages":[{"id":"m","author":{"kind":"human"},"body":"Why?","created_at":1}]});
    let app = json!({"id":"v","owner":{"invocation_id":"i"},"task_id":"t","title":"Board",
        "description":"d","state":{"tab":1},"source":"s","session_id":"s","placement":"attachment",
        "key":"k","extension":"e","surfaces":{"inline":true},"icon":"app","settings_name":"n",
        "settings_key":"app_k","scope":"global","is_persistent":true,"is_stale":true,
        "is_reconnectable":true,"is_archived":true,"is_closed":false,"channel_ids":["web"],
        "nodes":vec![thread;nodes],"shortcuts":[{"key":"a"}],"header":["n"],"agent_note":"Open.",
        "submissions":[],"log":[],"timeout_ms":0,"seq":2,"created_at":3});
    let view = serde_json::from_value::<LiveView>(app.clone()).unwrap();
    assert_eq!(json!(view), app);
    view
}

#[test]
fn a_summary_has_each_key_but_not_the_body() {
    let app = app(201);
    let mut expected = json!(app);
    let fields = expected.as_object_mut().unwrap();
    for body in ["nodes", "agent_note", "submissions", "log"] {
        fields.shift_remove(body);
    }
    let draft = json!({"node_id":"n","thread_id":"n","body":"Later.","quote":"Why?"});
    fields.insert("is_summary".into(), true.into());
    fields.insert("drafts".into(), vec![draft; 200].into());
    let summary = json!(LiveViewSummary::from(&app));
    assert_eq!(summary.to_string(), expected.to_string());
}

/// The gateway writes it for each client that hears of the app. The body can be megabytes.
#[test]
fn a_summary_is_written_without_a_copy() {
    let mut app = app(1);
    let text = ComponentParagraph::new("p".into(), "x".repeat(1000));
    app.nodes = vec![Component::Paragraph(text.into()); 1000];
    let summary = LiveViewSummary::from(&app);
    let mut out = Vec::with_capacity(1024);
    let (written, used) = used(|| serde_json::to_writer(&mut out, &summary));
    written.unwrap();
    assert_eq!(used.requests, 0, "{used:?}");
}
