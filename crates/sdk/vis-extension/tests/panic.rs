//! A built-in tool runs inside the gateway. Its panic must end one call only.

use serde_json::{Value, json};
use std::{
    io::{BufRead, BufReader, Write},
    sync::mpsc,
    time::Duration,
};
use vis_extension::{CallContext, Extension, HandlerFuture, Tool, serve_local};

struct Probe(&'static str);

impl Tool for Probe {
    fn id(&self) -> &'static str {
        self.0
    }
    fn call<'a>(&'a self, _: &'a CallContext, _: Value) -> HandlerFuture<'a> {
        assert!(self.0 != "early", "before the future");
        Box::pin(async move {
            tokio::task::yield_now().await;
            assert!(self.0 != "late", "secret detail");
            Ok(json!("fine"))
        })
    }
    #[cfg(feature = "manifest")]
    fn declaration(&self) -> vis_extension::Result<Value> {
        Ok(Value::Null)
    }
}

#[test]
fn a_panic_ends_one_call_and_keeps_the_worker() {
    let mut local = serve_local("panic-test", || {
        ["early", "late", "works"]
            .into_iter()
            .fold(Extension::new(), |all, id| all.tool(Probe(id)))
    })
    .unwrap();
    let (send, replies) = mpsc::channel();
    std::thread::spawn(move || {
        for line in BufReader::new(local.output).lines() {
            send.send(line.unwrap()).unwrap();
        }
    });
    let mut ask = |request: Value| -> Value {
        writeln!(local.input, "{request}").unwrap();
        let line = replies.recv_timeout(Duration::from_secs(5)).unwrap();
        serde_json::from_str(&line).unwrap()
    };
    ask(json!({"id":1,"op":"hello","protocol_version":1,"role":"extension","limits":{}}));
    let bound = ask(
        json!({"id":2,"op":"bind","package_dir":"/p","implementation":"vis","prepared":{},
        "declaration":{"tools":[{"id":"early"},{"id":"late"},{"id":"works"}]}}),
    );
    assert!(bound.get("error").is_none(), "{bound}");
    let mut call = |id: u64, target: &str| {
        ask(
            json!({"id":id,"op":"call","call":format!("c{id}"),"kind":"tool","target":target,
            "arguments":{},"context":{}}),
        )
    };
    for (id, target) in [(3, "early"), (4, "late")] {
        let reply = call(id, target);
        assert_eq!(reply["error"]["code"], "tool-panic", "{reply}");
        assert!(!reply.to_string().contains("secret detail"));
    }
    assert_eq!(call(5, "works")["value"], "fine");
}
