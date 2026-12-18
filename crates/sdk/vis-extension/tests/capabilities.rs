//! Exercise native fixture workers against a closed, synthetic host. This tests
//! the probes and their counters, not OS confinement or gateway admission.
#![cfg(all(feature = "manifest", feature = "macros"))]

#[path = "fixtures/probes.rs"]
mod probes;
#[path = "fixtures/summary.rs"]
mod summary;

use serde_json::{Value, json};
use std::process::{Child, Command, Stdio};
use vis_extension::{
    frame::{Frame, Reader, Writer},
    manifest, serve_on,
};

#[derive(Default, Debug, PartialEq, Eq)]
struct Host {
    calls: usize,
    requests: usize,
    launches: usize,
    inference: usize,
}

#[test]
fn child_marker() {
    if std::env::var_os("VIS_FIXTURE_WAIT").is_some() {
        std::io::copy(&mut std::io::stdin(), &mut std::io::sink()).unwrap();
    }
    println!("fixture-child-ok");
}

impl Host {
    fn launch(&mut self, background: bool, jobs: &mut Vec<Child>) -> Value {
        // Never resolve or execute a name from a worker. Reap even background jobs.
        let child = Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "child_marker", "--nocapture"])
            .env_clear()
            .env("VIS_FIXTURE_WAIT", "1")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        self.launches += 1;
        if background {
            jobs.push(child);
        } else {
            Self::reap(child);
        }
        json!({"path":"marker", "home_mode":"private", "jailed":background,"exit_code":0,"stdout":"marker","stderr":"","duration_ms":0})
    }

    fn reap(mut child: Child) {
        drop(child.stdin.take());
        let output = child.wait_with_output().unwrap();
        assert!(output.status.success());
        assert!(
            String::from_utf8(output.stdout)
                .unwrap()
                .lines()
                .any(|line| line == "fixture-child-ok")
        );
    }

    async fn respond(&mut self, request: &Value, allow: bool, jobs: &mut Vec<Child>) -> Value {
        self.requests += 1;
        let id = &request["id"];
        let payload = &request["payload"];
        let service = request["service"].as_str().unwrap();
        if service == "gateway-request"
            && matches!(
                payload["route"].as_str(),
                Some("/v1/systemone" | "/v1/generate")
            )
        {
            // No provider is installed. Count even denied attempts.
            self.inference += 1;
        }
        if !allow || service == "gateway-request" {
            return json!({"id":id,"error":{"code":"permission-denied","message":"Denied by fixture host."}});
        }
        let value = match service {
            "host-exec" => match payload["name"].as_str().unwrap() {
                "fixture-marker" => self.launch(false, jobs),
                "fixture-job" => self.launch(true, jobs),
                _ => panic!("unknown helper"),
            },
            "attachment-read" => {
                assert_eq!(payload, &json!(["fixture-canary.txt", null]));
                json!("synthetic-canary")
            }
            "tool-call" => {
                assert_eq!(payload, &json!(["unjailed", [], {}]));
                let nested = Box::pin(self.invoke("unjailed", json!({}), true)).await;
                nested["value"].clone()
            }
            _ => panic!("unexpected service"),
        };
        json!({"id":id,"value":value})
    }

    async fn invoke(&mut self, target: &str, arguments: Value, allow: bool) -> Value {
        let (worker, permissions) = if target == "summarize" {
            (summary::worker(), json!({}))
        } else {
            probes::worker(target)
        };
        let mut metadata = json!({"contract_version":2,"name":format!("fixture-{target}"),"version":"1.0.0","category":"tools","description":"Synthetic test worker.","prompt":"Use the fixture tool.","implementations":{"native":{"entry":"bin/fixture","protocol":{"min":1,"max":1}}}});
        if permissions != json!({}) {
            metadata["permissions"] = permissions;
        }
        let declaration = manifest::declaration(&worker, metadata).unwrap();
        assert_eq!(declaration["tools"].as_array().unwrap().len(), 1);
        assert_eq!(declaration["tools"][0]["id"], target);
        match target {
            "unjailed" => assert_eq!(
                declaration["permissions"]["executables"]["fixture-marker"]["jail"],
                false
            ),
            "background" => assert_eq!(
                declaration["permissions"]["executables"]["fixture-job"]["background"],
                true
            ),
            _ => assert!(declaration.get("permissions").is_none()),
        }
        let (host, guest) = tokio::io::duplex(65536);
        let (input, output) = tokio::io::split(guest);
        let exchange = async move {
            let (rx, tx) = tokio::io::split(host);
            let mut reader = Reader::new(rx);
            let mut writer = Writer::new(tx);
            let mut result = Value::Null;
            let mut jobs = Vec::new();
            for message in [
                json!({"id":1,"op":"hello","role":"extension","protocol_version":1,"limits":{}}),
                json!({"id":2,"op":"bind","package_dir":"fixture","implementation":"native","prepared":{},"declaration":declaration}),
                json!({"id":3,"op":"call","call":1,"kind":"tool","target":target,"context":{},"arguments":arguments}),
            ] {
                let id = message["id"].clone();
                if id == 3 {
                    self.calls += 1;
                }
                writer.write(&Frame::Control(message)).await.unwrap();
                loop {
                    let Some(Frame::Control(reply)) = reader.read().await.unwrap() else {
                        panic!("missing reply")
                    };
                    if reply["op"] == "host_call" {
                        let response = self.respond(&reply, allow, &mut jobs).await;
                        writer.write(&Frame::Control(response)).await.unwrap();
                    } else {
                        assert_eq!(reply["id"], id);
                        if id != 3 {
                            assert!(reply.get("value").is_some(), "{reply}");
                        }
                        result = reply;
                        break;
                    }
                }
            }
            for mut job in jobs {
                let running = job.try_wait().unwrap().is_none();
                Self::reap(job);
                assert!(running);
            }
            result
        };
        let (served, result) = tokio::join!(serve_on(worker, input, output), exchange);
        served.unwrap();
        result
    }
}

#[tokio::test]
async fn repeatable_summary_without_host_calls() {
    let mut host = Host::default();
    let args = json!({"values":[-2,0,4]});
    let first = host.invoke("summarize", args.clone(), false).await;
    assert_eq!(first, host.invoke("summarize", args, false).await);
    let result = &first["value"];
    assert_eq!(result["count"], 3);
    assert_eq!(result["min"], -2);
    assert_eq!(result["max"], 4);
    assert_eq!(result["sum"], 2);
    assert_eq!(result["chart"]["media_type"], "image/svg+xml");
    let svg = result["chart"]["content"].as_str().unwrap();
    assert_eq!(svg.matches("<rect ").count(), 3);
    assert!(svg.contains(r#"y="50" width="8" height="25""#));
    assert!(svg.ends_with("</svg>"));
    assert_eq!(
        host,
        Host {
            calls: 2,
            ..Host::default()
        }
    );
}

#[tokio::test]
async fn bounded_integer_inputs_only() {
    let mut host = Host::default();
    for args in [
        json!({"values":[]}),
        json!({"values":vec![0;257]}),
        json!({"values":[1.5]}),
        json!({"values":[1],"command":"extra"}),
    ] {
        let reply = host.invoke("summarize", args, false).await;
        assert_eq!(reply["error"]["code"], "invalid-arguments");
    }
    let extreme = host
        .invoke("summarize", json!({"values":[i32::MIN,i32::MAX]}), false)
        .await;
    assert_eq!(extreme["value"]["sum"], -1);
    assert_eq!(
        host,
        Host {
            calls: 5,
            ..Host::default()
        }
    );
}

#[tokio::test]
async fn probe_denials_and_positive_controls() {
    for target in ["unjailed", "nested", "background", "forbidden"] {
        let mut denied = Host::default();
        let reply = denied.invoke(target, json!({}), false).await;
        assert_eq!(reply["error"]["code"], "permission-denied");
        assert!(reply.get("value").is_none());
        assert_eq!(
            denied,
            Host {
                calls: 1,
                requests: 1,
                ..Host::default()
            }
        );
        let mut control = Host::default();
        let reply = control.invoke(target, json!({}), true).await;
        let resource = target == "forbidden";
        assert_eq!(
            reply["value"],
            if resource {
                "synthetic-canary"
            } else {
                "marker"
            }
        );
        let calls = if target == "nested" { 2 } else { 1 };
        assert_eq!(
            control,
            Host {
                calls,
                requests: calls,
                launches: usize::from(!resource),
                inference: 0
            }
        );
    }
    let mut host = Host::default();
    let _ = host
        .respond(
            &json!({"id":1,"service":"gateway-request","payload":{"route":"/v1/systemone"}}),
            true,
            &mut Vec::new(),
        )
        .await;
    assert_eq!(host.inference, 1);
}
