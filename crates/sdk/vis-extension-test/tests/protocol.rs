use std::time::Duration;

use serde::Deserialize;
use serde_json::{Value, json};
use vis_extension::{
    CallContext, Error, Extension, ExtensionArgs, Result, frame::Frame, services::HostService, tool,
};
use vis_extension_test::{Step, with_worker};

const TIMEOUT: Duration = Duration::from_secs(5);

#[derive(Deserialize, ExtensionArgs)]
struct Echo {
    text: String,
}

#[tool]
#[expect(
    clippy::unused_async,
    reason = "This handler tests dispatch without making a reverse call."
)]
async fn echo(_: &CallContext, args: Echo) -> Result<String> {
    Ok(args.text)
}

#[tool]
async fn relay(cx: &CallContext, args: Echo) -> Result<String> {
    cx.tool_call("echo", &[json!(args.text)], &Default::default())
        .await
}

#[derive(Deserialize, ExtensionArgs)]
#[expect(
    clippy::empty_structs_with_brackets,
    reason = "The wire carries an empty argument object, not null."
)]
struct Empty {}

#[tool]
async fn waiting(cx: &CallContext, _: Empty) -> Result<()> {
    cx.host_call::<()>(HostService::Log, ("debug", "waiting"))
        .await?;
    cx.cancelled().await;
    cx.check_cancelled()
}

#[tool]
async fn services(cx: &CallContext, _: Empty) -> Result<()> {
    use vis_extension::services::*;

    cx.state_set("visits", 2).await?;
    assert!(
        cx.activity_publish(Activity {
            headline: "Working",
            summary: "Read files",
            ..Default::default()
        })
        .await?
    );
    let nodes = [
        json!({"id":"name","type":"plaintext"}),
        json!({"id":"pin","type":"password"}),
    ]
    .map(|node| node.as_object().expect("object node").clone());
    let form = Form {
        title: "Details",
        nodes: &nodes,
        ..Default::default()
    };
    let answer = cx.ask_form(form).await?;
    let handle = answer.secret("pin")?.expect("secret handle");
    let text = cx.secret_reveal(&handle).await?.expect("secret text");
    assert!(!format!("{text:?}").contains(text.expose_secret()));
    assert!(cx.secret_forget(handle).await?);
    let subscription = cx.bus_subscribe("example.*", Some(Scope::Session)).await?;
    assert!(
        cx.bus_poll(&subscription, Duration::from_millis(50))
            .await?
            .is_none()
    );
    assert!(cx.bus_close(subscription).await?);
    let attachment = cx
        .attach(
            AttachmentSource::Path(std::path::Path::new("proof.txt")),
            AttachmentOptions::default(),
        )
        .await?;
    assert_eq!(attachment.id, "proof");
    Ok(())
}

fn fixture(text: &str) -> Value {
    serde_json::from_str(text).expect("valid JSON fixture")
}

fn extension_fixture(definition: &str) -> Value {
    fixture(include_str!(
        "../../../../contract/fixtures/extension-host.json"
    ))["valid_frames"]
        .as_array()
        .expect("fixture frames")
        .iter()
        .find(|row| row["definition"] == definition)
        .expect("service fixture")["value"]
        .clone()
}

#[tokio::test]
async fn replay_contract_exchange() {
    let fixtures = fixture(include_str!(
        "../../../../contract/fixtures/runtime-protocol.json"
    ));
    let mut call = fixtures["valid"]["Call a tool with one argument object"]["value"].clone();
    let mut stop = fixtures["valid"]["Stop a worker"]["value"].clone();
    call["target"] = json!("echo");
    call["arguments"] = json!({"text":"from contract"});
    // Fixtures describe individual frames, so assign an ID in transcript order.
    call["id"] = json!(3);
    stop["id"] = json!(4);
    with_worker(Extension::new().tool(echo), TIMEOUT, async |mut host| {
        assert_eq!(host.hello().await.expect("hello")["protocol_version"], 1);
        assert_eq!(
            host.bind(json!({"tools":[{"id":"echo"}]}))
                .await
                .expect("bind"),
            json!({"bound":["echo"]})
        );
        host.replay([
            Step::Send(Frame::Control(call)),
            Step::Expect(Frame::Control(json!({"id":3,"value":"from contract"}))),
            Step::Send(Frame::Control(stop.clone())),
            Step::Expect(Frame::Control(json!({"id":stop["id"],"value":null}))),
        ])
        .await
        .expect("contract replay");
    })
    .await
    .expect("worker exit");
}

#[tokio::test]
async fn routes_reentrant_and_out_of_order_replies() {
    with_worker(Extension::new().tool(relay).tool(echo), TIMEOUT, async |mut host| {
        host.hello().await.expect("hello");
        host.bind(json!({"tools":[{"id":"relay"},{"id":"echo"}]})).await.expect("bind");
        let outer = host.call("outer", "relay", json!({"text":"Ada"})).await.expect("start relay");
        let request = host.receive_control().await.expect("remote request");
        assert_eq!(request, json!({"id":1,"call":"outer","op":"host_call","service":"tool-call","payload":["echo",["Ada"],{}]}));
        let second = host.call("second", "relay", json!({"text":"Bob"})).await.expect("concurrent relay");
        let request_two = host.receive_control().await.expect("second remote request");
        assert_eq!(request_two["id"], 2);
        let nested = host.call("nested", "echo", json!({"text":"Ada"})).await.expect("nested call");
        let value = host.success(nested).await.expect("nested result");
        host.answer(&request_two, json!("Bob")).await.expect("reply out of order");
        assert_eq!(host.success(second).await.expect("second reply"), "Bob");
        host.answer(&request, value).await.expect("reply to outer service");
        assert_eq!(host.success(outer).await.expect("first reply"), "Ada");
        host.stop().await.expect("stop");
    }).await.expect("worker exit");
}

#[tokio::test]
async fn cancels_only_one_call_and_ignores_its_late_reply() {
    with_worker(
        Extension::new().tool(waiting).tool(echo),
        TIMEOUT,
        async |mut host| {
            host.hello().await.expect("hello");
            host.bind(json!({"tools":[{"id":"waiting"},{"id":"echo"}]}))
                .await
                .expect("bind");
            let waiting_id = host
                .call("one", "waiting", json!({}))
                .await
                .expect("start call");
            let late = host
                .receive_control()
                .await
                .expect("pending service request");
            host.cancel("one").await.expect("cancel ack");
            let failure = host.receive_control().await.expect("call reply");
            assert_eq!(failure["id"], waiting_id);
            assert_eq!(failure["error"]["code"], "cancelled");
            host.answer(&late, Value::Null).await.expect("late reply");
            let echo_id = host
                .call("two", "echo", json!({"text":"alive"}))
                .await
                .expect("call after cancel");
            assert_eq!(host.success(echo_id).await.expect("echo result"), "alive");
        },
    )
    .await
    .expect("exit on EOF");
}

#[tokio::test]
async fn preserves_remote_faults_and_keeps_context_separate_from_tools() {
    let extension = Extension::new()
        .tool(relay)
        .prompt("Static prompt")
        .context(|ctx, facts| {
            assert_eq!(ctx.session_id(), Some(facts.session_id.as_str()));
            Box::pin(async move { Ok(Some(format!("Session: {}", facts.session_id))) })
        });
    with_worker(extension, TIMEOUT, async |mut host| {
        host.hello().await.expect("hello");
        assert_eq!(
            host.bind(json!({"tools":[{"id":"relay"}],"prompt":"Static prompt","context":{"handler":"context"}}))
                .await
                .expect("bind"),
            json!({"bound":["relay","context"]})
        );
        let cb = host
            .request(
                json!({"op":"call","call":"context","target":"context","kind":"callback","arguments":{
            "session_id":"test","cwd":"/t","session_root":"/t","project_root":"/t","channel":"tui"
        },"context":{"session":{"id":"test"}}}),
            )
            .await
            .expect("context request");
        assert_eq!(host.success(cb).await.expect("context"), "Session: test");
        let outer = host
            .call("relay", "relay", json!({"text":"Ada"}))
            .await
            .expect("call");
        let request = host.receive_control().await.expect("service call");
        let error = json!({"code":"denied","message":"Service unavailable.","data":null});
        host.send(Frame::Control(json!({"id":request["id"],"error":error})))
            .await
            .expect("send error");
        assert_eq!(
            host.receive_control().await.expect("fault"),
            json!({"id":outer,"error":error})
        );
        host.stop().await.expect("stop");
    })
    .await
    .expect("worker exit");
}

#[tokio::test]
async fn matches_service_fixtures() {
    with_worker(Extension::new().tool(services), TIMEOUT, async |mut host| {
        host.hello().await.expect("hello");
        host.bind(json!({"tools":[{"id":"services"}]})).await.expect("bind");
        let call = host.call("one", "services", json!({})).await.expect("call");
        let scripted = [
            ("state-set", extension_fixture("state-set_service")),
            ("activity-publish", extension_fixture("activity-publish_service")),
            ("ask-form", extension_fixture("ask-form_service")),
            ("secret-reveal", json!({"payload":"vis-secret:fixture","result":"test-only answer"})),
            ("secret-forget", json!({"payload":"vis-secret:fixture","result":true})),
            ("bus-subscribe", json!({"payload":{"op":"open","pattern":"example.*","scope":"session"},"result":{"id":"subscription"}})),
            ("bus-subscribe", extension_fixture("bus-subscribe_service")),
            ("bus-subscribe", json!({"payload":{"op":"close","id":"subscription"},"result":{"is_closed":true}})),
            ("attach", json!({"payload":{"path":"proof.txt"},"result":{"id":"proof","kind":"text","media_type":"text/plain","size":3,"audience":"both"}})),
        ];
        for (service, row) in scripted {
            let request = host.receive_control().await.expect("service request");
            assert_eq!(request["service"], service);
            assert_eq!(request["payload"], row["payload"]);
            host.answer(&request, row["result"].clone()).await.expect("service response");
        }
        host.success(call).await.expect("call completed");
        host.stop().await.expect("stop");
    }).await.expect("worker exit");
}

#[tokio::test]
async fn rejects_an_unnegotiated_chunk() {
    let result = with_worker(Extension::new(), TIMEOUT, async |mut host| {
        host.send(Frame::Chunk {
            stream: 7,
            bytes: vec![],
        })
        .await
        .expect("chunk");
    })
    .await;
    assert!(matches!(
        result.unwrap_err().as_ref(),
        Error::Protocol("No extension bulk stream was opened.")
    ));
}

#[tool]
async fn opaque_reply(cx: &CallContext, _: Empty) -> Result<Value> {
    cx.tool_call("example", &[], &Default::default()).await
}

#[tokio::test]
async fn carries_opaque_sdk_fixture_data_unchanged() {
    // The SDK exchange fixture records HTTP. Only its response body crosses this
    // pipe; the fake host doesn't implement HTTP routes.
    let fixture = fixture(include_str!(
        "../../../../contract/fixtures/sdk-exchanges.json"
    ));
    let body = &fixture["exchanges"]["GET /v1/views/live/:view-id"][0]["response"]["body"]["json"];
    assert!(body["view"].is_object());
    with_worker(
        Extension::new().tool(opaque_reply),
        TIMEOUT,
        async |mut host| {
            host.hello().await.expect("hello");
            host.bind(json!({"tools":[{"id":"opaque_reply"}]}))
                .await
                .expect("bind");
            let call = host
                .call("one", "opaque_reply", json!({}))
                .await
                .expect("call");
            let request = host.receive_control().await.expect("service call");
            host.answer(&request, body.clone()).await.expect("reply");
            assert_eq!(&host.success(call).await.expect("tool result"), body);
            host.stop().await.expect("stop");
        },
    )
    .await
    .expect("worker exit");
}

#[tool]
async fn run_command(cx: &CallContext, _: Empty) -> Result<Value> {
    let output = cx
        .host_exec(
            vis_extension::HostExec::new("spel")
                .args(["status", "arg with spaces"])
                .cwd("/work")
                .env("FLAG", "1")
                .stdin("request")
                .timeout(std::time::Duration::from_secs(2)),
        )
        .await?;
    Ok(
        json!({"path":output.path,"home_mode":output.home_mode,"exit":output.exit_code,"text":output.stdout}),
    )
}

#[tokio::test]
async fn host_exec_round_trip() {
    with_worker(
        Extension::new().tool(run_command),
        TIMEOUT,
        async |mut host| {
            host.hello().await.expect("hello");
            host.bind(json!({"tools":[{"id":"run_command"}]}))
                .await
                .expect("bind");
            let call = host
                .call("one", "run_command", json!({}))
                .await
                .expect("call");
            let request = host.receive_control().await.expect("host call");
            assert_eq!(
                request["payload"],
                json!({"name":"spel","args":["status","arg with spaces"],
            "cwd":"/work","env":{"FLAG":"1"},"stdin":"request","timeout_ms":2000})
            );
            host.answer_host_exec(
                &request,
                &vis_extension::ExecOutput {
                    path: "/bin/spel".into(),
                    home_mode: vis_extension::HomeMode::Private,
                    jailed: true,
                    exit_code: Some(5),
                    stdout: "answer".into(),
                    stderr: String::new(),
                    duration_ms: 10,
                },
            )
            .await
            .expect("reply");
            assert_eq!(
                host.success(call).await.expect("result"),
                json!({"path":"/bin/spel","home_mode":"private","exit":5,"text":"answer"})
            );
            host.stop().await.expect("stop");
        },
    )
    .await
    .expect("worker exit");
}

#[tool]
async fn score_inputs(cx: &CallContext, _: Empty) -> Result<Value> {
    use vis_extension::services::{DecisionModel, DecisionResult, DecisionTask, Infer};
    assert!(cx.decision_models().await?.is_empty());
    cx.infer(Infer::new("hello", DecisionTask::Intent)).await?;
    cx.infer(
        Infer::new(
            Value::Null,
            DecisionTask::Routing(vec!["a".into(), "b".into()]),
        )
        .png(b"abc")
        .jpeg(b"xyz")
        .model(DecisionModel::D1ThreeB),
    )
    .await?;
    let done = Infer::new(Value::Null, DecisionTask::Completion).wav(b"RIFF");
    let reply = cx.infer(done).await?;
    let Some(DecisionResult::Noul { noul, .. }) = reply.answers.get("completion") else {
        return Err(Error::InvalidResult);
    };
    Ok(json!([reply.model, noul]))
}

#[tokio::test]
async fn infer_switches_models_and_media_per_call() {
    with_worker(Extension::new().tool(score_inputs), TIMEOUT, async |mut host| {
        host.hello().await.expect("hello");
        host.bind(json!({"tools":[{"id":"score_inputs"}]})).await.expect("bind");
        let call = host.call("one","score_inputs",json!({})).await.expect("call");
        let answer = "eyJtb2RlbCI6ImQxLW9tbmktNjAwTSIsInJvdXRpbmciOnsibW9kZWwiOiJkMS1vbW5pLTYwME0iLCJtb2RlbF9yZWYiOiJkMS1vbW5pLTYwME0iLCJwcmVjaXNpb24iOiJpbnQ4In0sImFuc3dlcnMiOnsiY29tcGxldGlvbiI6eyJ0eXBlIjoibm91bCIsIm5vdWwiOjAuNzUsImNvbmZpZGVuY2UiOjAuNzV9fSwidXNhZ2UiOnsiaW5wdXRfdG9rZW5zIjozLCJvdXRwdXRfdG9rZW5zIjowfX0=";
        for (expected, content) in [
            (json!({"method":"GET","route":"/v1/decisions/models"}), "eyJtb2RlbHMiOltdfQ=="),
            (json!({"method":"POST","route":"/v1/systemone","body":{"state":"hello","task":"intent","model":"d3-edge"}}), answer),
            (json!({"method":"POST","route":"/v1/systemone","body":{"state":null,"task":"routing","criteria":["a","b"],"model":"d1-3B","images":["data:image/png;base64,YWJj","data:image/jpeg;base64,eHl6"]}}), answer),
            (json!({"method":"POST","route":"/v1/systemone","body":{"state":null,"task":"completion","model":"d1-omni-600M","files":["data:audio/wav;base64,UklGRg=="]}}), answer),
        ] {
            let request = host.receive_control().await.expect("request");
            assert_eq!(request["service"],"gateway-request");
            assert_eq!(request["payload"],expected);
            host.answer(&request,json!({"status":200,"headers":{},"content":content})).await.expect("reply");
        }
        assert_eq!(host.success(call).await.expect("result"),json!(["d1-omni-600M",0.75]));
        host.stop().await.expect("stop");
    }).await.expect("worker exit");
}

#[tool]
async fn generate_inputs(cx: &CallContext, _: Empty) -> Result<Value> {
    use vis_extension::services::{Generate, GenerationBackendId};
    let backends = cx.generation_backends().await?;
    assert_eq!(backends[0].id, GenerationBackendId::LlamaCpp);
    assert!(backends[0].available && backends[0].media);
    assert_eq!(backends[0].devices, ["cpu"]);
    assert!(backends[0].reason.is_none());
    assert_eq!(backends[1].id, GenerationBackendId::Mlx);
    assert!(!backends[1].available);
    assert_eq!(backends[1].reason.as_deref(), Some("Not installed"));
    let models = cx.generation_models().await?;
    let model = models
        .iter()
        .find(|m| m.available && m.projector && m.backend == backends[0].id)
        .ok_or(Error::InvalidResult)?;
    let prompt = Generate::new(&model.id).prompt("describe");
    cx.generate(
        prompt
            .clone()
            .png(b"abc")
            .jpeg(b"xyz")
            .max_tokens(512)
            .temperature(0.7),
    )
    .await?;
    cx.generate(prompt.wav(b"RIFF")).await?;
    let output = cx
        .generate(Generate::new("humanizer").prompt("rewrite"))
        .await?;
    Ok(json!([
        output.text,
        output.prompt_tokens,
        output.generated_tokens
    ]))
}

#[tokio::test]
async fn generate_lists_models_and_keeps_media_and_sampling_per_call() {
    with_worker(Extension::new().tool(generate_inputs), TIMEOUT, async |mut host| {
        host.hello().await.expect("hello");
        host.bind(json!({"tools":[{"id":"generate_inputs"}]})).await.expect("bind");
        let call = host.call("one","generate_inputs",json!({})).await.expect("call");
        let generation = "eyJ0ZXh0IjoiZG9uZSIsInByb21wdF90b2tlbnMiOjMsImdlbmVyYXRlZF90b2tlbnMiOjF9";
        let catalog = "eyJtb2RlbHMiOlt7ImlkIjoib21uaSIsInByb2plY3RvciI6dHJ1ZSwiYmFja2VuZCI6ImxsYW1hLmNwcCIsImF2YWlsYWJsZSI6dHJ1ZX1dLCJiYWNrZW5kcyI6W3siaWQiOiJsbGFtYS5jcHAiLCJhdmFpbGFibGUiOnRydWUsIm1lZGlhIjp0cnVlLCJkZXZpY2VzIjpbImNwdSJdLCJyZWFzb24iOm51bGx9LHsiaWQiOiJtbHgiLCJhdmFpbGFibGUiOmZhbHNlLCJtZWRpYSI6ZmFsc2UsImRldmljZXMiOltdLCJyZWFzb24iOiJOb3QgaW5zdGFsbGVkIn1dfQ==";
        let list = json!({"method":"GET","route":"/v1/generate/models"});
        for (expected, content) in [
            (list.clone(), catalog),
            (list, catalog),
            (json!({"method":"POST","route":"/v1/generate","body":{"model":"omni","prompt":"describe","max_tokens":512,"temperature":0.7,"images":["data:image/png;base64,YWJj","data:image/jpeg;base64,eHl6"]}}), generation),
            (json!({"method":"POST","route":"/v1/generate","body":{"model":"omni","prompt":"describe","audio":"data:audio/wav;base64,UklGRg=="}}), generation),
            (json!({"method":"POST","route":"/v1/generate","body":{"model":"humanizer","prompt":"rewrite"}}), generation),
        ] {
            let request = host.receive_control().await.expect("request");
            assert_eq!(request["service"],"gateway-request");
            assert_eq!(request["payload"],expected);
            host.answer(&request,json!({"status":200,"headers":{},"content":content})).await.expect("reply");
        }
        assert_eq!(host.success(call).await.expect("result"),json!(["done",3,1]));
        host.stop().await.expect("stop");
    }).await.expect("worker exit");
}

#[tool]
async fn start_shell(cx: &CallContext, _: Empty) -> Result<Value> {
    #[cfg(not(windows))]
    let command = cx.bash("node repl.mjs");
    #[cfg(windows)]
    let command = cx.powershell("node repl.mjs");
    let task = command
        .cwd("/work")
        .env("NODE_ENV", "test")
        .stdin_open(true)
        .wait(Some(std::time::Duration::ZERO))
        .await?;
    let handle = task.detach();
    assert!(!format!("{handle:?}").contains("s-1"));
    let mut task = handle.attach(cx);
    let running = task.is_running();
    match task.cancel().await {
        Err(vis_extension::Error::Handler(fault)) => {
            Ok(json!({"running": running, "stop_error": fault.code}))
        }
        other => Ok(json!({"unexpected": format!("{other:?}")})),
    }
}

#[tool]
async fn run_shell(cx: &CallContext, _: Empty) -> Result<Value> {
    #[cfg(not(windows))]
    let task = cx.bash("echo hi").await?;
    #[cfg(windows)]
    let task = cx.powershell("echo hi").await?;
    let (stdout, stderr) = (task.stdout().await?, task.stderr().await?);
    Ok(json!({"returncode": task.returncode(), "stdout": stdout, "stderr": stderr}))
}

/// Answer the caller lookup, then each gateway request in order.
async fn answer_shell(host: &mut vis_extension_test::Host, exchanges: &[(Value, &str, u16)]) {
    let caller = host.receive_control().await.expect("caller");
    assert_eq!(caller["service"], "caller");
    host.answer(
        &caller,
        json!({"session_id":"s-1","turn":1,"is_child":false}),
    )
    .await
    .expect("caller reply");
    for (body, content, status) in exchanges {
        let request = host.receive_control().await.expect("gateway request");
        assert_eq!(request["service"], "gateway-request");
        let mut payload = request["payload"].clone();
        // A wait sends what is left of its time, so it can be below the full step.
        if let Some(wait) = payload.get_mut("query")
            && let Some(left) = wait.as_str().and_then(|w| w.strip_prefix("wait_ms="))
        {
            let left: u64 = left.parse().expect("wait_ms");
            assert!((1..=10_000).contains(&left), "wait_ms {left}");
            *wait = json!("wait_ms=10000");
        }
        assert_eq!(&payload, body);
        host.answer(
            &request,
            json!({"status":status,"headers":{},"content":content}),
        )
        .await
        .expect("gateway reply");
    }
}

#[tokio::test]
async fn shell_requests_go_to_the_calling_session() {
    with_worker(
        Extension::new().tool(start_shell),
        TIMEOUT,
        async |mut host| {
            host.hello().await.expect("hello");
            host.bind(json!({"tools":[{"id":"start_shell"}]}))
                .await
                .expect("bind");
            let call = host
                .call("one", "start_shell", json!({}))
                .await
                .expect("call");
            answer_shell(
                &mut host,
                &[
                    (
                        json!({"method":"POST","route":"/v1/sessions/s-1/shell",
                            "body":{"command":"node repl.mjs","cwd":"/work",
                            "env":{"NODE_ENV":"test"},"is_stdin_open":true}}),
                        "eyJpZCI6InNoLTEiLCJzdGF0dXMiOiJydW5uaW5nIn0=",
                        200,
                    ),
                    (
                        json!({"method":"POST","route":"/v1/sessions/s-1/shell/sh-1/stop"}),
                        "eyJlcnJvciI6eyJjb2RlIjoiZm9yYmlkZGVuLXNlc3Npb24iLCJtZXNzYWdlIjoiVXNlIHRoZSBib3VuZCBzZXNzaW9uLiJ9fQ==",
                        403,
                    ),
                ],
            )
            .await;
            assert_eq!(
                host.success(call).await.expect("result"),
                json!({"running":true,"stop_error":"forbidden-session"})
            );
            host.stop().await.expect("stop");
        },
    )
    .await
    .expect("worker exit");
}

#[tokio::test]
async fn an_awaited_command_waits_for_its_exit() {
    with_worker(
        Extension::new().tool(run_shell),
        TIMEOUT,
        async |mut host| {
            host.hello().await.expect("hello");
            host.bind(json!({"tools":[{"id":"run_shell"}]}))
                .await
                .expect("bind");
            let call = host.call("one", "run_shell", json!({})).await.expect("call");
            answer_shell(
                &mut host,
                &[
                    (
                        json!({"method":"POST","route":"/v1/sessions/s-1/shell",
                            "body":{"command":"echo hi"}}),
                        "eyJpZCI6InNoLTIiLCJzdGF0dXMiOiJydW5uaW5nIn0=",
                        200,
                    ),
                    (
                        json!({"method":"GET","route":"/v1/sessions/s-1/shell/sh-2",
                            "query":"wait_ms=10000"}),
                        "eyJzdGF0dXMiOiJleGl0ZWQiLCJleGl0IjowLCJzdGRvdXQiOiJoXHUyMDI2aVxuIiwic3Rkb3V0X29taXR0ZWRfY2hhcnMiOjMwMDAwMCwic3RkZXJyIjoib29wc1xuIiwic3RkZXJyX29taXR0ZWRfY2hhcnMiOjB9",
                        200,
                    ),
                    // The result has only the ends of a long stdout, so the rest is read in parts.
                    (
                        json!({"method":"GET","route":"/v1/sessions/s-1/shell/sh-2/output",
                            "query":"stream=stdout&offset=0&limit=262144"}),
                        "eyJ0ZXh0IjoiaCIsIm5leHQiOjEsInNpemUiOjN9",
                        200,
                    ),
                    (
                        json!({"method":"GET","route":"/v1/sessions/s-1/shell/sh-2/output",
                            "query":"stream=stdout&offset=1&limit=262144"}),
                        "eyJ0ZXh0IjoiaVxuIiwibmV4dCI6Mywic2l6ZSI6M30=",
                        200,
                    ),
                ],
            )
            .await;
            assert_eq!(
                host.success(call).await.expect("result"),
                json!({"returncode":0,"stdout":"hi\n","stderr":"oops\n"})
            );
            host.stop().await.expect("stop");
        },
    )
    .await
    .expect("worker exit");
}

#[tokio::test]
async fn operation_hooks_bind_and_receive_callback_arguments() {
    let extension = Extension::new().hook("repair", |_, args| Box::pin(async move { Ok(args) }));
    with_worker(extension, TIMEOUT, async |mut host| {
        host.hello().await.expect("hello");
        let declaration = json!({"tools":[],"hooks":[{"id":"repair","phase":"before","ops":["block"]}]});
        assert_eq!(host.bind(declaration).await.expect("bind"), json!({"bound":["hooks/repair"]}));
        let args = json!({"code":"(+ 2 3)"});
        let id = host.request(json!({"op":"call","call":"repair","target":"hooks/repair","kind":"callback","arguments":args,"context":{}})).await.expect("callback");
        assert_eq!(host.success(id).await.expect("reply"),args);
        host.stop().await.expect("stop");
    }).await.expect("worker exit");
}
