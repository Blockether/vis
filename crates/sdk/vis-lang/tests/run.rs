//! `run` against a fake host: the worker asks for its scratch, starts a jailed
//! shell with the argv as words, and reads the complete output from files.

use std::time::Duration;

use serde_json::{Value, json};
use vis_extension::{CallContext, Extension, ExtensionArgs, Result, tool};
use vis_extension_test::with_worker;
use vis_lang::{RunError, run};

const TIMEOUT: Duration = Duration::from_secs(5);

#[derive(serde::Deserialize, ExtensionArgs)]
#[expect(
    clippy::empty_structs_with_brackets,
    reason = "The wire carries an empty argument object, not null."
)]
struct Empty {}

#[tool]
async fn lint(cx: &CallContext, _: Empty) -> Result<Value> {
    match run(cx, ["ruff", "check", "a b.py"]).cwd("/work").await {
        Ok(done) => Ok(
            json!({"exit": done.exit_code, "out": done.out, "err": done.err,
                              "command": done.command}),
        ),
        Err(RunError::Missing(program)) => Ok(json!({"missing": program})),
        Err(other) => Ok(json!({"error": other.to_string()})),
    }
}

#[tool]
async fn coordinate(cx: &CallContext, _: Empty) -> Result<Value> {
    let changes = vis_lang::affected(cx).await?;
    let delta = vis_lang::affected_since(cx, &changes.revision).await?;
    assert!(delta.paths.is_empty());
    let notice =
        vis_lang::wait_for_changes(cx, &changes.revision, Duration::from_millis(500)).await?;
    assert_eq!(notice.paths, ["new.rs"]);
    assert!(notice.sequence > changes.sequence);
    let marker = vis_lang::try_warmup(cx).await?.unwrap();
    vis_lang::finish_warmup(cx, &marker).await?;
    vis_lang::acquire_build(cx, true).await?;
    let status = vis_lang::build_status(cx).await?;
    vis_lang::release_build(cx).await?;
    Ok(json!([changes, status]))
}

#[tokio::test]
async fn language_services_use_the_bound_call() {
    with_worker(
        Extension::new().tool(coordinate),
        TIMEOUT,
        async |mut host| {
            host.hello().await.unwrap();
            host.bind(json!({"tools":[{"id":"coordinate"}]}))
                .await
                .unwrap();
            let call = host.call("one", "coordinate", json!({})).await.unwrap();
            let changes = json!({"revision":"r","sequence":1,"complete":true,"paths":["gone.rs"]});
            let status = json!({"active":true,"waiting":0,"workers":2});
            for (service, payload, answer) in [
                ("language-affected", Value::Null, changes.clone()),
                (
                    "language-affected",
                    json!("r"),
                    json!({"revision":"r","sequence":1,"complete":true,"paths":[]}),
                ),
                (
                    "language-affected",
                    json!({"since":"r","wait_ms":500}),
                    json!({"revision":"s","sequence":2,"complete":true,"paths":["new.rs"]}),
                ),
                ("language-build", json!("warmup"), json!("marker")),
                ("language-build", json!({"warmed":"marker"}), Value::Null),
                ("language-build", json!("interactive"), Value::Null),
                ("language-build", json!("status"), status.clone()),
                ("language-build", json!("release"), Value::Null),
            ] {
                let request = host.receive_control().await.unwrap();
                assert_eq!(request["service"], service);
                assert_eq!(request["payload"], payload);
                host.answer(&request, answer).await.unwrap();
            }
            assert_eq!(host.success(call).await.unwrap(), json!([changes, status]));
            host.stop().await.unwrap();
        },
    )
    .await
    .unwrap();
}

fn base64(bytes: &[u8]) -> String {
    const ABC: &[u8] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut out = String::new();
    for chunk in bytes.chunks(3) {
        let b = [
            chunk[0],
            *chunk.get(1).unwrap_or(&0),
            *chunk.get(2).unwrap_or(&0),
        ];
        let n = u32::from(b[0]) << 16 | u32::from(b[1]) << 8 | u32::from(b[2]);
        for i in 0..4 {
            if i <= chunk.len() {
                out.push(char::from(ABC[(n >> (18 - 6 * i) & 63) as usize]));
            } else {
                out.push('=');
            }
        }
    }
    out
}

/// Answer one toolchain run: write `out` and `err` where the worker asked, exit with `code`.
async fn answer_run(
    host: &mut vis_extension_test::Host,
    scratch: &str,
    out: &str,
    err: &str,
    code: i32,
) {
    let temp = host.receive_control().await.expect("temp-dir");
    assert_eq!(temp["service"], "temp-dir");
    host.answer(&temp, json!(scratch))
        .await
        .expect("temp reply");
    let caller = host.receive_control().await.expect("caller");
    assert_eq!(caller["service"], "caller");
    host.answer(
        &caller,
        json!({"session_id":"s-1","turn":1,"is_child":false}),
    )
    .await
    .expect("caller reply");
    let start = host.receive_control().await.expect("start");
    let payload = &start["payload"];
    assert_eq!(payload["route"], "/v1/sessions/s-1/shell");
    let body = &payload["body"];
    assert_eq!(body["args"], json!(["ruff", "check", "a b.py"]));
    assert_eq!(body["cwd"], "/work");
    assert_eq!(body["timeout"], json!(300.0));
    if cfg!(windows) {
        assert!(body["command"].as_str().unwrap().contains("vis-run"));
    } else {
        let script = format!(r#"{} "$@""#, body["command"].as_str().unwrap());
        let output = std::process::Command::new("bash")
            .args([
                "-c",
                &script,
                "bash",
                "bash",
                "-c",
                "echo out; echo err >&2; exit 7",
            ])
            .env(
                "VIS_LANG_OUT",
                body["env"]["VIS_LANG_OUT"].as_str().unwrap(),
            )
            .env(
                "VIS_LANG_ERR",
                body["env"]["VIS_LANG_ERR"].as_str().unwrap(),
            )
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(7));
        assert_eq!(output.stdout, b"out\n");
        assert_eq!(output.stderr, b"err\n");
        for (key, expected) in [("VIS_LANG_OUT", "out\n"), ("VIS_LANG_ERR", "err\n")] {
            assert_eq!(
                std::fs::read_to_string(body["env"][key].as_str().unwrap()).unwrap(),
                expected
            );
        }
    }
    for (key, text) in [("VIS_LANG_OUT", out), ("VIS_LANG_ERR", err)] {
        let path = body["env"][key].as_str().expect(key);
        assert!(path.starts_with(scratch), "{path}");
        std::fs::write(path, text).unwrap();
    }
    let started = json!({"id":"sh-1","token":"t","snapshot":{"status":"exited","exit":code}});
    host.answer(
        &start,
        json!({"status":200,"headers":{},
        "content": base64(started.to_string().as_bytes())}),
    )
    .await
    .expect("start reply");
}

async fn lint_once(out: &'static str, err: &'static str, code: i32) -> Value {
    let scratch = std::env::temp_dir().join(format!("vis-lang-run-{}-{code}", std::process::id()));
    std::fs::create_dir_all(&scratch).unwrap();
    let dir = scratch.to_string_lossy().into_owned();
    let mut result = Value::Null;
    with_worker(Extension::new().tool(lint), TIMEOUT, async |mut host| {
        host.hello().await.expect("hello");
        host.bind(json!({"tools":[{"id":"lint"}]}))
            .await
            .expect("bind");
        let call = host.call("one", "lint", json!({})).await.expect("call");
        answer_run(&mut host, &dir, out, err, code).await;
        result = host.success(call).await.expect("result");
        host.stop().await.expect("stop");
    })
    .await
    .expect("worker exit");
    let left: Vec<_> = std::fs::read_dir(scratch.join("vis-lang"))
        .unwrap()
        .collect();
    assert!(left.is_empty(), "the run directory is removed");
    std::fs::remove_dir_all(&scratch).unwrap();
    result
}

#[tokio::test]
async fn a_run_reads_all_output_from_its_files() {
    let long = "x".repeat(200_000);
    let out: &'static str = Box::leak(format!("{long}\nend\n").into_boxed_str());
    let result = lint_once(out, "warn\n", 1).await;
    assert_eq!(result["exit"], 1);
    assert_eq!(result["out"].as_str().unwrap().len(), out.len());
    assert_eq!(result["err"], "warn\n");
    assert_eq!(result["command"], json!(["ruff", "check", "a b.py"]));
}

#[tokio::test]
async fn a_missing_program_is_named() {
    let result = lint_once("", "bash: ruff: command not found\n", 127).await;
    assert_eq!(result, json!({"missing":"ruff"}));
}
