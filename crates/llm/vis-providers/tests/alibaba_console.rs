//! The Alibaba console adapter against `contract/fixtures/alibaba-console.json`.
use serde_json::{Value, json};
use vis_providers::{
    alibaba_console::{self, Answer, Site},
    limits,
};

fn fixture() -> Value {
    serde_json::from_str(include_str!(
        "../../../../contract/fixtures/alibaba-console.json"
    ))
    .unwrap()
}

fn close(actual: &Value, expected: &Value, what: &str) {
    match (actual.as_f64(), expected.as_f64()) {
        (Some(a), Some(e)) => assert!((a - e).abs() < 1e-9, "{what}: {a} != {e}"),
        _ => assert_eq!(actual, expected, "{what}"),
    }
}

#[test]
fn the_site_follows_the_inference_host() {
    for case in fixture()["sites"].as_array().unwrap() {
        let url = case["base_url"].as_str().unwrap();
        let expected = (!case["site"].is_null()).then(|| Site {
            region: if case["site"]["region"] == "cn-beijing" {
                "cn-beijing"
            } else {
                "ap-southeast-1"
            },
            international: case["site"]["international"] == true,
        });
        assert_eq!(alibaba_console::site(url), expected, "{url}");
        if let Some(site) = expected {
            assert_eq!(site.region, case["site"]["region"], "{url}");
        }
    }
}

#[test]
fn a_token_keeps_its_expiry() {
    for case in fixture()["tokens"].as_array().unwrap() {
        let token = alibaba_console::parse_token(
            u16::try_from(case["status"].as_u64().unwrap()).unwrap(),
            &case["reply"],
            case["now_ms"].as_i64().unwrap(),
        );
        assert_eq!(
            token.map(|t| t.expires_at_ms),
            case["expires_at_ms"].as_i64(),
            "{}",
            case["name"]
        );
    }
}

#[test]
fn console_replies_become_quota_rows() {
    for case in fixture()["usage"].as_array().unwrap() {
        let name = case["name"].as_str().unwrap();
        let provider = case["provider"].as_str().unwrap();
        let status = u16::try_from(case["status"].as_u64().unwrap()).unwrap();
        let answer = alibaba_console::parse_usage(provider, status, &case["reply"]);
        match case["answer"].as_str().unwrap() {
            "rows" => {
                let Answer::Rows(rows, note) = &answer else {
                    panic!("{name}: {answer:?}");
                };
                assert_eq!(
                    note.map(str::to_owned),
                    case["note"].as_str().map(str::to_owned),
                    "{name}"
                );
                let expected = case["rows"].as_array().unwrap();
                assert_eq!(rows.len(), expected.len(), "{name}");
                for (row, want) in rows.iter().zip(expected) {
                    assert_eq!(row["id"], want["id"], "{name}");
                    for key in ["used", "limit", "remaining"] {
                        close(&row[key], &want[key], &format!("{name} {key}"));
                    }
                    assert_eq!(row["window"]["unit"], want["unit"], "{name}");
                    assert_eq!(row["window"]["size"], want["size"], "{name}");
                    assert_eq!(
                        row["window"]["resets_at_ms"], want["resets_at_ms"],
                        "{name}"
                    );
                    assert_eq!(row["scope"], "plan", "{name}");
                }
            }
            "signed-out" => assert_eq!(answer, Answer::SignedOut, "{name}"),
            "failed" => assert_eq!(
                answer,
                Answer::Failed(status, case["code"].as_str().map(str::to_owned)),
                "{name}"
            ),
            other => panic!("{name}: unknown answer {other}"),
        }
    }
}

#[test]
fn the_console_report_goes_through_the_shared_cache() {
    let case = &fixture()["usage"][0];
    let answer = alibaba_console::parse_usage("alibaba-coding-plan", 200, &case["reply"]);
    let report = limits::console_report("alibaba-coding-plan", answer, 1_000);
    assert_eq!(report["status"], "ok");
    let presented = limits::present_report("Alibaba Coding Plan", report);
    let cached = limits::settle(presented, alibaba_console::LIMITS_FRESH_MS, 0, None);
    assert_eq!(cached.expires_at_ms, alibaba_console::LIMITS_FRESH_MS);
    assert!(cached.last_good.is_some());
    assert_eq!(
        cached.report["dynamic"]["limits"].as_array().unwrap().len(),
        3
    );

    // A throttled console serves the last good report and backs off.
    let throttled = limits::console_report("alibaba-coding-plan", Answer::Failed(429, None), 2_000);
    let backed_off = limits::settle(
        throttled,
        alibaba_console::LIMITS_FRESH_MS,
        0,
        cached.last_good,
    );
    assert_eq!(backed_off.expires_at_ms, limits::THROTTLED_FRESH_MS);
    assert_eq!(
        backed_off.report["dynamic"]["limits"]
            .as_array()
            .unwrap()
            .len(),
        3
    );

    for (answer, status) in [
        (Answer::SignedOut, "unauthenticated"),
        (Answer::Rejected(404), "unauthenticated"),
        (Answer::Rejected(503), "error"),
    ] {
        assert_eq!(
            limits::console_report("alibaba-token-plan", answer, 0)["status"],
            json!(status)
        );
    }
}

#[test]
fn the_quota_read_names_the_plan_and_the_region() {
    let china = alibaba_console::site("https://dashscope.aliyuncs.com/compatible-mode/v1").unwrap();
    let request = alibaba_console::usage_request("alibaba-coding-plan", china, "tok").unwrap();
    assert_eq!(
        request.url,
        "https://bailian-cs.console.aliyun.com/cli/api.json?action=BroadScopeAspnGateway&product=sfm_bailian&api=zeldaEasy.broadscope-bailian.codingPlan.queryCodingPlanInstanceInfoV2"
    );
    assert_eq!(request.headers["authorization"], "Bearer tok");
    let body = String::from_utf8(request.body).unwrap();
    assert!(body.ends_with("&region=cn-beijing"), "{body}");
    assert!(body.contains("sfm_codingplan_public_cn"), "{body}");
    let token = alibaba_console::token_request(china, "id", "secret", 0, "n");
    assert_eq!(
        token.url,
        "https://modelstudio.cn-beijing.aliyuncs.com/modelstudio/cli/generateAccessToken"
    );
    assert!(alibaba_console::usage_request("zai", china, "tok").is_none());
}
