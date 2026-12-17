//! The Alibaba console adapter against `contract/fixtures/alibaba-console.json`.
use serde_json::{Value, json};
use vis_llm_providers::{
    alibaba_console::{
        self, AccessKey, Answer, Site,
        oauth::{self, Grant, Session},
    },
    auth::Pkce,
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
fn alibaba_keeps_the_whole_snapshot_on_timeout_or_missing_windows() {
    let id = "alibaba-token-plan";
    let report = |data: Value, now| {
        limits::console_report(id, alibaba_console::parse_usage(id, 200, &data), now)
    };
    let good = report(
        json!({"per5HourPercentage":0.9,"per1WeekPercentage":0.1,"per5HourResetTime":9000}),
        1000,
    );
    for next in [
        limits::empty_report(id, "error", 2000),
        report(json!({}), 2000),
        report(json!({"per1WeekPercentage":0.5}), 2000),
        report(
            json!({"per5HourPercentage":0.2,"per1MonthPercentage":0.3,"per5HourResetTime":9000}),
            2000,
        ),
        report(
            json!({"per5HourPercentage":0.2,"per1WeekPercentage":0.3}),
            2000,
        ),
    ] {
        let cached = limits::settle(next, 60000, 0, Some(good.clone()));
        assert_eq!(
            cached.report["dynamic"]["limits"],
            good["dynamic"]["limits"]
        );
        assert_eq!(cached.report["fetched_at_ms"], 1000);
        assert!(cached.report["dynamic"]["note"].is_string());
        assert_eq!(cached.last_good.as_ref(), Some(&good));
        assert_eq!(cached.expires_at_ms, limits::LIMITS_FRESH_MS);
    }
    let fresh = report(
        json!({"per5HourPercentage":0.2,"per1WeekPercentage":0.3,"per5HourResetTime":10000}),
        3000,
    );
    assert_eq!(
        limits::settle(fresh.clone(), 60000, 0, Some(good.clone())).last_good,
        Some(fresh)
    );
    let denied = limits::console_report(id, Answer::SignedOut, 4000);
    assert_eq!(
        limits::settle(denied, 60000, 0, Some(good)).report["status"],
        "unauthenticated"
    );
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
    let key = AccessKey {
        id: "id".into(),
        secret: "secret".into(),
        security_token: None,
    };
    let token = alibaba_console::token_request(china, &key, 0, "n");
    assert_eq!(
        token.url,
        "https://modelstudio.cn-beijing.aliyuncs.com/modelstudio/cli/generateAccessToken"
    );
    assert!(alibaba_console::usage_request("zai", china, "tok").is_none());
}

fn status(case: &Value) -> u16 {
    u16::try_from(case["status"].as_u64().unwrap()).unwrap()
}

/// The vectors come from the signer of `bailian-cli` 2.21.0 with the same inputs.
#[test]
fn both_key_kinds_sign_like_the_official_cli() {
    for case in fixture()["oauth"]["signatures"].as_array().unwrap() {
        let site = alibaba_console::site(case["site"].as_str().unwrap()).unwrap();
        let key = AccessKey {
            id: case["id"].as_str().unwrap().into(),
            secret: case["secret"].as_str().unwrap().into(),
            security_token: case["security_token"].as_str().map(str::to_owned),
        };
        let request = alibaba_console::token_request(
            site,
            &key,
            case["now_ms"].as_i64().unwrap(),
            case["nonce"].as_str().unwrap(),
        );
        assert_eq!(
            request.headers["authorization"], case["authorization"],
            "{}",
            case["name"]
        );
        assert_eq!(
            request
                .headers
                .get("x-acs-security-token")
                .map(String::as_str),
            case["security_token"].as_str(),
            "{}",
            case["name"]
        );
    }
}

#[test]
fn sign_in_replies_become_sessions() {
    for case in fixture()["oauth"]["tokens"].as_array().unwrap() {
        let name = case["name"].as_str().unwrap();
        let grant = oauth::parse_session(
            status(case),
            &case["reply"],
            case["previous"].as_str(),
            case["now_ms"].as_i64().unwrap(),
        );
        match case["grant"].as_str().unwrap() {
            "session" => {
                let want = &case["session"];
                assert_eq!(
                    grant,
                    Grant::Session(Session {
                        access_token: want["access_token"].as_str().unwrap().into(),
                        refresh_token: want["refresh_token"].as_str().unwrap().into(),
                        expires_at_ms: want["expires_at_ms"].as_i64().unwrap(),
                    }),
                    "{name}"
                );
            }
            "rejected" => assert_eq!(grant, Grant::Rejected, "{name}"),
            "failed" => assert_eq!(grant, Grant::Failed(status(case)), "{name}"),
            other => panic!("{name}: unknown grant {other}"),
        }
    }
}

#[test]
fn the_exchange_gives_a_temporary_key() {
    for case in fixture()["oauth"]["exchanges"].as_array().unwrap() {
        let name = case["name"].as_str().unwrap();
        let sts = oauth::parse_sts(
            status(case),
            &case["reply"],
            case["now_ms"].as_i64().unwrap(),
        );
        if let Some(refused) = case["refused"].as_u64() {
            assert_eq!(sts, Err(u16::try_from(refused).unwrap()), "{name}");
            continue;
        }
        let want = &case["key"];
        assert_eq!(
            sts,
            Ok((
                AccessKey {
                    id: want["id"].as_str().unwrap().into(),
                    secret: want["secret"].as_str().unwrap().into(),
                    security_token: want["security_token"].as_str().map(str::to_owned),
                },
                case["ends_at_ms"].as_i64().unwrap(),
            )),
            "{name}"
        );
    }
}

#[test]
fn the_sign_in_uses_the_cli_client_of_each_site() {
    let pkce = Pkce::from_bytes([1; 32], [2; 32]);
    let intl = alibaba_console::site("https://coding-intl.dashscope.aliyuncs.com/v1").unwrap();
    let china = alibaba_console::site("https://dashscope.aliyuncs.com/compatible-mode/v1").unwrap();
    let url = oauth::authorize_url(intl, &pkce);
    assert!(
        url.starts_with("https://signin.alibabacloud.com/oauth2/v1/auth?response_type=code&client_id=4102369295402391842&"),
        "{url}"
    );
    assert!(
        url.contains("redirect_uri=http%3A%2F%2F127.0.0.1%3A12345%2Foauth%2Fcallback"),
        "{url}"
    );
    assert!(url.contains("code_challenge_method=S256"), "{url}");
    assert!(
        oauth::authorize_url(china, &pkce).starts_with("https://signin.aliyun.com/oauth2/v1/auth?")
    );
    assert_ne!(oauth::file(intl), oauth::file(china));

    let request = oauth::code_request(intl, &pkce, "code-1", Some(pkce.state()), false).unwrap();
    assert_eq!(request.url, "https://oauth.alibabacloud.com/v1/token");
    let body = String::from_utf8(request.body).unwrap();
    assert!(
        body.starts_with(
            "grant_type=authorization_code&client_id=4102369295402391842&code=code-1&"
        ),
        "{body}"
    );
    assert!(body.contains("code_verifier="), "{body}");
    // A callback with another state, or none, is refused.
    assert!(oauth::code_request(intl, &pkce, "code-1", Some("other"), false).is_none());
    assert!(oauth::code_request(intl, &pkce, "code-1", None, false).is_none());
    assert!(oauth::code_request(intl, &pkce, "code-1", None, true).is_some());

    assert_eq!(
        oauth::refresh_request(china, "rt").url,
        "https://oauth.aliyun.com/v1/token"
    );
    assert_eq!(
        oauth::revoke_request(china, "rt").url,
        "https://oauth.aliyun.com/v1/revoke"
    );
    let exchange = oauth::exchange_request(intl, "at");
    assert_eq!(exchange.url, "https://oauth.alibabacloud.com/v1/exchange");
    assert_eq!(exchange.headers["authorization"], "Bearer at");

    let session = Session {
        access_token: "at".into(),
        refresh_token: "rt".into(),
        expires_at_ms: 100_000,
    };
    assert_eq!(
        Session::from_file(&session.file_bytes()),
        Some(session.clone())
    );
    assert!(!session.is_stale(39_999));
    assert!(session.is_stale(40_000));
}
