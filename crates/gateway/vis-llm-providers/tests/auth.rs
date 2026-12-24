use serde_json::{Value, json};
use vis_llm_providers::auth::{
    AccountType, AuthError, ClientCredentials, CopilotLease, DeviceCode, DevicePoll, OAuth,
    OAuthToken, Pkce, antigravity_email, codex_poll, copilot_cache_account, copilot_exchange,
    copilot_poll, device_start, key_book, refresh_request,
};
use vis_llm_providers::ports::Method;

const CLIENT: ClientCredentials<'_> = ClientCredentials {
    id: "local-fixture",
    secret: Some("mock+/ secret"),
};

#[test]
fn claude_pkce_and_subscription_file_match_vis() {
    let pkce = Pkce::from_bytes([1; 32], [2; 32]);
    let url = pkce.authorize(OAuth::Anthropic, CLIENT.id, None).unwrap();
    assert!(url.starts_with("https://claude.ai/oauth/authorize?"));
    assert!(url.contains("code_challenge_method=S256"));
    assert!(url.contains("org%3Acreate_api_key+user%3Aprofile"));
    assert_eq!(
        pkce.exchange(OAuth::Anthropic, &CLIENT, "code", Some("other"), false),
        Err(AuthError::StateMismatch)
    );
    assert_eq!(
        pkce.exchange(OAuth::Anthropic, &CLIENT, "code", None, false),
        Err(AuthError::StateMismatch)
    );
    let grant = pkce
        .exchange(OAuth::Anthropic, &CLIENT, "code", None, true)
        .unwrap();
    let json: Value = serde_json::from_slice(&grant.body).unwrap();
    assert_eq!(json["state"], pkce.state());
    assert_eq!(json["redirect_uri"], "http://localhost:53692/callback");
    let token = OAuthToken::parse(OAuth::Anthropic, 200, &json!({"access_token":"sample","refresh_token":"new","expires_in":3600,"organization":{"uuid":"org"}}).to_string(), None, 1000).unwrap();
    let bytes = token.file_bytes(OAuth::Anthropic, 1000).unwrap();
    assert_eq!(bytes, br#"{"access_token":"sample","refresh_token":"new","expires_at_ms":3301000,"account_uuid":"org","saved_at_ms":1000}"#);
    assert_eq!(
        OAuthToken::read_file(OAuth::Anthropic, &bytes)
            .unwrap()
            .account
            .as_deref(),
        Some("org")
    );
    assert!(token.usable_at(3_001_000 - 1));
    assert!(!token.usable_at(3_001_000));
}

#[test]
fn codex_device_steps_and_account_claim() {
    let req = device_start(OAuth::Codex, CLIENT.id, None).unwrap();
    assert!(req.url.ends_with("/deviceauth/usercode"));
    assert_eq!(
        serde_json::from_slice::<Value>(&req.body).unwrap(),
        json!({"client_id":"local-fixture"})
    );
    let device = DeviceCode::parse(
        OAuth::Codex,
        200,
        &json!({"device_auth_id":"private-code","usercode":"WORK","interval":"99"}).to_string(),
    )
    .unwrap();
    assert_eq!(device.interval_ms, 60_000);
    assert!(!format!("{device:?}").contains("private-code"));
    let poll = device.poll(OAuth::Codex, CLIENT.id, None).unwrap();
    assert_eq!(
        serde_json::from_slice::<Value>(&poll.body).unwrap(),
        json!({"device_auth_id":"private-code","user_code":"WORK"})
    );
    assert!(matches!(
        codex_poll(404, ""),
        Ok(DevicePoll::Pending { extra_wait_ms: 0 })
    ));
    let DevicePoll::Authorized(grant) = codex_poll(
        200,
        &json!({"authorization_code":"auth+code","code_verifier":"check"}).to_string(),
    )
    .unwrap() else {
        panic!("expected a grant")
    };
    let req = grant.exchange(&CLIENT).unwrap();
    let body = String::from_utf8(req.body).unwrap();
    assert!(body.contains("code=auth%2Bcode"));
    assert!(body.contains("redirect_uri=https%3A%2F%2Fauth.openai.com%2Fdeviceauth%2Fcallback"));
    let access =
        "p.eyJodHRwczovL2FwaS5vcGVuYWkuY29tL2F1dGgiOnsiY2hhdGdwdF9hY2NvdW50X2lkIjoic2FtcGxlIn19.s";
    let token = OAuthToken::parse(
        OAuth::Codex,
        200,
        &json!({"access_token":access,"refresh_token":"new","expires_in":900}).to_string(),
        None,
        1000,
    )
    .unwrap();
    assert_eq!(token.account.as_deref(), Some("sample"));
    let bytes = token.file_bytes(OAuth::Codex, 1001).unwrap();
    assert_eq!(bytes, format!(r#"{{"access_token":"{access}","refresh_token":"new","expires_at_ms":901000,"account_id":"sample","saved_at":1001}}"#).into_bytes());
}

#[test]
fn copilot_github_credential_is_not_the_inference_lease() {
    let req = device_start(OAuth::Copilot, CLIENT.id, Some("example.test")).unwrap();
    assert_eq!(req.url, "https://example.test/login/device/code");
    assert!(req.headers.contains_key("editor-version"));
    let device = DeviceCode::parse(OAuth::Copilot, 200, &json!({"user_code":"CODE","device_code":"private","verification_uri":"https://example.test/activate","interval":1}).to_string()).unwrap();
    assert_eq!(device.interval_ms, 5000);
    assert!(matches!(
        copilot_poll(200, r#"{"error":"slow_down"}"#, AccountType::Business, 1),
        Ok(DevicePoll::Pending {
            extra_wait_ms: 5000
        })
    ));
    let DevicePoll::Authorized(oauth) =
        copilot_poll(200, r#"{"access_token":"mock"}"#, AccountType::Business, 17).unwrap()
    else {
        panic!("expected an OAuth token")
    };
    assert_eq!(
        oauth.file_bytes(),
        br#"{"oauth_token":"mock","refresh_token":null,"account_type":"business","created_at":17}"#
    );
    let req = copilot_exchange(&oauth.oauth_token, None).unwrap();
    assert_eq!(req.method, Method::Get);
    assert_eq!(req.headers["authorization"], "Bearer mock");
    let value = json!({"token":"new-short-lease","expires_at":1800,"refresh_in":400,"endpoints":{"api":"https://other.example.test/v1/"}}).to_string();
    let lease = CopilotLease::parse(200, &value, oauth.account_type, None, 300_000, |host| {
        host == "other.example.test"
    })
    .unwrap();
    assert_eq!(lease.refresh_at_ms, 400_000);
    assert_eq!(lease.api_base, "https://other.example.test/v1");
    let rejected =
        CopilotLease::parse(200, &value, oauth.account_type, None, 300_000, |_| false).unwrap();
    assert_eq!(
        rejected.api_base,
        "https://api.business.githubcopilot.com/v1"
    );
    assert_eq!(
        copilot_cache_account("abc"),
        "github-oauth:ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    );
    assert!(!format!("{lease:?}").contains(&lease.token));
}

#[test]
fn antigravity_refresh_uses_host_secret_and_retains_refresh_credential() {
    let pkce = Pkce::from_bytes([1; 32], [2; 32]);
    let url = pkce.authorize(OAuth::Antigravity, CLIENT.id, None).unwrap();
    assert!(url.contains("access_type=offline&prompt=consent"));
    assert!(!url.contains("client_secret"));
    let request = refresh_request(OAuth::Antigravity, &CLIENT, "ref+").unwrap();
    let text = String::from_utf8(request.body).unwrap();
    assert!(text.contains("refresh_token=ref%2B"));
    assert!(text.contains("client_secret=mock%2B%2F+secret"));
    let mut first = OAuthToken::parse(
        OAuth::Antigravity,
        200,
        r#"{"access_token":"a","refresh_token":"r","expires_in":3600}"#,
        None,
        0,
    )
    .unwrap();
    assert_eq!(first.file_bytes(OAuth::Antigravity, 11).unwrap(), br#"{"access_token":"a","refresh_token":"r","expires_at_ms":3600000,"email":null,"saved_at":11}"#);
    first.account = antigravity_email(200, r#"{"email":"mock@example.test"}"#);
    assert_eq!(
        antigravity_email(503, r#"{"email":"mock@example.test"}"#),
        None
    );
    let next = OAuthToken::parse(
        OAuth::Antigravity,
        200,
        r#"{"access_token":"b","expires_in":3600}"#,
        Some(&first),
        300,
    )
    .unwrap();
    assert_eq!(next.refresh_token, "r");
    assert_eq!(next.account.as_deref(), Some("mock@example.test"));
}

#[test]
fn plan_key_books_do_not_remove_the_other_plan() {
    let pass = key_book("zai").unwrap();
    let coding = key_book("zai-coding-plan").unwrap();
    let bytes = pass.update(b"", Some("pass-key"), 1).unwrap();
    let bytes = coding.update(&bytes, Some("coding-key"), 2).unwrap();
    assert_eq!(pass.read(&bytes).as_deref(), Some("pass-key"));
    let bytes = pass.update(&bytes, None, 3).unwrap();
    assert_eq!(coding.read(&bytes).as_deref(), Some("coding-key"));
    assert!(pass.read(&bytes).is_none());
    assert!(coding.update(&bytes, None, 4).is_none());
}

#[test]
fn oauth_files_match_recorded_credential_bytes() {
    // The lines are recorded credential file bytes.
    let mut expected = include_str!("fixtures/auth-vis.jsonl").lines();
    const SAMPLE: &str = "test/ä\u{1}\t\n\u{8}\u{c}\r\"\\\u{7f}😀";
    for (provider, account) in [
        (OAuth::Anthropic, None),
        (OAuth::Codex, Some("test/account")),
        (OAuth::Antigravity, Some("é@example.invalid")),
    ] {
        let bytes = OAuthToken {
            access_token: SAMPLE.into(),
            refresh_token: "refresh".into(),
            expires_at_ms: 1234000,
            account: account.map(str::to_owned),
        }
        .file_bytes(provider, 42)
        .unwrap();
        assert_eq!(bytes, expected.next().unwrap().as_bytes());
        let decoded = OAuthToken::read_file(provider, &bytes).unwrap();
        assert_eq!(decoded.access_token, SAMPLE);
        assert_eq!(decoded.account.as_deref(), account);
    }
    let github = vis_llm_providers::auth::CopilotOAuth {
        oauth_token: SAMPLE.into(),
        refresh_token: None,
        account_type: AccountType::Individual,
        created_at: 42,
    };
    assert_eq!(github.file_bytes(), expected.next().unwrap().as_bytes());
}

#[test]
fn key_books_match_recorded_credential_bytes() {
    let mut expected = include_str!("fixtures/auth-vis.jsonl").lines().skip(4);
    let row: Value = serde_json::from_str(expected.clone().next().unwrap()).unwrap();
    let key = row["api_key"].as_str().unwrap();
    let flat = key_book("openrouter").unwrap();
    let coding = key_book("zai-coding-plan").unwrap();
    let pass = key_book("zai").unwrap();
    assert_eq!(
        flat.update(b"", Some(key), 42).unwrap(),
        expected.next().unwrap().as_bytes()
    );
    let book = coding.update(b"", Some("one"), 41).unwrap();
    assert_eq!(
        pass.update(&book, Some(key), 42).unwrap(),
        expected.next().unwrap().as_bytes()
    );
    let book = pass.update_from_env(b"", "two", 42).unwrap();
    let book = coding.update_from_env(&book, "one", 41).unwrap();
    let book = pass.update_from_env(&book, "three", 43).unwrap();
    assert_eq!(book, expected.next().unwrap().as_bytes());
}

/// The key sets that Vis writes to each auth file, so a sign-in survives the upgrade.
#[test]
fn vis_auth_files_read_after_the_upgrade() {
    use vis_llm_providers::auth::CopilotOAuth;
    let copilot = |text: &str| CopilotOAuth::read_file(text.as_bytes()).unwrap();
    let full = copilot(
        r#"{"oauth_token":"gho_x","refresh_token":null,"account_type":"business","created_at":1700000000000}"#,
    );
    assert_eq!(full.account_type, AccountType::Business);
    assert_eq!(full.created_at, 1_700_000_000_000);
    // Vis reads a missing creation time and an unknown account type as absent.
    let edited = copilot(r#"{"oauth_token":"gho_x","account_type":"Personal"}"#);
    assert_eq!(edited.account_type, AccountType::Individual);
    assert_eq!(
        copilot(r#"{"oauth-token":"gho_x","account-type":"Enterprise"}"#).account_type,
        AccountType::Enterprise
    );
    for (adapter, account_key, account) in [
        (OAuth::Anthropic, "account_uuid", None),
        (OAuth::Codex, "account_id", Some("acct")),
        (OAuth::Antigravity, "email", Some("me@example.test")),
    ] {
        let file = json!({"access_token":"a","refresh_token":"r","expires_at_ms":1_700_000_000_000_i64,
            account_key:account,"saved_at_ms":1,"saved_at":1});
        let token = OAuthToken::read_file(adapter, file.to_string().as_bytes()).unwrap();
        assert_eq!(
            (
                token.access_token.as_str(),
                token.refresh_token.as_str(),
                token.expires_at_ms
            ),
            ("a", "r", 1_700_000_000_000),
            "{}",
            adapter.file()
        );
    }
    for (provider, file) in [
        (
            "zai-coding-plan",
            r#"{"coding":{"api_key":"k1","saved_at":1},"pass":{"api_key":"k2"}}"#,
        ),
        (
            "zai",
            r#"{"coding":{"api_key":"k1"},"pass":{"api_key":"k2","saved_at":1}}"#,
        ),
        (
            "alibaba-token-plan",
            r#"{"token":{"api_key":"k2","saved_at":1,"from":"cli"}}"#,
        ),
        ("openrouter", r#"{"api_key":"k2","saved_at":1}"#),
        (
            "opencode-go",
            r#"{"api_key":"k2","saved_at":1,"from":"cli"}"#,
        ),
    ] {
        let expected = if provider == "zai-coding-plan" {
            "k1"
        } else {
            "k2"
        };
        assert_eq!(
            key_book(provider).unwrap().read(file.as_bytes()).as_deref(),
            Some(expected),
            "{provider}"
        );
    }
}
