use serde_json::{Value, json};
use vis_llm_providers::auth::{
    AccountType, AuthError, ClientCredentials, CopilotLease, CopilotOAuth, DeviceCode, DevicePoll,
    OAuth, OAuthToken, Pkce, antigravity_email, codex_poll, copilot_cache_account,
    copilot_exchange, copilot_poll, device_start, key_file, read_key, refresh_request,
};
use vis_llm_providers::ports::{Header, Method};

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
    assert!(req.headers.has(Header::EditorVersion));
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
    assert_eq!(
        req.headers.get(Header::Authorization).unwrap(),
        "Bearer mock"
    );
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
fn an_account_file_reads_back() {
    const SAMPLE: &str = "test/ä\u{1}\t\n\u{8}\u{c}\r\"\\\u{7f}😀";
    for (provider, account) in [
        (OAuth::Anthropic, None),
        (OAuth::Codex, Some("test/account")),
        (OAuth::Antigravity, Some("é@example.invalid")),
    ] {
        let bytes = OAuthToken {
            access_token: SAMPLE.into(),
            refresh_token: "refresh".into(),
            expires_at_ms: 1_234_000,
            account: account.map(str::to_owned),
        }
        .file_bytes(provider, 42)
        .unwrap();
        let read = OAuthToken::read_file(provider, &bytes).unwrap();
        assert_eq!(read.access_token, SAMPLE);
        assert_eq!(read.refresh_token, "refresh");
        assert_eq!(read.expires_at_ms, 1_234_000);
        assert_eq!(read.account.as_deref(), account);
    }
    let copilot = CopilotOAuth {
        oauth_token: SAMPLE.into(),
        refresh_token: None,
        account_type: AccountType::Business,
        created_at: 42,
    };
    let read = CopilotOAuth::read_file(&copilot.file_bytes()).unwrap();
    assert_eq!(read.oauth_token, SAMPLE);
    assert_eq!(read.account_type, AccountType::Business);
    assert_eq!(read_key(&key_file(SAMPLE, 42)).as_deref(), Some(SAMPLE));
    assert_eq!(read_key(br#"{"api_key":" ","saved_at":1}"#), None);
}
