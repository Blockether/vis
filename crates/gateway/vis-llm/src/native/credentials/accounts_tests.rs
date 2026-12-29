use super::*;
use crate::native::accounts::{AccountEntry, first_id};
use vis_llm_providers::ports::{HttpRequest, HttpResponse, PortError};

struct NoHttp;
impl HttpPort for NoHttp {
    fn send(&self, _: HttpRequest) -> BoxFuture<'_, std::result::Result<HttpResponse, PortError>> {
        panic!("no request expected")
    }
}

fn credentials(home: &Path) -> NativeCredentials {
    NativeCredentials::new(
        home.into(),
        BTreeMap::new(),
        None,
        None,
        Arc::new(NoHttp),
        Arc::new(NativeTime::new(std::time::Duration::ZERO)),
    )
}

fn mode(path: &Path) -> u32 {
    use std::os::unix::fs::PermissionsExt;
    fs::metadata(path).unwrap().permissions().mode() & 0o777
}

const OTHER: &str = "bbbbbbbb-0000-4000-8000-000000000000";

#[tokio::test]
async fn a_fallback_account_resolves_its_own_file() {
    let home = tempfile::tempdir().unwrap();
    let creds = credentials(home.path());
    let primary = first_id("opencode-go");
    for (id, key) in [(primary.as_str(), "one"), (OTHER, "two")] {
        write_at(
            &accounts::file(home.path(), "opencode-go", id),
            format!(r#"{{"api_key":"{key}"}}"#).as_bytes(),
        )
        .unwrap();
    }
    let mut config = ProviderConfig::default();
    config.accounts.insert(
        "opencode-go".into(),
        vec![
            AccountEntry {
                account: primary.clone(),
                label: "work".into(),
            },
            AccountEntry {
                account: OTHER.into(),
                label: "private".into(),
            },
        ],
    );
    creds.configure(config);
    let ids: Vec<_> = creds
        .accounts("opencode-go")
        .into_iter()
        .map(|a| a.id)
        .collect();
    assert_eq!(ids, [primary.clone(), OTHER.into()]);
    if env_key("opencode-go").is_none() {
        let one = creds
            .resolve_account_of("opencode-go", None, None)
            .await
            .unwrap();
        assert_eq!(one.credential.as_deref(), Some("one"));
    }
    // The environment key belongs to the primary only.
    let two = creds
        .resolve_account_of("opencode-go", Some(OTHER), None)
        .await
        .unwrap();
    assert_eq!(two.credential.as_deref(), Some("two"));
    assert!(matches!(
        creds
            .resolve_account_of(
                "opencode-go",
                Some("cccccccc-0000-4000-8000-000000000000"),
                None
            )
            .await,
        Err(CredentialError::Missing)
    ));
}

#[tokio::test]
async fn gates_of_two_accounts_do_not_wait_for_each_other() {
    let home = tempfile::tempdir().unwrap();
    let creds = credentials(home.path());
    let a = creds.gate("copilot", &first_id("github-copilot"));
    let _held = a.try_lock().unwrap();
    assert!(creds.gate("copilot", OTHER).try_lock().is_ok());
    assert!(
        creds
            .gate("copilot", &first_id("github-copilot"))
            .try_lock()
            .is_err()
    );
}

#[tokio::test]
async fn sign_in_with_the_same_person_updates_that_account() {
    let home = tempfile::tempdir().unwrap();
    let creds = credentials(home.path());
    let token = |email: &str| OAuthToken {
        access_token: "a".into(),
        refresh_token: "r".into(),
        expires_at_ms: i64::MAX / 2,
        account: Some(email.into()),
    };
    let first = creds
        .save_oauth(OAuth::Antigravity, None, &token("me@example.com"))
        .await
        .unwrap();
    assert_eq!(first, first_id("antigravity"));
    let again = creds
        .save_oauth(OAuth::Antigravity, Some(OTHER), &token("me@example.com"))
        .await
        .unwrap();
    assert_eq!(again, first);
    assert!(!accounts::file(home.path(), "antigravity", OTHER).exists());
    let other = creds
        .save_oauth(OAuth::Antigravity, Some(OTHER), &token("you@example.com"))
        .await
        .unwrap();
    assert_eq!(other, OTHER);
    let listed = creds.accounts("antigravity");
    assert_eq!(
        listed[0].provider_account.as_deref(),
        Some("me@example.com")
    );
    assert_eq!(
        listed[1].provider_account.as_deref(),
        Some("you@example.com")
    );
}

#[tokio::test]
async fn a_codex_workspace_id_never_merges_two_accounts() {
    let home = tempfile::tempdir().unwrap();
    let creds = credentials(home.path());
    let token = OAuthToken {
        access_token: "a".into(),
        refresh_token: "r".into(),
        expires_at_ms: i64::MAX / 2,
        account: Some("workspace".into()),
    };
    creds.save_oauth(OAuth::Codex, None, &token).await.unwrap();
    let second = creds
        .save_oauth(OAuth::Codex, Some(OTHER), &token)
        .await
        .unwrap();
    assert_eq!(second, OTHER);
}

#[tokio::test]
async fn an_anthropic_organization_id_never_merges_two_accounts() {
    let home = tempfile::tempdir().unwrap();
    let creds = credentials(home.path());
    let token = OAuthToken {
        access_token: "a".into(),
        refresh_token: "r".into(),
        expires_at_ms: i64::MAX / 2,
        account: Some("organization".into()),
    };
    creds
        .save_oauth(OAuth::Anthropic, None, &token)
        .await
        .unwrap();
    let second = creds
        .save_oauth(OAuth::Anthropic, Some(OTHER), &token)
        .await
        .unwrap();
    assert_eq!(second, OTHER);
    assert_eq!(creds.accounts("anthropic-coding-plan").len(), 2);
}

#[tokio::test]
async fn a_fallback_key_is_saved_and_cleared_in_its_own_file() {
    let home = tempfile::tempdir().unwrap();
    let creds = credentials(home.path());
    let mut config = ProviderConfig::default();
    config.accounts.insert(
        "openrouter".into(),
        vec![
            AccountEntry {
                account: first_id("openrouter"),
                label: "work".into(),
            },
            AccountEntry {
                account: OTHER.into(),
                label: "private".into(),
            },
        ],
    );
    creds.configure(config);
    assert!(
        creds
            .save_key("openrouter", OTHER, Some("two"))
            .await
            .unwrap()
    );
    let path = accounts::file(home.path(), "openrouter", OTHER);
    assert_eq!(mode(&path), 0o600);
    let resolved = creds
        .resolve_account_of("openrouter", Some(OTHER), None)
        .await
        .unwrap();
    assert_eq!(resolved.credential.as_deref(), Some("two"));
    assert!(!accounts::file(home.path(), "openrouter", &first_id("openrouter")).exists());
    assert!(creds.save_key("openrouter", OTHER, None).await.unwrap());
    assert!(!path.exists());
    assert!(!creds.save_key("openrouter", OTHER, None).await.unwrap());
    assert!(matches!(
        creds.save_key("openai-codex", OTHER, Some("k")).await,
        Err(CredentialError::Missing)
    ));
    assert!(matches!(
        creds.save_key("openrouter", "../x", Some("k")).await,
        Err(CredentialError::Missing)
    ));
}

#[tokio::test]
async fn both_plans_share_one_console_sign_in_per_site() {
    let home = tempfile::tempdir().unwrap();
    let home = home.path();
    let creds = credentials(home);
    let intl =
        vis_llm_providers::alibaba_console::site("https://dashscope-intl.aliyuncs.com").unwrap();
    let cn = vis_llm_providers::alibaba_console::site("https://dashscope.aliyuncs.com").unwrap();
    let session = vis_llm_providers::alibaba_console::oauth::Session {
        access_token: "a".into(),
        refresh_token: "r".into(),
        expires_at_ms: 1,
    };
    creds.save_console(intl, Some(&session)).await.unwrap();
    let file = console_file(home, intl);
    assert_eq!(file, home.join("auth/alibaba-cloud/intl.json"));
    assert_eq!(mode(&file), 0o600);
    assert_eq!(creds.console_session(intl).unwrap().refresh_token, "r");
    assert!(creds.console_session(cn).is_none());
    creds.save_console(intl, None).await.unwrap();
    assert!(creds.console_session(intl).is_none());
    assert!(!file.exists());
}
