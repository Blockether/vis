use super::*;
use crate::native::accounts::{AccountEntry, legacy_id};
use vis_llm_providers::ports::{HttpRequest, HttpResponse, PortError};

struct NoHttp;
impl HttpPort for NoHttp {
    fn send(
        &self,
        _: HttpRequest,
    ) -> LocalFuture<'_, std::result::Result<HttpResponse, PortError>> {
        panic!("no request expected")
    }
}

fn credentials(home: &Path) -> NativeCredentials {
    NativeCredentials::new(
        home.into(),
        BTreeMap::new(),
        None,
        None,
        Rc::new(NoHttp),
        Rc::new(NativeTime(std::time::Instant::now())),
    )
}

fn mode(path: &Path) -> u32 {
    use std::os::unix::fs::PermissionsExt;
    fs::metadata(path).unwrap().permissions().mode() & 0o777
}

const OTHER: &str = "bbbbbbbb-0000-4000-8000-000000000000";

#[tokio::test]
async fn migration_moves_each_old_file_once_and_splits_books() {
    let home = tempfile::tempdir().unwrap();
    let home = home.path();
    let codex = br#"{"access_token":"a","refresh_token":"r","expires_at":1}"#;
    fs::write(home.join("openai-codex-auth.json"), codex).unwrap();
    fs::write(
        home.join("zai-auth.json"),
        br#"{"pass":{"api_key":"pass-key"},"coding":{"api_key":"coding-key"}}"#,
    )
    .unwrap();
    fs::write(
        home.join("openrouter-auth.json"),
        br#"{"api_key":"or-key"}"#,
    )
    .unwrap();

    assert_eq!(migrate_auth(home, None).await.unwrap(), 3);
    let new = accounts::file(home, "openai-codex", &legacy_id("openai-codex"));
    assert_eq!(fs::read(&new).unwrap(), codex);
    assert_eq!(mode(&new), 0o600);
    assert!(!home.join("openai-codex-auth.json").exists());
    assert!(!home.join("zai-auth.json").exists());
    let creds = credentials(home);
    for (id, key) in [
        ("zai", "pass-key"),
        ("zai-coding-plan", "coding-key"),
        ("openrouter", "or-key"),
    ] {
        let resolved = creds.resolve_account_of(id, None, None).await;
        if std::env::var_os(preset(id).unwrap().env[0]).is_none() {
            assert_eq!(resolved.unwrap().credential.as_deref(), Some(key), "{id}");
        }
    }
    // Safe twice: nothing left to move, and new files stay.
    assert_eq!(migrate_auth(home, None).await.unwrap(), 0);
    assert_eq!(fs::read(&new).unwrap(), codex);
}

#[tokio::test]
async fn migration_keeps_a_newer_account_file() {
    let home = tempfile::tempdir().unwrap();
    let home = home.path();
    let new = accounts::file(home, "openrouter", &legacy_id("openrouter"));
    fs::create_dir_all(new.parent().unwrap()).unwrap();
    fs::write(&new, br#"{"api_key":"new"}"#).unwrap();
    fs::write(home.join("openrouter-auth.json"), br#"{"api_key":"old"}"#).unwrap();
    migrate_auth(home, None).await.unwrap();
    assert_eq!(fs::read(&new).unwrap(), br#"{"api_key":"new"}"#);
    assert!(!home.join("openrouter-auth.json").exists());
}

#[tokio::test]
async fn a_fallback_account_resolves_its_own_file() {
    let home = tempfile::tempdir().unwrap();
    let creds = credentials(home.path());
    let primary = legacy_id("opencode-go");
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
    let a = creds.gate("copilot", &legacy_id("github-copilot"));
    let _held = a.try_lock().unwrap();
    assert!(creds.gate("copilot", OTHER).try_lock().is_ok());
    assert!(
        creds
            .gate("copilot", &legacy_id("github-copilot"))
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
    assert_eq!(first, legacy_id("antigravity"));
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
