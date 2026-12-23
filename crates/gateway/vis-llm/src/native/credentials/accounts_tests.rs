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
        Arc::new(NoHttp),
        Arc::new(NativeTime(std::time::Instant::now())),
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
    set_age(&home.join("openrouter-auth.json"), 60);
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

fn set_age(path: &Path, seconds_ago: u64) {
    let when = std::time::SystemTime::now() - std::time::Duration::from_secs(seconds_ago);
    fs::File::options()
        .write(true)
        .open(path)
        .unwrap()
        .set_modified(when)
        .unwrap();
}

#[tokio::test]
async fn migration_moves_every_row_of_the_table() {
    let home = tempfile::tempdir().unwrap();
    let home = home.path();
    let files: &[(&str, &[u8])] = &[
        ("openai-codex-auth.json", br#"{"access_token":"codex"}"#),
        ("anthropic-auth.json", br#"{"access_token":"claude"}"#),
        ("antigravity-auth.json", br#"{"access_token":"ag"}"#),
        ("github-copilot-auth.json", br#"{"oauth_token":"gh"}"#),
        (
            "zai-auth.json",
            br#"{"pass":{"api_key":"p"},"coding":{"api_key":"c"}}"#,
        ),
        (
            "alibaba-auth.json",
            br#"{"coding":{"api_key":"ac"},"token":{"api_key":"at"}}"#,
        ),
        ("openrouter-auth.json", br#"{"api_key":"or"}"#),
        ("opencode-auth.json", br#"{"api_key":"oc"}"#),
        ("alibaba-cloud-intl-auth.json", br#"{"console":"keep"}"#),
    ];
    for (name, bytes) in files {
        fs::write(home.join(name), bytes).unwrap();
    }
    assert_eq!(migrate_auth(home, None).await.unwrap(), 9);
    let expect: &[(&str, &[u8])] = &[
        ("openai-codex", files[0].1),
        ("anthropic-coding-plan", files[1].1),
        ("antigravity", files[2].1),
        ("github-copilot", files[3].1),
        ("openrouter", files[6].1),
        ("opencode-go", files[7].1),
    ];
    for (kind, bytes) in expect {
        let new = accounts::file(home, kind, &legacy_id(kind));
        assert_eq!(&fs::read(&new).unwrap()[..], *bytes, "{kind}");
        assert_eq!(mode(&new), 0o600, "{kind}");
        assert_eq!(mode(new.parent().unwrap()), 0o700, "{kind}");
    }
    for (kind, key) in [
        ("zai", "p"),
        ("zai-coding-plan", "c"),
        ("alibaba-coding-plan", "ac"),
        ("alibaba-token-plan", "at"),
    ] {
        let new = accounts::file(home, kind, &legacy_id(kind));
        let v: Value = serde_json::from_slice(&fs::read(&new).unwrap()).unwrap();
        assert_eq!(v["api_key"], key, "{kind}");
        assert_eq!(mode(&new), 0o600, "{kind}");
    }
    for (name, _) in files {
        assert!(!home.join(name).exists(), "{name}");
    }
    // The Alibaba console sign-in moves to one file per site, and no secret goes to state.yml.
    let site =
        vis_llm_providers::alibaba_console::site("https://dashscope-intl.aliyuncs.com").unwrap();
    let new = console_file(home, site);
    assert_eq!(fs::read(&new).unwrap(), files[8].1);
    assert_eq!(mode(&new), 0o600);
    assert!(!home.join("state.yml").exists());
}

#[tokio::test]
async fn an_enterprise_copilot_file_moves_to_its_realm() {
    let home = tempfile::tempdir().unwrap();
    let home = home.path();
    let old = copilot_legacy_file(Some("ghe.example.com"));
    fs::write(home.join(&old), br#"{"oauth_token":"ent"}"#).unwrap();
    fs::write(
        home.join("github-copilot-auth.json"),
        br#"{"oauth_token":"pub"}"#,
    )
    .unwrap();
    assert_eq!(
        migrate_auth(home, Some("GHE.example.com")).await.unwrap(),
        1
    );
    let dir = auth_dir(home, "github-copilot", Some("ghe.example.com"));
    assert_ne!(dir, accounts::dir(home, "github-copilot"));
    let new = dir.join(format!("{}.json", legacy_id("github-copilot")));
    assert_eq!(fs::read(&new).unwrap(), br#"{"oauth_token":"ent"}"#);
    // The public sign-in is not moved into the enterprise realm.
    assert!(home.join("github-copilot-auth.json").exists());
}

#[tokio::test]
async fn migration_waits_for_the_old_lock_and_for_a_refresh() {
    for held_new in [false, true] {
        let home = tempfile::tempdir().unwrap();
        let home = home.path();
        let old = home.join("openai-codex-auth.json");
        fs::write(&old, br#"{"access_token":"before"}"#).unwrap();
        let new = accounts::file(home, "openai-codex", &legacy_id("openai-codex"));
        let held = lock(lock_path(if held_new { &new } else { &old }))
            .await
            .unwrap();
        let writer = async {
            tokio::time::sleep(Duration::from_millis(300)).await;
            // A refresh under the held lock writes a newer token.
            if !held_new {
                fs::write(&old, br#"{"access_token":"refreshed"}"#).unwrap();
            }
            assert!(!new.exists() || held_new, "migration did not wait");
            drop(held);
        };
        let (moved, ()) = tokio::join!(migrate_auth(home, None), writer);
        moved.unwrap();
        if !held_new {
            assert_eq!(fs::read(&new).unwrap(), br#"{"access_token":"refreshed"}"#);
        }
        assert!(!old.exists());
    }
}

#[tokio::test]
async fn a_crash_after_the_write_loses_nothing_on_the_next_start() {
    let home = tempfile::tempdir().unwrap();
    let home = home.path();
    let book = br#"{"pass":{"api_key":"p"},"coding":{"api_key":"c"}}"#;
    fs::write(home.join("zai-auth.json"), book).unwrap();
    // The first run wrote one half of the split, then stopped.
    let pass = accounts::file(home, "zai", &legacy_id("zai"));
    write_at(&pass, br#"{"api_key":"p"}"#).unwrap();
    set_age(&pass, 0);
    set_age(&home.join("zai-auth.json"), 60);
    assert_eq!(migrate_auth(home, None).await.unwrap(), 1);
    let coding = accounts::file(home, "zai-coding-plan", &legacy_id("zai-coding-plan"));
    let v: Value = serde_json::from_slice(&fs::read(&coding).unwrap()).unwrap();
    assert_eq!(v["api_key"], "c");
    assert_eq!(fs::read(&pass).unwrap(), br#"{"api_key":"p"}"#);
    assert!(!home.join("zai-auth.json").exists());
}

#[tokio::test]
async fn an_old_file_refreshed_after_the_move_wins() {
    let home = tempfile::tempdir().unwrap();
    let home = home.path();
    let new = accounts::file(home, "openai-codex", &legacy_id("openai-codex"));
    write_at(&new, br#"{"refresh_token":"spent"}"#).unwrap();
    set_age(&new, 3600);
    // An older Vis on the same home rotated the refresh token afterwards.
    let old = home.join("openai-codex-auth.json");
    fs::write(&old, br#"{"refresh_token":"rotated"}"#).unwrap();
    migrate_auth(home, None).await.unwrap();
    assert_eq!(fs::read(&new).unwrap(), br#"{"refresh_token":"rotated"}"#);
    assert_eq!(mode(&new), 0o600);
    assert!(!old.exists());
}

#[tokio::test]
async fn a_broken_old_file_does_not_stop_the_others() {
    let home = tempfile::tempdir().unwrap();
    let home = home.path();
    fs::write(home.join("zai-auth.json"), b"{not json").unwrap();
    fs::write(home.join("openrouter-auth.json"), br#"{"api_key":"or"}"#).unwrap();
    assert!(migrate_auth(home, None).await.is_err());
    let new = accounts::file(home, "openrouter", &legacy_id("openrouter"));
    assert_eq!(fs::read(&new).unwrap(), br#"{"api_key":"or"}"#);
    // The broken file stays for the next start.
    assert!(home.join("zai-auth.json").exists());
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
                account: legacy_id("openrouter"),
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
    assert!(!accounts::file(home.path(), "openrouter", &legacy_id("openrouter")).exists());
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
async fn console_sign_ins_move_to_one_file_per_site() {
    let home = tempfile::tempdir().unwrap();
    let home = home.path();
    let intl = br#"{"access_token":"ia","refresh_token":"ir","expires_at_ms":1}"#;
    let cn = br#"{"access_token":"ca","refresh_token":"cr","expires_at_ms":1}"#;
    fs::write(home.join("alibaba-cloud-intl-auth.json"), intl).unwrap();
    fs::write(home.join("alibaba-cloud-cn-auth.json"), cn).unwrap();
    assert_eq!(migrate_auth(home, None).await.unwrap(), 2);
    let creds = credentials(home);
    for (url, bytes, refresh) in [
        ("https://dashscope-intl.aliyuncs.com", &intl[..], "ir"),
        ("https://dashscope.aliyuncs.com", &cn[..], "cr"),
    ] {
        let site = vis_llm_providers::alibaba_console::site(url).unwrap();
        let new = console_file(home, site);
        assert_eq!(fs::read(&new).unwrap(), bytes, "{url}");
        assert_eq!(mode(&new), 0o600);
        assert_eq!(creds.console_session(site).unwrap().refresh_token, refresh);
    }
    assert!(!home.join("alibaba-cloud-intl-auth.json").exists());
    assert!(!home.join("alibaba-cloud-cn-auth.json").exists());
    // Safe twice, and an old file that an older Vis wrote later wins.
    assert_eq!(migrate_auth(home, None).await.unwrap(), 0);
    let site = vis_llm_providers::alibaba_console::site("https://dashscope.aliyuncs.com").unwrap();
    let new = console_file(home, site);
    set_age(&new, 3600);
    let rotated = br#"{"access_token":"ca","refresh_token":"rotated","expires_at_ms":1}"#;
    fs::write(home.join("alibaba-cloud-cn-auth.json"), rotated).unwrap();
    assert_eq!(migrate_auth(home, None).await.unwrap(), 1);
    assert_eq!(fs::read(&new).unwrap(), rotated);
}

#[tokio::test]
async fn console_copies_per_plan_join_one_file_and_the_newest_wins() {
    let home = tempfile::tempdir().unwrap();
    let home = home.path();
    let site =
        vis_llm_providers::alibaba_console::site("https://dashscope-intl.aliyuncs.com").unwrap();
    let copy = |plan: &str| {
        let dir = accounts::dir(home, plan).join("console/intl");
        fs::create_dir_all(&dir).unwrap();
        dir.join(format!("{}.json", legacy_id(plan)))
    };
    let old = br#"{"access_token":"a1","refresh_token":"r1","expires_at_ms":1}"#;
    let new = br#"{"access_token":"a2","refresh_token":"r2","expires_at_ms":1}"#;
    // The token plan refreshed last: its copy holds the live refresh token.
    fs::write(copy("alibaba-coding-plan"), old).unwrap();
    set_age(&copy("alibaba-coding-plan"), 3600);
    fs::write(copy("alibaba-token-plan"), new).unwrap();
    // A broken copy stays for the next start and does not stop the others.
    let broken =
        accounts::dir(home, "alibaba-coding-plan").join(format!("console/cn/{OTHER}.json"));
    fs::create_dir_all(broken.parent().unwrap()).unwrap();
    fs::write(&broken, old).unwrap();
    let chmod = |path: &Path, mode: u32| {
        use std::os::unix::fs::PermissionsExt;
        fs::set_permissions(path, fs::Permissions::from_mode(mode)).unwrap();
    };
    chmod(&broken, 0o000);
    fs::write(home.join("openai-codex-auth.json"), b"{}").unwrap();
    migrate_auth(home, None).await.unwrap_err();
    let file = console_file(home, site);
    assert_eq!(fs::read(&file).unwrap(), new);
    assert_eq!(mode(&file), 0o600);
    assert!(!copy("alibaba-coding-plan").exists());
    assert!(!copy("alibaba-token-plan").exists());
    assert!(accounts::file(home, "openai-codex", &legacy_id("openai-codex")).is_file());
    assert!(broken.exists());
    // The next start moves it; then the migration is safe twice.
    chmod(&broken, 0o600);
    assert_eq!(migrate_auth(home, None).await.unwrap(), 1);
    assert!(!broken.exists());
    let cn = vis_llm_providers::alibaba_console::site("https://dashscope.aliyuncs.com").unwrap();
    assert_eq!(fs::read(console_file(home, cn)).unwrap(), old);
    assert_eq!(migrate_auth(home, None).await.unwrap(), 0);
    assert_eq!(fs::read(&file).unwrap(), new);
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
