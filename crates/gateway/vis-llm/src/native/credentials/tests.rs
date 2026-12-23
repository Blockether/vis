use super::*;
use std::{
    io::{BufRead, BufReader},
    os::unix::fs::PermissionsExt,
    process::{Child, Command},
};

struct Home(PathBuf);
impl Home {
    fn new() -> Self {
        let home =
            Self(std::env::temp_dir().join(format!("vis-credentials-{}", random_tag().unwrap())));
        mkdir(&home.0).unwrap();
        home
    }
}
impl Drop for Home {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
struct Process(Child);
impl Drop for Process {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

#[tokio::test]
async fn refresh_lock_excludes_a_posix_peer_and_other_local_waiters() {
    let home = Home::new();
    let path = home.0.join("openai-codex-auth.json.lock");
    let mut peer=Process(Command::new("python3").args(["-c", "import fcntl,sys; f=open(sys.argv[1],'a+'); fcntl.lockf(f,fcntl.LOCK_EX); print('ready',flush=True); sys.stdin.buffer.read()"]).arg(&path).stdin(Stdio::piped()).stdout(Stdio::piped()).spawn().unwrap());
    let mut ready = String::new();
    BufReader::new(peer.0.stdout.take().unwrap())
        .read_line(&mut ready)
        .unwrap();
    assert_eq!(ready.trim_end(), "ready");
    let mut acquire = std::pin::pin!(lock(path.clone()));
    assert!(
        tokio::time::timeout(Duration::from_millis(100), &mut acquire)
            .await
            .is_err()
    );
    drop(peer.0.stdin.take());
    let guard = tokio::time::timeout(Duration::from_secs(2), acquire)
        .await
        .unwrap()
        .unwrap();
    assert!(
        tokio::time::timeout(Duration::from_millis(100), lock(path.clone()))
            .await
            .is_err()
    );
    drop(guard);
    let _next = tokio::time::timeout(Duration::from_secs(2), lock(path))
        .await
        .unwrap()
        .unwrap();
}

#[test]
fn replaces_the_bytes_with_owner_only_permissions() {
    let home = Home::new();
    let path = home.0.join(OAuth::Codex.file());
    let old = OAuthToken {
        access_token: "test-access".into(),
        refresh_token: "test-refresh".into(),
        account: Some("test-account".into()),
        expires_at_ms: 123_456,
    };
    let bytes = old.file_bytes(OAuth::Codex, 100).unwrap();
    write(&path, &bytes).unwrap();
    assert_eq!(read(&path).unwrap().unwrap(), bytes);
    assert_eq!(
        fs::metadata(&path).unwrap().permissions().mode() & 0o777,
        0o600
    );
    let next = OAuthToken {
        expires_at_ms: 200_000,
        ..old
    };
    let bytes = next.file_bytes(OAuth::Codex, 200).unwrap();
    write(&path, &bytes).unwrap();
    assert_eq!(read(&path).unwrap().unwrap(), bytes);
    assert_eq!(fs::read_dir(&home.0).unwrap().count(), 1);
}

#[test]
fn only_custom_loopback_can_resolve_without_a_credential() {
    for (id, url, allowed) in [
        ("local-v4", "http://127.0.0.1:3100/v1", true),
        ("local-v6", "http://[::1]:3100/v1", true),
        ("remote", "https://api.example.invalid/v1", false),
        ("spoof", "http://127.0.0.1.example.invalid/v1", false),
        ("userinfo", "http://127.0.0.1@api.example.invalid/v1", false),
        ("openai", "http://127.0.0.1:3100/v1", false),
    ] {
        let entry = ConfiguredProvider {
            id: id.into(),
            base_url: Some(url.into()),
            ..ConfiguredProvider::default()
        };
        assert_eq!(custom_loopback(&entry), allowed, "{id}");
    }
}

#[tokio::test]
async fn copilot_caches_a_fake_keychain_hit_or_miss_without_saving_it() {
    use std::{
        sync::atomic::{AtomicUsize, Ordering},
        time::Instant,
    };
    use vis_llm_providers::ports::{HttpRequest, HttpResponse, PortError};

    struct NoHttp;
    impl HttpPort for NoHttp {
        fn send(
            &self,
            _: HttpRequest,
        ) -> LocalFuture<'_, std::result::Result<HttpResponse, PortError>> {
            panic!("A Keychain read must not use HTTP");
        }
    }
    for answer in [Some(" fixture-keychain "), None] {
        let home = tempfile::tempdir().unwrap();
        let reads = Arc::new(AtomicUsize::new(0));
        let read = {
            let reads = reads.clone();
            Arc::new(move || -> LocalFuture<'static, Option<String>> {
                reads.fetch_add(1, Ordering::SeqCst);
                Box::pin(async move { answer.map(str::to_owned) })
            })
        };
        let credentials = NativeCredentials::new(
            home.path().to_path_buf(),
            BTreeMap::new(),
            None,
            Some(read),
            Arc::new(NoHttp),
            Arc::new(NativeTime(Instant::now())),
        );
        for _ in 0..2 {
            assert_eq!(
                credentials.keychain_token().await.as_deref(),
                answer.map(str::trim)
            );
        }
        assert_eq!(reads.load(Ordering::SeqCst), 1);
        assert!(fs::read_dir(home.path()).unwrap().next().is_none());
    }
}

#[test]
fn an_environment_key_wins_over_the_saved_file() {
    let saved = || Ok(Some("saved".to_owned()));
    assert_eq!(
        static_key(Some("env".into()), saved).ok().as_deref(),
        Some("env")
    );
    assert_eq!(static_key(None, saved).ok().as_deref(), Some("saved"));
    assert!(matches!(
        static_key(None, || Ok(None)),
        Err(CredentialError::Missing)
    ));
}
