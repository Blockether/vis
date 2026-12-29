//! The `jail.network` policy of session Bash. With the jail on, a jailed command
//! reaches the network only through a session proxy. Each request reads the
//! live policy, so `/reload` applies new rules to the next request.

use crate::host::extensions::{Gate, Proxy, Verdict, gateway_ports};
use std::{io, path::PathBuf, sync::Arc};
use vis_policy::{Egress, Network};
use vis_tools::jail::files::Authority;

/// The proxy variables that common HTTP clients read.
const PROXY_KEYS: [&str; 6] = [
    "http_proxy",
    "https_proxy",
    "all_proxy",
    "HTTP_PROXY",
    "HTTPS_PROXY",
    "ALL_PROXY",
];

struct Session {
    authority: Arc<dyn Authority + Send + Sync>,
    home: PathBuf,
}

impl Gate for Session {
    fn refuse<'a>(
        &'a self,
        host: &'a str,
        port: u16,
        method: Option<&'a str>,
        path: Option<&'a str>,
    ) -> Verdict<'a> {
        let policy = self.authority.policy();
        Box::pin(async move {
            policy
                .network
                .decide(host, method, path, Some(port))
                .err()
                .map(|refusal| {
                    format!("{refusal}: {host}:{port}. Change jail.network to allow it.")
                })
        })
    }

    fn floor(&self) -> (Network, Vec<u16>) {
        (
            self.authority.policy().network.clone(),
            gateway_ports(&self.home),
        )
    }
}

/// The proxy of one session. `home` is the gateway state directory.
pub(super) async fn start(
    authority: Arc<dyn Authority + Send + Sync>,
    home: PathBuf,
) -> io::Result<Arc<Proxy>> {
    Ok(Arc::new(
        Proxy::session(Arc::new(Session { authority, home })).await?,
    ))
}

/// The jail rule that lets a command reach only the proxy.
pub(super) fn egress(proxy: Option<&Proxy>) -> Egress {
    proxy.map_or(Egress::Off, |proxy| Egress::Proxy {
        port: proxy.port,
        loopback: false,
        loopback_deny: Vec::new(),
    })
}

/// A jail without a proxy bridge runs commands with network access off.
pub(super) async fn session_proxy(
    authority: Arc<dyn Authority + Send + Sync>,
    home: PathBuf,
) -> io::Result<Option<Arc<Proxy>>> {
    if vis_tools::jail::userns::proxy_available() {
        start(authority, home).await.map(Some)
    } else {
        Ok(None)
    }
}

/// The variables that send a jailed command through the proxy.
pub(super) fn variables(proxy: &Proxy) -> impl Iterator<Item = (String, String)> + '_ {
    PROXY_KEYS
        .into_iter()
        .map(|key| (key.to_owned(), proxy.url.clone()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{net::Ipv4Addr, path::Path, sync::RwLock, time::Duration};
    use tokio::{
        io::{AsyncReadExt, AsyncWriteExt},
        net::{TcpListener, TcpStream},
        time::timeout,
    };
    use vis_policy::{Access, Policy};
    use vis_tools::jail::files::Identity;

    struct Live(RwLock<Policy>);
    impl Authority for Live {
        fn policy(&self) -> Arc<Policy> {
            Arc::new(self.0.read().unwrap().clone())
        }
        fn held(&self, _: &Path, _: Option<Identity>) -> bool {
            false
        }
        fn gate(&self, _: Access, _: &Path) -> Result<(), String> {
            Ok(())
        }
    }

    fn policy(raw: serde_json::Value) -> Policy {
        let dir = std::env::temp_dir();
        let config = vis_contract::config::Sandbox::read(&raw).unwrap();
        crate::policy_settings::policy(&config, &dir, &dir, &dir.join("vis-egress-state")).unwrap()
    }

    /// The sandboxes of a host config and of a session that adds nothing to it.
    fn both(raw: &serde_json::Value) -> vis_config::Sandboxes {
        let host = vis_contract::config::Sandbox::read(raw).unwrap();
        vis_config::Sandboxes {
            session: host.clone(),
            host,
        }
    }

    /// Send one request through the proxy. Returns the status and the body.
    async fn send(proxy: &Proxy, line: &str) -> (u16, String) {
        let user = proxy
            .url
            .trim_start_matches("http://")
            .split_once(':')
            .unwrap()
            .0;
        let key = vis_contract::base64::base64_encode(format!("{user}:vis").as_bytes());
        let mut socket = TcpStream::connect((Ipv4Addr::LOCALHOST, proxy.port))
            .await
            .unwrap();
        let request = format!("{line}\r\nHost: x\r\nProxy-Authorization: Basic {key}\r\n\r\n");
        socket.write_all(request.as_bytes()).await.unwrap();
        let mut bytes = Vec::new();
        timeout(Duration::from_secs(5), socket.read_to_end(&mut bytes))
            .await
            .unwrap()
            .unwrap();
        let text = String::from_utf8_lossy(&bytes).into_owned();
        let status = text.split_whitespace().nth(1).unwrap().parse().unwrap();
        (
            status,
            text.split("\r\n\r\n").nth(1).unwrap_or_default().to_owned(),
        )
    }

    async fn origin() -> u16 {
        let peer = TcpListener::bind((Ipv4Addr::LOCALHOST, 0)).await.unwrap();
        let port = peer.local_addr().unwrap().port();
        tokio::spawn(async move {
            while let Ok((mut client, _)) = peer.accept().await {
                let mut buffer = [0; 1024];
                let _ = client.read(&mut buffer).await;
                let _ = client
                    .write_all(
                        b"HTTP/1.1 200 OK\r\nContent-Length: 3\r\nConnection: close\r\n\r\nyes",
                    )
                    .await;
            }
        });
        port
    }

    #[test]
    fn network_is_off_without_a_proxy() {
        assert_eq!(egress(None), Egress::Off);
    }

    #[tokio::test]
    async fn the_session_proxy_applies_the_live_jail_network_policy() {
        let port = origin().await;
        let live = Arc::new(Live(RwLock::new(policy(serde_json::json!({})))));
        let proxy = start(live.clone(), std::env::temp_dir().join("vis-egress-home"))
            .await
            .unwrap();
        for request in [
            "GET http://127.0.0.1:7890/ HTTP/1.1",
            "CONNECT 127.0.0.1:7890 HTTP/1.1",
        ] {
            let (status, body) = send(&proxy, request).await;
            assert_eq!(status, 403);
            assert!(
                body.contains("gateway") && body.contains("session"),
                "{body}"
            );
        }
        let get = format!("GET http://127.0.0.1:{port}/data HTTP/1.1");
        let post = format!("POST http://127.0.0.1:{port}/data HTTP/1.1");
        assert_eq!(send(&proxy, &get).await, (200, "yes".into()));

        *live.0.write().unwrap() = policy(serde_json::json!({"jail":{"network":{
            "denied_domains":["127.0.0.1"]
        }}}));
        let (status, body) = send(&proxy, &get).await;
        assert_eq!(status, 403);
        assert!(body.contains("Change jail.network"), "{body}");

        *live.0.write().unwrap() = policy(serde_json::json!({"jail":{"network":{
            "allowed_domains":["example.invalid"]
        }}}));
        assert_eq!(send(&proxy, &get).await.0, 403);

        *live.0.write().unwrap() = policy(serde_json::json!({"jail":{"network":{
            "rules":[{"host":"127.0.0.1","access":"read-only",
                      "allow":[{"method":"POST","path":"/upload/**"}]}]
        }}}));
        assert_eq!(send(&proxy, &get).await, (200, "yes".into()));
        assert_eq!(send(&proxy, &post).await.0, 403);
        let upload = format!("POST http://127.0.0.1:{port}/upload/a HTTP/1.1");
        assert_eq!(send(&proxy, &upload).await.0, 200);

        *live.0.write().unwrap() = policy(serde_json::json!({"jail":{"network":{
            "rules":[{"host":"127.0.0.1","ports":[1]}]
        }}}));
        assert_eq!(send(&proxy, &get).await.0, 403);
    }

    #[test]
    fn the_session_policy_keeps_the_keychain_and_inbound_ports_of_the_config() {
        let dir = std::env::temp_dir().join(format!("vis-egress-{}", std::process::id()));
        let (state, home, work) = (dir.join("state"), dir.join("home"), dir.join("work"));
        for path in [&state, &home, &work] {
            std::fs::create_dir_all(path).unwrap();
        }
        let session = |raw: serde_json::Value| {
            super::super::filesystem_policy(&state, &home, &work, &both(&raw)).unwrap()
        };
        let on = session(serde_json::json!({"jail":{"enabled":true,"keychain":true,
            "network":{"inbound_ports":[5273]}}}));
        let profile = on
            .profile(std::slice::from_ref(&work), None, Egress::Off)
            .unwrap();
        assert!(profile.keychain);
        assert_eq!(profile.inbound, [5273]);
        // With the jail off, no profile applies, so the keys have no effect.
        let off = session(serde_json::json!({"jail":{"keychain":true,
            "network":{"inbound_ports":[5273]}}}));
        assert!(
            off.profile(std::slice::from_ref(&work), None, Egress::Off)
                .is_none()
        );
        std::fs::remove_dir_all(dir).unwrap();
    }

    #[tokio::test]
    #[cfg(target_os = "macos")]
    #[ignore = "needs the pinned macOS jail release resources"]
    async fn a_jailed_command_reaches_the_network_only_through_the_session_proxy() {
        let resources = std::env::var_os("VIS_JAIL_TEST_RESOURCES")
            .map(PathBuf::from)
            .expect("Set VIS_JAIL_TEST_RESOURCES to the pinned release resources.");
        let port = origin().await;
        let dir = std::env::temp_dir().join(format!("vis-egress-jail-{}", std::process::id()));
        let (state, home, work) = (dir.join("state"), dir.join("home"), dir.join("work"));
        for path in [&state, &home, &work, &dir.join("jail")] {
            std::fs::create_dir_all(path).unwrap();
        }
        let raw = serde_json::json!({"jail":{"enabled":true,"network":{
            "rules":[{"host":"127.0.0.1","access":"read-only"}]
        }}});
        let policy = super::super::filesystem_policy(&state, &home, &work, &both(&raw)).unwrap();
        let live = Arc::new(Live(RwLock::new(policy.clone())));
        let proxy = start(live, state.clone()).await.unwrap();
        let profile = policy
            .profile(std::slice::from_ref(&work), None, egress(Some(&proxy)))
            .unwrap();
        let script = format!(
            r#"
            try() {{ if out=$(eval "$1" 2>/dev/null); then echo "$2=$out"; else echo "$2=no"; fi; }}
            try 'curl -sf http://127.0.0.1:{port}/' proxied_get
            try 'curl -sf -X POST http://127.0.0.1:{port}/' proxied_post
            try 'curl -sf --noproxy "*" http://127.0.0.1:{port}/' direct_get
            "#
        );
        let jail = vis_tools::jail::Jail::load(&resources, &dir.join("jail")).unwrap();
        let launcher = vis_tools::jail::Launcher::new(
            jail,
            {
                let profile = profile.clone();
                move |_: &vis_tools::worker::host::LaunchPurpose| Ok(profile.clone())
            },
            dir.clone(),
            dir.clone(),
        );
        let mut command = std::process::Command::new("/bin/sh");
        command
            .current_dir(&work)
            .env_clear()
            .env("HOME", &home)
            .env("PATH", "/usr/bin:/bin")
            .envs(variables(&proxy))
            .args(["-c", &script]);
        let out = tokio::task::spawn_blocking(move || {
            use std::io::Read as _;
            let mut pipe = launcher.spawn_pipe(command, &profile).unwrap();
            pipe.child.wait().unwrap();
            let mut out = Vec::new();
            let mut chunk = [0; 4096];
            loop {
                match pipe.stdout.read(&mut chunk) {
                    Ok(0) => break,
                    Ok(n) => out.extend_from_slice(&chunk[..n]),
                    Err(e) if e.kind() == io::ErrorKind::WouldBlock => break,
                    Err(e) => panic!("{e}"),
                }
            }
            String::from_utf8(out).unwrap()
        })
        .await
        .unwrap();
        for line in ["proxied_get=yes", "proxied_post=no", "direct_get=no"] {
            assert!(out.lines().any(|l| l.trim() == line), "{line}: {out}");
        }
        std::fs::remove_dir_all(dir).unwrap();
    }
}
