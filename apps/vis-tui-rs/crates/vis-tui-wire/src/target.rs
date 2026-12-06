//! Select a gateway without leaking a local token to a remote target.

use crate::Error;
use reqwest::Url;
use std::{
    env, fs,
    path::{Path, PathBuf},
};

pub const DEFAULT_URL: &str = "http://127.0.0.1:7890";

#[derive(Clone)]
pub struct Target {
    base: String,
    scheme: String,
    host: String,
    port: u16,
    pub(crate) secret: Option<String>,
    pub(crate) local: bool,
    auto_start: bool,
}

impl Target {
    pub fn from_env(url: Option<&str>, token: Option<&str>) -> Result<Self, Error> {
        let env_url = env::var("VIS_GATEWAY_URL").ok();
        let env_token = env::var("VIS_GATEWAY_TOKEN").ok();
        let marker = env::var("VIS_TUI_LOCAL_GATEWAY").ok();
        let forwarded = env::var("VIS_TUI_FORWARD_TOKEN").ok();
        let selected = url.or(env_url.as_deref());
        let token = token.or(inherited_token(
            selected,
            env_url.as_deref(),
            marker.as_deref(),
            env_token.as_deref(),
            forwarded.as_deref(),
        ));
        Self::resolve(selected, token, marker.as_deref(), vis_home())
    }

    pub fn resolve(
        url: Option<&str>,
        token: Option<&str>,
        local_gateway: Option<&str>,
        home: PathBuf,
    ) -> Result<Self, Error> {
        let raw = url.unwrap_or(DEFAULT_URL).trim().trim_end_matches('/');
        let absolute = if raw.contains("://") {
            raw.to_owned()
        } else {
            format!("http://{raw}")
        };
        let invalid = || {
            let raw = url.unwrap_or_default();
            // Do not display a password or a query string from a malformed address.
            let safe = if raw.contains('@') {
                "<redacted>"
            } else {
                raw.split(['?', '#']).next().unwrap_or_default()
            };
            Error::InvalidAddress(serde_json::to_string(safe).unwrap())
        };
        if raw
            .chars()
            .any(|c| c.is_whitespace() || c.is_control() || c == '\\')
        {
            return Err(invalid());
        }
        let parsed = Url::parse(&absolute).map_err(|_| invalid())?;
        let scheme = parsed.scheme();
        if !matches!(scheme, "http" | "https")
            || !parsed.username().is_empty()
            || parsed.password().is_some()
        {
            return Err(invalid());
        }
        let host = parsed.host_str().ok_or_else(invalid)?;
        let authority = absolute
            .split_once("://")
            .map(|(_, rest)| rest)
            .unwrap_or_default()
            .split(['/', '?', '#'])
            .next()
            .unwrap_or_default();
        let declared_port = authority
            .rsplit_once(':')
            .and_then(|(_, port)| port.parse::<u16>().ok());
        let port = declared_port
            .filter(|port| *port > 0)
            .unwrap_or(if scheme == "https" { 443 } else { 7890 });
        let prefix = parsed.path().trim_end_matches('/');
        let base = format!("{scheme}://{host}:{port}{prefix}");
        let secret = trimmed_token(token).or_else(|| {
            if url.is_none() {
                token_file(&home)
            } else {
                None
            }
        });
        let local = matches!(host, "127.0.0.1" | "localhost" | "[::1]")
            && local_gateway == Some(absolute.as_str());
        Ok(Self {
            base,
            scheme: scheme.into(),
            host: host.into(),
            port,
            secret,
            local,
            auto_start: url.is_none(),
        })
    }

    pub fn base_url(&self) -> &str {
        &self.base
    }
    pub fn is_local(&self) -> bool {
        self.local
    }
    pub fn wants_managed_launcher(&self) -> bool {
        self.auto_start
    }

    pub fn has_token(&self) -> bool {
        self.secret.is_some()
    }
    pub(crate) fn endpoint(&self) -> String {
        format!("{}://{}:{}", self.scheme, self.host, self.port)
    }
}

/// The same launcher entry as `bin/vis-agent tui`. It owns local daemon
/// discovery, recovery and the parent lease; it passes connection data by env.
pub fn managed_launch(
    executable: &Path,
    args: &[std::ffi::OsString],
    token: Option<&str>,
) -> std::process::Command {
    let mut launch = std::process::Command::new("vis-agent");
    launch.args(["gateway", "tui", "--"]).arg(executable);
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        if arg == "--gateway-token" {
            args.next();
        } else {
            launch.arg(arg);
        }
    }
    launch.env_remove("VIS_TUI_FORWARD_TOKEN");
    if let Some(token) = token {
        launch.env("VIS_TUI_FORWARD_TOKEN", token);
    }
    launch
}

fn inherited_token<'a>(
    selected: Option<&str>,
    url: Option<&str>,
    marker: Option<&str>,
    token: Option<&'a str>,
    forwarded: Option<&'a str>,
) -> Option<&'a str> {
    if marker.is_some_and(|value| !value.is_empty()) && marker == url {
        // Both credentials belong to the launcher URL, not a CLI override.
        if selected.map(|url| url.trim().trim_end_matches('/')) == marker {
            forwarded.or(token)
        } else {
            None
        }
    } else {
        token
    }
}

fn trimmed_token(value: Option<&str>) -> Option<String> {
    value
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .map(str::to_owned)
}

fn token_file(home: &Path) -> Option<String> {
    let path = home.join("gateway.token");
    if !path.is_file() {
        return None;
    }
    trimmed_token(fs::read_to_string(path).ok().as_deref())
}

pub fn vis_home() -> PathBuf {
    let home = PathBuf::from(
        env::var_os("HOME")
            .or_else(|| env::var_os("USERPROFILE"))
            .unwrap_or_default(),
    );
    let setting = env::var_os("VIS_HOME").map(PathBuf::from);
    vis_home_at(
        setting.as_deref(),
        &home,
        &env::current_dir().unwrap_or_default(),
    )
}

fn vis_home_at(setting: Option<&Path>, home: &Path, cwd: &Path) -> PathBuf {
    let Some(setting) = setting.filter(|setting| !setting.as_os_str().is_empty()) else {
        return home.join(".vis");
    };
    if let Ok(suffix) = setting.strip_prefix("~") {
        return home.join(suffix);
    }
    cwd.join(setting)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn vis_home_expands_only_a_complete_tilde_and_resolves_relative_paths() {
        let root = Path::new("/invocation");
        let home = Path::new("/user");
        let resolve = |value: Option<&str>| vis_home_at(value.map(Path::new), home, root);
        assert_eq!(resolve(Some("~/.isolated")), home.join(".isolated"));
        assert_eq!(resolve(Some("~")), home);
        assert_eq!(resolve(Some("~another/vis")), root.join("~another/vis"));
        assert_eq!(resolve(Some("data")), root.join("data"));
        assert_eq!(resolve(Some("/data")), Path::new("/data"));
        assert_eq!(resolve(Some("")), home.join(".vis"));
        assert_eq!(resolve(None), home.join(".vis"));
    }

    #[test]
    fn default_port_scheme_and_prefix_follow_reference() {
        let target = |url| Target::resolve(Some(url), None, None, PathBuf::new()).unwrap();
        assert_eq!(
            target(" service.local/path/// ").base_url(),
            "http://service.local:7890/path"
        );
        assert_eq!(
            target("http://service.local:80").base_url(),
            "http://service.local:80"
        );
        assert_eq!(
            target("https://service.local").base_url(),
            "https://service.local:443"
        );
        assert_eq!(target("[::1]:8000").base_url(), "http://[::1]:8000");
        assert!(Target::resolve(Some("ftp://service.local"), None, None, PathBuf::new()).is_err());
        assert!(Target::resolve(Some(""), None, None, PathBuf::new()).is_err());
    }

    #[test]
    fn managed_launch_does_not_pass_credentials_in_argv() {
        let launch = managed_launch(
            Path::new("/tmp/vis-tui"),
            &["--gateway-token".into(), "test-value".into(), "-r".into()],
            Some("test-value"),
        );
        assert_eq!(launch.get_program(), "vis-agent");
        assert_eq!(
            launch.get_args().collect::<Vec<_>>(),
            ["gateway", "tui", "--", "/tmp/vis-tui", "-r"]
        );
        assert_eq!(launch.get_envs().next().unwrap().1.unwrap(), "test-value");
    }

    #[test]
    fn an_override_never_inherits_a_managed_gateway_token() {
        let env = Some("http://127.0.0.1:7890");
        let token = |selected, marker| {
            inherited_token(selected, env, marker, Some("managed"), Some("forwarded"))
        };
        assert_eq!(token(env, env), Some("forwarded"));
        assert_eq!(
            token(Some(" http://127.0.0.1:7890/ "), env),
            Some("forwarded")
        );
        assert_eq!(token(Some("https://different.example"), env), None);
        assert_eq!(
            token(Some("https://different.example"), None),
            Some("managed")
        );
    }

    #[test]
    fn explicit_remote_never_reads_local_token() {
        let home = std::env::temp_dir().join(format!("vis-tui-target-{}", std::process::id()));
        fs::create_dir_all(&home).unwrap();
        fs::write(home.join("gateway.token"), "file-token\n").unwrap();
        let target =
            |url, token| Target::resolve(url, token, Some(DEFAULT_URL), home.clone()).unwrap();
        assert_eq!(target(None, None).secret.as_deref(), Some("file-token"));
        assert_eq!(
            target(None, Some(" explicit ")).secret.as_deref(),
            Some("explicit")
        );
        assert!(!target(Some("service.local"), None).has_token());
        assert!(!target(Some(DEFAULT_URL), None).has_token());
        assert!(target(Some(DEFAULT_URL), None).is_local());
        fs::remove_dir_all(home).unwrap();
    }
}
