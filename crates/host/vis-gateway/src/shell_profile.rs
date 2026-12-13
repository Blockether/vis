//! Read shell exports once, outside the session. Commands still start without profiles.
use std::{collections::BTreeMap, env, path::PathBuf, sync::OnceLock};

type Values = BTreeMap<String, String>;
static PROFILE: OnceLock<Values> = OnceLock::new();

pub(crate) fn home() -> Option<PathBuf> {
    env::var_os("HOME")
        .filter(|p| !p.is_empty())
        .map(PathBuf::from)
        .or_else(env::home_dir)
        .filter(|p| p.is_absolute())
}

pub(crate) fn init(#[cfg(windows)] rt: &tokio::runtime::Runtime) {
    if env::var_os("VIS_LOGIN_ENV").is_some_and(|v| v == "0") {
        return;
    }
    let Some(home) = home() else { return };
    #[cfg(unix)]
    let profile = crate::login_env::bash_profile(&home).ok();
    #[cfg(windows)]
    let profile = rt.block_on(read(&home));
    if let Some(values) = profile {
        PROFILE.get_or_init(|| values.into_iter().filter(|(k, _)| tool_key(k)).collect());
    }
}

// A profile can export credentials. Import only tool locations and locale settings.
fn tool_key(key: &str) -> bool {
    key == "PATH"
        || (vis_guest::native::requestable_worker_env(key)
            && (key.ends_with("_HOME")
                || key.starts_with("LC_")
                || matches!(
                    key,
                    "LANG"
                        | "GOPATH"
                        | "GOROOT"
                        | "GOBIN"
                        | "VIRTUAL_ENV"
                        | "NVM_DIR"
                        | "SDKMAN_DIR"
                        | "PSMODULEPATH"
                        | "APPDATA"
                        | "LOCALAPPDATA"
                        | "USERNAME"
                        | "USERDOMAIN"
                )))
}

pub(crate) fn extend(values: &mut Values) {
    if let Some(profile) = PROFILE.get() {
        for (key, value) in profile {
            if key != "PATH" {
                values.insert(key.clone(), value.clone());
            }
        }
    }
}

pub(crate) fn paths() -> Vec<PathBuf> {
    let mut dirs = Vec::new();
    if let Some(path) = PROFILE.get().and_then(|v| v.get("PATH")) {
        dirs.extend(env::split_paths(path));
    }
    if let Some(path) = env::var_os("PATH") {
        dirs.extend(env::split_paths(&path));
    }
    let mut seen = std::collections::BTreeSet::new();
    dirs.retain(|dir| seen.insert(dir.clone()));
    dirs
}

#[cfg(windows)]
async fn read(home: &std::path::Path) -> Option<Values> {
    use std::{process::Stdio, time::Duration};
    let exe = vis_tools::powershell::executable(env::var("ProgramFiles").ok().as_deref());
    let script = r#"[Console]::OutputEncoding = [Text.UTF8Encoding]::new($false)
[Console]::Write('__VIS_ENV__')
foreach ($pair in [Environment]::GetEnvironmentVariables().GetEnumerator()) {
    [Console]::Write($pair.Key + '=' + $pair.Value + [char]0)
}
[Console]::Write('__VIS_ENV__')"#;
    let mut cmd = tokio::process::Command::new(exe);
    cmd.args(["-NoLogo", "-NonInteractive", "-Command", script])
        .current_dir(home)
        .env("HOME", home)
        .env("VIS_LOGIN_ENV", "1")
        .stdin(Stdio::null())
        .stderr(Stdio::null())
        .kill_on_drop(true);
    let out = tokio::time::timeout(Duration::from_secs(10), cmd.output())
        .await
        .ok()?
        .ok()?;
    parse_windows(&out.stdout)
}

#[cfg(any(test, windows))]
fn parse_windows(out: &[u8]) -> Option<Values> {
    let text = String::from_utf8_lossy(out);
    let (_, rest) = text.split_once("__VIS_ENV__")?;
    let (body, _) = rest.split_once("__VIS_ENV__")?;
    Some(
        body.split('\0')
            .filter_map(|s| s.split_once('='))
            .map(|(k, v)| (k.to_ascii_uppercase(), v.into()))
            .collect(),
    )
}

#[cfg(windows)]
pub(crate) fn windows_values() -> Values {
    let mut values: Values = env::vars()
        .map(|(k, v)| (k.to_ascii_uppercase(), v))
        .filter(|(k, _)| k != "PATH" && tool_key(k))
        .collect();
    extend(&mut values);
    values
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn powershell_exports_ignore_profile_output_and_key_case() {
        let values = parse_windows(
            b"hello__VIS_ENV__Path=C:\\bin;D:\\tools\0PSModulePath=C:\\A=B\0__VIS_ENV__bye",
        )
        .unwrap();
        assert_eq!(values["PATH"], r"C:\bin;D:\tools");
        assert_eq!(values["PSMODULEPATH"], r"C:\A=B");
        assert!(parse_windows(b"__VIS_ENV__Path=broken").is_none());
        for name in [
            "VIS_HOME",
            "HOME",
            "BASH_ENV",
            "API_TOKEN_HOME",
            "HTTP_PROXY",
        ] {
            assert!(!tool_key(name));
        }
        assert!(tool_key("JAVA_HOME"));
    }

    #[cfg(unix)]
    #[test]
    fn bash_reads_an_interactive_rc_without_a_login_profile() {
        let home = env::temp_dir().join(format!("vis-bash-rc-{}", std::process::id()));
        std::fs::create_dir_all(&home).unwrap();
        std::fs::write(
            home.join(".bashrc"),
            "echo hello\nexport PATH=\"$HOME/tools:$PATH\" JAVA_HOME=/jdk\n",
        )
        .unwrap();
        let values = crate::login_env::bash_profile(&home);
        let _ = std::fs::remove_dir_all(&home);
        let values = values.unwrap();
        assert_eq!(values["JAVA_HOME"], "/jdk");
        assert!(values["PATH"].starts_with(&format!("{}/tools:", home.display())));
    }
}
