//! Read shell exports once, outside the session. Commands still start without profiles.
use std::{collections::BTreeMap, env, path::PathBuf, sync::OnceLock};
use vis_contract::env::{Var, login};

type Values = BTreeMap<String, String>;
static PROFILE: OnceLock<Values> = OnceLock::new();

pub(crate) fn home() -> Option<PathBuf> {
    vis_contract::env::home()
        .or_else(env::home_dir)
        .filter(|p| p.is_absolute())
}

/// Read the profile of PowerShell beside the gateway.
#[cfg(windows)]
pub(crate) fn begin(rt: &tokio::runtime::Runtime) {
    if Var::LoginEnv.os().is_some_and(|v| v == "0") {
        return;
    }
    let (Some(home), Some(pending)) = (home(), login::begin()) else {
        return;
    };
    rt.spawn(async move {
        if let Some(values) = read(&home).await {
            set(&values);
        }
        drop(pending);
    });
}

/// Keep the tools of this shell.
pub(crate) fn set(values: &Values) {
    let tools = values.iter().filter(|(key, _)| tool_key(key));
    PROFILE.get_or_init(|| tools.map(|(k, v)| (k.clone(), v.clone())).collect());
}

/// The tools of the shell. Waits until it answered.
fn profile() -> Option<&'static Values> {
    login::wait();
    PROFILE.get()
}

// A profile can export credentials. Import only tool locations and locale settings.
fn tool_key(key: &str) -> bool {
    let var = Var::of(key);
    var == Some(Var::Path)
        || (vis_tools::worker::host::requestable_worker_env(key)
            && (key.ends_with("_HOME")
                || key.starts_with("LC_")
                || matches!(
                    var,
                    Some(
                        Var::Lang
                            | Var::XdgConfigDirs
                            | Var::XdgDataDirs
                            | Var::XdgRuntimeDir
                            | Var::GoPath
                            | Var::GoRoot
                            | Var::GoBin
                            | Var::VirtualEnv
                            | Var::NvmDir
                            | Var::SdkmanDir
                            | Var::PsModulePath
                            | Var::AppData
                            | Var::LocalAppData
                            | Var::UserName
                            | Var::UserDomain
                    )
                )))
}

/// A variable of the host that tells a member nothing about the host.
#[cfg(not(windows))]
pub(crate) fn is_harmless(key: &str) -> bool {
    key.starts_with("LC_")
        || matches!(
            Var::of(key),
            Some(Var::Lang | Var::Language | Var::Tz | Var::Term | Var::ColorTerm)
        )
}

/// Both the SDK shell and reviewed extension commands use the same layout.
/// A private home must not inherit the user's configuration paths.
pub(crate) fn config_dirs(home: &std::path::Path) -> impl Iterator<Item = (Var, PathBuf)> {
    [
        (Var::XdgConfigHome, ".config"),
        (Var::XdgCacheHome, ".cache"),
        (Var::XdgDataHome, ".local/share"),
        (Var::XdgStateHome, ".local/state"),
        #[cfg(windows)]
        (Var::AppData, "AppData/Roaming"),
        #[cfg(windows)]
        (Var::LocalAppData, "AppData/Local"),
    ]
    .into_iter()
    .map(move |(key, subdir)| (key, home.join(subdir)))
}

pub(crate) fn config_defaults(values: &mut Values, home: &std::path::Path) {
    for (key, path) in config_dirs(home) {
        if !values
            .get(key.name())
            .is_some_and(|s| std::path::Path::new(s).is_absolute())
        {
            values.insert(key.into(), path.to_string_lossy().into_owned());
        }
    }
    #[cfg(unix)]
    for (key, default) in [
        (Var::XdgConfigDirs, "/etc/xdg"),
        (Var::XdgDataDirs, "/usr/local/share:/usr/share"),
    ] {
        let dirs: Vec<_> = values
            .get(key.name())
            .into_iter()
            .flat_map(env::split_paths)
            .filter(|p| p.is_absolute())
            .collect();
        let value = if dirs.is_empty() {
            default.into()
        } else {
            env::join_paths(dirs)
                .map_or_else(|_| default.into(), |p| p.to_string_lossy().into_owned())
        };
        values.insert(key.into(), value);
    }
    if values
        .get(Var::XdgRuntimeDir.name())
        .is_some_and(|s| !std::path::Path::new(s).is_absolute())
    {
        values.remove(Var::XdgRuntimeDir.name());
    }
}

pub(crate) fn extend(values: &mut Values, home: &std::path::Path) {
    if let Some(profile) = profile() {
        for (key, value) in profile {
            if key != Var::Path.name() {
                values.insert(key.clone(), value.clone());
            }
        }
    }
    config_defaults(values, home);
}

pub(crate) fn paths() -> Vec<PathBuf> {
    paths_for(home().as_deref())
}

pub(crate) fn paths_for(home: Option<&std::path::Path>) -> Vec<PathBuf> {
    let mut dirs = Vec::new();
    if let Some(path) = profile().and_then(|v| v.get(Var::Path.name())) {
        dirs.extend(env::split_paths(path));
    }
    if let Some(path) = Var::Path.os() {
        dirs.extend(env::split_paths(&path));
    }
    if let Some(home) = home {
        dirs.extend(
            [
                home.join(".cargo/bin"),
                home.join(".local/bin"),
                home.join("bin"),
            ]
            .into_iter()
            .filter(|p| p.is_dir()),
        );
    }
    #[cfg(unix)]
    dirs.extend(
        ["/opt/homebrew/bin", "/usr/local/bin"]
            .map(PathBuf::from)
            .into_iter()
            .filter(|p| p.is_dir()),
    );
    let mut seen = std::collections::BTreeSet::new();
    dirs.retain(|dir| seen.insert(dir.clone()));
    dirs
}

#[cfg(windows)]
async fn read(home: &std::path::Path) -> Option<Values> {
    use std::{process::Stdio, time::Duration};
    let exe = vis_tools::powershell::executable();
    let script = r#"[Console]::OutputEncoding = [Text.UTF8Encoding]::new($false)
[Console]::Write('__VIS_ENV__')
foreach ($pair in [Environment]::GetEnvironmentVariables().GetEnumerator()) {
    [Console]::Write($pair.Key + '=' + $pair.Value + [char]0)
}
[Console]::Write('__VIS_ENV__')"#;
    let mut cmd = tokio::process::Command::new(exe);
    cmd.args(["-NoLogo", "-NonInteractive", "-Command", script])
        .current_dir(home)
        .env(Var::Home, home)
        .env(Var::LoginEnv, "1")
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
pub(crate) fn windows_values(home: &std::path::Path) -> Values {
    let mut values: Values = vis_contract::env::texts()
        .map(|(k, v)| (k.to_ascii_uppercase(), v))
        .filter(|(k, _)| k != Var::Path.name() && tool_key(k))
        .collect();
    extend(&mut values, home);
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

    #[test]
    fn config_defaults_preserve_absolute_overrides_and_skip_relative_dirs() {
        let home = env::temp_dir();
        let custom = home.join("custom config").to_string_lossy().into_owned();
        let mut values = Values::from([
            ("XDG_CACHE_HOME".into(), "relative".into()),
            ("XDG_CONFIG_HOME".into(), custom.clone()),
            ("XDG_RUNTIME_DIR".into(), "".into()),
        ]);
        config_defaults(&mut values, &home);
        assert_eq!(values["XDG_CONFIG_HOME"], custom);
        assert_eq!(
            PathBuf::from(&values["XDG_CACHE_HOME"]),
            home.join(".cache")
        );
        assert!(!values.contains_key("XDG_RUNTIME_DIR"));
        for name in ["XDG_CONFIG_DIRS", "XDG_DATA_DIRS", "XDG_RUNTIME_DIR"] {
            assert!(tool_key(name));
        }
        assert!(!tool_key("XDG_SECRET"));
    }
}
