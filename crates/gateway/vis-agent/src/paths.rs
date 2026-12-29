//! Where the command, the state and the bundles live on each operating system.
use std::{
    collections::BTreeMap,
    env,
    ffi::OsString,
    io,
    path::{Path, PathBuf},
};

macro_rules! variables {
    ($($variable:ident => $name:literal,)*) => {
        /// A variable of the process environment that this command reads or sets.
        #[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
        pub(crate) enum Var {
            $($variable,)*
        }

        impl Var {
            pub(crate) const fn name(self) -> &'static str {
                match self {
                    $(Self::$variable => $name,)*
                }
            }
        }
    };
}

variables! {
    AgentReleases => "VIS_AGENT_RELEASES",
    AgentRepoSlug => "VIS_REPO_SLUG",
    ApplicationsDir => "VIS_APPLICATIONS_DIR",
    BuildJobs => "VIS_BUILD_JOBS",
    CacheHome => "XDG_CACHE_HOME",
    ConfigHome => "XDG_CONFIG_HOME",
    DataHome => "XDG_DATA_HOME",
    DesktopReleases => "VIS_DESKTOP_RELEASES",
    DesktopRepoSlug => "VIS_DESKTOP_REPO_SLUG",
    GatewayRepoUrl => "VIS_GATEWAY_REPO_URL",
    GatewayUrl => "VIS_GATEWAY_URL",
    GhToken => "GH_TOKEN",
    GithubToken => "GITHUB_TOKEN",
    Home => "HOME",
    InstallDir => "VIS_INSTALL_DIR",
    LocalAppData => "LOCALAPPDATA",
    Path => "PATH",
    Shell => "SHELL",
    UserProfile => "USERPROFILE",
    VisHome => "VIS_HOME",
    WebDir => "VIS_WEB_DIR",
    ZshFolder => "ZDOTDIR",
}

/// The process environment, or a fixed map in unit tests.
#[derive(Clone, Debug, Default)]
pub(crate) struct Env {
    fixed: Option<BTreeMap<Var, OsString>>,
}

impl Env {
    pub(crate) fn process() -> Self {
        Self { fixed: None }
    }

    #[cfg(test)]
    pub(crate) fn fixed(pairs: &[(Var, &str)]) -> Self {
        Self {
            fixed: Some(
                pairs
                    .iter()
                    .map(|(key, value)| (*key, OsString::from(value)))
                    .collect(),
            ),
        }
    }

    /// A value that is set and not blank.
    pub(crate) fn get(&self, var: Var) -> Option<OsString> {
        let value = self
            .fixed
            .as_ref()
            .map_or_else(|| env::var_os(var.name()), |map| map.get(&var).cloned())?;
        if value.to_string_lossy().trim().is_empty() {
            None
        } else {
            Some(value)
        }
    }

    /// True when the variable is set, also to a blank value.
    pub(crate) fn is_set(&self, var: Var) -> bool {
        self.fixed.as_ref().map_or_else(
            || env::var_os(var.name()).is_some(),
            |map| map.contains_key(&var),
        )
    }

    pub(crate) fn text(&self, var: Var) -> Option<String> {
        self.get(var)
            .map(|value| value.to_string_lossy().trim().to_owned())
    }
}

/// The Rust target of this binary, in the names that the release uses.
pub(crate) fn host_target() -> Option<&'static str> {
    if cfg!(all(target_os = "macos", target_arch = "aarch64")) {
        Some("aarch64-apple-darwin")
    } else if cfg!(all(
        target_os = "linux",
        target_arch = "aarch64",
        target_env = "gnu"
    )) {
        Some("aarch64-unknown-linux-gnu")
    } else if cfg!(all(
        target_os = "linux",
        target_arch = "x86_64",
        target_env = "gnu"
    )) {
        Some("x86_64-unknown-linux-gnu")
    } else if cfg!(all(
        target_os = "linux",
        target_arch = "aarch64",
        target_env = "musl"
    )) {
        Some("aarch64-unknown-linux-musl")
    } else if cfg!(all(
        target_os = "linux",
        target_arch = "x86_64",
        target_env = "musl"
    )) {
        Some("x86_64-unknown-linux-musl")
    } else if cfg!(all(windows, target_arch = "x86_64")) {
        Some("x86_64-pc-windows-msvc")
    } else if cfg!(all(windows, target_arch = "aarch64")) {
        Some("aarch64-pc-windows-msvc")
    } else {
        None
    }
}

/// `.zip` for Windows targets, `.tar.gz` for the others.
pub(crate) fn archive_extension(target: &str) -> &'static str {
    if target.contains("-windows-") {
        ".zip"
    } else {
        ".tar.gz"
    }
}

pub(crate) fn exe(name: &str) -> String {
    format!("{name}{}", env::consts::EXE_SUFFIX)
}

/// The engine file inside a bundle. Release tools know the bundle by this name.
pub(crate) fn engine_file() -> String {
    exe("vis-agent-native")
}

pub(crate) fn command_file() -> String {
    exe("vis-agent")
}

/// The command name for shell completion: the name this program was started
/// with. The engine of a bundle completes as the public `vis-agent` command.
pub(crate) fn program_name() -> String {
    env::args_os()
        .next()
        .map(PathBuf::from)
        .and_then(|path| path.file_stem().map(|s| s.to_string_lossy().into_owned()))
        .filter(|name| !name.is_empty() && !name.ends_with("-native"))
        .unwrap_or_else(|| "vis-agent".to_owned())
}

pub(crate) const STAMP: &str = "vis-agent-native.build";
pub(crate) const MANIFEST: &str = "manifest.json";

/// The state folders of one Vis home.
#[derive(Clone, Debug)]
pub(crate) struct Layout {
    pub(crate) home: PathBuf,
    pub(crate) install: PathBuf,
}

impl Layout {
    pub(crate) fn new(env: &Env) -> io::Result<Self> {
        let home = match env.get(Var::VisHome) {
            Some(path) => absolute(&expand_home(env, PathBuf::from(path))?)?,
            None => default_home(env)?,
        };
        Ok(Self::at(home))
    }

    pub(crate) fn at(home: PathBuf) -> Self {
        let install = home.join("install");
        Self { home, install }
    }

    pub(crate) fn bundles(&self) -> PathBuf {
        self.install.join("bundles")
    }

    pub(crate) fn bundle(&self, name: &str) -> PathBuf {
        self.bundles().join(name)
    }

    pub(crate) fn file(&self, name: &str) -> PathBuf {
        self.install.join(name)
    }
}

fn absolute(path: &Path) -> io::Result<PathBuf> {
    std::path::absolute(path)
}

/// The user's home folder: `HOME`, or `USERPROFILE` on Windows.
pub(crate) fn user_home(env: &Env) -> Option<PathBuf> {
    env.get(Var::Home)
        .or_else(|| {
            if cfg!(windows) {
                env.get(Var::UserProfile)
            } else {
                None
            }
        })
        .map(PathBuf::from)
}

fn expand_home(env: &Env, path: PathBuf) -> io::Result<PathBuf> {
    match path.strip_prefix("~") {
        Ok(tail) => Ok(user_home(env)
            .ok_or_else(|| io::Error::other("Set HOME to use ~ in a path"))?
            .join(tail)),
        Err(_) => Ok(path),
    }
}

/// `~/.vis` on macOS and Linux. `%LOCALAPPDATA%\Vis` on Windows.
fn default_home(env: &Env) -> io::Result<PathBuf> {
    if cfg!(windows) {
        if let Some(local) = env.get(Var::LocalAppData) {
            return Ok(PathBuf::from(local).join("Vis"));
        }
        return user_home(env)
            .map(|home| home.join("AppData").join("Local").join("Vis"))
            .ok_or_else(|| io::Error::other("Set LOCALAPPDATA, USERPROFILE or VIS_HOME"));
    }
    user_home(env)
        .map(|home| home.join(".vis"))
        .ok_or_else(|| io::Error::other("Set HOME or VIS_HOME"))
}

/// The folder of the public command: `VIS_INSTALL_DIR`, `~/.local/bin`, or
/// `%LOCALAPPDATA%\Vis\bin` on Windows.
pub(crate) fn default_command_dir(env: &Env, layout: &Layout) -> io::Result<PathBuf> {
    if let Some(dir) = env.get(Var::InstallDir) {
        return absolute(&expand_home(env, PathBuf::from(dir))?);
    }
    if cfg!(windows) {
        let base = env
            .get(Var::LocalAppData)
            .map(|local| PathBuf::from(local).join("Vis"))
            .unwrap_or_else(|| layout.home.clone());
        return Ok(base.join("bin"));
    }
    user_home(env)
        .map(|home| home.join(".local").join("bin"))
        .ok_or_else(|| io::Error::other("Set HOME or VIS_INSTALL_DIR"))
}

/// Show each path under the home folder as `~` in messages.
pub(crate) fn tilde(env: &Env, text: &str) -> String {
    let Some(home) = user_home(env) else {
        return text.to_owned();
    };
    let home = home.to_string_lossy().into_owned();
    if home.is_empty() || home == "/" {
        return text.to_owned();
    }
    let mut out = String::new();
    let mut rest = text;
    while let Some(at) = rest.find(&home) {
        let (before, after_home) = rest.split_at(at);
        let after = after_home.get(home.len()..).unwrap_or_default();
        out.push_str(before);
        // A longer name that starts with the home path is another folder.
        if after
            .chars()
            .next()
            .is_some_and(|c| c.is_alphanumeric() || matches!(c, '.' | '_' | '-'))
        {
            out.push_str(&home);
        } else {
            out.push('~');
        }
        rest = after;
    }
    out.push_str(rest);
    out
}

/// True when two paths name the same file after symbolic links are resolved.
pub(crate) fn same_file(a: &Path, b: &Path) -> bool {
    match (a.canonicalize(), b.canonicalize()) {
        (Ok(a), Ok(b)) => a == b,
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn vis_home_wins_and_expands_tilde() {
        // An absolute home on each platform: Windows paths start with a drive.
        let home = std::env::temp_dir().join("u");
        let text = home.to_string_lossy();
        let env = Env::fixed(&[
            (Var::Home, &text),
            (Var::UserProfile, &text),
            (Var::VisHome, "~/state"),
        ]);
        let layout = Layout::new(&env).unwrap();
        assert_eq!(layout.home, home.join("state"));
        assert_eq!(layout.install, home.join("state").join("install"));
        assert_eq!(
            layout.bundle("a"),
            home.join("state").join("install").join("bundles").join("a")
        );
    }

    #[cfg(unix)]
    #[test]
    fn unix_defaults_use_dot_vis_and_local_bin() {
        let env = Env::fixed(&[(Var::Home, "/home/u"), (Var::VisHome, " ")]);
        let layout = Layout::new(&env).unwrap();
        assert_eq!(layout.home, PathBuf::from("/home/u/.vis"));
        assert_eq!(
            default_command_dir(&env, &layout).unwrap(),
            PathBuf::from("/home/u/.local/bin")
        );
        let env = Env::fixed(&[(Var::Home, "/home/u"), (Var::InstallDir, "/opt/vis")]);
        assert_eq!(
            default_command_dir(&env, &layout).unwrap(),
            PathBuf::from("/opt/vis")
        );
    }

    #[cfg(windows)]
    #[test]
    fn windows_defaults_use_local_app_data() {
        let env = Env::fixed(&[(Var::LocalAppData, r"C:\Users\u\AppData\Local")]);
        let layout = Layout::new(&env).unwrap();
        assert_eq!(layout.home, PathBuf::from(r"C:\Users\u\AppData\Local\Vis"));
        assert_eq!(
            default_command_dir(&env, &layout).unwrap(),
            PathBuf::from(r"C:\Users\u\AppData\Local\Vis\bin")
        );
    }

    #[test]
    fn tilde_keeps_longer_names() {
        let env = Env::fixed(&[(Var::Home, "/home/u")]);
        assert_eq!(
            tilde(&env, "/home/u/.vis and /home/u2/x"),
            "~/.vis and /home/u2/x"
        );
        assert_eq!(tilde(&env, "/home/u"), "~");
    }
}
