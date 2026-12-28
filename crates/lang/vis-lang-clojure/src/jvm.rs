//! The JVMs that hold the Clojure CLI library for one project and lane.
//!
//! Vis embeds the library. The worker resolves its dependencies once
//! and then keeps one JVM per project and lane: a managed nREPL is that JVM's
//! child, so
//! a REPL started by one call answers the next one. The JVM runs in the session
//! jail through the SDK shell service, which supervises it and owns its log.

use std::{
    cell::RefCell,
    collections::BTreeMap,
    io,
    path::{Path, PathBuf},
    sync::atomic::{AtomicU64, Ordering},
};

use vis_extension::services::Shell;
use vis_extension::{CallContext, Error, Result};
use vis_lang::run;

use crate::wire::split_command;

const DEPS: &str = include_str!("../jvm/deps.edn");
fn sources() -> [(&'static str, &'static str); 12] {
    [
        (
            "com/blockether/vis/lang/clojure/api.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/api.clj"),
        ),
        (
            "com/blockether/vis/lang/clojure/cli.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/cli.clj"),
        ),
        (
            "com/blockether/vis/lang/clojure/coverage.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/coverage.clj"),
        ),
        (
            "com/blockether/vis/lang/clojure/format.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/format.clj"),
        ),
        (
            "com/blockether/vis/lang/clojure/host.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/host.clj"),
        ),
        (
            "com/blockether/vis/lang/clojure/lint.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/lint.clj"),
        ),
        (
            "com/blockether/vis/lang/clojure/nrepl_client.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/nrepl_client.clj"),
        ),
        (
            "com/blockether/vis/lang/clojure/reflection.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/reflection.clj"),
        ),
        (
            "com/blockether/vis/lang/clojure/repl_manager.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/repl_manager.clj"),
        ),
        (
            "com/blockether/vis/lang/clojure/shadow_cljs.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/shadow_cljs.clj"),
        ),
        (
            "com/blockether/vis/lang/clojure/shadow_repl.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/shadow_repl.clj"),
        ),
        (
            "com/blockether/vis/lang/clojure/test_runner.clj",
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/test_runner.clj"),
        ),
    ]
}
/// Minutes without a request after which a kept JVM ends itself.
pub const IDLE_MINUTES: u64 = 30;

/// Directory under the session scratch that holds the boot and the caches.
const BOOT: &str = "vis-lang-clojure";
const READER: &str = "repl_reader.clj";
const PREAMBLE: &str = "jvm-preamble.sh";
const LAUNCHER: &str = "java-launcher";
const TRUST: &str = "VisTrust.java";
/// The script that runs an install with the variables and the proxy of a kept JVM.
const INSTALLER: &str = "install.sh";
/// Its fixed part: `$1` is the folder of the stamp, and the rest is the command.
/// Exit 126 keeps the message: 127 would name `/bin/sh` as the missing program.
const INSTALL: &str = r#"environment=$1
shift
if ! command -v "$1" >/dev/null 2>&1; then
  echo "$1 is not installed or not on PATH." >&2
  exit 126
fi
/bin/sh "$(dirname -- "$0")/jvm-preamble.sh" "$@" || exit
[ -d "$environment" ] || mkdir -p "$environment"
"#;
static CACHE_WRITE: AtomicU64 = AtomicU64::new(0);

// Each session has its own thread and its own scratch.
thread_local! {
    static WRITTEN: RefCell<Option<PathBuf>> = const { RefCell::new(None) };
}

/// One JVM to start: the command, its words, its project and its variables.
#[derive(Debug)]
pub struct Launch {
    pub command: String,
    pub args: Vec<String>,
    pub cwd: PathBuf,
    pub env: BTreeMap<String, Option<String>>,
}

/// The scratch directory that outlives one call, with a boot directory inside.
///
/// The session scratch keeps its files between calls, so the resolved classpath
/// survives too. [`CallContext::temp_dir`] is the fallback; it can be removed
/// after every call, which only costs one classpath resolution.
pub async fn boot(cx: &CallContext) -> Result<PathBuf> {
    let scratch = match cx
        .host_call::<BTreeMap<String, String>>("hook-env", serde_json::Value::Null)
        .await
    {
        Ok(env) => env.get("VIS_SESSION_TMPDIR").map(PathBuf::from),
        Err(_) => None,
    };
    let scratch = match scratch {
        Some(dir) => dir,
        None => cx.temp_dir().await?,
    };
    let boot = scratch.join(BOOT);
    for dir in ["cpcache", "config", "tmp"] {
        vis_lang::fs::create_dir_all(boot.join(dir)).map_err(|error| io_fault(&error))?;
    }
    Ok(boot)
}

/// What to run for `root`, in the jail, with the assets and classpath written.
pub async fn launch(cx: &CallContext, boot: &Path, root: &Path) -> Result<Launch> {
    let env = environment(boot);
    if let Some(configured) = vis_lang::fs::var("VIS_LANG_CLOJURE_COMMAND")
        .ok()
        .map(|text| split_command(&text))
        .filter(|words| !words.is_empty())
    {
        let mut words = configured;
        let command = words.remove(0);
        return Ok(Launch {
            command,
            args: words,
            cwd: root.to_path_buf(),
            env,
        });
    }
    let classpath = classpath(cx, boot).await?;
    java_launch(boot, root, env, classpath)
}

fn java_launch(
    boot: &Path,
    root: &Path,
    mut env: BTreeMap<String, Option<String>>,
    classpath: String,
) -> Result<Launch> {
    let source = boot.join("src");
    for (name, content) in sources() {
        let path = source.join(name);
        if let Some(parent) = path.parent() {
            vis_lang::fs::create_dir_all(parent).map_err(|error| io_fault(&error))?;
        }
        if vis_lang::fs::read_to_string(&path).ok().as_deref() != Some(content) {
            vis_lang::fs::write(path, content).map_err(|error| io_fault(&error))?;
        }
    }
    let separator = if cfg!(windows) { ';' } else { ':' };
    let classpath = format!("{}{separator}{classpath}", source.display());
    let java = java_command();
    env.insert("JAVA_CMD".into(), Some(java.clone()));
    let reader = asset(READER)?;
    let preamble = write_assets(boot)?;
    if cfg!(windows) {
        // Windows has no `/bin/sh`: the flags the preamble sets become arguments.
        let mut args = java_flags(boot);
        args.extend([
            "-cp".to_owned(),
            classpath,
            "-Dclojure.main.report=stderr".to_owned(),
            "clojure.main".to_owned(),
            "-e".to_owned(),
            reader,
        ]);
        return Ok(Launch {
            command: java,
            args,
            cwd: root.to_path_buf(),
            env,
        });
    }
    Ok(Launch {
        command: "/bin/sh".into(),
        args: vec![
            preamble,
            java,
            "-cp".into(),
            classpath,
            "-Dclojure.main.report=stderr".into(),
            "clojure.main".into(),
            "-e".into(),
            reader,
        ],
        cwd: root.to_path_buf(),
        env,
    })
}

/// The words before an install command. A ready project pays one `stat` for them.
pub async fn installer(cx: &CallContext, environment: &Path) -> Result<Vec<String>> {
    if cfg!(windows) {
        // Windows has no `/bin/sh`, so nothing makes the folder after the command.
        vis_lang::fs::create_dir_all(environment).map_err(|error| io_fault(&error))?;
        return Ok(Vec::new());
    }
    let kept = WRITTEN.with_borrow(Clone::clone);
    let script = if let Some(script) = kept.filter(|script| vis_lang::fs::is_file(script)) {
        script
    } else {
        let script = write_installer(&boot(cx).await?)?;
        WRITTEN.set(Some(script.clone()));
        script
    };
    Ok(vec![
        "/bin/sh".into(),
        script.to_string_lossy().into_owned(),
        environment.to_string_lossy().into_owned(),
    ])
}

fn write_installer(boot: &Path) -> Result<PathBuf> {
    write_assets(boot)?;
    let mut text = String::from("#!/bin/sh\n");
    for (name, value) in environment(boot) {
        text.push_str(&match value {
            Some(value) => format!("export {name}='{}'\n", value.replace('\'', r"'\''")),
            None => format!("unset {name}\n"),
        });
    }
    text.push_str(INSTALL);
    let script = boot.join("jail").join(INSTALLER);
    vis_lang::fs::write(&script, text).map_err(|error| io_fault(&error))?;
    Ok(script)
}

/// The SDK command that starts this JVM in the jail of the calling session.
pub fn shell<'a>(cx: &'a CallContext, launch: &Launch) -> Shell<'a> {
    #[cfg(unix)]
    let mut command = cx.bash(&launch.command);
    #[cfg(windows)]
    let mut command = cx.powershell(&launch.command);
    command = command
        .args(launch.args.iter().cloned())
        .cwd(launch.cwd.to_string_lossy())
        .stdin_open(true);
    for (name, value) in &launch.env {
        command = match value {
            Some(value) => command.env(name, value),
            None => command.env_remove(name),
        };
    }
    command
}

/// The flags the unix preamble passes to `java`, as arguments.
fn java_flags(boot: &Path) -> Vec<String> {
    let mut args = vec![
        format!("-Djava.io.tmpdir={}", boot.join("tmp").to_string_lossy()),
        format!("-Duser.home={}", boot.to_string_lossy()),
    ];
    let url = ["https_proxy", "HTTPS_PROXY", "http_proxy", "HTTP_PROXY"]
        .iter()
        .find_map(|name| {
            vis_lang::fs::var(name)
                .ok()
                .filter(|value| !value.trim().is_empty())
        });
    if let Some(url) = url {
        let authority = url
            .rsplit("://")
            .next()
            .unwrap_or(&url)
            .rsplit('@')
            .next()
            .unwrap_or_default();
        let mut parts = authority
            .split('/')
            .next()
            .unwrap_or_default()
            .splitn(2, ':');
        let host = parts.next().unwrap_or_default();
        let port = parts.next().unwrap_or_default();
        if !host.is_empty() && !port.is_empty() {
            for scheme in ["http", "https"] {
                args.push(format!("-D{scheme}.proxyHost={host}"));
                args.push(format!("-D{scheme}.proxyPort={port}"));
            }
            args.push("-Dhttp.nonProxyHosts=localhost|127.0.0.1".to_owned());
        }
    }
    for store in vis_lang::fs::read_dir(boot).into_iter().flatten().flatten() {
        let name = store.file_name().to_string_lossy().into_owned();
        if name.starts_with("trust-") && name.ends_with(".p12") {
            args.push(format!(
                "-Djavax.net.ssl.trustStore={}",
                store.path().to_string_lossy()
            ));
            args.push("-Djavax.net.ssl.trustStoreType=PKCS12".to_owned());
            args.push("-Djavax.net.ssl.trustStorePassword=changeit".to_owned());
        }
    }
    args
}

/// A variable that holds more than blanks.
fn configured(name: &str) -> Option<String> {
    vis_lang::fs::var(name)
        .ok()
        .filter(|value| !value.trim().is_empty())
}

/// The folder of the person's own `deps.edn`.
pub fn clojure_config() -> PathBuf {
    configured("CLJ_CONFIG")
        .map(PathBuf::from)
        .or_else(|| configured("XDG_CONFIG_HOME").map(|dir| Path::new(&dir).join("clojure")))
        .unwrap_or_else(|| home().join(".clojure"))
}

/// The folder of the person's own `profiles.clj`.
pub fn lein_home() -> PathBuf {
    configured("LEIN_HOME").map_or_else(|| home().join(".lein"), PathBuf::from)
}

/// The variables the JVM and the Clojure CLI need inside the jail.
fn environment(boot: &Path) -> BTreeMap<String, Option<String>> {
    let home = home();
    let at = |path: &str| home.join(path).to_string_lossy().into_owned();
    let repository = configured("MAVEN_LOCAL_REPO").unwrap_or_else(|| at(".m2/repository"));
    let gitlibs = configured("GITLIBS").unwrap_or_else(|| at(".gitlibs"));
    let clojure = clojure_config().to_string_lossy().into_owned();
    let tmp = boot.join("tmp").to_string_lossy().into_owned();
    BTreeMap::from([
        ("CLJ_CONFIG".to_owned(), Some(clojure)),
        (
            "CLJ_CACHE".to_owned(),
            Some(boot.join("cpcache").to_string_lossy().into_owned()),
        ),
        ("GITLIBS".to_owned(), Some(gitlibs)),
        ("VIS_LANG_CLOJURE_MAVEN_REPO".to_owned(), Some(repository)),
        (
            "VIS_LANG_CLOJURE_IDLE_MINUTES".to_owned(),
            Some(IDLE_MINUTES.to_string()),
        ),
        (
            "VIS_CLJ_REPL_IDLE_MS".to_owned(),
            Some((IDLE_MINUTES * 60_000).to_string()),
        ),
        ("VIS_SESSION_TMPDIR".to_owned(), Some(tmp.clone())),
        ("TMPDIR".to_owned(), Some(tmp)),
    ])
}

/// A cached classpath is usable only if all its entries still exist.
fn read_classpath(cache: &Path) -> Option<String> {
    let saved = vis_lang::fs::read_to_string(cache).ok()?;
    let value = saved.trim();
    (!value.is_empty()
        && std::env::split_paths(value)
            .all(|path| path.is_absolute() && vis_lang::fs::exists(&path)))
    .then(|| value.to_owned())
}

fn classpath_file(directory: &Path) -> PathBuf {
    use std::hash::{DefaultHasher, Hash, Hasher};
    let mut hash = DefaultHasher::new();
    DEPS.hash(&mut hash);
    directory.join(format!("classpath-{:x}.txt", hash.finish()))
}

/// Publish the whole classpath at once, even when two lanes resolve it together.
fn write_classpath(directory: &Path, value: &str) -> io::Result<()> {
    let next = CACHE_WRITE.fetch_add(1, Ordering::Relaxed);
    let staged = directory.join(format!(".classpath-{}-{next}.tmp", std::process::id()));
    let result = vis_lang::fs::write(&staged, value)
        .and_then(|_| vis_lang::fs::rename(&staged, classpath_file(directory)));
    if result.is_err() {
        let _ = vis_lang::fs::remove_file(staged);
    }
    result
}

/// Read the session or package cache without asking Clojure to resolve anything.
async fn cached_classpath(cx: &CallContext, boot: &Path) -> Option<String> {
    if let Some(local) = read_classpath(&classpath_file(boot)) {
        return Some(local);
    }
    read_classpath(&classpath_file(&cx.state_dir().await.ok()?))
}

/// The classpath of the library plus the reader's parinfer, resolved explicitly.
async fn classpath(cx: &CallContext, boot: &Path) -> Result<String> {
    if let Some(saved) = cached_classpath(cx, boot).await {
        return Ok(saved);
    }
    let repo = environment(boot)
        .remove("VIS_LANG_CLOJURE_MAVEN_REPO")
        .flatten()
        .unwrap_or_default();
    let coordinate = DEPS.replace(
        ":paths [\"src\"]",
        &format!(
            ":paths [] :mvn/local-repo {}",
            serde_json::Value::String(repo)
        ),
    );
    let mut command = run(cx, ["clojure", "-Sdeps", &coordinate, "-Spath"])
        .cwd(boot)
        .timeout(std::time::Duration::from_secs(300));
    for (name, value) in environment(boot) {
        command = match value {
            Some(value) => command.env(name, value),
            None => command.env_remove(name),
        };
    }
    let resolved = command.await.map_err(|error| {
        Error::fault(
            "clojure-unavailable",
            format!("Could not resolve Clojure dependencies: {error}"),
            None,
        )
    })?;
    let classpath = resolved
        .out
        .lines()
        .map(str::trim)
        .rfind(|line| !line.is_empty())
        .unwrap_or_default()
        .to_owned();
    if !resolved.is_ok() || classpath.is_empty() {
        let said = if resolved.err.trim().is_empty() {
            resolved.out.trim()
        } else {
            resolved.err.trim()
        };
        return Err(Error::fault(
            "clojure-unavailable",
            format!("Could not resolve Clojure dependencies\n{said}"),
            None,
        ));
    }
    let saved = format!("{classpath}\n");
    write_classpath(boot, &saved).map_err(|error| io_fault(&error))?;
    if let Ok(shared) = cx.state_dir().await {
        let _ = write_classpath(&shared, &saved);
    }
    Ok(classpath)
}

/// The JDK the person installed, by `JAVA_CMD`, `JAVA_HOME`, or `PATH`.
fn java_command() -> String {
    if let Some(named) = vis_lang::fs::var("JAVA_CMD")
        .ok()
        .filter(|value| !value.trim().is_empty())
    {
        return named;
    }
    let home = vis_lang::fs::var("JAVA_HOME")
        .ok()
        .filter(|value| !value.trim().is_empty());
    if let Some(home) = home {
        let java = Path::new(&home).join("bin").join("java");
        if vis_lang::fs::is_file(&java) {
            return java.to_string_lossy().into_owned();
        }
    }
    "java".into()
}

/// The launcher the preamble puts on `JAVA_CMD`. The project's own commands run
/// it, so the worker checks it before it reuses a kept JVM.
pub fn launcher(boot: &Path) -> PathBuf {
    boot.join("jail").join("bin").join("java")
}

/// Write the sandbox assets next to the boot directory and name the preamble.
fn write_assets(boot: &Path) -> Result<String> {
    let jail = boot.join("jail");
    let bin = jail.join("bin");
    vis_lang::fs::create_dir_all(&bin).map_err(|error| io_fault(&error))?;
    for (name, target) in [
        (TRUST, jail.join(TRUST)),
        (LAUNCHER, launcher(boot)),
        (PREAMBLE, jail.join(PREAMBLE)),
    ] {
        let content = asset(name)?;
        if vis_lang::fs::read_to_string(&target).ok().as_deref() != Some(content.as_str()) {
            vis_lang::fs::write(&target, &content).map_err(|error| io_fault(&error))?;
        }
        #[cfg(unix)]
        if name == LAUNCHER {
            use std::os::unix::fs::PermissionsExt;
            vis_lang::fs::set_permissions(&target, std::fs::Permissions::from_mode(0o700))
                .map_err(|error| io_fault(&error))?;
        }
    }
    Ok(jail.join(PREAMBLE).to_string_lossy().into_owned())
}

/// One file the worker ships with it.
fn asset(name: &str) -> Result<String> {
    let text = match name {
        READER => vis_lang::language_text!("assets/repl_reader.clj"),
        PREAMBLE => vis_lang::language_text!("assets/jvm-preamble.sh"),
        LAUNCHER => vis_lang::language_text!("assets/java-launcher"),
        TRUST => vis_lang::language_text!("assets/VisTrust.java"),
        other => {
            return Err(Error::Declaration(format!(
                "The worker ships no asset named {other}."
            )));
        }
    };
    Ok(text.to_owned())
}

/// The person's home directory.
pub fn home() -> PathBuf {
    vis_lang::fs::var_os("HOME")
        .or_else(|| vis_lang::fs::var_os("USERPROFILE"))
        .map(PathBuf::from)
        .unwrap_or_default()
}

fn io_fault(error: &io::Error) -> Error {
    Error::fault("clojure-boot", error.to_string(), None)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    #[test]
    fn a_cached_classpath_requires_all_its_entries() {
        let root = std::env::temp_dir().join(format!("vis-clj-cache-{}", std::process::id()));
        fs::create_dir_all(&root).expect("cache directory");
        let cache = classpath_file(&root);
        let jar = root.join("clojure.jar");
        write_classpath(&root, &format!("{}\n", jar.display())).expect("cache file");
        assert!(read_classpath(&cache).is_none());
        fs::write(&jar, "").expect("cached jar");
        assert_eq!(read_classpath(&cache).as_deref(), jar.to_str());
        fs::remove_dir_all(&root).expect("clean up");
    }

    /// Run the install script with only `PATH`. It gives the exit code and stderr.
    #[cfg(unix)]
    fn install(boot: &Path, environment: &Path, words: &[&str]) -> (Option<i32>, String) {
        let done = std::process::Command::new("/bin/sh")
            .arg(write_installer(boot).expect("script"))
            .arg(environment)
            .args(words)
            .env_clear()
            .env("PATH", "/usr/bin:/bin")
            .env("JAVA_CMD", "/bin/sh")
            .output()
            .expect("sh runs");
        let said = String::from_utf8_lossy(&done.stderr).trim().to_owned();
        (done.status.code(), said)
    }

    #[cfg(unix)]
    #[test]
    fn an_install_names_a_missing_program_and_marks_only_a_good_run() {
        let boot = std::env::temp_dir().join(format!("vis clj's-{}", std::process::id()));
        let made = boot.join("state").join("made");
        let missing = install(&boot, &made, &["no-such-lein", "deps"]);
        let said = "no-such-lein is not installed or not on PATH.";
        assert_eq!(missing, (Some(126), said.to_owned()));
        let script = "echo broken >&2; exit 7";
        let failed = install(&boot, &made, &["sh", "-c", script]);
        assert_eq!(failed, (Some(7), "broken".to_owned()));
        assert!(!made.exists());
        // The command gets the variables that a kept JVM gets.
        let script = r#"test "$TMPDIR" = "$1" && test -n "$VIS_LANG_CLOJURE_MAVEN_REPO""#;
        let tmp = boot.join("tmp");
        let words = ["sh", "-c", script, "sh", tmp.to_str().expect("text")];
        assert_eq!(install(&boot, &made, &words), (Some(0), String::new()));
        assert!(made.is_dir());
        fs::remove_dir_all(&boot).expect("clean up");
    }
}
