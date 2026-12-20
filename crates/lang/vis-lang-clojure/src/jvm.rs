//! The JVMs that hold the Clojure CLI library for one project and lane.
//!
//! Vis embeds the library. The worker resolves its dependencies once
//! and then keeps one JVM per project and lane: a managed nREPL is that JVM's
//! child, so
//! a REPL started by one call answers the next one. The JVM runs in the session
//! jail through the SDK shell service, which supervises it and owns its log.

use std::{
    collections::BTreeMap,
    fs, io,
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
static CACHE_WRITE: AtomicU64 = AtomicU64::new(0);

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
        fs::create_dir_all(boot.join(dir)).map_err(|error| io_fault(&error))?;
    }
    Ok(boot)
}

/// What to run for `root`, in the jail, with the assets and classpath written.
pub async fn launch(cx: &CallContext, boot: &Path, root: &Path) -> Result<Launch> {
    let env = environment(boot);
    if let Some(configured) = std::env::var("VIS_LANG_CLOJURE_COMMAND")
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

/// The warm-up path never calls the dependency resolver or a custom command.
pub async fn warm_launch(cx: &CallContext, boot: &Path, root: &Path) -> Result<Option<Launch>> {
    if std::env::var_os("VIS_LANG_CLOJURE_COMMAND").is_some() {
        return Ok(None);
    }
    let Some(classpath) = cached_classpath(cx, boot).await else {
        return Ok(None);
    };
    java_launch(boot, root, environment(boot), classpath).map(Some)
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
            fs::create_dir_all(parent).map_err(|error| io_fault(&error))?;
        }
        if fs::read_to_string(&path).ok().as_deref() != Some(content) {
            fs::write(path, content).map_err(|error| io_fault(&error))?;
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
            std::env::var(name)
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
    for store in std::fs::read_dir(boot).into_iter().flatten().flatten() {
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

/// The variables the JVM and the Clojure CLI need inside the jail.
fn environment(boot: &Path) -> BTreeMap<String, Option<String>> {
    let home = home();
    let configured = |name: &str| {
        std::env::var(name)
            .ok()
            .filter(|value| !value.trim().is_empty())
    };
    let at = |path: &str| home.join(path).to_string_lossy().into_owned();
    let repository = configured("MAVEN_LOCAL_REPO").unwrap_or_else(|| at(".m2/repository"));
    let gitlibs = configured("GITLIBS").unwrap_or_else(|| at(".gitlibs"));
    let clojure = configured("CLJ_CONFIG")
        .or_else(|| configured("XDG_CONFIG_HOME").map(|dir| format!("{dir}/clojure")))
        .unwrap_or_else(|| at(".clojure"));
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
    let saved = fs::read_to_string(cache).ok()?;
    let value = saved.trim();
    (!value.is_empty()
        && std::env::split_paths(value).all(|path| path.is_absolute() && path.exists()))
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
    let result =
        fs::write(&staged, value).and_then(|_| fs::rename(&staged, classpath_file(directory)));
    if result.is_err() {
        let _ = fs::remove_file(staged);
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
    if let Some(named) = std::env::var("JAVA_CMD")
        .ok()
        .filter(|value| !value.trim().is_empty())
    {
        return named;
    }
    let home = std::env::var("JAVA_HOME")
        .ok()
        .filter(|value| !value.trim().is_empty());
    if let Some(home) = home {
        let java = Path::new(&home).join("bin").join("java");
        if java.is_file() {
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
    fs::create_dir_all(&bin).map_err(|error| io_fault(&error))?;
    for (name, target) in [
        (TRUST, jail.join(TRUST)),
        (LAUNCHER, launcher(boot)),
        (PREAMBLE, jail.join(PREAMBLE)),
    ] {
        let content = asset(name)?;
        if fs::read_to_string(&target).ok().as_deref() != Some(content.as_str()) {
            fs::write(&target, &content).map_err(|error| io_fault(&error))?;
        }
        #[cfg(unix)]
        if name == LAUNCHER {
            use std::os::unix::fs::PermissionsExt;
            fs::set_permissions(&target, fs::Permissions::from_mode(0o700))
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
fn home() -> PathBuf {
    std::env::var_os("HOME")
        .or_else(|| std::env::var_os("USERPROFILE"))
        .map(PathBuf::from)
        .unwrap_or_default()
}

fn io_fault(error: &io::Error) -> Error {
    Error::fault("clojure-boot", error.to_string(), None)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn warmup_can_reuse_only_an_existing_classpath() {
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

    #[test]
    fn the_environment_names_the_caches_and_the_scratch() {
        let boot = Path::new("/tmp/boot");
        let under = |name: &str| Some(boot.join(name).to_string_lossy().into_owned());
        let env = environment(boot);
        assert_eq!(env["CLJ_CACHE"], under("cpcache"));
        assert_eq!(env["VIS_SESSION_TMPDIR"], under("tmp"));
        assert_eq!(
            env["VIS_LANG_CLOJURE_IDLE_MINUTES"],
            Some(IDLE_MINUTES.to_string())
        );
        assert!(env["VIS_LANG_CLOJURE_MAVEN_REPO"].is_some());
    }

    #[test]
    fn the_windows_flags_name_the_scratch_and_the_home() {
        let flags = java_flags(Path::new("/boot"));
        assert!(
            flags
                .iter()
                .any(|flag| flag.starts_with("-Djava.io.tmpdir="))
        );
        assert!(flags.iter().any(|flag| flag.starts_with("-Duser.home=")));
    }

    #[test]
    fn every_shipped_asset_is_embedded() {
        for (name, source) in sources() {
            assert!(!source.trim().is_empty(), "{name}");
        }
        for name in [READER, PREAMBLE, LAUNCHER, TRUST] {
            assert!(!asset(name).unwrap().trim().is_empty(), "{name}");
        }
        assert!(asset("missing.sh").is_err());
    }

    #[test]
    fn the_reader_checks_delimiters_with_the_released_library() {
        let reader = asset(READER).unwrap();
        assert!(reader.contains("com.blockether.parinferish"));
        assert!(reader.contains("repl-check"));
    }

    #[test]
    fn a_kept_jvm_is_checked_against_the_launcher_of_its_boot() {
        // The project's own commands run this file. A boot directory that a turn
        // scratch took away leaves a JVM that can start neither a REPL nor its
        // tests, so the worker names the file it checks before reuse.
        assert!(launcher(Path::new("/scratch/vis-lang-clojure")).ends_with("jail/bin/java"));
    }
}
