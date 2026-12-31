use std::{
    collections::BTreeSet,
    env, fs,
    io::Read,
    path::{Path, PathBuf},
    process::{Output, Stdio},
    sync::{Mutex, PoisonError},
    time::Duration,
};
use vis_contract::env::Var;

use tokio::{
    io::{AsyncRead, AsyncReadExt, AsyncWriteExt},
    process::Command,
    runtime::Runtime,
};
use vis_codec::etag::sha256;

use super::{NULL, checked};

mod config;

/// Largest repository configuration that Vis reads.
const MAX_CONFIG: u64 = 1024 * 1024;
/// Digests of configurations that passed `config::check`. The result depends only
/// on the bytes, so an unchanged file needs no `git config` process.
static CHECKED: Mutex<BTreeSet<[u8; 32]>> = Mutex::new(BTreeSet::new());
const MAX_CHECKED: usize = 256;

pub(super) struct Repository {
    top: PathBuf,
    directory: PathBuf,
    common: PathBuf,
    config: Vec<Vec<u8>>,
}

#[derive(Clone, Copy)]
pub(super) struct Git<'a>(&'a Path, &'a Repository, &'a Runtime);

impl Repository {
    pub(super) fn find(root: &Path) -> Result<Option<Self>, String> {
        for top in root.ancestors() {
            let dot = top.join(".git");
            let metadata = match fs::symlink_metadata(&dot) {
                Ok(metadata) => metadata,
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => continue,
                Err(error) => return Err(error.to_string()),
            };
            let (directory, common) = if metadata.is_dir() {
                (dot.clone(), dot)
            } else if metadata.is_file() {
                linked(&dot)?
            } else {
                return Err("Cannot use linked Git metadata at this path".into());
            };
            let repo = Self {
                top: top.into(),
                directory,
                common,
                config: Vec::new(),
            };
            repo.check_layout()?;
            return Ok(Some(repo));
        }
        Ok(None)
    }

    fn check_layout(&self) -> Result<(), String> {
        // These files can redirect Git to a different repository or object store.
        for path in [
            self.common.join("commondir"),
            self.common.join("objects/info/alternates"),
            self.common.join("objects/info/http-alternates"),
        ] {
            if !matches!(fs::symlink_metadata(path), Err(error) if error.kind() == std::io::ErrorKind::NotFound)
            {
                return Err("Cannot use redirected Git object storage".into());
            }
        }
        for path in [
            self.common.join("config"),
            self.directory.join("config.worktree"),
            self.directory.join("HEAD"),
            self.directory.join("index"),
            self.common.join("packed-refs"),
            self.common.join("shallow"),
            self.directory.join("ORIG_HEAD"),
            self.directory.join("FETCH_HEAD"),
            self.common.join("info/attributes"),
            self.common.join("info/grafts"),
            self.common.join("info/exclude"),
        ] {
            regular_if_present(&path)?;
        }
        plain_tree(&self.common.join("objects"), true)?;
        for path in [
            self.common.join("refs"),
            self.common.join("logs"),
            self.common.join("info"),
            self.directory.join("logs"),
            self.directory.join("refs"),
        ] {
            plain_tree(&path, false)?;
        }
        Ok(())
    }

    pub(super) fn prepare(&mut self, root: &Path, runtime: &Runtime) -> Result<(), String> {
        self.config = Git(root, self, runtime).audit()?;
        Ok(())
    }

    pub(super) fn git<'a>(&'a self, root: &'a Path, runtime: &'a Runtime) -> Git<'a> {
        Git(root, self, runtime)
    }
}

impl<'a> Git<'a> {
    fn command(self) -> Result<Command, String> {
        vis_gateway_core::host_helpers::require().map_err(|error| error.to_string())?;
        let path = Var::Path.os().unwrap_or_default();
        let paths = env::split_paths(&path).filter(|dir| {
            dir.is_absolute()
                && dir
                    .canonicalize()
                    .is_ok_and(|dir| !dir.starts_with(&self.1.top))
        });
        let mut cmd = Command::new("git");
        cmd.env_clear().env(
            Var::Path,
            env::join_paths(paths).map_err(|error| error.to_string())?,
        );
        for key in [Var::Home, Var::UserProfile, Var::SystemRoot] {
            if let Some(value) = key.os() {
                cmd.env(key, value);
            }
        }
        cmd.env(Var::LcAll, "C")
            .env(Var::GitConfigNoSystem, "1")
            .env(Var::GitDir, NULL)
            .env(Var::GitConfigGlobal, NULL)
            .env(Var::GitAttrNoSystem, "1")
            .env(Var::GitTerminalPrompt, "0")
            .env(Var::GitOptionalLocks, "0")
            .env(Var::GitNoReplaceObjects, "1")
            .env(Var::GitAllowProtocol, "")
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .kill_on_drop(true);
        Ok(cmd)
    }

    /// Read and check the repository configuration. Return its exact bytes.
    fn audit(self) -> Result<Vec<Vec<u8>>, String> {
        let mut configs = Vec::new();
        for path in [
            self.1.common.join("config"),
            self.1.directory.join("config.worktree"),
        ] {
            if !regular_if_present(&path)? {
                configs.push(Vec::new());
                continue;
            }
            let mut contents = Vec::new();
            fs::File::open(&path)
                .and_then(|file| file.take(MAX_CONFIG + 1).read_to_end(&mut contents))
                .map_err(|error| error.to_string())?;
            if u64::try_from(contents.len()).map_or(true, |length| length > MAX_CONFIG) {
                return Err("Git configuration exceeds 1 MiB".into());
            }
            self.check(&contents)?;
            configs.push(contents);
        }
        Ok(configs)
    }

    fn check(self, contents: &[u8]) -> Result<(), String> {
        let digest = sha256(contents);
        let known = || CHECKED.lock().unwrap_or_else(PoisonError::into_inner);
        if known().contains(&digest) {
            return Ok(());
        }
        // Git parses the bytes that Vis read, not the file. No repository discovery or
        // include processing may run before these settings are checked.
        let mut cmd = self.command()?;
        cmd.current_dir(&self.1.common)
            .args(["config", "--no-includes", "--null", "--list", "--file", "-"])
            .stdin(Stdio::piped());
        let settings = checked(
            self.output(cmd, contents)?,
            "Could not read Git configuration",
        )?;
        config::check(&settings)?;
        let mut known = known();
        if known.len() == MAX_CHECKED {
            known.clear();
        }
        known.insert(digest);
        Ok(())
    }

    pub(super) fn top(self) -> &'a Path {
        &self.1.top
    }

    pub(super) fn run(self, args: &[&str]) -> Result<Output, String> {
        if self.audit()? != self.1.config {
            return Err("Git configuration changed.".into());
        }
        let mut cmd = self.command()?;
        cmd.current_dir(self.0)
            .env(Var::GitDir, &self.1.directory)
            .env(Var::GitCommonDir, &self.1.common)
            .env(Var::GitWorkTree, &self.1.top)
            .args(["--no-pager", "--literal-pathspecs"]);
        for setting in [
            format!("core.hooksPath={NULL}"),
            format!("core.attributesFile={NULL}"),
            "core.fsmonitor=false".into(),
            "core.untrackedCache=false".into(),
            "core.protectHFS=true".into(),
            "core.protectNTFS=true".into(),
            "maintenance.auto=false".into(),
            "gc.auto=0".into(),
            "credential.helper=".into(),
            "http.followRedirects=false".into(),
            "submodule.recurse=false".into(),
            "rerere.enabled=false".into(),
            "commit.gpgSign=false".into(),
            "push.gpgSign=false".into(),
        ] {
            cmd.args(["-c", &setting]);
        }
        cmd.args(args);
        self.output(cmd, &[])
    }

    fn output(self, cmd: Command, input: &[u8]) -> Result<Output, String> {
        self.2.block_on(async {
            tokio::time::timeout(Duration::from_secs(60), child_output(cmd, input))
                .await
                .map_err(|_| "Git operation timed out".to_owned())?
        })
    }
}

async fn child_output(mut cmd: Command, input: &[u8]) -> Result<Output, String> {
    let mut child = cmd
        .spawn()
        .map_err(|error| format!("Could not start Git: {error}"))?;
    let out = child.stdout.take().ok_or("Missing Git stdout")?;
    let err = child.stderr.take().ok_or("Missing Git stderr")?;
    let stdin = child.stdin.take();
    let write = async {
        match stdin {
            Some(mut pipe) => pipe
                .write_all(input)
                .await
                .map_err(|error| error.to_string()),
            None => Ok(()),
        }
    };
    let wait = async { child.wait().await.map_err(|error| error.to_string()) };
    let (stdout, stderr, (), status) = tokio::try_join!(bounded(out), bounded(err), write, wait)?;
    Ok(Output {
        status,
        stdout,
        stderr,
    })
}

async fn bounded(reader: impl AsyncRead + Unpin) -> Result<Vec<u8>, String> {
    const LIMIT: u64 = 8 * 1024 * 1024;
    let mut bytes = Vec::new();
    reader
        .take(LIMIT + 1)
        .read_to_end(&mut bytes)
        .await
        .map_err(|error| error.to_string())?;
    if u64::try_from(bytes.len()).map_or(true, |length| length > LIMIT) {
        return Err("Git output exceeds 8 MiB".into());
    }
    Ok(bytes)
}

fn regular_if_present(path: &Path) -> Result<bool, String> {
    match fs::symlink_metadata(path) {
        Ok(meta) if meta.is_file() && !multiple_links(&meta) => Ok(true),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(false),
        _ => Err("Cannot use non-regular Git metadata".into()),
    }
}

fn plain_tree(path: &Path, allow_hardlinks: bool) -> Result<(), String> {
    let mut pending = vec![path.to_owned()];
    while let Some(path) = pending.pop() {
        let metadata = match fs::symlink_metadata(&path) {
            Ok(metadata) => metadata,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => continue,
            Err(error) => return Err(error.to_string()),
        };
        if metadata.is_file() && (allow_hardlinks || !multiple_links(&metadata)) {
            continue;
        }
        if !metadata.is_dir() {
            return Err("Cannot use non-regular Git metadata".into());
        }
        for entry in path.read_dir().map_err(|error| error.to_string())? {
            pending.push(entry.map_err(|error| error.to_string())?.path());
        }
    }
    Ok(())
}

fn multiple_links(metadata: &fs::Metadata) -> bool {
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        metadata.nlink() > 1
    }
    #[cfg(not(unix))]
    {
        let _ = metadata;
        false
    }
}

fn linked(dot: &Path) -> Result<(PathBuf, PathBuf), String> {
    let invalid = "Cannot verify linked worktree metadata";
    let file = pointer(dot)?;
    let path = file.strip_prefix("gitdir: ").ok_or(invalid)?;
    let directory = dot
        .parent()
        .ok_or(invalid)?
        .join(path)
        .canonicalize()
        .map_err(|_| invalid)?;
    let worktrees = directory.parent().ok_or(invalid)?;
    let common = worktrees.parent().ok_or(invalid)?;
    let common_ptr = pointer(&directory.join("commondir"))?;
    let back_ptr = pointer(&directory.join("gitdir"))?;
    if worktrees.file_name().and_then(|part| part.to_str()) != Some("worktrees")
        || common.file_name().and_then(|part| part.to_str()) != Some(".git")
        || common_ptr != "../.."
        || directory.join(back_ptr) != dot
    {
        return Err(invalid.into());
    }
    Ok((directory.clone(), common.into()))
}

fn pointer(path: &Path) -> Result<String, String> {
    if !regular_if_present(path)? {
        return Err("Missing Git worktree metadata".into());
    }
    let meta = fs::metadata(path).map_err(|error| error.to_string())?;
    if meta.len() > 4096 {
        return Err("Git worktree metadata is too large".into());
    }
    let mut value = fs::read_to_string(path).map_err(|error| error.to_string())?;
    if value.ends_with('\n') {
        value.pop();
    }
    if value.contains(['\r', '\n', '\0']) {
        return Err("Invalid Git worktree metadata".into());
    }
    Ok(value)
}
