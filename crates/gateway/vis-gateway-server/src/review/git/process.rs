use std::{
    env, fs,
    path::{Path, PathBuf},
    process::{Output, Stdio},
    time::Duration,
};

use tokio::{
    io::{AsyncRead, AsyncReadExt, AsyncWriteExt},
    process::Command,
    runtime::Runtime,
};
use vis_codec::etag::sha256_hex;

use super::{BASE_REFS, NULL, checked};

mod config;
pub(super) use config::{remote_name, remote_url};

pub(super) struct Repository {
    top: PathBuf,
    directory: PathBuf,
    common: PathBuf,
    config: String,
}

#[derive(Clone, Copy)]
pub(super) struct Git<'a>(pub(super) &'a Path, &'a Repository, &'a Runtime);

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
                return Err("Review cannot use linked Git metadata at this path".into());
            };
            let repo = Self {
                top: top.into(),
                directory,
                common,
                config: String::new(),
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
                return Err("Review cannot use redirected Git object storage".into());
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
        self.config = Git(root, self, runtime).audit(false)?;
        Ok(())
    }

    pub(super) fn git<'a>(&'a self, root: &'a Path, runtime: &'a Runtime) -> Git<'a> {
        Git(root, self, runtime)
    }
}

impl<'a> Git<'a> {
    fn command(self) -> Result<Command, String> {
        let path = env::var_os("PATH").unwrap_or_default();
        let paths = env::split_paths(&path).filter(|dir| {
            dir.is_absolute()
                && dir
                    .canonicalize()
                    .is_ok_and(|dir| !dir.starts_with(&self.1.top))
        });
        let mut cmd = Command::new("git");
        cmd.env_clear().env(
            "PATH",
            env::join_paths(paths).map_err(|error| error.to_string())?,
        );
        for key in ["HOME", "USERPROFILE", "SYSTEMROOT", "SSH_AUTH_SOCK"] {
            if let Some(value) = env::var_os(key) {
                cmd.env(key, value);
            }
        }
        cmd.env("LC_ALL", "C")
            .env("GIT_CONFIG_NOSYSTEM", "1")
            .env("GIT_DIR", NULL)
            .env("GIT_CONFIG_GLOBAL", NULL)
            .env("GIT_ATTR_NOSYSTEM", "1")
            .env("GIT_TERMINAL_PROMPT", "0")
            .env("GIT_OPTIONAL_LOCKS", "0")
            .env("GIT_NO_REPLACE_OBJECTS", "1")
            .env("GIT_ALLOW_PROTOCOL", "https:ssh")
            .env("GIT_SSH_COMMAND", "ssh -F /dev/null -oBatchMode=yes")
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .kill_on_drop(true);
        Ok(cmd)
    }

    fn audit(self, rebases: bool) -> Result<String, String> {
        let mut configs = Vec::new();
        for path in [
            self.1.common.join("config"),
            self.1.directory.join("config.worktree"),
        ] {
            if !regular_if_present(&path)? {
                configs.push(Vec::new());
                continue;
            }
            // --file --no-includes reads only the named file. No repository discovery or
            // include processing may run before these settings are checked.
            let mut cmd = self.command()?;
            cmd.current_dir(&self.1.common)
                .args(["config", "--no-includes", "--null", "--list", "--file"])
                .arg(path);
            let contents = checked(self.output(cmd, None)?, "Could not read Git configuration")?;
            config::check(&contents, rebases)?;
            configs.push(contents);
        }
        let bytes = serde_json::to_vec(&configs).map_err(|error| error.to_string())?;
        Ok(sha256_hex(&bytes))
    }

    pub(super) fn config_revision(self) -> &'a str {
        &self.1.config
    }

    pub(super) fn top(self) -> &'a Path {
        &self.1.top
    }

    pub(super) fn directory(self) -> &'a Path {
        &self.1.directory
    }

    pub(super) fn run(self, args: &[&str]) -> Result<Output, String> {
        self.execute(args, None)
    }

    pub(super) fn with_paths(self, args: &[&str], paths: &[&str]) -> Result<Output, String> {
        let args = [args, &["--pathspec-from-file=-", "--pathspec-file-nul"]].concat();
        let mut input = Vec::new();
        for path in paths {
            input.extend_from_slice(path.as_bytes());
            input.push(0);
        }
        self.execute(&args, Some(input))
    }

    fn execute(self, args: &[&str], input: Option<Vec<u8>>) -> Result<Output, String> {
        if matches!(
            args.first().copied(),
            Some("add" | "commit" | "pull" | "push" | "branch")
        ) {
            self.1.check_layout()?;
        }
        if self.audit(args.first() == Some(&"pull"))? != self.1.config {
            return Err("Git configuration changed. Refresh Review before trying again.".into());
        }
        let mut cmd = self.command()?;
        cmd.current_dir(self.0)
            .env("GIT_DIR", &self.1.directory)
            .env("GIT_COMMON_DIR", &self.1.common)
            .env("GIT_WORK_TREE", &self.1.top)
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
        self.output_with_identity(cmd, args, input)
    }

    fn output_with_identity(
        self,
        mut cmd: Command,
        args: &[&str],
        input: Option<Vec<u8>>,
    ) -> Result<Output, String> {
        if matches!(args.first().copied(), Some("commit" | "pull")) {
            for key in ["user.name", "user.email"] {
                self.identity(&mut cmd, key)?;
            }
        }
        cmd.args(args);
        self.output(cmd, input)
    }

    fn identity(self, cmd: &mut Command, key: &str) -> Result<(), String> {
        // Import only the user's name and email from trusted global configuration.
        let mut global = self.command()?;
        global
            .current_dir(&self.1.common)
            .env_remove("GIT_CONFIG_GLOBAL")
            .args(["config", "--global", "--no-includes", "--get", key]);
        let output = self.output(global, None)?;
        if !output.status.success() {
            return Ok(());
        }
        let Ok(value) = String::from_utf8(output.stdout) else {
            return Ok(());
        };
        let mut local = self.command()?;
        local
            .current_dir(&self.1.common)
            .args(["config", "--no-includes", "--file"])
            .arg(self.1.common.join("config"))
            .args(["--get", key]);
        if !self.output(local, None)?.status.success() {
            cmd.args(["-c", &format!("{key}={}", value.trim_end_matches('\n'))]);
        }
        Ok(())
    }

    fn output(self, cmd: Command, input: Option<Vec<u8>>) -> Result<Output, String> {
        self.2.block_on(async {
            tokio::time::timeout(Duration::from_secs(60), child_output(cmd, input))
                .await
                .map_err(|_| "Git operation timed out".to_owned())?
        })
    }

    pub(super) fn read(self, args: &[&str]) -> Option<String> {
        let result = self.run(args).ok()?;
        if !result.status.success() {
            return None;
        }
        let mut value = String::from_utf8(result.stdout).ok()?;
        if value.ends_with('\n') {
            value.pop();
        }
        Some(value)
    }

    pub(super) fn base(self) -> Option<String> {
        BASE_REFS.iter().find_map(|reference| {
            self.read(&["rev-parse", "--verify", &format!("{reference}^{{commit}}")])
        })
    }
}

async fn child_output(mut cmd: Command, input: Option<Vec<u8>>) -> Result<Output, String> {
    if input.is_some() {
        cmd.stdin(Stdio::piped());
    }
    let mut child = cmd
        .spawn()
        .map_err(|error| format!("Could not start Git: {error}"))?;
    let out = child.stdout.take().ok_or("Missing Git stdout")?;
    let err = child.stderr.take().ok_or("Missing Git stderr")?;
    let stdin = child.stdin.take();
    let wait = async { child.wait().await.map_err(|error| error.to_string()) };
    let (stdout, stderr, (), status) =
        tokio::try_join!(bounded(out), bounded(err), send_input(stdin, input), wait)?;
    Ok(Output {
        status,
        stdout,
        stderr,
    })
}

async fn send_input(
    stdin: Option<tokio::process::ChildStdin>,
    input: Option<Vec<u8>>,
) -> Result<(), String> {
    let (Some(mut stdin), Some(input)) = (stdin, input) else {
        return Ok(());
    };
    if let Err(error) = stdin.write_all(&input).await
        && error.kind() != std::io::ErrorKind::BrokenPipe
    {
        return Err(error.to_string());
    }
    Ok(())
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
        _ => Err("Review cannot use non-regular Git metadata".into()),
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
            return Err("Review cannot use non-regular Git metadata".into());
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
    let invalid = "Review cannot verify linked worktree metadata";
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
