//! Fetch a direct GitHub source pinned to one commit.

use super::*;
use crate::server::Canonical;
use std::process::{Command, Stdio};
use vis_contract::env::Var;
use vis_tools::worker::host::exit;

const GITHUB: &str = "https://github.com/";
#[derive(Debug, PartialEq, Eq)]
pub(super) struct Repository {
    pub url: String,
    pub folder: String,
}

impl Repository {
    pub(super) fn slug(&self) -> &str {
        self.url.strip_prefix(GITHUB).unwrap_or(&self.url)
    }

    pub fn from_source(input: &str, subdirectory: Option<&str>) -> io::Result<Option<Self>> {
        let invalid =
            || bad("Use a GitHub owner/repository or https://github.com/owner/repository.");
        let (raw, explicit) = input
            .strip_prefix(GITHUB)
            .map_or((input, false), |rest| (rest, true));
        let raw = raw.trim_end_matches('/');
        let mut parts = raw.splitn(3, '/');
        let owner = parts.next().unwrap_or_default();
        let part = parts.next().unwrap_or_default();
        let suffix = parts.next().unwrap_or_default();
        let repo = part.strip_suffix(".git").unwrap_or(part);
        // Existing relative paths take priority over GitHub shorthand.
        if !explicit && Path::new(input).exists() {
            return Ok(None);
        }
        if owner.is_empty()
            || owner.len() > 39
            || !owner
                .as_bytes()
                .first()
                .is_some_and(u8::is_ascii_alphanumeric)
            || !owner
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'-')
            || part.len() > 100
            || matches!(repo, "" | "." | "..")
            || !repo
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'.' | b'_' | b'-'))
        {
            return if explicit { Err(invalid()) } else { Ok(None) };
        }
        let folder = self::folder(suffix)?;
        let selected = self::folder(subdirectory.unwrap_or_default())?;
        if !folder.is_empty() && !selected.is_empty() && folder != selected {
            return Err(bad(
                "Name the project folder once, in the source or with --subdirectory.",
            ));
        }
        Ok(Some(Self {
            url: format!(
                "{GITHUB}{}/{}",
                owner.to_ascii_lowercase(),
                repo.to_ascii_lowercase()
            ),
            folder: if selected.is_empty() {
                folder
            } else {
                selected
            }
            .into(),
        }))
    }

    pub(super) fn checkout(&self, revision: &str) -> io::Result<(Scratch, PathBuf)> {
        self.checkout_at(revision, &self.url, "https")
    }

    fn checkout_at(
        &self,
        revision: &str,
        url: &str,
        protocol: &str,
    ) -> io::Result<(Scratch, PathBuf)> {
        if !sha(revision) {
            return Err(bad("Use a full lowercase Git commit SHA."));
        }
        let temp = env::temp_dir().canonical()?;
        let id = crate::server::NativeRandom
            .uuid()
            .ok_or_else(|| bad("Cannot generate a checkout directory ID."))?;
        let path = temp.join(format!("vis-extension-git-{id}"));
        fs::DirBuilder::new().mode(0o700).create(&path)?;
        let scratch = Scratch(path);
        git(
            &scratch.0,
            &["init", "--quiet", "--template="],
            false,
            protocol,
        )?;
        git(
            &scratch.0,
            &[
                "fetch",
                "--quiet",
                "--depth=1",
                "--no-recurse-submodules",
                "--",
                url,
                revision,
            ],
            false,
            protocol,
        )?;
        if git(
            &scratch.0,
            &["rev-parse", "--verify", "FETCH_HEAD^{commit}"],
            true,
            protocol,
        )?
        .trim()
            != revision
        {
            return Err(bad(
                "The fetched commit does not match the requested GitHub commit.",
            ));
        }
        git(
            &scratch.0,
            &["checkout", "--quiet", "--detach", revision],
            false,
            protocol,
        )?;
        let root = if self.folder.is_empty() {
            scratch.0.clone()
        } else {
            confined(&scratch.0, &self.folder, &[".git"])?
        };
        real_dir(&root)?;
        Ok((scratch, root))
    }
}

pub(super) struct Pin<'a> {
    pub repository: Repository,
    pub revision: &'a str,
    pub active: Option<Receipt>,
}

/// A name may select an installed Git source. Its revision always comes from the caller.
pub(super) fn select<'a>(
    store: &Path,
    input: &str,
    folder: Option<&str>,
    pin: Option<&'a str>,
    change: Change,
) -> io::Result<Option<Pin<'a>>> {
    let source = Repository::from_source(input, folder)?;
    if source.is_none() && pin.is_none() {
        return Ok(None);
    }
    let revision = revision(pin)?;
    let (repository, active) = if change == Change::Update {
        let installed = active(store, input, source.as_ref(), folder.is_some())?
            .ok_or_else(|| bad("No active installation matches this plugin."))?;
        let url = installed
            .repository_url
            .as_deref()
            .ok_or_else(|| bad("Only GitHub plugins can be updated by revision."))?;
        let repository = Repository::from_source(url, installed.subdirectory.as_deref())?
            .ok_or_else(|| bad("The receipt names no GitHub repository."))?;
        if let Some(folder) = folder
            && self::folder(folder)? != repository.folder
        {
            return Err(bad("The project folder differs from the installed plugin."));
        }
        (repository, Some(installed))
    } else {
        (
            source.ok_or_else(|| bad("Use --revision only for a GitHub plugin."))?,
            None,
        )
    };
    Ok(Some(Pin {
        repository,
        revision,
        active,
    }))
}

fn active(
    store: &Path,
    source: &str,
    remote: Option<&Repository>,
    explicit_folder: bool,
) -> io::Result<Option<Receipt>> {
    let mut matched = None;
    for (name, version) in installed(store)? {
        let receipt = snapshot_data(&store.join(&name), &name, &version)?;
        let matches = if name_ok(source) {
            name == source
        } else {
            remote.is_some_and(|remote| {
                receipt.repository_url.as_ref() == Some(&remote.url)
                    && (receipt.subdirectory.as_ref() == Some(&remote.folder)
                        || (!explicit_folder && remote.folder.is_empty()))
            })
        };
        if matches && matched.replace(receipt).is_some() {
            return Err(bad(
                "Several packages match. Give the installed name or project folder.",
            ));
        }
    }
    Ok(matched)
}

pub(super) fn revision(input: Option<&str>) -> io::Result<&str> {
    input.filter(|value| sha(value)).ok_or_else(|| {
        bad("Pin a GitHub plugin with --revision followed by a full lowercase commit SHA.")
    })
}

fn folder(input: &str) -> io::Result<&str> {
    if matches!(input, "" | ".") {
        return Ok("");
    }
    if input.len() > 1024
        || input.split('/').any(|p| {
            p.is_empty()
                || matches!(p, "." | "..")
                || p.eq_ignore_ascii_case(".git")
                || p.contains(['\\', ':', '?', '#', '%'])
                || p.chars().any(char::is_control)
        })
    {
        return Err(bad("Use a portable project folder inside the repository."));
    }
    Ok(input)
}

fn sha(input: &str) -> bool {
    input.len() == 40
        && input
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

fn git(root: &Path, args: &[&str], capture: bool, protocol: &str) -> io::Result<String> {
    use std::io::Read;
    vis_gateway_core::host_helpers::require()?;
    let fail = || {
        bad("Could not fetch the GitHub commit. Check Git, the repository URL, and the connection.")
    };
    let mut command = Command::new("git");
    command.env_clear().env(Var::Home, root).env(
        Var::Path,
        Var::Path.os().unwrap_or_else(|| "/usr/bin:/bin".into()),
    );
    for key in [
        Var::HttpsProxy,
        Var::LowerHttpsProxy,
        Var::NoProxy,
        Var::LowerNoProxy,
        Var::SslCertFile,
        Var::SslCertDir,
    ] {
        if let Some(value) = key.os() {
            command.env(key, value);
        }
    }
    let mut child = command
        .env(Var::GitConfigNoSystem, "1")
        .env(Var::GitConfigGlobal, "/dev/null")
        .env(Var::GitAllowProtocol, protocol)
        .env(Var::GitTerminalPrompt, "0")
        .env(Var::GitLfsSkipSmudge, "1")
        .args([
            "-c",
            "core.hooksPath=/dev/null",
            "-c",
            "credential.helper=",
            "-c",
            "credential.interactive=never",
            "-c",
            "core.protectHFS=true",
            "-c",
            "core.protectNTFS=true",
            "-c",
            "http.followRedirects=false",
        ])
        .args(args)
        .current_dir(root)
        .stdin(Stdio::null())
        .stderr(Stdio::null())
        .stdout(if capture {
            Stdio::piped()
        } else {
            Stdio::null()
        })
        .spawn()
        .map_err(|_| fail())?;
    let status = exit::reap(&mut child, Duration::from_secs(120));
    if !matches!(status, Ok(Some(status)) if status.success()) {
        let _ = child.kill();
        let _ = child.wait();
        return Err(fail());
    }
    let mut out = String::new();
    if let Some(stdout) = child.stdout {
        stdout
            .take(128)
            .read_to_string(&mut out)
            .map_err(|_| fail())?;
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn remote_sources_accept_only_fixed_hosts_and_confined_folders() {
        let parsed = Repository::from_source("https://github.com/Owner/Tool.git/sub/tool", None)
            .unwrap()
            .unwrap();
        assert_eq!(parsed.url, "https://github.com/owner/tool");
        assert_eq!(parsed.folder, "sub/tool");
        assert!(
            Repository::from_source("./mine/tool", None)
                .unwrap()
                .is_none()
        );
        for input in [
            "https://github.com/owner/tool/../outside",
            "https://github.com/owner/tool/%2f",
            "https://github.com/owner/tool?bad=yes",
            "https://github.com/owner/tool/.git",
        ] {
            assert!(Repository::from_source(input, None).is_err(), "{input}");
        }
        assert!(
            Repository::from_source("owner/tool", Some("folder"))
                .unwrap()
                .is_some()
        );
    }

    #[test]
    fn a_github_source_can_select_a_project_folder() {
        let parsed = Repository::from_source("Blockether/spel/extensions/vis-spel", None)
            .unwrap()
            .unwrap();
        assert_eq!(parsed.url, "https://github.com/blockether/spel");
        assert_eq!(parsed.folder, "extensions/vis-spel");
        assert!(
            Repository::from_source("Blockether/spel/extensions/vis-spel", Some("other")).is_err()
        );
        // The test runs in the crate folder, so this relative path exists.
        let local = format!("vis-git-{}", std::process::id());
        let nested = format!("{local}/tool/sub");
        fs::create_dir_all(&nested).unwrap();
        let found = Repository::from_source(&nested, None);
        fs::remove_dir_all(&local).unwrap();
        assert!(found.unwrap().is_none());
    }

    #[test]
    fn only_a_pinned_revision_can_be_installed() {
        for input in [None, Some("main"), Some("1.0.0"), Some("deadbeef")] {
            assert!(
                revision(input)
                    .unwrap_err()
                    .to_string()
                    .contains("--revision")
            );
        }
        let pin = "a".repeat(40);
        assert_eq!(revision(Some(&pin)).unwrap(), pin);
    }

    #[cfg(unix)]
    #[test]
    fn checkout_fetches_the_pinned_commit_instead_of_the_branch_tip() {
        let (_, path) = crate::host::runtime::scratch::create("vis-git-source-").unwrap();
        let source = Scratch(path);
        git(
            &source.0,
            &["init", "--quiet", "--template="],
            false,
            "file",
        )
        .unwrap();
        fs::create_dir(source.0.join("plugin")).unwrap();
        let commit = |contents: &str| {
            fs::write(source.0.join("plugin/file"), contents).unwrap();
            git(&source.0, &["add", "plugin/file"], false, "file").unwrap();
            git(
                &source.0,
                &[
                    "-c",
                    "user.name=Fixture",
                    "-c",
                    "user.email=fixture@example.invalid",
                    "commit",
                    "-qm",
                    "fixture",
                ],
                false,
                "file",
            )
            .unwrap();
        };
        commit("pinned");
        let revision = git(&source.0, &["rev-parse", "HEAD"], true, "file").unwrap();
        commit("later");
        let repository = Repository::from_source("owner/tool/plugin", None)
            .unwrap()
            .unwrap();
        let (_checkout, root) = repository
            .checkout_at(revision.trim(), source.0.to_str().unwrap(), "file")
            .unwrap();
        assert_eq!(fs::read_to_string(root.join("file")).unwrap(), "pinned");
    }

    #[cfg(unix)]
    #[test]
    fn a_git_update_requires_the_installed_source_and_a_new_explicit_pin() {
        let (_, path) = crate::host::runtime::scratch::create("vis-git-update-").unwrap();
        let store = Scratch(path);
        let input = "https://github.com/owner/tool";
        let pin = "b".repeat(40);
        let update = |source, folder| select(&store.0, source, folder, Some(&pin), Change::Update);
        assert!(update(input, None).is_err());
        let installed = store.0.join("tool");
        let snapshot = installed.join("1.0.0");
        fs::create_dir_all(&snapshot).unwrap();
        let receipt = Receipt {
            name: "tool".into(),
            version: "1.0.0".into(),
            revision: Some("a".repeat(40)),
            repository_url: Some(input.into()),
            subdirectory: Some("plugins/tool".into()),
            ..Receipt::default()
        };
        write(&snapshot.join("receipt.json"), &receipt).unwrap();
        symlink("1.0.0", installed.join("current")).unwrap();
        assert!(select(&store.0, input, None, None, Change::Update).is_err());
        assert!(update(input, Some("other")).is_err());
        assert!(update("tool", Some("other")).is_err());
        for source in ["tool", input, "owner/tool/plugins/tool"] {
            let change = update(source, None).unwrap().unwrap();
            assert_eq!(change.active.as_ref(), Some(&receipt));
            assert_eq!(change.repository.url, input);
            assert_eq!(change.repository.folder, "plugins/tool");
            assert_eq!(change.revision, pin);
        }
    }
}
