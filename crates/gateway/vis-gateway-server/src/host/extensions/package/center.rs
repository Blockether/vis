//! Resolve approved releases and copy only the reviewed Git commit.

use super::*;
use crate::server::Canonical;
use serde::Deserialize;
use std::process::{Command, Stdio};
use vis_contract::open::or_default;
use vis_llm_providers::ports::HttpPort;

/// One approved release of Extension Center.
#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(super) struct Release {
    pub name: String,
    pub version: String,
    pub revision: String,
    pub repository_url: String,
    pub subdirectory: Option<String>,
    pub prerelease: bool,
    /// Only a native package needs it.
    #[serde(default, deserialize_with = "or_default")]
    pub release_tag: Option<String>,
}

const GITHUB: &str = "https://github.com/";
const LISTING: &str = "https://vis.blockether.com/extensions/";
const CENTER: &str = "https://vis.blockether.com/api/extensions/";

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
        let invalid = || bad("Use a GitHub owner/repository or Extension Center listing.");
        let (raw, explicit) = input
            .strip_prefix(GITHUB)
            .or_else(|| input.strip_prefix(LISTING))
            .map_or((input, false), |rest| (rest, true));
        let raw = raw.trim_end_matches('/');
        let mut parts = raw.splitn(3, '/');
        let owner = parts.next().unwrap_or_default();
        let part = parts.next().unwrap_or_default();
        let suffix = parts.next().unwrap_or_default();
        let repo = part.strip_suffix(".git").unwrap_or(part);
        // A catalog ID `owner/repository/folder` is a GitHub source. A
        // relative path that exists on this computer stays a local source.
        if !explicit && !suffix.is_empty() && Path::new(input).exists() {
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

    pub(super) async fn releases(&self, http: &dyn HttpPort) -> io::Result<Vec<Release>> {
        let id = vis_codec::etag::sha256_hex(format!("{}\n{}", self.url, self.folder).as_bytes());
        let fetch = super::remote::Download {
            accept: "application/json",
            limit: 4 * 1024 * 1024,
            unavailable: "Could not reach Extension Center.",
            not_found: "Extension Center has no approved release for this project.",
            too_large: "Extension Center response exceeds 4 MiB.",
        };
        let bytes = fetch
            .read(http, format!("{CENTER}{}", id.get(..24).unwrap_or(&id)))
            .await?;
        self.validated(&bytes)
    }

    fn validated(&self, bytes: &[u8]) -> io::Result<Vec<Release>> {
        #[derive(Deserialize)]
        struct Answer {
            releases: Vec<Release>,
        }
        let invalid = || bad("Extension Center returned invalid release data.");
        let Answer { releases } = serde_json::from_slice(bytes).map_err(|_| invalid())?;
        let mut versions = std::collections::BTreeSet::new();
        if !releases.iter().all(|row| {
            row.repository_url.to_lowercase() == self.url
                && row.subdirectory.as_deref().unwrap_or_default() == self.folder
                && sha(&row.revision)
                && version_ok(&row.version)
                && versions.insert(&row.version)
                && name_ok(&row.name)
        }) {
            return Err(invalid());
        }
        Ok(releases)
    }

    pub(super) async fn review(
        &self,
        http: &dyn HttpPort,
        version: Option<&str>,
    ) -> io::Result<Release> {
        select(self.releases(http).await?, version)
    }

    pub(super) fn checkout(&self, revision: &str) -> io::Result<(Scratch, PathBuf)> {
        self.checkout_at(revision, &self.url, "https")
    }

    pub(super) fn checkout_at(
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
                "The fetched commit does not match the reviewed GitHub commit.",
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

pub(super) fn active(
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

fn key(version: &str) -> (u32, u32, u32, u8, u32) {
    let mut parts = version.split('.');
    let number = |value: &str| value.parse::<u32>().unwrap_or(0);
    let major = number(parts.next().unwrap_or_default());
    let minor = number(parts.next().unwrap_or_default());
    let patch = parts.next().unwrap_or_default();
    let (patch, stage) = patch.split_at(patch.bytes().take_while(u8::is_ascii_digit).count());
    let (rank, serial) = ["a", "b", "rc"]
        .iter()
        .enumerate()
        .find_map(|(i, prefix)| stage.strip_prefix(prefix).map(|s| (i as u8, number(s))))
        .unwrap_or((3, 0));
    (major, minor, number(patch), rank, serial)
}

fn select(releases: Vec<Release>, version: Option<&str>) -> io::Result<Release> {
    releases
        .into_iter()
        .find(|row| version.map_or(!row.prerelease, |version| row.version == version))
        .ok_or_else(|| {
            if version.is_some() {
                bad("The requested version is not approved in Extension Center.")
            } else {
                bad("No approved stable release. Select a prerelease with --version.")
            }
        })
}

pub(super) fn version_list(releases: &[Release], active: Option<&Receipt>) -> String {
    use std::fmt::Write as _;
    let mut out = String::new();
    let latest = releases
        .iter()
        .find(|row| !row.prerelease)
        .map(|row| row.version.as_str());
    if let Some(installed) = active.map(|row| &row.version) {
        let state = if latest.is_some_and(|latest| key(latest) > key(installed)) {
            "Update available."
        } else {
            "No newer stable release."
        };
        let _ = writeln!(out, "Installed: {installed}. {state}");
    }
    let _ = writeln!(out, "Latest approved stable: {}", latest.unwrap_or("none"));
    for row in releases {
        let tag = if row.prerelease { "  prerelease" } else { "" };
        let _ = writeln!(out, "{}  {}{tag}", row.version, row.revision);
    }
    out
}

pub(super) fn change_release(
    version: Option<&str>,
    active: &Receipt,
    releases: Vec<Release>,
) -> io::Result<Option<Release>> {
    let release = select(releases, version)?;
    let order = key(&release.version).cmp(&key(&active.version));
    // Only one version stays installed, so --version also selects an older one.
    if version.is_some() && order.is_lt() {
        return Ok(Some(release));
    }
    if order.is_eq() && active.revision.as_ref() != Some(&release.revision) {
        return Err(bad(
            "A published version cannot change its approved commit.",
        ));
    }
    Ok(order.is_gt().then_some(release))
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

pub(super) fn sha(input: &str) -> bool {
    input.len() == 40
        && input
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

fn git(root: &Path, args: &[&str], capture: bool, protocol: &str) -> io::Result<String> {
    use std::io::Read;
    let fail = || {
        bad("Could not fetch the GitHub commit. Check Git, the repository URL, and the connection.")
    };
    let mut command = Command::new("git");
    command.env_clear().env("HOME", root).env(
        "PATH",
        env::var_os("PATH").unwrap_or_else(|| "/usr/bin:/bin".into()),
    );
    for key in [
        "HTTPS_PROXY",
        "https_proxy",
        "NO_PROXY",
        "no_proxy",
        "SSL_CERT_FILE",
        "SSL_CERT_DIR",
    ] {
        if let Some(value) = env::var_os(key) {
            command.env(key, value);
        }
    }
    let mut child = command
        .env("GIT_CONFIG_NOSYSTEM", "1")
        .env("GIT_CONFIG_GLOBAL", "/dev/null")
        .env("GIT_ALLOW_PROTOCOL", protocol)
        .env("GIT_TERMINAL_PROMPT", "0")
        .env("GIT_LFS_SKIP_SMUDGE", "1")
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
    let deadline = Instant::now() + Duration::from_secs(120);
    loop {
        match child.try_wait() {
            Ok(Some(status)) if status.success() => break,
            Ok(None) if Instant::now() < deadline => std::thread::sleep(Duration::from_millis(25)),
            _ => {
                let _ = child.kill();
                let _ = child.wait();
                return Err(fail());
            }
        }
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
        let parsed = Repository::from_source(
            "https://vis.blockether.com/extensions/Owner/Tool.git/sub/tool",
            None,
        )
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
    fn a_catalog_id_with_a_folder_is_a_github_source() {
        let parsed = Repository::from_source("Blockether/spel/extensions/vis-spel", None)
            .unwrap()
            .unwrap();
        assert_eq!(parsed.url, "https://github.com/blockether/spel");
        assert_eq!(parsed.folder, "extensions/vis-spel");
        assert!(
            Repository::from_source("Blockether/spel/extensions/vis-spel", Some("other")).is_err()
        );
        // The test runs in the crate folder, so this relative path exists.
        let local = format!("vis-center-{}", std::process::id());
        let nested = format!("{local}/tool/sub");
        fs::create_dir_all(&nested).unwrap();
        let found = Repository::from_source(&nested, None);
        fs::remove_dir_all(&local).unwrap();
        assert!(found.unwrap().is_none());
    }

    #[test]
    fn update_selects_the_newest_or_the_named_approved_release() {
        let release = |version: &str, revision: &str, prerelease| Release {
            name: "tool".into(),
            version: version.into(),
            revision: revision.into(),
            repository_url: "https://github.com/owner/tool".into(),
            subdirectory: None,
            prerelease,
            release_tag: None,
        };
        let installed = |row: &Release| Receipt {
            version: row.version.clone(),
            revision: Some(row.revision.clone()),
            ..Receipt::default()
        };
        let one = release("1.0.0", "a", false);
        let pre = release("1.2.0rc1", "b", true);
        let two = release("1.10.0", "c", false);
        let (old, new) = (installed(&one), installed(&two));
        let releases = || vec![two.clone(), pre.clone(), one.clone()];
        assert_eq!(
            change_release(None, &old, releases()).unwrap(),
            Some(two.clone())
        );
        assert_eq!(change_release(None, &new, releases()).unwrap(), None);
        assert_eq!(
            change_release(Some("1.0.0"), &new, releases()).unwrap(),
            Some(one.clone())
        );
        assert_eq!(
            change_release(Some("1.2.0rc1"), &new, releases()).unwrap(),
            Some(pre.clone())
        );
        assert_eq!(
            change_release(Some("1.10.0"), &new, releases()).unwrap(),
            None
        );
        assert!(
            change_release(
                None,
                &installed(&release("1.10.0", "other", false)),
                releases()
            )
            .is_err()
        );
    }

    #[test]
    fn review_rejects_mixed_catalog_rows_before_selecting_a_release() {
        let repo = Repository::from_source("owner/tool", None)
            .unwrap()
            .unwrap();
        let row = json!({"name":"tool","version":"1.0.0","revision":"a".repeat(40),"repository_url":repo.url,"subdirectory":"","prerelease":false});
        let document = |rows| json!({"releases":rows}).to_string();
        assert_eq!(
            repo.validated(document(vec![row.clone()]).as_bytes())
                .unwrap(),
            [Release::deserialize(&row).unwrap()]
        );
        for (key, value) in [
            ("prerelease", json!("false")),
            ("revision", json!("main")),
            ("name", Value::Null),
            ("subdirectory", json!("other")),
        ] {
            let mut wrong = row.clone();
            wrong[key] = value;
            assert!(repo.validated(document(vec![wrong]).as_bytes()).is_err());
        }
        let mut cased = row.clone();
        cased["repository_url"] = json!("https://github.com/Owner/Tool");
        assert!(repo.validated(document(vec![cased]).as_bytes()).is_ok());
        assert!(
            repo.validated(document(vec![row.clone(), row.clone()]).as_bytes())
                .is_err()
        );
        let mut other = row.clone();
        other["version"] = json!("0.9.0");
        other["repository_url"] = json!("https://github.com/other/tool");
        assert!(
            repo.validated(document(vec![row, other]).as_bytes())
                .is_err()
        );
    }
}
