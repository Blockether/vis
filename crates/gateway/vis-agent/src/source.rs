//! Where releases come from: GitHub releases, or a local folder with the same
//! layout (`VIS_AGENT_RELEASES`), which tests and offline mirrors use.
//!
//! Folder layout: `<dir>/<tag>/<asset>`. `<dir>/latest` holds the latest release
//! tag, and `<dir>/installer/native-beta` the newest published beta tag.
use crate::{http::Http, paths::Env, track};
use serde::Deserialize;
use std::{
    fs, io,
    path::{Path, PathBuf},
};
use vis_contract::env::Var;

const DEFAULT_SLUG: &str = "Blockether/vis";
const DESKTOP_SLUG: &str = "Blockether/vis";
const TEXT_LIMIT: usize = 4 * 1024 * 1024;

#[derive(Debug)]
pub(crate) enum Source {
    GitHub { slug: String, http: Http },
    Folder(PathBuf),
}

fn slug_valid(slug: &str) -> bool {
    let mut parts = slug.split('/');
    let ok = |part: Option<&str>| {
        part.is_some_and(|part| {
            !part.is_empty()
                && part
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'.' | b'_' | b'-'))
        })
    };
    ok(parts.next()) && ok(parts.next()) && parts.next().is_none()
}

impl Source {
    /// The gateway releases: `VIS_AGENT_RELEASES`, else GitHub `VIS_REPO_SLUG`.
    pub(crate) fn new(env: &Env) -> io::Result<Self> {
        Self::from_env(env, Var::AgentReleases, Var::AgentRepoSlug, DEFAULT_SLUG)
    }

    /// The Vis releases with the desktop app: `VIS_DESKTOP_RELEASES`, else GitHub
    /// `VIS_DESKTOP_REPO_SLUG`.
    pub(crate) fn desktop(env: &Env) -> io::Result<Self> {
        Self::from_env(
            env,
            Var::DesktopReleases,
            Var::DesktopRepoSlug,
            DESKTOP_SLUG,
        )
    }

    fn from_env(env: &Env, folder: Var, repo: Var, default: &str) -> io::Result<Self> {
        if let Some(dir) = env.get(folder) {
            return Ok(Self::Folder(PathBuf::from(dir)));
        }
        let slug = env.text(repo).unwrap_or_else(|| default.to_owned());
        if !slug_valid(&slug) {
            return Err(io::Error::other(format!(
                "{} is not OWNER/REPO: {slug}",
                repo.name()
            )));
        }
        let token = env
            .text(Var::GhToken)
            .or_else(|| env.text(Var::GithubToken));
        Ok(Self::GitHub {
            slug,
            http: Http::new(token)?,
        })
    }

    pub(crate) fn describe(&self) -> String {
        match self {
            Self::GitHub { slug, .. } => format!("https://github.com/{slug}/releases"),
            Self::Folder(dir) => dir.display().to_string(),
        }
    }

    fn asset_url(slug: &str, tag: &str, asset: &str) -> String {
        format!("https://github.com/{slug}/releases/download/{tag}/{asset}")
    }

    /// The tag of the latest stable release. It comes from the redirect of
    /// `releases/latest`, not from the REST API and its hourly limit.
    pub(crate) fn latest(&self) -> io::Result<String> {
        let tag = match self {
            Self::Folder(dir) => read_tag(&dir.join("latest"))?,
            Self::GitHub { slug, http } => {
                let url = format!("https://github.com/{slug}/releases/latest");
                let answer = http.get(&url, TEXT_LIMIT)?;
                answer
                    .location
                    .as_deref()
                    .and_then(|location| location.rsplit_once("/releases/tag/"))
                    .map(|(_, tag)| tag.to_owned())
                    .ok_or_else(|| {
                        io::Error::other(format!(
                            "could not read the latest release from GitHub\n  Checked {url}\n  Retry later, or name a version: vis-agent update <version>."
                        ))
                    })?
            }
        };
        track::release_tag(&tag)
            .filter(|normal| *normal == tag)
            .ok_or_else(|| {
                io::Error::other(format!("the latest release has an invalid tag: {tag}"))
            })
    }

    /// The newest complete beta, as the beta publication records it.
    pub(crate) fn beta(&self) -> io::Result<String> {
        let tag = match self.text("installer", "native-beta")? {
            Some(text) => text.trim().to_owned(),
            None => {
                return Err(io::Error::other(
                    "no native beta is published\n  Use the release track: vis-agent update release",
                ));
            }
        };
        if track::beta_tag_valid(&tag) {
            Ok(tag)
        } else {
            Err(io::Error::other("invalid published native beta selection"))
        }
    }

    /// A small text asset. `Ok(None)` when the release or the asset is missing.
    pub(crate) fn text(&self, tag: &str, asset: &str) -> io::Result<Option<String>> {
        match self {
            Self::Folder(dir) => match fs::read_to_string(dir.join(tag).join(asset)) {
                Ok(text) => Ok(Some(text)),
                Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(None),
                Err(error) => Err(error),
            },
            Self::GitHub { slug, http } => {
                http.text(&Self::asset_url(slug, tag, asset), TEXT_LIMIT)
            }
        }
    }

    /// Copy one asset to `dest`. `Ok(false)` when it is not published.
    pub(crate) fn download(&self, tag: &str, asset: &str, dest: &Path) -> io::Result<bool> {
        match self {
            Self::Folder(dir) => match fs::copy(dir.join(tag).join(asset), dest) {
                Ok(_) => Ok(true),
                Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(false),
                Err(error) => Err(error),
            },
            Self::GitHub { slug, http } => http.download(&Self::asset_url(slug, tag, asset), dest),
        }
    }

    /// True when the release exists. A missing tag is reported before a missing asset.
    pub(crate) fn has_release(&self, tag: &str) -> io::Result<bool> {
        match self {
            Self::Folder(dir) => Ok(dir.join(tag).is_dir()),
            Self::GitHub { slug, http } => {
                let url = format!("https://github.com/{slug}/releases/tag/{tag}");
                let answer = http.get(&url, TEXT_LIMIT)?;
                match answer.status {
                    200..=399 => Ok(true),
                    404 => Ok(false),
                    status => Err(io::Error::other(format!(
                        "GitHub answered HTTP {status}\n  Checked {url}\n  Retry later."
                    ))),
                }
            }
        }
    }

    /// Published tags, newest first. An empty list when they cannot be read.
    pub(crate) fn tags(&self) -> Vec<String> {
        match self {
            Self::Folder(dir) => {
                let mut tags: Vec<(std::time::SystemTime, String)> = fs::read_dir(dir)
                    .into_iter()
                    .flatten()
                    .flatten()
                    .filter(|entry| entry.path().is_dir())
                    .map(|entry| {
                        let modified = entry
                            .metadata()
                            .and_then(|meta| meta.modified())
                            .unwrap_or(std::time::UNIX_EPOCH);
                        (modified, entry.file_name().to_string_lossy().into_owned())
                    })
                    .filter(|(_, name)| name != "installer")
                    .collect();
                tags.sort_by(|a, b| b.cmp(a));
                tags.into_iter().map(|(_, name)| name).collect()
            }
            Self::GitHub { slug, http } => {
                let url = format!("https://api.github.com/repos/{slug}/releases?per_page=20");
                http.text(&url, TEXT_LIMIT)
                    .ok()
                    .flatten()
                    .and_then(|text| published_tags(&text).ok())
                    .unwrap_or_default()
            }
        }
    }

    /// The beta tags that start with `beta-<prefix>`.
    pub(crate) fn beta_tags(&self, prefix: &str) -> io::Result<Vec<String>> {
        match self {
            Self::Folder(_) => Ok(self.tags()),
            Self::GitHub { slug, http } => {
                let url = format!(
                    "https://api.github.com/repos/{slug}/git/matching-refs/tags/beta-{prefix}"
                );
                let text = http
                    .text(&url, TEXT_LIMIT)?
                    .ok_or_else(|| io::Error::other("GitHub does not list the beta tags now"))?;
                ref_tags(&text).map_err(io::Error::other)
            }
        }
    }
}

fn read_tag(path: &Path) -> io::Result<String> {
    fs::read_to_string(path)
        .map(|text| text.trim().to_owned())
        .map_err(|error| io::Error::other(format!("cannot read {}: {error}", path.display())))
}

/// A row of the GitHub release list.
#[derive(Deserialize)]
struct Release {
    tag_name: String,
    #[serde(default)]
    draft: bool,
}

/// A row of a GitHub `matching-refs` answer.
#[derive(Deserialize)]
struct GitRef {
    #[serde(rename = "ref")]
    name: String,
}

/// The tags of the releases that are not drafts, from the GitHub release list.
fn published_tags(text: &str) -> serde_json::Result<Vec<String>> {
    let releases: Vec<Release> = serde_json::from_str(text)?;
    let published = releases.into_iter().filter(|release| !release.draft);
    Ok(published.map(|release| release.tag_name).collect())
}

/// The tag names from a GitHub `matching-refs` answer.
fn ref_tags(text: &str) -> serde_json::Result<Vec<String>> {
    let refs: Vec<GitRef> = serde_json::from_str(text)?;
    let names = refs.iter().map(|row| row.name.strip_prefix("refs/tags/"));
    Ok(names.flatten().map(str::to_owned).collect())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn github_lists_give_tags_without_drafts() {
        let releases = r#"[{"tag_name":"v2","draft":true,"id":2},{"tag_name":"v1","draft":false}]"#;
        assert_eq!(published_tags(releases).unwrap(), ["v1"]);
        let refs = r#"[{"ref":"refs/tags/beta-1a","node_id":"x"},{"ref":"refs/heads/main"}]"#;
        assert_eq!(ref_tags(refs).unwrap(), ["beta-1a"]);
        assert!(ref_tags(r#"{"message":"rate limited"}"#).is_err());
    }

    #[test]
    fn slugs() {
        for (slug, expected) in [
            ("Blockether/vis", true),
            ("Blockether", false),
            ("a/b/c", false),
            ("a/b c", false),
        ] {
            assert_eq!(slug_valid(slug), expected, "{slug}");
        }
    }

    #[test]
    fn folder_source() {
        let dir = std::env::temp_dir().join(format!("vis-agent-source-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let beta = format!("beta-{}", "a".repeat(40));
        fs::create_dir_all(dir.join("v0.1.0")).unwrap();
        fs::create_dir_all(dir.join("installer")).unwrap();
        fs::create_dir_all(dir.join(&beta)).unwrap();
        fs::write(dir.join("latest"), "v0.1.0\n").unwrap();
        fs::write(dir.join("installer/native-beta"), format!("{beta}\n")).unwrap();
        fs::write(dir.join("v0.1.0/SHA256SUMS"), "x").unwrap();
        let source = Source::Folder(dir.clone());
        assert_eq!(source.latest().unwrap(), "v0.1.0");
        assert_eq!(source.beta().unwrap(), beta);
        assert!(source.has_release("v0.1.0").unwrap());
        assert!(!source.has_release("v0.9.0").unwrap());
        assert_eq!(
            source.text("v0.1.0", "SHA256SUMS").unwrap().as_deref(),
            Some("x")
        );
        assert_eq!(source.text("v0.1.0", "nope").unwrap(), None);
        let mut tags = source.tags();
        tags.sort();
        assert_eq!(tags, vec![beta, "v0.1.0".to_owned()]);
        fs::remove_dir_all(dir).unwrap();
    }
}
