//! Package release sources and redirects. A source may be a document or archive.
use crate::http::{Http, check_runtime_url};
use serde::Deserialize;
use std::{
    fs,
    io::{self, Write},
    path::PathBuf,
};
use url::Url;
use vis_contract::foreign;

pub(crate) const MANIFEST_BYTES: u64 = 256 * 1024;

#[derive(Debug)]
pub(crate) enum Location {
    Local(PathBuf),
    Web(Url),
}

impl Location {
    pub(crate) fn resolve(word: &str) -> io::Result<Self> {
        if let Some(s3) = word.strip_prefix("s3://") {
            return Ok(Self::Web(s3_url(s3)?));
        }
        if word.starts_with("https://") || word.starts_with("http://") {
            return Ok(Self::Web(parse(word)?));
        }
        if word.starts_with("file://") {
            let url = parse(word)?;
            if url.query().is_some() || url.fragment().is_some() || url.host_str().is_some() {
                return Err(invalid("File URLs must name a local path without a query."));
            }
            return url
                .to_file_path()
                .map(Self::Local)
                .map_err(|()| invalid("Invalid file URL."));
        }
        if word.contains("://") {
            return Err(invalid("Unsupported package source scheme."));
        }
        Ok(Self::Local(std::path::absolute(word)?))
    }

    pub(crate) fn relative(&self, word: &str, allow_http: bool) -> io::Result<Self> {
        match self {
            Self::Web(base) => {
                let next = if let Some(s3) = word.strip_prefix("s3://") {
                    s3_url(s3)?
                } else {
                    base.join(word)
                        .map_err(|_| invalid("Invalid archive URL."))?
                };
                if base.scheme() == "https" && next.scheme() == "http" {
                    return Err(invalid("An HTTPS manifest cannot link to an HTTP archive."));
                }
                check_runtime_url(&next, allow_http)?;
                Ok(Self::Web(next))
            }
            Self::Local(path) if !word.contains("://") => Ok(Self::Local(
                path.parent()
                    .ok_or_else(|| invalid("The manifest has no parent directory."))?
                    .join(word),
            )),
            Self::Local(_) => Self::resolve(word),
        }
    }

    pub(crate) fn fetch(self, allow_http: bool, out: &mut impl Write) -> io::Result<Self> {
        match self {
            Self::Web(url) => Http::new(None)?
                .runtime_asset(url, allow_http, out)
                .map(Self::Web),
            Self::Local(path) => {
                if !fs::metadata(&path)?.is_file() {
                    return Err(invalid("A local package source must be a regular file."));
                }
                io::copy(&mut fs::File::open(&path)?, out)?;
                Ok(Self::Local(path))
            }
        }
    }

    fn receipt(&self) -> (String, bool) {
        match self {
            Self::Web(url) => {
                let mut label = url.clone();
                let redacted = label.query().is_some();
                label.set_query(None);
                (label.to_string(), redacted)
            }
            Self::Local(path) => (path.to_string_lossy().into_owned(), false),
        }
    }

    pub(crate) fn insecure(&self) -> bool {
        matches!(self, Self::Web(url) if url.scheme() == "http")
    }
}

fn parse(word: &str) -> io::Result<Url> {
    Url::parse(word).map_err(|_| invalid("Invalid package source URL."))
}

fn s3_url(word: &str) -> io::Result<Url> {
    let (bucket, key) = word
        .split_once('/')
        .ok_or_else(|| invalid("Use s3://bucket/key."))?;
    if !(3..=63).contains(&bucket.len())
        || key.is_empty()
        || bucket.contains("..")
        || !bucket
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || matches!(b, b'-' | b'.'))
        || !bucket
            .as_bytes()
            .first()
            .is_some_and(u8::is_ascii_alphanumeric)
        || !bucket
            .as_bytes()
            .last()
            .is_some_and(u8::is_ascii_alphanumeric)
    {
        return Err(invalid("Invalid S3 bucket or key."));
    }
    // Path style also works for bucket names containing dots (TLS wildcard).
    parse(&format!("https://s3.amazonaws.com/{bucket}/{key}"))
}

fn invalid(message: &str) -> io::Error {
    io::Error::other(message)
}

pub(crate) struct Source {
    pub(crate) location: Location,
    pub(crate) label: String,
    pub(crate) redacted: bool,
    pub(crate) release: Option<String>,
}

impl Source {
    pub(crate) fn resolve(word: &str, allow_http: bool, asset_name: &str) -> io::Result<Self> {
        if let Some((forge, project)) = Forge::split(word) {
            let api = forge.api(project)?;
            let mut out = super::Bounded::new(Vec::new(), MANIFEST_BYTES, false);
            Location::Web(api).fetch(allow_http, &mut out)?;
            let (release, url) = forge.release(&out.out, asset_name)?;
            return Ok(Self {
                location: Location::Web(url),
                label: word.to_owned(),
                redacted: false,
                release: Some(release),
            });
        }
        let location = Location::resolve(word)?;
        let (label, redacted) = location.receipt();
        Ok(Self {
            location,
            label,
            redacted,
            release: None,
        })
    }
}

#[derive(Clone, Copy)]
enum Forge {
    GitHub,
    GitLab,
}

impl Forge {
    fn split(word: &str) -> Option<(Self, &str)> {
        word.strip_prefix("github:")
            .map(|word| (Self::GitHub, word))
            .or_else(|| {
                word.strip_prefix("gitlab:")
                    .map(|word| (Self::GitLab, word))
            })
    }

    fn api(self, project: &str) -> io::Result<Url> {
        let (slug, tag) = project
            .split_once('@')
            .map_or((project, None), |(s, t)| (s, Some(t)));
        let count = slug.split('/').count();
        if count < 2
            || (matches!(self, Self::GitHub) && count != 2)
            || !slug.split('/').all(slug_part)
            || tag.is_some_and(|t| !tag_valid(t))
        {
            return Err(invalid(
                "Use github:owner/repo[@tag] or gitlab:group/project[@tag].",
            ));
        }
        let (mut url, prefix, last) = match self {
            Self::GitHub => (
                parse("https://api.github.com/repos/")?,
                slug.to_owned(),
                if tag.is_some() { "tags" } else { "latest" },
            ),
            Self::GitLab => (
                parse("https://gitlab.com/api/v4/projects/")?,
                slug.replace('/', "%2F"),
                if tag.is_some() {
                    ""
                } else {
                    "permalink/latest"
                },
            ),
        };
        url.set_path(&format!("{}{prefix}/releases/{last}", url.path()));
        if let Some(tag) = tag {
            url.path_segments_mut()
                .map_err(|()| invalid("Invalid forge URL."))?
                .pop_if_empty()
                .push(tag);
        }
        Ok(url)
    }

    fn release(self, bytes: &[u8], asset_name: &str) -> io::Result<(String, Url)> {
        let body = std::str::from_utf8(bytes).map_err(io::Error::other)?;
        let (tag, assets) = match self {
            Self::GitHub => {
                let GitHubRelease { tag_name, assets } = foreign::read(body)?;
                (tag_name, assets)
            }
            Self::GitLab => {
                let GitLabRelease { tag_name, assets } = foreign::read(body)?;
                (tag_name, assets.links)
            }
        };
        let tag = tag
            .filter(|tag| tag_valid(tag))
            .ok_or_else(|| invalid("The forge release does not have a valid tag."))?;
        let mut assets = assets
            .into_iter()
            .filter(|asset| asset.name.as_deref() == Some(asset_name));
        let asset = assets
            .next()
            .filter(|_| assets.next().is_none())
            .ok_or_else(|| {
                io::Error::other(format!(
                    "The release must have exactly one {asset_name} asset."
                ))
            })?;
        let url = match self {
            Self::GitHub => asset.browser_download_url,
            Self::GitLab => asset.direct_asset_url.or(asset.url),
        }
        .ok_or_else(|| invalid("The release asset is missing a download URL."))?;
        let url = parse(&url)?;
        check_runtime_url(&url, false)?;
        Ok((tag, url))
    }
}

/// The part of a release that names its files. The forge owns the document.
#[derive(Default, Deserialize)]
#[serde(default)]
struct GitHubRelease {
    #[serde(deserialize_with = "foreign::string")]
    tag_name: Option<String>,
    #[serde(deserialize_with = "foreign::rows")]
    assets: Vec<Asset>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct GitLabRelease {
    #[serde(deserialize_with = "foreign::string")]
    tag_name: Option<String>,
    #[serde(deserialize_with = "foreign::object")]
    assets: Links,
}

/// GitLab keeps the files of a release in a list of links.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Links {
    #[serde(deserialize_with = "foreign::rows")]
    links: Vec<Asset>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Asset {
    #[serde(deserialize_with = "foreign::string")]
    name: Option<String>,
    #[serde(deserialize_with = "foreign::string")]
    browser_download_url: Option<String>,
    #[serde(deserialize_with = "foreign::string")]
    direct_asset_url: Option<String>,
    #[serde(deserialize_with = "foreign::string")]
    url: Option<String>,
}

fn slug_part(part: &str) -> bool {
    !part.is_empty()
        && !part.starts_with('.')
        && part
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'.' | b'_' | b'-'))
}

fn tag_valid(tag: &str) -> bool {
    tag.len() <= 240
        && tag.split('/').all(|part| {
            !matches!(part, "" | "." | "..")
                && part
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'.' | b'_' | b'-' | b'+'))
        })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn forge_urls_and_release_assets() {
        assert_eq!(
            Forge::GitHub.api("group/repo").unwrap().as_str(),
            "https://api.github.com/repos/group/repo/releases/latest"
        );
        assert_eq!(
            Forge::GitHub.api("group/repo@branch/1.0").unwrap().as_str(),
            "https://api.github.com/repos/group/repo/releases/tags/branch%2F1.0"
        );
        assert_eq!(
            Forge::GitLab.api("group/sub/repo").unwrap().as_str(),
            "https://gitlab.com/api/v4/projects/group%2Fsub%2Frepo/releases/permalink/latest"
        );
        assert_eq!(
            Forge::GitLab.api("group/repo@v1").unwrap().as_str(),
            "https://gitlab.com/api/v4/projects/group%2Frepo/releases/v1"
        );
        for (forge, doc) in [
            (
                Forge::GitHub,
                r#"{"tag_name":"v1","assets":[{"name":"vis-runtime-release.json","browser_download_url":"https://example.test/manifest"}]}"#,
            ),
            (
                Forge::GitLab,
                r#"{"tag_name":"v1","assets":{"links":[{"name":"vis-runtime-release.json","url":"https://example.test/manifest"}]}}"#,
            ),
        ] {
            let (tag, url) = forge
                .release(doc.as_bytes(), "vis-runtime-release.json")
                .unwrap();
            assert_eq!(tag, "v1");
            assert_eq!(url.as_str(), "https://example.test/manifest");
        }
        // A forge owns its answer, so a file of another shape does not hide the others.
        let odd = r#"{"tag_name":"v1","assets":[null,{"name":null},{"name":"a","browser_download_url":"https://example.test/a","url":7}]}"#;
        let (_, url) = Forge::GitHub.release(odd.as_bytes(), "a").unwrap();
        assert_eq!(url.as_str(), "https://example.test/a");
        for body in [r#"{"tag_name":null,"assets":[]}"#, "[]"] {
            let error = Forge::GitLab.release(body.as_bytes(), "a").unwrap_err();
            assert_eq!(
                error.to_string(),
                "The forge release does not have a valid tag."
            );
        }
        assert!(Forge::GitHub.release(br#"{"tag_name":"v1","assets":[{"name":"vis-runtime-release.json"},{"name":"vis-runtime-release.json"}]}"#, "vis-runtime-release.json").is_err());
    }

    #[test]
    fn s3_and_secure_relative_links() {
        let s3 = s3_url("some.bucket/path/file").unwrap();
        assert_eq!(
            s3.as_str(),
            "https://s3.amazonaws.com/some.bucket/path/file"
        );
        assert!(s3_url("bucket@example/key").is_err());
        let source = Location::resolve("https://example.test/base/manifest?secret=yes").unwrap();
        let (receipt, redacted) = source.receipt();
        assert_eq!(receipt, "https://example.test/base/manifest");
        assert!(redacted);
        assert_eq!(
            source.relative("../archive", false).unwrap().receipt().0,
            "https://example.test/archive"
        );
        for next in [
            "http://insecure.test/asset",
            "file:///tmp/archive",
            "//user:password@other.test/asset",
        ] {
            assert!(source.relative(next, true).is_err(), "{next}");
        }
    }
}
