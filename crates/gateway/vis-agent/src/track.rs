//! Tracks, build identifiers and the optional parts of an installation.
//! These functions do no I/O.
use std::fmt;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Track {
    /// The newest complete stable release.
    Release,
    /// The newest published beta, or one named beta build.
    Beta,
    /// The newest `main` source, built on this computer with Cargo.
    Dev,
}

impl Track {
    pub(crate) fn parse(text: &str) -> Option<Self> {
        match text.trim() {
            "release" => Some(Self::Release),
            "beta" => Some(Self::Beta),
            "dev" => Some(Self::Dev),
            _ => None,
        }
    }

    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Release => "release",
            Self::Beta => "beta",
            Self::Dev => "dev",
        }
    }
}

impl fmt::Display for Track {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.name())
    }
}

/// A numeric version with an optional pre-release suffix: `0.2.0`, `0.2.0-beta.1`.
pub(crate) fn version_valid(text: &str) -> bool {
    let (core, suffix) = text.split_once('-').unwrap_or((text, ""));
    let parts: Vec<&str> = core.split('.').collect();
    parts.len() == 3
        && parts
            .iter()
            .all(|part| !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit()))
        && (text.len() == core.len()
            || (!suffix.is_empty()
                && suffix.split(['.', '-']).all(|part| {
                    !part.is_empty() && part.bytes().all(|b| b.is_ascii_alphanumeric())
                })))
}

fn hex(text: &str) -> bool {
    !text.is_empty()
        && text
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

pub(crate) fn commit_valid(text: &str) -> bool {
    text.len() == 40 && hex(text)
}

/// `beta-` and the full commit of a published beta build.
pub(crate) fn beta_tag_valid(text: &str) -> bool {
    text.strip_prefix("beta-").is_some_and(commit_valid)
}

/// `vX.Y.Z`. A bare `X.Y.Z` is accepted and gets the `v`.
pub(crate) fn release_tag(text: &str) -> Option<String> {
    let version = text.strip_prefix('v').unwrap_or(text);
    version_valid(version).then(|| format!("v{version}"))
}

/// What an update installs.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Wanted {
    /// The newest build of the track.
    Newest,
    /// Exactly this release or beta tag.
    Tag(String),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Plan {
    pub(crate) track: Track,
    pub(crate) wanted: Wanted,
}

/// Choose the track and the build of an update.
///
/// A track or a version names the track; else the update follows the recorded
/// track (release when none is recorded).
pub(crate) fn plan(
    target: Option<&str>,
    track: Option<&str>,
    recorded: Option<Track>,
) -> Result<Plan, Vec<String>> {
    let named = match track {
        Some(name) => Some(Track::parse(name).ok_or_else(|| {
            vec![
                format!("unknown track '{name}'"),
                "Tracks are release, beta and dev".to_owned(),
            ]
        })?),
        None => None,
    };
    let wanted = match target {
        None | Some("latest") => Wanted::Newest,
        Some(tag) if tag.starts_with("beta-") => {
            if !beta_tag_valid(tag) {
                return Err(vec![
                    format!("'{tag}' is not a beta tag"),
                    "A beta tag is beta-<commit> with the full 40-character commit.".to_owned(),
                    "See the published betas: vis-agent update --list".to_owned(),
                ]);
            }
            Wanted::Tag(tag.to_owned())
        }
        Some(text) => match release_tag(text) {
            Some(tag) => Wanted::Tag(tag),
            None => {
                return Err(vec![
                    format!("'{text}' is not a released version"),
                    "Use vX.Y.Z, beta-<commit>, or dev for main source".to_owned(),
                ]);
            }
        },
    };
    let implied = match &wanted {
        Wanted::Tag(tag) if tag.starts_with("beta-") => Some(Track::Beta),
        Wanted::Tag(_) => Some(Track::Release),
        Wanted::Newest => None,
    };
    let track = match (named, implied) {
        (Some(named), Some(implied)) if named != implied => {
            return Err(if implied == Track::Beta {
                vec![
                    format!("'{}' is a beta build, not a {named} build", tag_of(&wanted)),
                    format!("Use: vis-agent update {}", tag_of(&wanted)),
                ]
            } else {
                vec!["versions are available only on the release track".to_owned()]
            });
        }
        (Some(track), _) | (None, Some(track)) => track,
        (None, None) => recorded.unwrap_or(Track::Release),
    };
    Ok(Plan { track, wanted })
}

fn tag_of(wanted: &Wanted) -> &str {
    match wanted {
        Wanted::Tag(tag) => tag,
        Wanted::Newest => "latest",
    }
}

/// What `vis-agent update <identifier>` selects.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Target {
    /// The newest build of the recorded track.
    Latest,
    Track(Track),
    Tag(String),
    /// 7 to 39 hexadecimal digits of a beta commit. A lookup finds the tag.
    CommitPrefix(String),
}

pub(crate) fn target(identifier: &str) -> Result<Target, Vec<String>> {
    if identifier == "latest" {
        return Ok(Target::Latest);
    }
    if let Some(track) = Track::parse(identifier) {
        return Ok(Target::Track(track));
    }
    let lower = identifier.to_ascii_lowercase();
    if (7..=40).contains(&lower.len()) && hex(&lower) {
        return Ok(if lower.len() == 40 {
            Target::Tag(format!("beta-{lower}"))
        } else {
            Target::CommitPrefix(lower)
        });
    }
    if beta_tag_valid(identifier) {
        return Ok(Target::Tag(identifier.to_owned()));
    }
    if identifier.starts_with('v')
        && let Some(tag) = release_tag(identifier)
    {
        return Ok(Target::Tag(tag));
    }
    Err(vec![
        format!("'{identifier}' is not a version or a track"),
        "Run: vis-agent update --list".to_owned(),
    ])
}

/// The one beta tag among `tags` that starts with `beta-<prefix>`.
pub(crate) fn match_commit_prefix(prefix: &str, tags: &[String]) -> Result<String, Vec<String>> {
    let wanted = format!("beta-{prefix}");
    let mut found: Vec<&String> = tags
        .iter()
        .filter(|tag| beta_tag_valid(tag) && tag.starts_with(&wanted))
        .collect();
    found.sort();
    found.dedup();
    match found.as_slice() {
        [one] => Ok((*one).clone()),
        [] => Err(vec![
            format!("no beta was built from commit {prefix}"),
            "A release is selected by its version, for example vis-agent update v0.2.0.".to_owned(),
            "Run: vis-agent update --list".to_owned(),
        ]),
        many => Err(vec![
            format!("commit {prefix} matches {} betas", many.len()),
            "Give more characters of the commit.".to_owned(),
        ]),
    }
}

/// The optional parts of an installation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Components {
    pub(crate) web: bool,
    pub(crate) desktop: bool,
}

impl Components {
    pub(crate) const NONE: Self = Self {
        web: false,
        desktop: false,
    };

    pub(crate) const DEFAULT: Self = Self {
        web: true,
        desktop: false,
    };

    /// `none`, `all` or names separated by commas. `None` for an unknown name.
    pub(crate) fn read(list: &str) -> Option<Self> {
        let mut parts = Self::NONE;
        match list.trim() {
            "none" => {}
            "all" => (parts.web, parts.desktop) = (true, true),
            names => {
                for name in names.split(',') {
                    match name {
                        "web" => parts.web = true,
                        "desktop" => parts.desktop = true,
                        _ => return None,
                    }
                }
            }
        }
        Some(parts)
    }
}

/// The names in canonical order, as `read` takes them.
impl fmt::Display for Components {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str(match (self.web, self.desktop) {
            (true, true) => "web,desktop",
            (true, false) => "web",
            (false, true) => "desktop",
            (false, false) => "none",
        })
    }
}

fn runtime_id(text: &str) -> bool {
    let mut bytes = text.bytes();
    bytes.next().is_some_and(|b| b.is_ascii_lowercase())
        && text.len() <= 40
        && bytes.all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
}

/// `all`, `none`, or runtime IDs separated by commas.
pub(crate) fn runtimes(list: &str) -> Option<String> {
    let list = list.trim();
    if list == "all" || list == "none" {
        return Some(list.to_owned());
    }
    list.split(',').all(runtime_id).then(|| list.to_owned())
}

pub(crate) fn runtime_selected(selection: &str, id: &str) -> bool {
    selection == "all" || selection.split(',').any(|item| item == id)
}

/// The build stamp: `<version> <commit> <track> <instant>`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Stamp {
    pub(crate) version: String,
    pub(crate) commit: String,
    pub(crate) track: Track,
    pub(crate) instant: String,
}

impl Stamp {
    pub(crate) fn parse(text: &str) -> Option<Self> {
        let mut words = text.split_whitespace();
        let stamp = Self {
            version: words.next()?.to_owned(),
            commit: words.next()?.to_owned(),
            track: Track::parse(words.next()?)?,
            instant: words.next()?.to_owned(),
        };
        Some(stamp)
    }

    pub(crate) fn line(&self) -> String {
        format!(
            "{} {} {} {}",
            self.version, self.commit, self.track, self.instant
        )
    }

    /// The release tag that this build was published under.
    pub(crate) fn tag(&self) -> Option<String> {
        match self.track {
            Track::Release => Some(format!("v{}", self.version)),
            Track::Beta => Some(format!("beta-{}", self.commit)),
            Track::Dev => None,
        }
    }
}

/// Bundle folder names: letters, digits, `.`, `_` and `-`, not hidden.
pub(crate) fn bundle_name_valid(name: &str) -> bool {
    !name.is_empty()
        && !name.starts_with('.')
        && name.len() <= 120
        && name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'.' | b'_' | b'-'))
}

/// The selection record: the stamp of the selected bundle, then
/// `rollback=<previous>` when there is one, then `bundle=<name>`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Selection {
    pub(crate) stamp: Stamp,
    pub(crate) bundle: String,
    pub(crate) rollback: Option<String>,
}

impl Selection {
    pub(crate) fn parse(text: &str) -> Option<Self> {
        let line = text.lines().next()?;
        let words: Vec<&str> = line.split_whitespace().collect();
        let (last, rest) = words.split_last()?;
        let bundle = last.strip_prefix("bundle=")?;
        let (rollback, stamp_words) = match rest.split_last() {
            Some((word, before)) if word.starts_with("rollback=") => {
                (word.strip_prefix("rollback="), before)
            }
            _ => (None, rest),
        };
        if stamp_words.len() != 4
            || !bundle_name_valid(bundle)
            || rollback.is_some_and(|name| !bundle_name_valid(name))
        {
            return None;
        }
        Some(Self {
            stamp: Stamp::parse(&stamp_words.join(" "))?,
            bundle: bundle.to_owned(),
            rollback: rollback.map(str::to_owned),
        })
    }

    pub(crate) fn line(&self) -> String {
        let rollback = self
            .rollback
            .as_ref()
            .map(|name| format!(" rollback={name}"))
            .unwrap_or_default();
        format!("{}{rollback} bundle={}\n", self.stamp.line(), self.bundle)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const C: &str = "0123456789abcdef0123456789abcdef01234567";

    #[test]
    fn versions_and_tags() {
        for (version, expected) in [
            ("0.2.0", true),
            ("0.2.0-beta.1", true),
            ("0.2", false),
            ("0.2.0-", false),
            ("0..2", false),
        ] {
            assert_eq!(version_valid(version), expected, "{version}");
        }
        for (version, expected) in [
            ("0.2.0", Some("v0.2.0")),
            ("v1.10.3", Some("v1.10.3")),
            ("dev", None),
        ] {
            assert_eq!(release_tag(version).as_deref(), expected, "{version}");
        }
        for (tag, expected) in [
            (format!("beta-{C}"), true),
            ("beta-0123".to_owned(), false),
            (format!("beta-{}", C.to_uppercase()), false),
        ] {
            assert_eq!(beta_tag_valid(&tag), expected, "{tag}");
        }
    }

    #[test]
    fn update_follows_the_recorded_track() {
        let plan = plan(None, None, Some(Track::Beta)).unwrap();
        assert_eq!(plan.track, Track::Beta);
        assert_eq!(plan.wanted, Wanted::Newest);
        assert_eq!(plan_track(None, None, None), Track::Release);
        assert_eq!(
            plan_track(Some("latest"), None, Some(Track::Dev)),
            Track::Dev
        );
    }

    fn plan_track(target: Option<&str>, track: Option<&str>, recorded: Option<Track>) -> Track {
        plan(target, track, recorded).unwrap().track
    }

    #[test]
    fn a_version_names_its_track() {
        let beta = format!("beta-{C}");
        let plan_beta = plan(Some(&beta), None, Some(Track::Release)).unwrap();
        assert_eq!(plan_beta.track, Track::Beta);
        assert_eq!(plan_beta.wanted, Wanted::Tag(beta.clone()));
        let release = plan(Some("0.3.0"), None, Some(Track::Beta)).unwrap();
        assert_eq!(release.track, Track::Release);
        assert_eq!(release.wanted, Wanted::Tag("v0.3.0".to_owned()));
        for (version, track, accepted) in [
            (Some(beta.as_str()), Some("release"), false),
            (Some("v0.3.0"), Some("dev"), false),
            (Some("v0.3.0"), Some("release"), true),
            (Some("beta-123"), None, false),
            (Some("main"), None, false),
            (None, Some("nightly"), false),
        ] {
            assert_eq!(
                plan(version, track, None).is_ok(),
                accepted,
                "{version:?} {track:?}"
            );
        }
        assert_eq!(plan_track(None, Some("dev"), Some(Track::Beta)), Track::Dev);
    }

    #[test]
    fn update_identifiers() {
        let beta = format!("beta-{C}");
        for (id, expected) in [
            ("latest", Target::Latest),
            ("beta", Target::Track(Track::Beta)),
            ("dev", Target::Track(Track::Dev)),
            ("v0.2.0", Target::Tag("v0.2.0".to_owned())),
            (&C.to_uppercase(), Target::Tag(beta.clone())),
            ("ABCDEF1", Target::CommitPrefix("abcdef1".to_owned())),
            (&beta, Target::Tag(beta.clone())),
        ] {
            assert_eq!(target(id).unwrap(), expected, "{id}");
        }
        for id in ["abc", "0.2.0", "main", "list"] {
            assert!(target(id).is_err(), "{id}");
        }
    }

    #[test]
    fn commit_prefix_must_match_one_beta() {
        let tags = vec![
            format!("beta-{C}"),
            format!("beta-{}", C.replace('0', "f")),
            "v0.1.0".to_owned(),
        ];
        assert_eq!(match_commit_prefix("0123456", &tags).unwrap(), tags[0]);
        assert!(match_commit_prefix("7777777", &tags).is_err());
        let twice = vec![
            format!("beta-{C}"),
            format!("beta-{}", "0123456f".repeat(5)),
        ];
        assert!(match_commit_prefix("0123456", &twice).is_err());
    }

    #[test]
    fn components_are_canonical() {
        for (input, expected) in [
            ("web,web", Some("web")),
            ("all", Some("web,desktop")),
            ("none", Some("none")),
            ("desktop,desktop", Some("desktop")),
            ("unknown,gui", None),
            ("", None),
        ] {
            let read = Components::read(input).map(|parts| parts.to_string());
            assert_eq!(read.as_deref(), expected, "{input:?}");
        }
    }

    #[test]
    fn selection_record_round_trip() {
        let line = format!("0.2.0 {C} release 2026-12-07T00:00:00Z rollback=old.1 bundle=new.2\n");
        let selection = Selection::parse(&line).unwrap();
        assert_eq!(selection.bundle, "new.2");
        assert_eq!(selection.rollback.as_deref(), Some("old.1"));
        assert_eq!(selection.stamp.tag().as_deref(), Some("v0.2.0"));
        assert_eq!(selection.line(), line);
        let plain = Selection::parse(&format!("0.2.0 {C} beta 2026 bundle=b")).unwrap();
        assert_eq!(plain.rollback, None);
        assert_eq!(plain.stamp.tag(), Some(format!("beta-{C}")));
        for line in [
            "0.2.0 c release now bundle=../x",
            "0.2.0 c release bundle=x",
            "",
        ] {
            assert!(Selection::parse(line).is_none(), "{line:?}");
        }
    }
}
