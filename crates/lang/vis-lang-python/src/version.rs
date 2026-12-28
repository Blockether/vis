//! Which Python versions a project accepts, and the ones that version managers installed.

use std::{
    cmp::Ordering,
    path::{Component, Path, PathBuf},
};
use vis_lang::fs::PathExt as _;

use crate::{
    environment::python_in,
    manifest::{Manifest, Pipfile},
    project::expand_home,
};

/// The numbers of a version. An absent number is 0 when two versions are compared.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Version(Vec<u32>);

impl Version {
    /// The numbers at the start of `text`, such as `3.14.0.final.0`.
    pub(crate) fn read(text: &str) -> Option<Self> {
        let mut parts = Vec::new();
        for part in text.trim().split('.') {
            let digits: String = part.chars().take_while(char::is_ascii_digit).collect();
            let Ok(number) = digits.parse() else { break };
            parts.push(number);
            if digits.len() != part.len() {
                break;
            }
        }
        parts.truncate(3);
        (!parts.is_empty()).then_some(Self(parts))
    }

    /// The version of the virtualenv in `folder`, from its own file.
    pub(crate) fn of_environment(folder: &Path) -> Option<Self> {
        let text = vis_lang::fs::read_to_string(folder.join("pyvenv.cfg")).ok()?;
        text.lines().find_map(|line| {
            let (name, value) = line.split_once('=')?;
            // The standard library, and uv with virtualenv.
            matches!(name.trim(), "version" | "version_info")
                .then(|| Self::read(value))
                .flatten()
        })
    }

    fn part(&self, at: usize) -> u32 {
        self.0.get(at).copied().unwrap_or(0)
    }

    pub(crate) fn against(&self, other: &Self) -> Ordering {
        (0..3)
            .map(|at| self.part(at).cmp(&other.part(at)))
            .find(|order| order.is_ne())
            .unwrap_or(Ordering::Equal)
    }

    fn starts_with(&self, parts: &[u32]) -> bool {
        parts
            .iter()
            .enumerate()
            .all(|(at, part)| self.part(at) == *part)
    }

    pub(crate) fn is_supported(&self, oldest_minor: u32) -> bool {
        self.against(&Self(vec![3, oldest_minor])).is_ge()
    }

    /// `3.14`: the part that decides which packages work.
    pub(crate) fn short(&self) -> String {
        format!("{}.{}", self.part(0), self.part(1))
    }
}

/// Whether `limits` of `requires-python` or of Poetry allow `version`.
fn allows(limits: &str, version: &Version) -> bool {
    const SIGNS: [char; 6] = ['=', '<', '>', '!', '~', '^'];
    limits.split("||").any(|limits| {
        // `>= 3.10` is one limit, and Poetry also takes `>=3.10 <4`.
        let mut joined = String::new();
        for word in limits.split([',', ' ']).filter(|word| !word.is_empty()) {
            if !joined.is_empty() && !joined.ends_with(SIGNS) {
                joined.push(' ');
            }
            joined.push_str(word);
        }
        joined.split(' ').all(|limit| {
            let number = limit.trim_start_matches(SIGNS);
            let sign = limit.strip_suffix(number).unwrap_or_default();
            fits(sign, number, version)
        })
    })
}

fn fits(sign: &str, number: &str, version: &Version) -> bool {
    // A limit that Vis cannot read must not stop the work.
    let Some(limit) = Version::read(number) else {
        return true;
    };
    let order = version.against(&limit);
    let is_same = if number.ends_with(".*") {
        version.starts_with(&limit.0)
    } else {
        order.is_eq()
    };
    let (_, series) = limit.0.split_last().unwrap_or((&0, &[]));
    match sign {
        ">=" => order.is_ge(),
        "<=" => order.is_le(),
        ">" => order.is_gt(),
        "<" => order.is_lt(),
        "==" | "===" => is_same,
        "!=" => !is_same,
        "~=" => order.is_ge() && version.starts_with(series),
        "~" => order.is_ge() && version.starts_with(limit.0.get(..2).unwrap_or(&limit.0)),
        "^" => order.is_ge() && version.starts_with(limit.0.get(..1).unwrap_or(&limit.0)),
        // `3.12` in `.python-version` means each 3.12.
        _ => version.starts_with(&limit.0),
    }
}

/// What `.python-version` names.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Pin {
    Version(String),
    /// A virtualenv of pyenv, or another build such as `pypy3.11-7.3.19`.
    Named(String),
}

impl Pin {
    fn read(text: &str) -> Option<Self> {
        let line = text
            .lines()
            .map(|line| line.split('#').next().unwrap_or(line).trim())
            .find(|line| !line.is_empty())?;
        let bare = ["cpython-", "cpython@", "python-", "python"]
            .iter()
            .find_map(|prefix| line.strip_prefix(prefix))
            .unwrap_or(line);
        if line == "system" {
            None
        } else if bare.starts_with(|first: char| first.is_ascii_digit() || "<>=!~".contains(first))
            && !bare.contains('/')
        {
            Some(Self::Version(bare.to_owned()))
        } else {
            Some(Self::Named(line.to_owned()))
        }
    }

    /// The pin of `root`. It can be in a folder above, up to the root of the repository.
    fn at(root: &Path) -> Option<Self> {
        for folder in root.ancestors() {
            if let Ok(text) = vis_lang::fs::read_to_string(folder.join(".python-version")) {
                return Self::read(&text);
            }
            if folder.join(".git").entry_exists() {
                break;
            }
        }
        None
    }
}

/// The Python that a project asks for.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(crate) struct Wanted {
    pin: Option<Pin>,
    requires: Option<String>,
}

impl Wanted {
    pub(crate) fn at(root: &Path, manifest: &Manifest) -> Self {
        Self {
            pin: Pin::at(root),
            requires: manifest
                .requires_python()
                .or_else(|| Pipfile::read(root).requires_python()),
        }
    }

    pub(crate) fn is_free(&self) -> bool {
        self.pin.is_none() && self.requires.is_none()
    }

    pub(crate) fn is_named(&self) -> bool {
        matches!(self.pin, Some(Pin::Named(_)))
    }

    /// The limit of the project files that `version` breaks.
    pub(crate) fn broken_by(&self, version: &Version) -> Option<&str> {
        self.requires
            .as_deref()
            .filter(|limits| !allows(limits, version))
    }

    pub(crate) fn fits(&self, version: &Version) -> bool {
        let is_pinned = match &self.pin {
            Some(Pin::Version(limits)) => allows(limits, version),
            // Its folder decides, not its number.
            Some(Pin::Named(_)) | None => true,
        };
        is_pinned && self.broken_by(version).is_none()
    }

    /// The limits as the project files write them.
    pub(crate) fn text(&self) -> String {
        let pin = self.pin.as_ref().map(|pin| {
            let (Pin::Version(text) | Pin::Named(text)) = pin;
            format!("{text} (.python-version)")
        });
        let requires = self.requires.as_ref();
        let requires = requires.map(|limits| format!("{limits} (project file)"));
        let all: Vec<String> = pin.into_iter().chain(requires).collect();
        all.join(" and ")
    }

    /// The Pythons of pyenv, mise and asdf that fit, newest first.
    pub(crate) fn installed(&self) -> Vec<PathBuf> {
        if let Some(Pin::Named(name)) = &self.pin {
            let is_plain = |part: Component<'_>| matches!(part, Component::Normal(_));
            return stores()
                .into_iter()
                .filter(|_| Path::new(name).components().all(is_plain))
                .filter_map(|store| python_of(&store.join(name)))
                .collect();
        }
        let mut found: Vec<(Version, PathBuf)> = stores()
            .iter()
            .filter_map(|store| vis_lang::fs::read_dir(store).ok())
            .flatten()
            .filter_map(Result::ok)
            .filter_map(|entry| {
                let version = Version::read(&entry.file_name().to_string_lossy())?;
                // mise has links such as `3.12` that lead to a full version.
                let is_whole = version.0.len() == 3;
                (is_whole && self.fits(&version)).then(|| (version, entry.path()))
            })
            .collect();
        found.sort_by(|a, b| b.0.against(&a.0));
        found
            .iter()
            .filter_map(|(_, folder)| python_of(folder))
            .collect()
    }
}

/// The interpreter of an installed Python. On Windows it is at the top.
fn python_of(folder: &Path) -> Option<PathBuf> {
    let top = folder.join("python.exe");
    python_in(folder).or_else(|| top.file_exists().then_some(top))
}

/// The folders where version managers put each Python.
fn stores() -> Vec<PathBuf> {
    let place = |name: &str, usual: &str| {
        vis_lang::fs::var_os(name)
            .filter(|value| !value.is_empty())
            .map_or_else(|| expand_home(usual), PathBuf::from)
    };
    let data = place("XDG_DATA_HOME", "~/.local/share").join("mise");
    vec![
        place("PYENV_ROOT", "~/.pyenv").join("versions"),
        place("MISE_DATA_DIR", &data.to_string_lossy()).join("installs/python"),
        place("ASDF_DATA_DIR", "~/.asdf").join("installs/python"),
    ]
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_limits_of_each_tool_allow_the_right_versions() {
        for (limits, yes, no) in [
            (">=3.10", "3.10.0", "3.9.6"),
            (">= 3.10, < 3.13", "3.12.4", "3.13.0"),
            (">=3.10 <3.13", "3.12.4", "3.13.0"),
            ("~=3.10", "3.14.0", "4.0.0"),
            ("~=3.10.2", "3.10.5", "3.11.0"),
            ("==3.12.*", "3.12.9", "3.13.0"),
            (">=3.9,!=3.12.*", "3.13.1", "3.12.1"),
            ("^3.12", "3.14.0", "3.11.9"),
            ("~3.12", "3.12.9", "3.13.0"),
            ("<3.10 || >=3.12", "3.9.1", "3.11.0"),
            ("3.12", "3.12.9", "3.1.0"),
            (">3.12,<=3.13", "3.13.0", "3.13.1"),
        ] {
            assert!(allows(limits, &Version::read(yes).unwrap()), "{limits}");
            assert!(!allows(limits, &Version::read(no).unwrap()), "{limits}");
        }
        assert!(allows("*", &Version::read("3.9").unwrap()));
    }

    #[test]
    fn a_pin_is_a_version_or_a_name() {
        let version = |text: &str| Some(Pin::Version(text.to_owned()));
        assert_eq!(Pin::read("# ours\n3.12.4\n3.11\n"), version("3.12.4"));
        assert_eq!(Pin::read("cpython-3.12"), version("3.12"));
        assert_eq!(Pin::read("system\n"), None);
        for name in ["my-env", "pypy3.11-7.3.19", "3.12.4/envs/app"] {
            assert_eq!(Pin::read(name), Some(Pin::Named(name.to_owned())));
        }
    }
}
