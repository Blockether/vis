//! Installation state under `$VIS_HOME/install`.
//!
//! - `track`: the installed track (release, beta or dev).
//! - `components`: the optional parts (`web`, `none`, ...).
//! - `runtimes`: the runtime package selection (`all`, `none` or IDs).
//! - `selected`: the selection record of the bundle that runs.
//! - `install.json`: what `vis-agent install` made: the command, the edition,
//!   the PATH entry. `vis-agent uninstall` removes exactly these.
use crate::track::{self, Components, Selection, Track};
use serde::{Deserialize, Serialize, Serializer};
use std::{
    fs,
    io::{self, Write},
    path::{Path, PathBuf},
};

use crate::paths::Layout;

pub(crate) const TRACK: &str = "track";
pub(crate) const COMPONENTS: &str = "components";
pub(crate) const RUNTIMES: &str = "runtimes";
pub(crate) const SELECTED: &str = "selected";
pub(crate) const RECORD: &str = "install.json";

/// The first non-blank line of a state file, trimmed.
pub(crate) fn read_line(path: &Path) -> Option<String> {
    let text = fs::read_to_string(path).ok()?;
    text.lines()
        .map(str::trim)
        .find(|line| !line.is_empty())
        .map(str::to_owned)
}

/// Write a file by rename, so a reader sees the old or the new content.
pub(crate) fn write_atomic(path: &Path, bytes: &[u8]) -> io::Result<()> {
    let parent = path
        .parent()
        .ok_or_else(|| io::Error::other("A state file needs a parent folder"))?;
    fs::create_dir_all(parent)?;
    let name = path
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_default();
    let temp = parent.join(format!(".{name}.{}.tmp", std::process::id()));
    let result = (|| {
        let mut file = fs::File::create(&temp)?;
        file.write_all(bytes)?;
        file.sync_all()?;
        drop(file);
        fs::rename(&temp, path)
    })();
    if result.is_err() {
        let _ = fs::remove_file(&temp);
    }
    result
}

pub(crate) fn track(layout: &Layout) -> Option<Track> {
    read_line(&layout.file(TRACK)).and_then(|text| Track::parse(&text))
}

/// The saved selection, or the default for an installation that never chose one.
pub(crate) fn components(layout: &Layout) -> Components {
    read_line(&layout.file(COMPONENTS))
        .and_then(|text| {
            if text == "tui" {
                return Some(Components::NONE);
            }
            Components::read(
                &text
                    .split(',')
                    .filter(|name| *name != "tui")
                    .collect::<Vec<_>>()
                    .join(","),
            )
        })
        .unwrap_or(Components::DEFAULT)
}

pub(crate) fn runtimes(layout: &Layout) -> String {
    read_line(&layout.file(RUNTIMES))
        .and_then(|text| track::runtimes(&text))
        .unwrap_or_else(|| "all".to_owned())
}

pub(crate) fn selection(layout: &Layout) -> Option<Selection> {
    fs::read_to_string(layout.file(SELECTED))
        .ok()
        .and_then(|text| Selection::parse(&text))
}

pub(crate) fn save_choices(
    layout: &Layout,
    track: Track,
    components: Components,
    runtimes: &str,
) -> io::Result<()> {
    write_atomic(&layout.file(TRACK), format!("{track}\n").as_bytes())?;
    write_atomic(
        &layout.file(COMPONENTS),
        format!("{components}\n").as_bytes(),
    )?;
    write_atomic(&layout.file(RUNTIMES), format!("{runtimes}\n").as_bytes())
}

/// The format of `install.json` that this program reads and writes.
const FORMAT: u64 = 1;

/// A path as text. A name that is not Unicode must not stop the install.
fn lossy<S: Serializer>(path: &Path, to: S) -> Result<S::Ok, S::Error> {
    to.serialize_str(&path.to_string_lossy())
}

/// The PATH change that the installer made.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "kebab-case")]
pub(crate) enum PathEntry {
    /// A `# Vis Agent command` block in a shell profile.
    Profile {
        #[serde(serialize_with = "lossy")]
        file: PathBuf,
        line: String,
    },
    /// A folder in the `Path` value of the Windows user environment.
    WindowsUser {
        #[serde(serialize_with = "lossy")]
        dir: PathBuf,
    },
}

/// What `vis-agent install` made.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) struct Record {
    #[serde(serialize_with = "lossy")]
    pub(crate) command: PathBuf,
    pub(crate) edition: String,
    pub(crate) path_entry: Option<PathEntry>,
}

/// `install.json`.
#[derive(Serialize, Deserialize)]
struct Stored<R> {
    format: u64,
    #[serde(flatten)]
    record: R,
}

impl Record {
    pub(crate) fn read(layout: &Layout) -> io::Result<Option<Self>> {
        let path = layout.file(RECORD);
        let text = match fs::read_to_string(&path) {
            Ok(text) => text,
            Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
            Err(error) => return Err(error),
        };
        Self::parse(&text)
            .map(Some)
            .ok_or_else(|| io::Error::other(format!("Invalid install record {}", path.display())))
    }

    fn parse(text: &str) -> Option<Self> {
        let stored: Stored<Self> = serde_json::from_str(text).ok()?;
        (stored.format == FORMAT).then_some(stored.record)
    }

    pub(crate) fn write(&self, layout: &Layout) -> io::Result<()> {
        let mut text = serde_json::to_string_pretty(&Stored {
            format: FORMAT,
            record: self,
        })
        .map_err(io::Error::other)?;
        text.push('\n');
        write_atomic(&layout.file(RECORD), text.as_bytes())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn record_round_trip() {
        let dir = std::env::temp_dir().join(format!("vis-agent-state-{}", std::process::id()));
        let layout = Layout::at(dir.clone());
        assert_eq!(Record::read(&layout).unwrap(), None);
        for path_entry in [
            None,
            Some(PathEntry::Profile {
                file: dir.join(".zshrc"),
                line: "export PATH=\"$HOME/.local/bin:$PATH\"".to_owned(),
            }),
            Some(PathEntry::WindowsUser {
                dir: dir.join("bin"),
            }),
        ] {
            let record = Record {
                command: dir.join("bin/vis-agent"),
                edition: "vis".to_owned(),
                path_entry,
            };
            record.write(&layout).unwrap();
            assert_eq!(Record::read(&layout).unwrap(), Some(record));
        }
        // The text that earlier versions wrote.
        let saved = r#"{"command":"/b/vis-agent","edition":"vis","format":1,
            "path_entry":{"dir":"/b","kind":"windows-user"}}"#;
        fs::write(layout.file(RECORD), saved).unwrap();
        let record = Record::read(&layout).unwrap().unwrap();
        assert_eq!(record.command, Path::new("/b/vis-agent"));
        let dir_entry = PathEntry::WindowsUser { dir: "/b".into() };
        assert_eq!(record.path_entry, Some(dir_entry));
        fs::write(layout.file(RECORD), "{\"format\":2}").unwrap();
        assert!(Record::read(&layout).is_err());
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn choices_default_and_round_trip() {
        let dir = std::env::temp_dir().join(format!("vis-agent-choices-{}", std::process::id()));
        let layout = Layout::at(dir.clone());
        assert_eq!(track(&layout), None);
        assert_eq!(components(&layout).to_string(), "web");
        assert_eq!(runtimes(&layout), "all");
        save_choices(&layout, Track::Beta, Components::NONE, "lisp").unwrap();
        assert_eq!(track(&layout), Some(Track::Beta));
        assert_eq!(components(&layout).to_string(), "none");
        assert_eq!(runtimes(&layout), "lisp");
        fs::write(layout.file(COMPONENTS), "tui,desktop").unwrap();
        assert_eq!(components(&layout).to_string(), "desktop");
        fs::write(layout.file(COMPONENTS), "tui").unwrap();
        assert_eq!(components(&layout).to_string(), "none");
        fs::write(layout.file(COMPONENTS), "bad,gui\n").unwrap();
        assert_eq!(components(&layout).to_string(), "web");
        fs::remove_dir_all(dir).unwrap();
    }
}
