//! The apps of the gateway host that can open a file: the file manager, editors
//! and terminals. The table is fixed, so a caller names an opener by its id and
//! never supplies a program or an argument.

use serde_json::{Value, json};
use std::{
    ffi::{OsStr, OsString},
    path::{Path, PathBuf},
    process::Command,
};

/// How an opener takes the line to stand at.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Line {
    /// `-g path:line`, as VS Code and its forks take it.
    Goto,
    /// `path:line`.
    Colon,
    /// `--line N path`.
    Flag,
    /// `+N path`.
    Plus,
    /// The opener cannot take a line.
    None,
}

/// What the opener is given: the file itself, or the folder that holds it.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Target {
    File,
    Folder,
}

struct Known {
    id: &'static str,
    label: &'static str,
    /// macOS app bundles, the first one found wins.
    bundles: &'static [&'static str],
    /// The command line tool inside the bundle, which can take a line.
    bundle_cli: Option<&'static str>,
    /// Programs on `PATH`, for Linux and Windows.
    programs: &'static [&'static str],
    line: Line,
    target: Target,
}

const KNOWN: &[Known] = &[
    Known {
        id: "vscode",
        label: "VS Code",
        bundles: &["Visual Studio Code.app"],
        bundle_cli: Some("Contents/Resources/app/bin/code"),
        programs: &["code"],
        line: Line::Goto,
        target: Target::File,
    },
    Known {
        id: "cursor",
        label: "Cursor",
        bundles: &["Cursor.app"],
        bundle_cli: Some("Contents/Resources/app/bin/cursor"),
        programs: &["cursor"],
        line: Line::Goto,
        target: Target::File,
    },
    Known {
        id: "windsurf",
        label: "Windsurf",
        bundles: &["Windsurf.app"],
        bundle_cli: Some("Contents/Resources/app/bin/windsurf"),
        programs: &["windsurf"],
        line: Line::Goto,
        target: Target::File,
    },
    Known {
        id: "zed",
        label: "Zed",
        bundles: &["Zed.app"],
        bundle_cli: Some("Contents/MacOS/cli"),
        programs: &["zed", "zeditor"],
        line: Line::Colon,
        target: Target::File,
    },
    Known {
        id: "sublime",
        label: "Sublime Text",
        bundles: &["Sublime Text.app"],
        bundle_cli: Some("Contents/SharedSupport/bin/subl"),
        programs: &["subl"],
        line: Line::Colon,
        target: Target::File,
    },
    Known {
        id: "intellij",
        label: "IntelliJ IDEA",
        bundles: &[
            "IntelliJ IDEA.app",
            "IntelliJ IDEA Ultimate.app",
            "IntelliJ IDEA CE.app",
        ],
        bundle_cli: Some("Contents/MacOS/idea"),
        programs: &[
            "idea",
            "idea64",
            "intellij-idea-ultimate",
            "intellij-idea-community",
        ],
        line: Line::Flag,
        target: Target::File,
    },
    Known {
        id: "xcode",
        label: "Xcode",
        bundles: &["Xcode.app"],
        bundle_cli: None,
        programs: &[],
        line: Line::None,
        target: Target::File,
    },
    Known {
        id: "emacs",
        label: "Emacs",
        bundles: &["Emacs.app"],
        bundle_cli: None,
        programs: &["emacsclient", "emacs"],
        line: Line::Plus,
        target: Target::File,
    },
    Known {
        id: "terminal",
        label: "Terminal",
        bundles: &["Terminal.app"],
        bundle_cli: None,
        programs: &[],
        line: Line::None,
        target: Target::Folder,
    },
    Known {
        id: "iterm",
        label: "iTerm",
        bundles: &["iTerm.app"],
        bundle_cli: None,
        programs: &[],
        line: Line::None,
        target: Target::Folder,
    },
    Known {
        id: "ghostty",
        label: "Ghostty",
        bundles: &["Ghostty.app"],
        bundle_cli: None,
        programs: &[],
        line: Line::None,
        target: Target::Folder,
    },
];

/// Where the host looks for openers.
#[derive(Debug)]
struct Host {
    is_mac: bool,
    is_windows: bool,
    /// Folders that hold macOS app bundles.
    apps: Vec<PathBuf>,
    /// The folders of `PATH`.
    path: Vec<PathBuf>,
    /// The absolute program in `VIS_FILE_EDITOR`.
    editor: Option<PathBuf>,
}

impl Host {
    fn current() -> Self {
        let mut apps: Vec<PathBuf> = [
            "/Applications",
            "/Applications/Utilities",
            "/System/Applications",
            "/System/Applications/Utilities",
        ]
        .into_iter()
        .map(PathBuf::from)
        .collect();
        if let Some(home) = std::env::var_os("HOME") {
            apps.insert(1, PathBuf::from(home).join("Applications"));
        }
        Self {
            is_mac: cfg!(target_os = "macos"),
            is_windows: cfg!(windows),
            apps,
            path: std::env::var_os("PATH")
                .map(|path| std::env::split_paths(&path).collect())
                .unwrap_or_default(),
            editor: std::env::var_os("VIS_FILE_EDITOR")
                .map(PathBuf::from)
                .filter(|editor| editor.is_absolute()),
        }
    }

    fn bundle(&self, names: &[&str]) -> Option<PathBuf> {
        names
            .iter()
            .flat_map(|name| self.apps.iter().map(move |dir| dir.join(name)))
            .find(|app| app.is_dir())
    }

    fn program(&self, names: &[&str]) -> Option<PathBuf> {
        let suffixes: &[&str] = if self.is_windows {
            &[".exe", ".cmd", ".bat"]
        } else {
            &[""]
        };
        names.iter().find_map(|name| {
            self.path.iter().find_map(|dir| {
                suffixes
                    .iter()
                    .map(|suffix| dir.join(format!("{name}{suffix}")))
                    .find(|file| file.is_file())
            })
        })
    }

    /// `VIS_FILE_EDITOR`, the file manager, then each known opener that this host has.
    fn found(&self) -> Vec<Found> {
        let mut found = Vec::new();
        if let Some(editor) = &self.editor {
            found.push(Found {
                id: "editor",
                label: "Editor",
                program: editor.clone(),
                how: How::File(Line::None),
            });
        }
        if self.is_mac {
            found.push(Found::manager("finder", "Finder", "/usr/bin/open"));
        } else if self.is_windows {
            found.push(Found::manager("explorer", "Explorer", "explorer.exe"));
        } else if let Some(open) = self.program(&["xdg-open"]) {
            found.push(Found {
                id: "files",
                label: "Files",
                program: open,
                how: How::Folder,
            });
        }
        for known in KNOWN {
            let how = |line| match known.target {
                Target::File => How::File(line),
                Target::Folder => How::Folder,
            };
            if self.is_mac
                && let Some(app) = self.bundle(known.bundles)
            {
                let cli = known
                    .bundle_cli
                    .map(|cli| app.join(cli))
                    .filter(|cli| cli.is_file());
                found.push(match cli {
                    Some(cli) => Found {
                        id: known.id,
                        label: known.label,
                        program: cli,
                        how: how(known.line),
                    },
                    None => Found {
                        id: known.id,
                        label: known.label,
                        program: "/usr/bin/open".into(),
                        how: How::MacApp(app, known.target == Target::Folder),
                    },
                });
            } else if let Some(program) = self.program(known.programs) {
                found.push(Found {
                    id: known.id,
                    label: known.label,
                    program,
                    how: how(known.line),
                });
            }
        }
        found
    }
}

#[derive(Debug, PartialEq)]
enum How {
    File(Line),
    /// Show the file in its folder.
    Reveal,
    /// Open the folder that holds the file.
    Folder,
    /// `open -a <app> <path>`, with the folder when the flag is set.
    MacApp(PathBuf, bool),
}

#[derive(Debug)]
struct Found {
    id: &'static str,
    label: &'static str,
    program: PathBuf,
    how: How,
}

impl Found {
    fn manager(id: &'static str, label: &'static str, program: &str) -> Self {
        Self {
            id,
            label,
            program: program.into(),
            how: How::Reveal,
        }
    }

    /// The arguments that open `path` at `line`.
    fn args(&self, path: &Path, line: Option<u64>, is_windows: bool) -> Vec<OsString> {
        let folder = || path.parent().unwrap_or(path).as_os_str().to_owned();
        let at = |separator: &str| {
            let mut text = path.as_os_str().to_owned();
            if let Some(line) = line {
                text.push(format!("{separator}{line}"));
            }
            text
        };
        match &self.how {
            How::Reveal if is_windows => {
                let mut select = OsString::from("/select,");
                select.push(path.as_os_str());
                vec![select]
            }
            How::Reveal => vec!["-R".into(), path.as_os_str().to_owned()],
            How::Folder => vec![folder()],
            How::MacApp(app, is_folder) => vec![
                "-a".into(),
                app.as_os_str().to_owned(),
                if *is_folder {
                    folder()
                } else {
                    path.as_os_str().to_owned()
                },
            ],
            How::File(Line::Goto) => vec!["-g".into(), at(":")],
            How::File(Line::Colon) => vec![at(":")],
            How::File(Line::Flag) => match line {
                Some(line) => vec!["--line".into(), line.to_string().into(), path.into()],
                None => vec![path.into()],
            },
            How::File(Line::Plus) => {
                let mut args: Vec<OsString> = Vec::new();
                if self.program.file_stem() == Some(OsStr::new("emacsclient")) {
                    // Without a server, emacsclient starts Emacs itself.
                    args.extend(["-n".into(), "-a".into(), "".into()]);
                }
                if let Some(line) = line {
                    args.push(format!("+{line}").into());
                }
                args.push(path.into());
                args
            }
            How::File(Line::None) => vec![path.into()],
        }
    }
}

/// The openers of this host, as `{"openers": [{"id", "label"}]}`.
pub(super) fn list() -> Value {
    rows(&Host::current())
}

fn rows(host: &Host) -> Value {
    let openers: Vec<Value> = host
        .found()
        .into_iter()
        .map(|found| json!({"id": found.id, "label": found.label}))
        .collect();
    json!({ "openers": openers })
}

/// The command that opens `path` in the opener `id`, or `None` for an opener
/// this host does not have.
pub(super) fn command(id: &str, path: &Path, line: Option<u64>) -> Option<Command> {
    command_on(&Host::current(), id, path, line)
}

fn command_on(host: &Host, id: &str, path: &Path, line: Option<u64>) -> Option<Command> {
    let found = host.found().into_iter().find(|found| found.id == id)?;
    let mut command = Command::new(&found.program);
    command.args(found.args(path, line, host.is_windows));
    Some(command)
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use std::fs;

    fn host(name: &str, is_mac: bool) -> (PathBuf, Host) {
        let dir = std::env::temp_dir().join(format!("vis-openers-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(dir.join("apps")).unwrap();
        fs::create_dir_all(dir.join("bin")).unwrap();
        let host = Host {
            is_mac,
            is_windows: false,
            apps: vec![dir.join("apps")],
            path: vec![dir.join("bin")],
            editor: None,
        };
        (dir, host)
    }

    fn args(command: &Command) -> Vec<String> {
        command
            .get_args()
            .map(|arg| arg.to_string_lossy().into_owned())
            .collect()
    }

    #[test]
    fn a_mac_lists_finder_and_the_apps_it_has() {
        let (dir, host) = host("mac", true);
        let code = dir.join("apps/Visual Studio Code.app/Contents/Resources/app/bin");
        fs::create_dir_all(&code).unwrap();
        fs::write(code.join("code"), "").unwrap();
        fs::create_dir_all(dir.join("apps/Terminal.app")).unwrap();
        let ids: Vec<String> = rows(&host)["openers"]
            .as_array()
            .unwrap()
            .iter()
            .map(|row| row["id"].as_str().unwrap().to_owned())
            .collect();
        assert_eq!(ids, ["finder", "vscode", "terminal"]);

        let file = Path::new("/work/src/main.rs");
        let vscode = command_on(&host, "vscode", file, Some(42)).unwrap();
        assert_eq!(vscode.get_program(), code.join("code").as_os_str());
        assert_eq!(args(&vscode), ["-g", "/work/src/main.rs:42"]);
        let finder = command_on(&host, "finder", file, Some(42)).unwrap();
        assert_eq!(args(&finder), ["-R", "/work/src/main.rs"]);
        let terminal = command_on(&host, "terminal", file, None).unwrap();
        assert_eq!(
            args(&terminal),
            [
                "-a",
                &dir.join("apps/Terminal.app").to_string_lossy(),
                "/work/src"
            ]
        );
        assert!(command_on(&host, "zed", file, None).is_none());
        fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn linux_uses_programs_on_path() {
        let (dir, host) = host("linux", false);
        for name in ["xdg-open", "emacsclient", "zeditor"] {
            fs::write(dir.join("bin").join(name), "").unwrap();
        }
        let file = Path::new("/work/a.py");
        let emacs = command_on(&host, "emacs", file, Some(7)).unwrap();
        assert_eq!(args(&emacs), ["-n", "-a", "", "+7", "/work/a.py"]);
        let zed = command_on(&host, "zed", file, Some(7)).unwrap();
        assert_eq!(args(&zed), ["/work/a.py:7"]);
        let files = command_on(&host, "files", file, Some(7)).unwrap();
        assert_eq!(args(&files), ["/work"]);
        assert!(command_on(&host, "finder", file, None).is_none());
        assert!(command_on(&host, "/bin/sh", file, None).is_none());
        fs::remove_dir_all(&dir).unwrap();
    }
}
