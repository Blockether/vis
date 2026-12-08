//! Arguments and help of the commands that this binary owns: install, update,
//! switch, rollback and uninstall. The engine owns every other command.
use std::collections::BTreeMap;

pub(crate) const INSTALL_HELP: &str = "\
Usage: vis-agent install [--install-dir DIR] [--track release|beta|dev]
                         [--version vX.Y.Z|beta-<commit>] [--edition vis-micro|vis]
                         [--components LIST] [--runtimes LIST]
                         [--keep-gateway] [--no-modify-path]
                         [--apparmor|--no-apparmor]

Install the vis-agent command and the newest complete release of its track.
  --install-dir DIR  folder of the command. The default is VIS_INSTALL_DIR,
                     else ~/.local/bin (%LOCALAPPDATA%\\Vis\\bin on Windows).
  --track NAME       release (default), beta, or dev (build main with Cargo).
  --version TAG      exactly that release (vX.Y.Z) or published beta
                     (beta-<commit>). It never falls back to another build.
  --edition NAME     vis-micro (no local inference) or vis (local inference).
                     The default is the edition of this binary.
  --components LIST  tui, web and desktop separated by commas, all, or none.
                     The default is tui,web, or the earlier selection.
  --runtimes LIST    all bundled runtime packages (default), none, or IDs.
  --no-modify-path   do not add the folder to PATH.
  --apparmor         on Linux, when AppArmor refuses user namespaces, add a
                     profile for the Vis engine with sudo, without a question.
  --no-apparmor      do not add it. The default asks on a terminal.
Each archive must match the SHA256SUMS of its release before it is unpacked.
State and bundles live in $VIS_HOME/install (default ~/.vis/install,
%LOCALAPPDATA%\\Vis\\install on Windows).
";

pub(crate) const UPDATE_HELP: &str = "\
Usage: vis-agent update|upgrade [vX.Y.Z|beta-<commit>|latest] [--track release|beta|dev]
                               [--edition vis-micro|vis] [--keep-gateway]
                               [--components LIST] [--runtimes LIST]
  `upgrade` is an alias of `update`.
  --track NAME  release  newest complete stable release
                beta     newest published beta
                dev      newest main source, built here with Cargo
                Without --track, the update stays on the recorded track
                (release when none is recorded).
  vX.Y.Z        install that version on the release track only.
  beta-<commit> install exactly that published beta. A missing, incomplete or
                unverified beta stops the update.
  --keep-gateway
                leave a running gateway alone. Otherwise an idle managed gateway
                is released before its runtime is replaced. Busy or user-owned
                gateways are never stopped.
  --components LIST
                optional parts: tui, web and desktop separated by commas, all,
                or none. Each update keeps the last selection.
  --runtimes LIST
                copy all bundled runtime packages (default), none, or IDs.
  The update replaces this command too. vis-agent rollback selects the
  preceding build. Each download must match the SHA256SUMS of its release.
";

pub(crate) const SWITCH_HELP: &str = "\
Usage: vis-agent switch list
       vis-agent switch <identifier> [--keep-gateway] [--components LIST] [--runtimes LIST]

  list           Show the installed build and every identifier you can select.
  release        Newest complete stable release.
  beta           Newest published beta.
  dev            Newest main source, built here with Cargo.
  vX.Y.Z         That stable release.
  beta-<commit>  That published beta build.
  <commit>       The published beta of that commit: 7 to 40 hex characters.

  A switch installs the build it names and records the selection, so later
  launches and updates use it.
";

pub(crate) const ROLLBACK_HELP: &str = "\
Usage: vis-agent rollback
  Select the preceding build again. A running gateway keeps its build until it stops.
";

pub(crate) const APPARMOR_HELP: &str = "\
Usage: vis-agent apparmor
  On Linux, add or refresh the AppArmor profile that lets the Vis jail make
  user namespaces. Ubuntu 23.10 and later need it when
  kernel.apparmor_restrict_unprivileged_userns is 1. It runs sudo tee and
  sudo apparmor_parser. vis-agent doctor tells when the profile is needed.
";

pub(crate) const UNINSTALL_HELP: &str = "\
Usage: vis-agent uninstall [--yes] [--keep-data] [--dry-run]
  Remove Vis from this computer. It stops the gateway, then removes the
  vis-agent command, its bundles, the desktop app copies and data, the PATH
  entry that the installer added, and $VIS_HOME (sessions, configuration and
  credentials).
  --yes        do not ask first. A run without a terminal needs it.
  --keep-data  keep $VIS_HOME data and the desktop app data. Remove only the
               installation (the command and $VIS_HOME/install).
  --dry-run    show what the command removes, and change nothing.
";

/// The section that `vis-agent help` adds after the engine help.
pub(crate) const HELP_SECTION: &str = "
INSTALLATION
  install          Install the vis-agent command and a release (install --help)
  update           Install the newest build of the track, and this command with it
  switch           Select a release, a beta or the dev track (switch list)
  rollback         Select the preceding build again
  uninstall        Remove Vis from this computer
  apparmor         Let the Linux jail make user namespaces under AppArmor
  tui              Open the terminal client with a local gateway
  desktop          Open the Companion desktop app (desktop --help)
";

use vis_gateway::vis_cli::completion::Extra;

/// The commands of this binary for shell completion. The engine adds its own tree.
pub(crate) const COMPLETION: &[Extra] = &[
    Extra {
        name: "install",
        doc: "Install the vis-agent command and a release",
        values: INSTALL.values,
        flags: INSTALL.flags,
        positional: None,
    },
    Extra {
        name: "update",
        doc: "Install the newest build of the track, and this command with it",
        values: UPDATE.values,
        flags: UPDATE.flags,
        positional: None,
    },
    Extra {
        name: "upgrade",
        doc: "Install the newest build of the track (alias of update)",
        values: UPDATE.values,
        flags: UPDATE.flags,
        positional: None,
    },
    Extra {
        name: "switch",
        doc: "Select a release, a beta or the dev track",
        values: SWITCH.values,
        flags: SWITCH.flags,
        positional: Some("switch"),
    },
    Extra {
        name: "rollback",
        doc: "Select the preceding build again",
        values: &[],
        flags: &[],
        positional: None,
    },
    Extra {
        name: "uninstall",
        doc: "Remove Vis from this computer",
        values: UNINSTALL.values,
        flags: UNINSTALL.flags,
        positional: None,
    },
    Extra {
        name: "apparmor",
        doc: "Let the Linux jail make user namespaces under AppArmor",
        values: &[],
        flags: &[],
        positional: None,
    },
    Extra {
        name: "tui",
        doc: "Open the terminal client with a local gateway",
        values: &[
            "gateway",
            "gateway-token",
            "runtime",
            "session-id",
            "extensions",
            "tools",
        ],
        flags: &[
            "resume",
            "continue",
            "check-audio",
            "no-global",
            "no-project",
            "vanilla",
            "debug",
            "version",
        ],
        positional: None,
    },
    Extra {
        name: "desktop",
        doc: "Open the Companion desktop app",
        values: DESKTOP.values,
        flags: DESKTOP.flags,
        positional: None,
    },
    Extra {
        name: "completion",
        doc: "Write the shell completion script",
        values: &[],
        flags: &[],
        positional: Some("shells"),
    },
];

#[derive(Clone, Copy)]
pub(crate) struct Spec {
    pub(crate) values: &'static [&'static str],
    pub(crate) flags: &'static [&'static str],
    pub(crate) positional: usize,
}

#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct Parsed {
    pub(crate) values: BTreeMap<String, String>,
    pub(crate) flags: Vec<String>,
    pub(crate) positional: Vec<String>,
    pub(crate) help: bool,
}

impl Parsed {
    pub(crate) fn value(&self, name: &str) -> Option<&str> {
        self.values.get(name).map(String::as_str)
    }

    pub(crate) fn flag(&self, name: &str) -> bool {
        self.flags.iter().any(|flag| flag == name)
    }
}

/// Take `--name`, `--name value` or `--name=value`. False when `spec` does not know it.
fn long_option<'a>(
    command: &str,
    name: &str,
    rest: &mut impl Iterator<Item = &'a String>,
    spec: Spec,
    parsed: &mut Parsed,
) -> Result<bool, Vec<String>> {
    let (name, inline) = name
        .split_once('=')
        .map_or((name, None), |(n, v)| (n, Some(v)));
    if spec.values.contains(&name) {
        let value = inline.map_or_else(|| rest.next().cloned().unwrap_or_default(), str::to_owned);
        if value.is_empty() {
            return Err(vec![format!("{command}: --{name} needs a value")]);
        }
        parsed.values.insert(name.to_owned(), value);
        return Ok(true);
    }
    if spec.flags.contains(&name) && inline.is_none() {
        parsed.flags.push(name.to_owned());
        return Ok(true);
    }
    Ok(false)
}

pub(crate) fn parse(command: &str, args: &[String], spec: Spec) -> Result<Parsed, Vec<String>> {
    let mut parsed = Parsed::default();
    let mut iter = args.iter();
    while let Some(arg) = iter.next() {
        if matches!(arg.as_str(), "-h" | "--help") {
            parsed.help = true;
            continue;
        }
        if let Some(name) = arg.strip_prefix("--")
            && long_option(command, name, &mut iter, spec, &mut parsed)?
        {
            continue;
        }
        if arg == "-y" && spec.flags.contains(&"yes") {
            parsed.flags.push("yes".to_owned());
            continue;
        }
        // Vis words these errors for each command.
        match command {
            "rollback" => return Err(vec!["Usage: vis-agent rollback".to_owned()]),
            "uninstall" => return Err(vec![format!("uninstall: unknown argument: {arg}")]),
            _ => {}
        }
        if arg.starts_with('-') {
            return Err(vec![
                format!("{command}: unknown option {arg}"),
                format!("Run: vis-agent {command} --help"),
            ]);
        }
        if parsed.positional.len() >= spec.positional {
            let mut lines = vec![format!("{command}: one identifier at a time")];
            if command == "switch" {
                lines.push("Run: vis-agent switch list".to_owned());
            }
            return Err(lines);
        }
        parsed.positional.push(arg.clone());
    }
    Ok(parsed)
}

pub(crate) const INSTALL: Spec = Spec {
    values: &[
        "install-dir",
        "track",
        "version",
        "edition",
        "components",
        "runtimes",
    ],
    flags: &["keep-gateway", "no-modify-path", "apparmor", "no-apparmor"],
    positional: 0,
};

pub(crate) const UPDATE: Spec = Spec {
    values: &["track", "edition", "components", "runtimes"],
    flags: &["keep-gateway"],
    positional: 1,
};

pub(crate) const SWITCH: Spec = Spec {
    values: &["components", "runtimes"],
    flags: &["keep-gateway"],
    positional: 1,
};

pub(crate) const UNINSTALL: Spec = Spec {
    values: &[],
    flags: &["yes", "keep-data", "dry-run"],
    positional: 0,
};

pub(crate) const DESKTOP: Spec = Spec {
    values: &["track", "gateway", "gateway-token"],
    flags: &["update", "no-gateway", "debug", "verbose"],
    positional: 0,
};

pub(crate) const NONE: Spec = Spec {
    values: &[],
    flags: &[],
    positional: 0,
};

#[cfg(test)]
mod tests {
    use super::*;

    fn args(text: &str) -> Vec<String> {
        text.split_whitespace().map(str::to_owned).collect()
    }

    #[test]
    fn values_flags_and_positionals() {
        let parsed = parse(
            "update",
            &args("v0.2.0 --track=release --components tui --keep-gateway"),
            UPDATE,
        )
        .unwrap();
        assert_eq!(parsed.positional, ["v0.2.0"]);
        assert_eq!(parsed.value("track"), Some("release"));
        assert_eq!(parsed.value("components"), Some("tui"));
        assert!(parsed.flag("keep-gateway"));
        for text in ["v1 v2", "--nope", "--track", "--keep-gateway=1"] {
            assert!(parse("update", &args(text), UPDATE).is_err(), "{text}");
        }
        assert!(parse("update", &args("-h"), UPDATE).unwrap().help);
        assert!(
            parse("uninstall", &args("-y --dry-run"), UNINSTALL)
                .unwrap()
                .flag("yes")
        );
    }

    /// The argument errors of Vis for rollback, uninstall and switch.
    #[test]
    fn errors_follow_vis() {
        for (command, text, spec, expected) in [
            (
                "rollback",
                "extra",
                NONE,
                &["Usage: vis-agent rollback"][..],
            ),
            ("rollback", "--x", NONE, &["Usage: vis-agent rollback"][..]),
            (
                "uninstall",
                "--bogus",
                UNINSTALL,
                &["uninstall: unknown argument: --bogus"][..],
            ),
            (
                "switch",
                "a b",
                SWITCH,
                &[
                    "switch: one identifier at a time",
                    "Run: vis-agent switch list",
                ][..],
            ),
        ] {
            assert_eq!(
                parse(command, &args(text), spec).unwrap_err(),
                expected,
                "{command} {text}"
            );
        }
    }
}
