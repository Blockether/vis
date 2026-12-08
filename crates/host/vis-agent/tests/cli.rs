//! Command-line behavior of the launcher: Vis argument errors, flags before
//! `desktop`, and shell completion. Each run has an empty temporary home.
use std::{
    env, fs,
    path::PathBuf,
    process::{Command, Output},
};

struct Home(PathBuf);

impl Home {
    fn new(name: &str) -> Self {
        let root = env::temp_dir().join(format!("vis-agent-cli-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        fs::create_dir_all(&root).unwrap();
        Self(root)
    }

    fn run(&self, args: &[&str]) -> Output {
        Command::new(env!("CARGO_BIN_EXE_vis-agent"))
            .args(args)
            .env_clear()
            .env("HOME", &self.0)
            .env("USERPROFILE", &self.0)
            .env("LOCALAPPDATA", self.0.join("local"))
            .env("PATH", env::var_os("PATH").unwrap_or_default())
            .output()
            .unwrap()
    }
}

impl Drop for Home {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).into_owned()
}

/// `vis-agent --debug desktop --help` is `vis-agent desktop --debug --help`, as in Vis.
#[test]
fn flags_before_desktop_move_after_it() {
    let home = Home::new("desktop");
    let out = home.run(&["--debug", "desktop", "--help"]);
    assert!(out.status.success(), "{}", text(&out.stderr));
    assert!(
        text(&out.stdout).starts_with("Usage: vis-agent desktop"),
        "{}",
        text(&out.stdout)
    );
}

#[test]
fn argument_errors_follow_vis() {
    let home = Home::new("errors");
    let out = home.run(&["rollback", "extra"]);
    assert_eq!(out.status.code(), Some(1));
    assert_eq!(text(&out.stderr), "vis-agent: Usage: vis-agent rollback\n");

    let out = home.run(&["uninstall", "--bogus"]);
    assert_eq!(out.status.code(), Some(1));
    assert!(text(&out.stdout).starts_with("Usage: vis-agent uninstall"));
    assert_eq!(
        text(&out.stderr),
        "vis-agent: uninstall: unknown argument: --bogus\n"
    );

    let out = home.run(&["update", "a", "b"]);
    assert_eq!(
        text(&out.stderr),
        "vis-agent: update: one identifier at a time\n  Run: vis-agent update --list\n"
    );

    let out = home.run(&["update", "main"]);
    assert_eq!(
        text(&out.stderr),
        "vis-agent: 'main' is not a version or a track\n  Run: vis-agent update --list\n"
    );

    // A release ships every part in one archive, so --only is for dev builds.
    let out = home.run(&["update", "release", "--only", "gateway"]);
    assert!(
        text(&out.stderr).starts_with("vis-agent: --only works on the dev track\n"),
        "{}",
        text(&out.stderr)
    );
    // Regression, user report (paraphrased): switch only called update, so it
    // goes. An old habit gets the new form, not the engine help and exit 0.
    let out = home.run(&["switch", "dev"]);
    assert_eq!(out.status.code(), Some(1));
    assert_eq!(
        text(&out.stderr),
        "vis-agent: switch is gone: update takes the track or the version\n  Run: vis-agent update dev\n"
    );
    let out = home.run(&["switch", "list"]);
    assert!(
        text(&out.stderr).ends_with("Run: vis-agent update --list\n"),
        "{}",
        text(&out.stderr)
    );

    let out = home.run(&["update", "dev", "--only", "web"]);
    assert!(
        text(&out.stderr).starts_with("vis-agent: unknown part 'web'\n"),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn completion_scripts_for_each_shell() {
    let home = Home::new("scripts");
    for (shell, marker) in [
        ("bash", "complete -F _vis_agent_complete vis-agent"),
        ("zsh", "#compdef vis-agent"),
        ("fish", "complete -c vis-agent -f"),
        (
            "powershell",
            "Register-ArgumentCompleter -Native -CommandName 'vis-agent'",
        ),
    ] {
        let out = home.run(&["completion", shell]);
        assert!(out.status.success(), "{shell}");
        assert!(text(&out.stdout).contains(marker), "{shell}");
        assert!(text(&out.stdout).contains("__complete"), "{shell}");
    }
    let out = home.run(&["completion", "tcsh"]);
    assert_eq!(out.status.code(), Some(2));
    assert!(text(&out.stderr).contains("unknown shell 'tcsh'"));
}

/// The launcher completes its own commands and the engine tree.
#[test]
fn complete_reads_both_command_trees() {
    let home = Home::new("complete");
    let out = home.run(&["__complete", "="]);
    let words: Vec<String> = text(&out.stdout)
        .lines()
        .map(|l| l.split('\t').next().unwrap_or_default().to_owned())
        .collect();
    for name in ["install", "update", "tui", "sessions", "gateway"] {
        assert!(words.iter().any(|w| w == name), "{name}: {words:?}");
    }
    assert!(!words.iter().any(|w| w == "switch"), "{words:?}");
    let out = home.run(&["__complete", "update", "=be"]);
    assert_eq!(text(&out.stdout), "beta\tNewest published beta.\n");
    let out = home.run(&["__complete", "update", "--only", "=g"]);
    assert_eq!(
        text(&out.stdout),
        "gateway\tBuild only the gateway on the dev track.\n"
    );
    let out = home.run(&["__complete", "providers", "status", "=openai"]);
    assert!(
        text(&out.stdout).starts_with("openai\t"),
        "{}",
        text(&out.stdout)
    );
    // No store yet: no session, and no error.
    let out = home.run(&["__complete", "sessions", "show", "="]);
    assert!(out.status.success());
    assert!(out.stdout.is_empty() && out.stderr.is_empty());
    assert!(!home.0.join(".vis").join("vis.mdb").exists());
}

/// Install writes the completion files that `uninstall` removes again.
#[cfg(unix)]
#[test]
fn completion_blocks_are_removed_on_uninstall() {
    let home = Home::new("blocks");
    let zshrc = home.0.join(".zshrc");
    fs::write(
        &zshrc,
        "export A=1\n# >>> Vis Agent completion >>>\nfpath=(\"$HOME/.zfunc\" $fpath)\n# <<< Vis Agent completion <<<\n",
    )
    .unwrap();
    let script = home.0.join(".zfunc").join("_vis-agent");
    fs::create_dir_all(script.parent().unwrap()).unwrap();
    fs::write(&script, "#compdef vis-agent\n__complete\n").unwrap();
    let out = home.run(&["uninstall", "--yes"]);
    assert!(out.status.success(), "{}", text(&out.stderr));
    assert_eq!(fs::read_to_string(&zshrc).unwrap(), "export A=1\n");
    assert!(!script.exists());
}

#[test]
#[cfg(unix)]
fn completion_install_writes_scripts_and_preserves_profiles() {
    let home = Home::new("completion-install");
    let rc = home.0.join(".bashrc");
    fs::write(&rc, "export KEEP_ME=yes\n").unwrap();
    let profile = home.0.join(".profile");
    fs::write(&profile, "export LOGIN=yes\n").unwrap();
    let out = home.run(&["completion", "install"]);
    assert!(out.status.success(), "{}", text(&out.stderr));
    let script = home
        .0
        .join(".local/share/bash-completion/completions/vis-agent");
    assert!(fs::read_to_string(script).unwrap().contains("__complete"));
    let login = fs::read_to_string(&profile).unwrap();
    assert!(login.starts_with("export LOGIN=yes\n"));
    assert!(login.contains("# >>> Vis Agent completion >>>"));
    assert!(!home.0.join(".bash_profile").exists());
    for (shell, command) in [
        ("bash", ". \"$1\"; complete -p vis-agent"),
        ("sh", ". \"$1\""),
    ] {
        let out = Command::new(shell)
            .args(["-c", command, "completion-test"])
            .arg(&profile)
            .env_remove("BASH_VERSION")
            .output()
            .unwrap();
        assert!(out.status.success(), "{}", text(&out.stderr));
    }
    let first = fs::read_to_string(&rc).unwrap();
    assert!(first.starts_with("export KEEP_ME=yes\n"));
    assert!(first.contains("# >>> Vis Agent completion >>>"));
    assert!(home.run(&["completion", "install"]).status.success());
    assert_eq!(fs::read_to_string(&rc).unwrap(), first);
    let out = home.run(&["__complete", "completion", "=ins"]);
    assert!(text(&out.stdout).starts_with("install\t"));
    let out = home.run(&["uninstall", "--yes"]);
    assert!(out.status.success(), "{}", text(&out.stderr));
    assert_eq!(fs::read_to_string(&rc).unwrap(), "export KEEP_ME=yes\n");
    assert_eq!(fs::read_to_string(&profile).unwrap(), "export LOGIN=yes\n");
}

#[test]
#[cfg(unix)]
fn completion_install_reports_write_errors() {
    let home = Home::new("completion-install-error");
    fs::write(home.0.join(".local"), "blocked").unwrap();
    let out = home.run(&["completion", "install"]);
    assert!(!out.status.success());
    assert!(!out.stderr.is_empty());
}

#[test]
fn completion_install_help_and_bad_arguments_do_not_install() {
    let home = Home::new("completion-install-help");
    let out = home.run(&["completion", "install", "--help"]);
    assert!(out.status.success());
    assert!(text(&out.stdout).contains("Restart your shell"));
    assert!(
        !home
            .run(&["completion", "install", "typo"])
            .status
            .success()
    );
    assert!(!home.0.join(".local").exists());
}
