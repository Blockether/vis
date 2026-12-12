use std::process::{Command, Output};

fn run(args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_vis-tui"))
        .args(args)
        .env_remove("VIS_RUNTIME")
        .output()
        .unwrap()
}

#[test]
fn help_aliases_show_usage_and_options_on_stdout() {
    for arg in ["--help", "-h", "help"] {
        let output = run(&["--ignored-by-help", arg]);
        assert_eq!(output.status.code(), Some(0));
        assert!(output.stderr.is_empty());
        let help = std::str::from_utf8(&output.stdout).unwrap();
        assert!(help.starts_with("vis-agent [--runtime ID] tui "));
        for option in [
            "--gateway",
            "--session-id",
            "--resume",
            "--continue",
            "--check-audio",
        ] {
            assert!(help.contains(option), "{arg}: missing {option}");
        }
        assert!(!help.contains("--ignored-by-help"));
    }
}

#[test]
fn version_aliases_work_without_a_tty() {
    let version = option_env!("VIS_VERSION")
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .unwrap_or(env!("CARGO_PKG_VERSION"));
    for arg in ["--version", "-V", "version"] {
        let output = run(&[arg]);
        assert!(output.status.success());
        assert_eq!(output.stdout, format!("{version}\n").into_bytes());
        assert!(output.stderr.is_empty());
    }
}

#[test]
fn usage_errors_show_the_prefix_and_exit_with_status_two() {
    for (args, first) in [
        (
            &["--gateway", "--help"][..],
            "vis-agent tui: --gateway requires a value",
        ),
        (&["--unknown"][..], "vis-agent: unknown flag: --unknown"),
        (
            &["--session-id"][..],
            "vis-agent: --session-id requires a value",
        ),
        (
            &["-r", "--vanilla"][..],
            "vis-agent: --no-global, --no-project, --vanilla and --extensions apply only to a new session. Do not use them with --session-id, --resume or --continue.",
        ),
    ] {
        let output = run(args);
        assert_eq!(output.status.code(), Some(2));
        assert!(output.stderr.is_empty());
        let text = std::str::from_utf8(&output.stdout).unwrap();
        assert_eq!(text.lines().next(), Some(first));
        assert!(
            text.contains("\nUsage: vis-agent [--runtime ID] tui "),
            "{text}"
        );
    }
}
