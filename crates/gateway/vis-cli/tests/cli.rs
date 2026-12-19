use vis_cli::{
    Command, GatewayClient, GatewayCommand, Globals, Local, LocalCommand, Output, dispatch, parse,
};

struct Stub;
impl GatewayClient for Stub {
    fn execute(&mut self, _: &Globals, _: GatewayCommand, _: vis_cli::Arguments) -> Output {
        Output::unimplemented()
    }
}
impl Local for Stub {
    fn execute(&mut self, _: &Globals, _: LocalCommand, _: vis_cli::Arguments) -> Output {
        Output::unimplemented()
    }
}

fn invoke(args: &[&str]) -> Output {
    let (globals, command) = parse(args.iter().map(|arg| (*arg).into()));
    dispatch(&globals, command, "dev", &mut Stub, &mut Stub)
}

#[test]
fn infer_is_a_gateway_command_and_keeps_repeated_image_paths() {
    let (globals, command) = parse(
        [
            "--gateway",
            "localhost:8080",
            "infer",
            "--model",
            "d1-3B",
            "--task",
            "intent",
            "--state=--debug",
            "--image",
            "first photo.png",
            "--image",
            "second.jpg",
        ]
        .into_iter()
        .map(str::to_owned),
    );
    let Command::Gateway(GatewayCommand::Domain(["infer"]), args) = command else {
        panic!("expected a gateway command, got {command:?}");
    };
    assert_eq!(globals.gateway.as_deref(), Some("localhost:8080"));
    assert!(!globals.debug);
    assert_eq!(args.value("model"), Some("d1-3B"));
    assert_eq!(args.value("state"), Some("--debug"));
    assert_eq!(args.repeated("image"), ["first photo.png", "second.jpg"]);
}

#[test]
fn infer_help_is_generated_from_its_command_spec() {
    assert_eq!(
        invoke(&["infer", "--help"]),
        Output::stdout(include_str!("fixtures/infer-help.txt")),
    );
}

#[test]
fn infer_reports_a_missing_flag_value() {
    let output = invoke(&["infer", "--image", "--task", "intent", "--audio"]);
    assert_eq!(output.code, 2);
    assert!(output.stdout.contains("--image needs a value"));
    let output = invoke(&["infer", "--audio", "a.wav", "--audio", "b.wav"]);
    assert_eq!(output.code, 2);
    assert!(output.stdout.contains("Use --audio once"));
}

#[test]
fn version_uses_the_supplied_build_version() {
    assert_eq!(
        invoke(&["--version"]),
        Output::stdout(include_str!("fixtures/version.txt"))
    );
}

#[test]
fn pinned_usage_errors_use_the_correct_stream() {
    let help = include_str!("fixtures/status-help.txt");
    let cases = [
        (
            &["gateway", "status", "--json"][..],
            format!(
                "Unknown flag: --json\n\nAccepted flags: --db\n\nAlso accepted: --help, -h.\n\n{help}"
            ),
        ),
        (
            &["gateway", "status", "extra"][..],
            format!("Unexpected argument: extra\n\n{help}"),
        ),
        (
            &["gateway", "sttaus", "--help"][..],
            format!(
                "Unknown command: vis-agent gateway sttaus\n\n{}",
                invoke(&["gateway", "--help"]).stdout
            ),
        ),
        (
            &["sesions"][..],
            format!(
                "{}\nUnknown command: sesions\nTo run a prompt: vis-agent -p \"prompt\"\n",
                include_str!("fixtures/root-help.txt")
            ),
        ),
        (
            &["update"][..],
            String::from(
                "vis-agent: `update` is handled by the vis-agent command itself, not by the engine.\nRun it through the launcher on your PATH: vis-agent update\n",
            ),
        ),
    ];
    for (argv, stdout) in cases {
        assert_eq!(
            invoke(argv),
            Output {
                stdout,
                code: 2,
                ..Output::default()
            },
            "{argv:?}"
        );
    }
    assert_eq!(
        invoke(&["doctor", "--days", "abc"]),
        Output::user_error("--days expects a whole number, got: abc")
    );
    let one_shot = invoke(&["-p", "--model", "--json", "--code", "task"]);
    assert_eq!(one_shot.code, 2);
    assert!(one_shot.stdout.is_empty());
    assert_eq!(
        one_shot.stderr,
        "vis-agent: --model needs a value (got --json)\nvis-agent: name one output mode, not --code and --json\n  See the flag list:            vis-agent --help\n"
    );
    assert_eq!(invoke(&["sessions", "show", "id"]), Output::unimplemented());
}

#[test]
fn global_selectors_and_child_arguments_stay_separate() {
    let (globals, command) = parse(
        [
            "--gateway=server",
            "__launch",
            "desktop",
            "--runtime",
            "sample-2",
            "--",
            "vis-desktop",
            "--gateway",
            "another",
            "-h",
        ]
        .into_iter()
        .map(str::to_owned),
    );
    assert_eq!(globals.gateway.as_deref(), Some("server"));
    assert_eq!(globals.runtime.as_deref(), Some("sample-2"));
    let Command::Gateway(GatewayCommand::Desktop, args) = command else {
        panic!("expected desktop helper")
    };
    assert_eq!(
        args.raw,
        ["--", "vis-desktop", "--gateway", "another", "-h"]
    );
}

#[test]
fn python_alias_is_not_a_command() {
    let out = invoke(&["python", "--version"]);
    assert_eq!(out.code, 2);
    assert!(out.stdout.contains("Unknown command: python --version"));
    assert_eq!(invoke(&["python", "--help"]).code, 2);
}

#[test]
fn one_shot_keeps_resume_options_and_literal_prompt_separate() {
    let (globals, command) = parse(
        [
            "--runtime=sample-2",
            "-p",
            "--session-id",
            "s",
            "--tools",
            "-tool",
            "--",
            "--json",
            "output",
        ]
        .map(str::to_owned),
    );
    assert_eq!(globals.runtime.as_deref(), Some("sample-2"));
    let Command::Local(LocalCommand::OneShot, args) = command else {
        panic!("expected one shot")
    };
    assert_eq!(args.value("prompt"), Some("--json output"));
    assert_eq!(args.value("tools"), Some("-tool"));
    assert!(args.flag("persist"));
    let error = invoke(&["-p", "--session-id", "s", "--vanilla", "task"]);
    assert_eq!(error.code, 2);
    assert!(error.stderr.starts_with("vis-agent: --no-global, --no-project, --vanilla and --extensions apply only to a new session; do not use them with --session-id\n"));
}

#[test]
fn runtime_accepts_only_package_management() {
    for tail in [
        "python --version",
        "-- python",
        "--review sample",
        "--approve sample digest",
    ] {
        let cmd = format!("runtime {tail}");
        let (_, parsed) = parse(cmd.split_whitespace().map(str::to_owned));
        assert!(
            matches!(parsed, Command::Display(Output { code: 2, .. })),
            "{cmd}"
        );
    }
    for verb in ["install", "list", "update", "remove"] {
        let (_, cmd) = parse(["runtime", verb, "arg"].map(str::to_owned));
        let Command::Local(LocalCommand::Domain(path), args) = cmd else {
            panic!("expected runtime {verb}");
        };
        assert_eq!(path, ["runtime", verb]);
        assert_eq!(args.raw, ["arg"]);
    }
    assert_eq!(invoke(&["--runtime", "bad/runtime", "version"]).code, 2);
}

/// Vis reads a word after `sessions`, `projects` or `automations` as a
/// subcommand, and refuses one that does not exist.
#[test]
fn runnable_parent_refuses_an_unknown_subcommand() {
    let out = invoke(&["sessions", "lsit", "now"]);
    assert_eq!(out.code, 2);
    assert!(
        out.stdout
            .starts_with("Unknown command: vis-agent sessions lsit now\n\n"),
        "{}",
        out.stdout
    );
    assert!(
        out.stdout
            .ends_with(include_str!("fixtures/sessions-help.txt"))
    );
    let out = invoke(&["automations", "bogus"]);
    assert_eq!(out.code, 2);
    assert!(
        out.stdout
            .starts_with("Unknown command: vis-agent automations bogus\n\n")
    );
    let out = invoke(&["automations", "--json", "bogus"]);
    assert!(
        out.stdout
            .starts_with("Unknown command: vis-agent automations bogus\n\n")
    );
    let out = invoke(&["automations", "bogus", "--zz"]);
    assert!(out.stdout.starts_with("Unknown flag: --zz\n"));
}

#[test]
fn decision_download_accepts_an_optional_model_and_license_flag() {
    for (tail, model, accepted) in [
        (&[][..], None, false),
        (&["--model", "d1-3B"][..], Some("d1-3B"), false),
        (
            &["--model", "d1-omni-600M", "--accept-license"][..],
            Some("d1-omni-600M"),
            true,
        ),
    ] {
        let (_, command) = parse(
            ["decisions", "models", "download"]
                .into_iter()
                .chain(tail.iter().copied())
                .map(str::to_owned),
        );
        let Command::Local(LocalCommand::Domain(["decisions", "models", "download"]), args) =
            command
        else {
            panic!("expected local decision download, got {command:?}");
        };
        assert_eq!(args.value("model"), model);
        assert_eq!(args.flag("accept-license"), accepted);
    }
}

#[test]
fn gateway_only_manages_the_daemon() {
    let help = invoke(&["gateway", "--help"]);
    assert_eq!(help.code, 0);
    let menu = help.stdout.split_once("SUBCOMMANDS\n").unwrap().1;
    let names: Vec<_> = menu
        .lines()
        .take_while(|line| !line.is_empty())
        .filter_map(|line| line.split_whitespace().next())
        .collect();
    assert_eq!(names, ["start", "status", "stop", "pair"]);
    for client in ["tui", "desktop", "web"] {
        assert_eq!(invoke(&["gateway", client]).code, 2);
        assert_eq!(invoke(&["gateway", client, "--help"]).code, 2);
    }
}

#[test]
fn the_launcher_passes_desktop_arguments_to_the_child() {
    let (_, command) =
        parse(["__launch", "desktop", "--", "open", "-W", "Vis.app"].map(str::to_owned));
    let Command::Gateway(GatewayCommand::Desktop, args) = command else {
        panic!("expected desktop helper")
    };
    assert_eq!(args.raw, ["--", "open", "-W", "Vis.app"]);
    assert!(!invoke(&["--help"]).stdout.contains("__launch"));
}
