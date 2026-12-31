use vis_cli::{
    Command, GatewayClient, GatewayCommand, Globals, Local, LocalCommand, Name, Output, Runtime,
    dispatch, parse,
};

#[test]
fn status_native_is_exclusive() {
    let (_, parsed) = parse(["gateway", "status", "--native"].map(str::to_owned));
    assert!(
        matches!(parsed, Command::Gateway(GatewayCommand::Status, args) if args.flag(Name::Native))
    );
    for args in [
        ["gateway", "status", "--native", "--db", "store"],
        ["--gateway", "remote", "gateway", "status", "--native"],
        [
            "--gateway-token",
            "redact-me",
            "gateway",
            "status",
            "--native",
        ],
    ] {
        let (_, parsed) = parse(args.map(str::to_owned));
        assert!(
            matches!(parsed, Command::Display(out) if out.code != 0 && !out.stderr.contains("redact-me"))
        );
    }
}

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
    let Command::Gateway(GatewayCommand::Infer, args) = command else {
        panic!("expected a gateway command, got {command:?}");
    };
    assert_eq!(globals.gateway.as_deref(), Some("localhost:8080"));
    assert!(!globals.debug);
    assert_eq!(args.value(Name::Model), Some("d1-3B"));
    assert_eq!(args.value(Name::State), Some("--debug"));
    let images: Vec<_> = args.repeated(Name::Image).collect();
    assert_eq!(images, ["first photo.png", "second.jpg"]);
}

#[test]
fn local_identity_commands_require_one_database_path() {
    for (verb, expected) in [
        ("activate", LocalCommand::Activate),
        ("recover", LocalCommand::Recover),
    ] {
        let (_, parsed) = parse(["gateway", verb, "--db=/local path/vis.mdb"].map(str::to_owned));
        let Command::Local(command, args) = parsed else {
            panic!("expected a local command, got {parsed:?}");
        };
        assert_eq!(command, expected);
        assert_eq!(args.value(Name::Db), Some("/local path/vis.mdb"));
        for tail in [
            &[][..],
            &["--db"],
            &["--db="],
            &["--db", "a", "--db", "b"],
            &["--db", "a", "--exchange", "b"],
        ] {
            let argv: Vec<_> = ["gateway", verb]
                .into_iter()
                .chain(tail.iter().copied())
                .collect();
            assert_eq!(invoke(&argv).code, 2, "{argv:?}");
        }
        let help = invoke(&["gateway", verb, "--help"]);
        assert_eq!(help.code, 0);
        assert!(
            help.stdout
                .contains(&format!("vis-agent gateway {verb} --db PATH"))
        );
        assert!(help.stdout.contains("(required)"));
    }
}

#[test]
fn pairing_keeps_the_legacy_route_and_accepts_an_offline_exchange() {
    let (globals, command) = parse(
        [
            "--gateway",
            "server",
            "gateway",
            "pair",
            "--advertise",
            "proxy",
        ]
        .map(str::to_owned),
    );
    let Command::Gateway(GatewayCommand::Pair, args) = command else {
        panic!("expected legacy pair, got {command:?}");
    };
    assert_eq!(globals.gateway.as_deref(), Some("server"));
    assert_eq!(args.value(Name::Advertise), Some("proxy"));
    assert!(!args.flag(Name::Exchange));

    let (_, command) = parse(
        [
            "gateway",
            "pair",
            "--exchange",
            "owner exchange",
            "--db",
            "local.mdb",
        ]
        .map(str::to_owned),
    );
    let Command::Gateway(GatewayCommand::Pair, args) = command else {
        panic!("expected pair with exchange, got {command:?}");
    };
    assert_eq!(args.value(Name::Exchange), Some("owner exchange"));
    assert_eq!(args.value(Name::Db), Some("local.mdb"));

    let (_, native) = parse(
        [
            "gateway",
            "pair",
            "--native",
            "--db",
            "a",
            "--exchange",
            "b",
        ]
        .map(str::to_owned),
    );
    assert!(matches!(native, Command::Gateway(GatewayCommand::Pair, _)));
    for tail in [
        &["--native"][..],
        &["--native", "--db", "a"],
        &["--native", "--exchange", "b"],
        &["--exchange", "x"][..],
        &["--exchange", "x", "--db"],
        &["--exchange=", "--db", "d"],
        &["--exchange=x", "--db", "d", "--advertise", "proxy"],
        &["--db", "d", "--exchange", "x", "--exchange=y"],
    ] {
        let argv: Vec<_> = ["gateway", "pair"]
            .into_iter()
            .chain(tail.iter().copied())
            .collect();
        assert_eq!(invoke(&argv).code, 2, "{argv:?}");
    }
    let help = invoke(&["gateway", "pair", "--help"]);
    assert_eq!(help.code, 0);
    assert!(help.stdout.contains("--db PATH --exchange PATH"));
}

#[test]
fn offline_identity_errors_do_not_echo_secret_arguments() {
    let secret = "do-not-print-this";
    for base in [
        &["gateway", "activate", "--db", "local.mdb"][..],
        &["gateway", "recover", "--db", "local.mdb"],
        &["gateway", "pair", "--db", "local.mdb", "--exchange=x"],
    ] {
        let inline = format!("--passphrase={secret}");
        let unknown = format!("--{secret}");
        for tail in [
            &["--gateway", secret][..],
            &["--gateway-token", secret],
            &["--runtime", "do-not-print-this!"],
            &["--passphrase", secret],
            &[inline.as_str()],
            &[unknown.as_str()],
            &[secret],
            &["--", secret],
        ] {
            let argv: Vec<_> = base.iter().chain(tail).copied().collect();
            let out = invoke(&argv);
            assert_eq!(out.code, 2);
            assert!(!out.stdout.contains(secret));
            assert!(!out.stderr.contains(secret));
        }
    }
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
fn pinned_usage_errors_use_the_correct_stream() {
    let help = include_str!("fixtures/status-help.txt");
    let cases = [
        (
            &["gateway", "status", "--json"][..],
            format!(
                "Unknown flag: --json\n\nAccepted flags: --db, --native\n\nAlso accepted: --help, -h.\n\n{help}"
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
fn one_shot_keeps_resume_options_and_literal_prompt_separate() {
    let (globals, command) = parse(
        [
            "--runtime=sample-2",
            "-p",
            "--session-id",
            "s",
            "--name",
            "sample",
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
    assert_eq!(args.value(Name::Prompt), Some("--json output"));
    assert_eq!(args.value(Name::Name), Some("sample"));
    assert!(args.flag(Name::Persist));
    let error = invoke(&["-p", "--session-id", "s", "--vanilla", "task"]);
    assert_eq!(error.code, 2);
    assert!(error.stderr.starts_with("vis-agent: --no-global, --no-project, --vanilla and --plugins apply only to a new session; do not use them with --session-id\n"));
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
    for (verb, runtime) in [
        ("install", Runtime::Install),
        ("list", Runtime::List),
        ("update", Runtime::Update),
        ("remove", Runtime::Remove),
    ] {
        let (_, cmd) = parse(["runtime", verb, "arg"].map(str::to_owned));
        let Command::Local(LocalCommand::Runtime(run), args) = cmd else {
            panic!("expected runtime {verb}");
        };
        assert_eq!(run, runtime);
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
        let Command::Local(LocalCommand::DecisionDownload, args) = command else {
            panic!("expected local decision download, got {command:?}");
        };
        assert_eq!(args.value(Name::Model), model);
        assert_eq!(args.flag(Name::AcceptLicense), accepted);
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

#[test]
fn the_words_of_a_group_pick_its_commands() {
    use vis_cli::{
        AutomationAction as Row, Automations, Mcp, McpAction, Plugin, Projects, Providers,
        SessionAction, Sessions, Speech,
    };
    let gateway = |line: &str, expected: GatewayCommand| {
        let (_, command) = parse(line.split(' ').map(str::to_owned));
        assert!(
            matches!(&command, Command::Gateway(found, _) if *found == expected),
            "{line}: {command:?}"
        );
    };
    for (line, command) in [
        ("automations list", Automations::List),
        ("automations create a.json", Automations::Create),
        ("automations show a", Automations::On(Row::Show)),
        ("automations run a", Automations::On(Row::Run)),
        ("automations pause a", Automations::On(Row::Pause)),
        ("automations resume a", Automations::On(Row::Resume)),
        ("automations delete a", Automations::On(Row::Delete)),
    ] {
        gateway(line, GatewayCommand::Automations(command));
    }
    for (line, command) in [
        ("providers list", Providers::List),
        ("providers status", Providers::Status),
        ("providers limits", Providers::Limits),
        ("providers auth", Providers::Auth),
        ("providers logout", Providers::Logout),
    ] {
        gateway(line, GatewayCommand::Providers(command));
    }
    for (line, command) in [
        ("speech models status", Speech::ModelStatus),
        ("speech models download", Speech::ModelDownload),
        ("speech voices", Speech::Voices),
        ("speech say a", Speech::Say),
        ("speech transcribe a.wav", Speech::Transcribe),
    ] {
        gateway(line, GatewayCommand::Speech(command));
    }
    for (line, command) in [
        ("mcp enable a", McpAction::Enable),
        ("mcp disable a", McpAction::Disable),
        (
            "mcp auth-complete a --flow-id f --input b",
            McpAction::AuthComplete,
        ),
        ("mcp start a", McpAction::Start),
        ("mcp kill a", McpAction::Kill),
        ("mcp auth-start a", McpAction::AuthStart),
        ("mcp auth-poll a --flow-id f", McpAction::AuthPoll),
        ("mcp auth-cancel a --flow-id f", McpAction::AuthCancel),
        ("mcp auth-logout a", McpAction::AuthLogout),
    ] {
        gateway(line, GatewayCommand::Mcp(Mcp::Act(command)));
    }
    let local = |line: &str, expected: LocalCommand| {
        let (_, command) = parse(line.split(' ').map(str::to_owned));
        assert!(
            matches!(&command, Command::Local(found, _) if *found == expected),
            "{line}: {command:?}"
        );
    };
    for (line, command) in [
        ("sessions list", Sessions::List),
        ("sessions search a", Sessions::Search),
        ("sessions import a", Sessions::Import),
        ("sessions show a", Sessions::On(SessionAction::Show)),
        ("sessions fork a", Sessions::On(SessionAction::Fork)),
        ("sessions export a", Sessions::On(SessionAction::Export)),
        ("sessions delete a", Sessions::On(SessionAction::Delete)),
    ] {
        local(line, LocalCommand::Sessions(command));
    }
    for (line, command) in [
        ("projects list", Projects::List),
        ("projects delete a", Projects::Delete),
    ] {
        local(line, LocalCommand::Projects(command));
    }
    for (line, command) in [
        ("plugin list", Plugin::List),
        ("plugin install a", Plugin::Install),
        ("plugin remove a", Plugin::Remove),
        ("plugin update a", Plugin::Update),
        ("plugin sync", Plugin::Sync),
    ] {
        local(line, LocalCommand::Plugin(command));
    }
}

#[test]
fn one_plugin_command_for_gateway_panels_and_reviewed_sources() {
    for line in [
        "plugin install ./notice.visplugin --trust",
        "plugin install https://example.invalid/notice.visplugin?key=a%2Fb --trust",
        "plugin update https://example.invalid/download --trust --sha256 abc",
        "plugin install https://example.invalid/notice.json --trust",
        "plugin update https://example.invalid/notice.json?sig=secret --trust",
        "plugin list --panel",
        "plugin remove notice --panel",
        "plugin install example/repo --revision abc --trust",
        "plugin update example/repo --revision def --trust",
    ] {
        let (_, cmd) = vis_cli::parse(line.split_whitespace().map(str::to_owned));
        assert!(matches!(cmd, vis_cli::Command::Local(_, _)), "{line}");
    }
    for line in [
        "extension install hello",
        "ext list",
        "plugin requests",
        "plugin approve example/repo",
        "plugin versions example/repo",
        "plugin install https://example.invalid/notice.json --panel --trust",
        "plugin update https://example.invalid/notice.json --panel --trust",
        "plugin install example/repo --version 1.0.0",
    ] {
        let (_, cmd) = vis_cli::parse(line.split_whitespace().map(str::to_owned));
        assert!(
            matches!(cmd, vis_cli::Command::Display(ref out) if out.code != 0),
            "{line}"
        );
    }
}
