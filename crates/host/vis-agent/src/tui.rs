//! Arguments of the engine and the terminal client. These functions do no I/O.

/// Launcher flags. They come before the command word.
const LAUNCHER_FLAGS: [&str; 2] = ["--measure", "--stream-trace"];

/// What to run for one invocation.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Launch {
    /// Run the engine with these arguments.
    Engine(Vec<String>),
    /// Run the terminal client through the engine: `gateway tui -- <tui> ARGS`.
    /// `before` goes before `gateway` (the session runtime), `after` after the client.
    LocalTui {
        before: Vec<String>,
        after: Vec<String>,
    },
    /// Run the terminal client alone, for a remote gateway or an information flag.
    RemoteTui(Vec<String>),
}

/// Environment values that the launcher flags set.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(crate) struct Flags {
    pub(crate) measure: bool,
    pub(crate) stream_trace: bool,
}

/// Set the environment flag of a launcher flag. False for another word.
fn launcher_flag(arg: &str, flags: &mut Flags) -> bool {
    match arg {
        "--measure" => flags.measure = true,
        "--stream-trace" => flags.stream_trace = true,
        flag if LAUNCHER_FLAGS.contains(&flag) => {}
        _ => return false,
    }
    true
}

/// The flags before the command word: the gateway flags, the runtime, and the rest.
#[derive(Default)]
struct Leading {
    gateway: Vec<String>,
    runtime: Vec<String>,
}

/// The number of words that one leading flag at `args[0]` takes, or 0 for the command word.
fn leading_flag(args: &[String], leading: &mut Leading, flags: &mut Flags) -> usize {
    let (Some(arg), value) = (args.first(), args.get(1)) else {
        return 0;
    };
    match arg.as_str() {
        "--runtime" => match value {
            Some(value) if !value.starts_with('-') => {
                leading.runtime.extend([arg.clone(), value.clone()]);
                2
            }
            _ => 0,
        },
        "--gateway" | "--gateway-token" => value.map_or(0, |value| {
            leading.gateway.extend([arg.clone(), value.clone()]);
            2
        }),
        "--debug" | "--verbose" | "-v" => {
            leading.gateway.push(arg.clone());
            1
        }
        other if other.starts_with("--runtime=") => {
            let id = other.trim_start_matches("--runtime=").to_owned();
            leading.runtime.extend(["--runtime".to_owned(), id]);
            1
        }
        other if other.starts_with("--gateway=") || other.starts_with("--gateway-token=") => {
            leading.gateway.push(arg.clone());
            1
        }
        other => usize::from(launcher_flag(other, flags)),
    }
}

/// Put the arguments in the order that the engine reads.
///
/// `--gateway`, `--gateway-token` and the debug flags name the gateway and the
/// logs of the whole invocation, so they can come before the command word.
/// Before `tui` and `desktop` they move after it. `--runtime ID` with no command
/// opens the terminal client in a session of that runtime.
pub(crate) fn plan(args: &[String], remote_gateway_env: bool) -> (Launch, Flags) {
    let mut flags = Flags::default();
    // Before the command word, read and drop the launcher flags.
    let mut at = args
        .iter()
        .take_while(|arg| launcher_flag(arg, &mut flags))
        .count();
    let mut leading = Leading::default();
    loop {
        let taken = leading_flag(args.get(at..).unwrap_or_default(), &mut leading, &mut flags);
        if taken == 0 {
            break;
        }
        at = at.saturating_add(taken);
    }
    let rest = args.get(at..).unwrap_or_default();
    let Leading { gateway, runtime } = leading;
    let tail: Vec<String> = rest.iter().skip(1).cloned().collect();
    let launch = match rest.first().map(String::as_str) {
        Some("tui") => tui(runtime, [gateway, tail].concat(), remote_gateway_env),
        Some("desktop") => {
            Launch::Engine([runtime, vec!["desktop".to_owned()], gateway, tail].concat())
        }
        None if !runtime.is_empty() => tui(runtime, gateway, remote_gateway_env),
        _ => Launch::Engine([runtime, gateway, rest.to_vec()].concat()),
    };
    (launch, flags)
}

fn tui(runtime: Vec<String>, args: Vec<String>, remote_gateway_env: bool) -> Launch {
    let mut local = !remote_gateway_env;
    let mut value = false;
    for arg in &args {
        if value {
            value = false;
            continue;
        }
        match arg.as_str() {
            "--runtime" | "--session-id" | "--extensions" | "--tools" => value = true,
            "--gateway" | "--gateway-token" | "--help" | "-h" | "help" | "--version" | "-V"
            | "version" | "--check-audio" => local = false,
            other if other.starts_with("--gateway=") || other.starts_with("--gateway-token=") => {
                local = false
            }
            _ => {}
        }
    }
    if local {
        Launch::LocalTui {
            before: runtime,
            after: args,
        }
    } else {
        let mut out = runtime;
        out.extend(args);
        Launch::RemoteTui(out)
    }
}

/// The engine arguments that run a local terminal client.
pub(crate) fn local_tui_args(before: &[String], tui: &str, after: &[String]) -> Vec<String> {
    let mut out: Vec<String> = before.to_vec();
    out.extend(["gateway", "tui", "--", tui].map(str::to_owned));
    out.extend(after.iter().cloned());
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn args(text: &str) -> Vec<String> {
        text.split_whitespace().map(str::to_owned).collect()
    }

    fn launch(text: &str) -> Launch {
        plan(&args(text), false).0
    }

    #[test]
    fn plain_commands_go_to_the_engine() {
        assert_eq!(
            launch("sessions list"),
            Launch::Engine(args("sessions list"))
        );
        assert_eq!(launch(""), Launch::Engine(vec![]));
        assert_eq!(
            launch("--debug gateway start"),
            Launch::Engine(args("--debug gateway start"))
        );
    }

    #[test]
    fn leading_gateway_flags_move_after_tui() {
        assert_eq!(
            launch("--gateway http://h:1 --debug tui --session-id s"),
            Launch::RemoteTui(args("--gateway http://h:1 --debug --session-id s"))
        );
        assert_eq!(
            launch("--debug tui"),
            Launch::LocalTui {
                before: vec![],
                after: args("--debug")
            }
        );
    }

    #[test]
    fn runtime_without_a_command_opens_the_tui() {
        assert_eq!(
            launch("--runtime lisp"),
            Launch::LocalTui {
                before: args("--runtime lisp"),
                after: vec![]
            }
        );
        assert_eq!(
            launch("--runtime=lisp tui --tools x"),
            Launch::LocalTui {
                before: args("--runtime lisp"),
                after: args("--tools x")
            }
        );
        assert_eq!(
            launch("--runtime lisp sessions"),
            Launch::Engine(args("--runtime lisp sessions"))
        );
    }

    #[test]
    fn information_flags_and_remote_gateways_skip_the_local_gateway() {
        for text in [
            "tui --version",
            "tui help",
            "tui --gateway=x",
            "tui --check-audio",
        ] {
            assert!(matches!(launch(text), Launch::RemoteTui(_)), "{text}");
        }
        // A value is not a flag.
        assert!(matches!(
            launch("tui --session-id --version"),
            Launch::LocalTui { .. }
        ));
        assert!(matches!(plan(&args("tui"), true).0, Launch::RemoteTui(_)));
    }

    #[test]
    fn old_launcher_flags_before_the_command_are_dropped() {
        let (launch, flags) = plan(&args("--measure --stream-trace tui"), false);
        assert_eq!(
            launch,
            Launch::LocalTui {
                before: vec![],
                after: vec![]
            }
        );
        assert_eq!(
            flags,
            Flags {
                measure: true,
                stream_trace: true
            }
        );
        // After the command word they belong to the command.
        assert_eq!(
            plan(&args("runtime --measure x"), false).0,
            Launch::Engine(args("runtime --measure x"))
        );
    }

    #[test]
    fn desktop_gets_the_leading_flags() {
        assert_eq!(
            launch("-v desktop --update"),
            Launch::Engine(args("desktop -v --update"))
        );
    }

    #[test]
    fn local_tui_engine_arguments() {
        assert_eq!(
            local_tui_args(&args("--runtime x"), "/b/vis-tui", &args("--debug")),
            args("--runtime x gateway tui -- /b/vis-tui --debug")
        );
    }
}
