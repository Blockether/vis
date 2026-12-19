/// Launcher flags. They come before the command word.
const LAUNCHER_FLAGS: [&str; 2] = ["--measure", "--stream-trace"];

/// The flags before the command word: the gateway flags, the runtime, and the rest.
#[derive(Default)]
struct Leading {
    gateway: Vec<String>,
    runtime: Vec<String>,
}

/// The number of words that one leading flag at `args[0]` takes, or 0 for the command word.
fn leading_flag(args: &[String], leading: &mut Leading) -> usize {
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
        other => usize::from(LAUNCHER_FLAGS.contains(&other)),
    }
}

/// Put the arguments in the order that the engine reads.
///
/// `--gateway`, `--gateway-token` and the debug flags name the gateway and the
/// logs of the whole invocation, so they can come before the command word.
pub(crate) fn plan(args: &[String]) -> Vec<String> {
    let mut at: usize = 0;
    let mut leading = Leading::default();
    loop {
        let taken = leading_flag(args.get(at..).unwrap_or_default(), &mut leading);
        if taken == 0 {
            break;
        }
        at = at.saturating_add(taken);
    }
    let rest = args.get(at..).unwrap_or_default();
    let Leading { gateway, runtime } = leading;
    if rest.first().is_some_and(|word| word == "desktop") {
        [
            runtime,
            vec!["desktop".to_owned()],
            gateway,
            rest.iter().skip(1).cloned().collect(),
        ]
        .concat()
    } else {
        [runtime, gateway, rest.to_vec()].concat()
    }
}

#[test]
fn desktop_gets_the_leading_flags() {
    assert_eq!(
        plan(&["-v".into(), "desktop".into(), "--update".into()]),
        ["desktop", "-v", "--update"]
    );
}
