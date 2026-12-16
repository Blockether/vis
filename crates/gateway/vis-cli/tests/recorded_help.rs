use vis_cli::{Command, parse};

const RECORDED: &str = include_str!("../../../../tests/cli/recorded-help.txt");

/// The help text of `words --help`, or why it is missing.
fn help(words: &[&str]) -> Result<String, &'static str> {
    let args = words.iter().copied().chain(["--help"]).map(str::to_owned);
    let (_, cmd) = parse(args);
    let Command::Display(out) = cmd else {
        return Err("did not show help");
    };
    if out.code != 0 || !out.stderr.is_empty() {
        return Err("help exit or stderr");
    }
    Ok(out.stdout)
}

fn flag_rows(help: &str) -> impl Iterator<Item = &str> {
    help.lines()
        .scan(false, |in_section, line| {
            if !line.starts_with(' ') {
                *in_section = matches!(
                    line,
                    "FLAGS"
                        | "Flags:"
                        | "ONE-SHOT FLAGS"
                        | "RUNTIME"
                        | "GATEWAY (WHICH DAEMON RUNS THE WORK)"
                );
                return Some(None);
            }
            Some(in_section.then_some(line))
        })
        .flatten()
        .flat_map(|line| {
            line.trim_start()
                .split("  ")
                .next()
                .unwrap_or_default()
                .split(|c: char| c == ',' || c.is_whitespace())
                .filter(|flag| flag.starts_with('-'))
        })
}

#[test]
fn pinned_built_in_commands_render_help_with_the_registered_flags() {
    let mut count = 0;
    let mut missing = Vec::new();
    for rendered in RECORDED.split("\n@@ ").skip(1) {
        let (heading, recorded) = rendered.split_once('\n').unwrap();
        count += 1;
        let words = if heading == "<root>" {
            vec![]
        } else {
            heading.split_ascii_whitespace().collect::<Vec<_>>()
        };
        if matches!(words.as_slice(), ["gateway", "tui" | "desktop"]) {
            assert!(help(&words).is_err(), "{heading} is now a root command");
            continue;
        }
        if matches!(words.as_slice(), ["extension", "requests" | "approve"]) {
            assert!(help(&words).is_err(), "{heading} is no longer a command");
            continue;
        }
        // The root help shows the main flags; `-p --help` shows every one-shot flag.
        let shown = if words.is_empty() {
            help(&[]).and_then(|root| help(&["-p"]).map(|run| root + &run))
        } else {
            help(&words)
        };
        let shown = match shown {
            Ok(shown) => shown,
            Err(why) => {
                missing.push(format!("{heading}: {why}"));
                continue;
            }
        };
        for flag in flag_rows(recorded) {
            if !flag_rows(&shown).any(|found| found == flag) {
                missing.push(format!("{heading} {flag}"));
            }
        }
    }
    assert_eq!(count, 82);
    assert!(
        missing.is_empty(),
        "missing pinned CLI help:\n{}",
        missing.join("\n")
    );
}
