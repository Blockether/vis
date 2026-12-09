use vis_cli::{Command, parse};

const RECORDED: &str = include_str!("../../../../tests/cli/recorded-help.txt");

fn flag_rows(help: &str) -> impl Iterator<Item = &str> {
    help.lines()
        .scan(false, |in_section, line| {
            if !line.starts_with(' ') {
                *in_section = matches!(
                    line,
                    "FLAGS" | "ONE-SHOT FLAGS" | "RUNTIME" | "GATEWAY (WHICH DAEMON RUNS THE WORK)"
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
        let mut words = if heading == "<root>" {
            vec![]
        } else {
            heading.split_ascii_whitespace().collect::<Vec<_>>()
        };
        if matches!(words.as_slice(), ["extension", "requests" | "approve"]) {
            continue; // LX4 owns the access review commands and their flags.
        }
        words.push("--help");
        let (_, cmd) = parse(words.into_iter().map(str::to_owned));
        let Command::Display(out) = cmd else {
            missing.push(format!("{heading}: did not show help"));
            continue;
        };
        if out.code != 0 || !out.stderr.is_empty() {
            missing.push(format!("{heading}: help exit or stderr"));
            continue;
        }
        for flag in flag_rows(recorded) {
            if !flag_rows(&out.stdout).any(|found| found == flag) {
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
