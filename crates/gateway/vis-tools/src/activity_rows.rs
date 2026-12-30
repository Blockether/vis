//! The Activity rows of the built-in verbs. A file or search row is quiet: the digest
//! counts it by its signal, and a client draws it as `verb · object`. A command row
//! shows its shell block, as the shell gallery of the contract does.

use crate::{Error, listing::Listing};
use vis_contract::{
    activity::{
        ContentShell, ContentShellOutput, ContentShellOutputStream, Evidence, Fallback,
        Presentation, Presenter, Projection, Resource, Row, Signal, State, Verdict,
    },
    services::{self, Service},
    shell::{ShellResult, ShellStatus},
};

/// Most output lines that a command row keeps, by the Activity schema.
const OUTPUT_LINES: usize = 400;
/// Most characters of one output line, by the Activity schema.
const LINE_CHARS: usize = 4096;

/// The row of one `show`, `edit` or `grep` call, or `None` for another service. The subject is
/// the file or the words of the call, and a change has its diff.
pub(crate) fn call(
    service: Service,
    subject: String,
    outcome: Result<Option<Evidence>, &Error>,
) -> Option<Row> {
    let (operation, signal, verb) = match service {
        Service::Show => ("cat", Signal::Observation, "Read"),
        Service::Edit => ("patch", Signal::Mutation, "Edited"),
        Service::Grep => ("grep", Signal::Observation, "Searched"),
        _ => return None,
    };
    let mut row = quiet(operation, signal, verb, &subject);
    if service != Service::Grep && !subject.is_empty() {
        row.resources = vec![Resource {
            r#type: "file".into(),
            id: subject,
        }];
    }
    match outcome {
        Ok(diff) => row.evidence = diff.into_iter().collect(),
        Err(error) => {
            row.state = State::Failed;
            row.error_summary = Some(error.message.clone());
            row.evidence = vec![Evidence::Error {
                text: error.message.clone(),
            }];
        }
    }
    Some(row)
}

/// The row of one `ls` call.
pub(crate) fn listing(listings: &[Listing]) -> Row {
    let paths: Vec<&str> = listings.iter().map(|l| l.path.as_str()).collect();
    quiet("ls", Signal::Observation, "Listed", &paths.join(", "))
}

/// Arguments may contain credentials, paths and source text. Only publish known
/// command words. Script text and the program that actually runs stay unchanged.
fn program_label(program: &str, args: &[String]) -> Option<String> {
    if args.is_empty() {
        return None;
    }
    let name = program.rsplit(['/', '\\']).next()?;
    let name = name
        .strip_suffix(".exe")
        .or_else(|| name.strip_suffix(".cmd"))
        .unwrap_or(name);
    if name == "git" {
        return git_label(args);
    }
    if matches!(
        name,
        "Google Chrome" | "google-chrome" | "chrome" | "chromium" | "Chromium"
    ) {
        let browser = if name.eq_ignore_ascii_case("chromium") {
            "chromium"
        } else {
            "chrome"
        };
        for arg in args {
            match arg.split('=').next()? {
                "--headless" | "--disable-gpu" | "--no-first-run" => {}
                "--user-data-dir" | "--window-size" if arg.contains('=') => {}
                "--screenshot" => return Some(format!("{browser} --screenshot")),
                _ => break,
            }
        }
        return Some(browser.into());
    }
    if name.contains(' ') {
        return None;
    }
    let mut allowed = public_subcommands(name)?;
    let mut words = args.iter().map(String::as_str);
    let mut label = name.to_owned();
    while let Some(word) = words.next() {
        match (name, word) {
            ("gh", "-R" | "--repo") | ("npm", "--prefix" | "-w" | "--workspace") => {
                if words.next().is_none() {
                    break;
                }
            }
            ("npm", "-s" | "--silent")
            | ("npx", "-y" | "--yes")
            | ("cargo", "-q" | "--quiet" | "+stable" | "+nightly" | "+beta") => {}
            _ if allowed.split_ascii_whitespace().any(|known| word == known) => {
                label.push(' ');
                label.push_str(word);
                let Some(next) = public_subcommands(&label) else {
                    break;
                };
                allowed = next;
            }
            _ => break,
        }
    }
    (label != name).then_some(label)
}

fn public_subcommands(command: &str) -> Option<&'static str> {
    Some(match command {
        "gh" => "api pr issue run workflow release repo search",
        "gh run" => "list view watch rerun cancel download",
        "gh pr" => "list view create checks diff merge checkout",
        "gh issue" | "gh repo" | "gh release" => "list view create",
        "gh workflow" => "list view run",
        "gh search" => "code repos issues prs",
        "cargo" => "build b test t check clippy fmt run r doc clean install update tree nextest",
        "cargo fmt" | "ruff format" => "--check",
        "cargo nextest" | "npx vitest" => "run",
        "npm" => "run run-script ci install i test t start init publish audit update",
        "npm run" | "npm run-script" => concat!(
            "lint typecheck build build:web test test:layout test:spacing test:typography ",
            "test:design test:overlays dev look format"
        ),
        "npx" => "vite vitest tsc eslint oxlint prettier playwright",
        "npx vite" => "build preview",
        "npx tsc" => "--noEmit",
        "cua-driver" => "call",
        "cua-driver call" => "get_window_state click",
        "vis" => "web sessions --help",
        "vis sessions" => "search --help",
        "vis web" | "vis sessions search" => "--help",
        "xcrun" => "simctl",
        "xcrun simctl" => "boot bootstatus shutdown list spawn",
        "appium" => "driver server",
        "appium driver" => "list",
        "claude" => "-p --print",
        "open" => "-a",
        "defaults" => "read write",
        "brew" => "update upgrade install info",
        "ruff" => "check format",
        "uv" => "venv pip run sync",
        "uv pip" => "install",
        "uv run" => "pytest",
        "npx playwright" => "test",
        "rg" | "ripgrep" => "--files",
        "python" | "python3" => "-m",
        "python -m" | "python3 -m" => "pytest unittest pip",
        _ => return None,
    })
}

fn git_label(args: &[String]) -> Option<String> {
    let mut words = args.iter().map(String::as_str);
    let operation = loop {
        match words.next()? {
            "-C" | "-c" | "--git-dir" | "--work-tree" | "--namespace" | "--config-env" => {
                words.next()?;
            }
            "--no-pager" | "--paginate" | "-p" | "-P" | "--bare" | "--no-optional-locks" => {}
            option
                if option.starts_with("-C")
                    || option.starts_with("-c")
                    || option.starts_with("--git-dir=")
                    || option.starts_with("--work-tree=")
                    || option.starts_with("--config-env=") => {}
            op @ ("status" | "log" | "show" | "diff" | "add" | "commit" | "push" | "fetch"
            | "pull" | "branch" | "grep" | "ls-files" | "ls-tree" | "rev-parse"
            | "rev-list" | "merge-base" | "merge" | "rebase" | "stash" | "reset"
            | "restore" | "checkout" | "switch" | "tag" | "reflog" | "config" | "archive"
            | "rm" | "mv" | "apply" | "check-ignore" | "range-diff" | "read-tree"
            | "update-index" | "blame" | "clone" | "cherry-pick" | "revert" | "worktree") => {
                break op;
            }
            _ => return None,
        }
    };
    let mut label = format!("git {operation}");
    // Stop at the first operand or unknown switch. Its value could look like a flag.
    for word in words.take(8) {
        match (operation, word) {
            (
                "status",
                "--short" | "-s" | "-sb" | "-bs" | "--porcelain" | "--porcelain=v1"
                | "--porcelain=v2" | "--branch",
            )
            | ("diff", "--staged" | "--cached" | "--check" | "--stat" | "--shortstat")
            | ("commit", "--amend" | "--dry-run" | "--no-edit")
            | ("push", "--dry-run" | "-n" | "--force-with-lease") => {
                label.push(' ');
                label.push_str(word);
            }
            _ => break,
        }
    }
    Some(label)
}

/// The current row of one shell command. `output` has both streams in the order they came.
pub(crate) fn shell(result: &ShellResult, output: &str, args: &[String]) -> Row {
    let label = program_label(&result.command, args);
    let command = label.as_deref().unwrap_or_else(|| result.command.trim());
    let verb = services::SHELL;
    let head = command.lines().next().unwrap_or(verb);
    let omitted = output.lines().count().saturating_sub(OUTPUT_LINES);
    let shown: Vec<String> = output.lines().skip(omitted).map(clean).collect();
    let mut typed: Vec<String> = command
        .lines()
        .filter(|line| !line.trim().is_empty())
        .map(clean)
        .collect();
    if typed.is_empty() {
        typed.push(verb.into());
    }
    let shell = ContentShell {
        command: typed,
        output: if shown.is_empty() {
            Vec::new()
        } else {
            vec![ContentShellOutput {
                stream: ContentShellOutputStream::Stdout,
                text: shown.join("\n"),
            }]
        },
        omitted_lines: u64::try_from(omitted).ok().filter(|count| *count > 0),
        exit: result.exit,
    };
    let state = match result.status {
        ShellStatus::Running => State::Running,
        ShellStatus::Failed => State::Failed,
        ShellStatus::Stopped => State::Cancelled,
        ShellStatus::Exited => State::Succeeded,
    };
    Row {
        presenter: Presenter::Shell,
        state,
        duration_ms: result.duration_ms,
        handle_id: Some(result.id.clone()).filter(|id| !id.is_empty()),
        fallback: None,
        presentation: Some(Presentation {
            // A nonzero exit is not a failed call: `rg` with no match or `test -f` exit 1 on
            // purpose. The block shows the code; the row gets no failure mark.
            verdict: (result.exit == Some(0)).then_some(Verdict::Passed),
            ..Presentation::new(clean(head), String::new(), vec![shell.into()])
        }),
        ..quiet(verb, Signal::External, "Ran", command)
    }
}

/// The Activity projection of the rows of one block, in call order.
#[cfg_attr(not(feature = "native"), allow(dead_code))]
pub(crate) fn projection(mut rows: Vec<Row>) -> Option<Projection> {
    for (row, sequence) in rows.iter_mut().zip(1..) {
        row.id = format!("call-{sequence}");
        row.sequence = sequence;
    }
    Projection::of(rows)
}

fn quiet(operation: &str, signal: Signal, verb: &str, object: &str) -> Row {
    Row {
        fallback: Some(Fallback {
            headline: verb.into(),
            object: Some(object.to_owned()).filter(|object| !object.trim().is_empty()),
        }),
        ..Row::quiet(operation.into(), signal, object.into())
    }
}

/// One terminal line: no control characters but tab, and at most `LINE_CHARS`.
fn clean(line: &str) -> String {
    line.chars()
        .filter(|c| *c == '\t' || !(c.is_control() || matches!(c, '\u{2028}' | '\u{2029}')))
        .take(LINE_CHARS)
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_contract::activity::Content;

    #[test]
    fn a_refused_edit_is_a_failed_mutation() {
        let error = Error::tool("old text not found");
        let row = call(Service::Edit, "a.rs".into(), Err(&error)).unwrap();
        assert_eq!((row.signal, row.state), (Signal::Mutation, State::Failed));
        assert_eq!(row.error_summary.as_deref(), Some("old text not found"));
        assert_eq!(row.resources[0].id, "a.rs");
    }

    #[test]
    fn a_search_names_its_words_and_no_file() {
        let row = call(Service::Grep, "Raw | raw".into(), Ok(None)).unwrap();
        assert_eq!(row.resources, []);
        assert_eq!(row.fallback.unwrap().object.as_deref(), Some("Raw | raw"));
        assert!(call(Service::Doc, String::new(), Ok(None)).is_none());
    }

    #[test]
    fn activity_names_tools_but_keeps_argv_values_private() {
        for (program, args, expected) in [
            ("/bin/gh", &["pr", "view", "private"][..], "gh pr view"),
            ("gh", &["-R", "private", "run", "list"], "gh run list"),
            ("gh", &["api", "private"], "gh api"),
            ("gh", &["api", "list"], "gh api"),
            ("npx", &["tsc", "--noEmit", "private"], "npx tsc --noEmit"),
            (
                "cua-driver",
                &["call", "click", "private"],
                "cua-driver call click",
            ),
            ("vis", &["web", "private"], "vis web"),
            ("xcrun", &["simctl", "boot", "private"], "xcrun simctl boot"),
            ("xcrun", &["simctl", "private"], "xcrun simctl"),
            ("uv", &["pip", "install", "private"], "uv pip install"),
            (
                "ruff",
                &["format", "--check", "private"],
                "ruff format --check",
            ),
            (
                "appium",
                &["driver", "list", "private"],
                "appium driver list",
            ),
            ("claude", &["-p", "private"], "claude -p"),
            ("open", &["-a", "private"], "open -a"),
            ("sleep", &["private"], "sleep"),
            ("vis", &["--help", "private"], "vis --help"),
            (
                "vis",
                &["sessions", "search", "--help"],
                "vis sessions search --help",
            ),
            (
                "vis",
                &["sessions", "search", "private"],
                "vis sessions search",
            ),
            (
                "/Applications/Google Chrome",
                &["--headless", "--screenshot=private", "private"],
                "chrome --screenshot",
            ),
            (
                "chromium",
                &["--screenshot", "private"],
                "chromium --screenshot",
            ),
            (
                "chrome",
                &["--user-data-dir=private", "--screenshot=private"],
                "chrome --screenshot",
            ),
            ("chrome", &["--unknown", "--screenshot=private"], "chrome"),
            ("npm", &["install", "test"], "npm install"),
            (
                "npm.cmd",
                &["--prefix", "private", "run", "lint"],
                "npm run lint",
            ),
            ("cargo", &["fmt", "--check"], "cargo fmt --check"),
            ("gh", &["unknown", "private"], "gh"),
            ("cargo", &["+stable", "test", "-p", "private"], "cargo test"),
            (
                "npm",
                &["run", "-s", "test:layout", "--", "private"],
                "npm run test:layout",
            ),
            ("npm", &["run", "private"], "npm run"),
            (
                "npx",
                &["vite", "build", "--config", "private"],
                "npx vite build",
            ),
            ("rg", &["--files", "private"], "rg --files"),
            ("rg", &["private"], "rg"),
            ("spel", &["open", "private"], "spel"),
        ] {
            let run = crate::shell_tests::result("job-1", program, ShellStatus::Exited);
            let words = args.iter().copied().map(String::from).collect::<Vec<_>>();
            let row = shell(&run, "", &words);
            assert_eq!(row.presentation.as_ref().unwrap().headline, expected);
            assert!(!json!(row).to_string().contains("private"));
            assert_eq!(run.command, program);
        }
    }

    #[test]
    fn only_known_git_operations_and_switches_are_visible() {
        let label = |words: &[&str]| {
            program_label(
                "/bin/git",
                &words.iter().copied().map(String::from).collect::<Vec<_>>(),
            )
        };
        assert_eq!(
            label(&["--no-pager", "status", "--short", "private"]).as_deref(),
            Some("git status --short")
        );
        assert_eq!(
            label(&["diff", "--cached", "--", "private"]).as_deref(),
            Some("git diff --cached")
        );
        assert_eq!(
            label(&["push", "--dry-run", "private"]).as_deref(),
            Some("git push --dry-run")
        );
        assert_eq!(
            label(&["commit", "--amend", "--dry-run"]).as_deref(),
            Some("git commit --amend --dry-run")
        );
        assert_eq!(
            label(&["commit", "-m", "private"]).as_deref(),
            Some("git commit")
        );
        assert_eq!(label(&["-c", "private"]), None);
        assert_eq!(label(&["custom-alias", "log"]), None);
        assert_eq!(program_label("other", &["log".into()]), None);
    }

    // User report: `rg` with no match (exit 1) showed a failed mark and "1 failed".
    #[test]
    fn a_command_that_exits_nonzero_is_no_failed_row() {
        let ended = |command, exit| ShellResult {
            exit: Some(exit),
            ..crate::shell_tests::result("job-1", command, ShellStatus::Exited)
        };
        let row = shell(&ended("rg -n nope src", 1), "", &[]);
        assert_eq!(row.state, State::Succeeded);
        let shown = row.presentation.clone().unwrap();
        assert_eq!((shown.verdict, shown.outcome), (None, None));
        let [Content::Shell(block)] = shown.content.as_slice() else {
            panic!("a command shows one shell block");
        };
        assert_eq!(block.exit, Some(1));
        assert_eq!(projection(vec![row]).unwrap().counts.failed, 0);
        let passed = shell(&ended("git status", 0), "", &[]);
        assert_eq!(passed.state, State::Succeeded);
        assert_eq!(passed.presentation.unwrap().verdict, Some(Verdict::Passed));
    }

    #[test]
    fn a_command_keeps_its_last_lines_as_one_text() {
        let run = crate::shell_tests::result("job-1", "seq", ShellStatus::Exited);
        let shown = |output: &str| {
            let content = shell(&run, output, &[]).presentation.unwrap().content;
            let [Content::Shell(block)] = content.as_slice() else {
                panic!("a command shows one shell block");
            };
            block.clone()
        };
        let long: Vec<String> = (1..=OUTPUT_LINES + 2).map(|n| n.to_string()).collect();
        let block = shown(&long.join("\n"));
        assert_eq!(block.omitted_lines, Some(2));
        assert_eq!(
            block.output,
            [ContentShellOutput {
                stream: ContentShellOutputStream::Stdout,
                text: long[2..].join("\n"),
            }]
        );
        assert_eq!(shown("a\n\nb\n").output[0].text, "a\n\nb");
        assert_eq!(shown("").output, []);
    }

    #[test]
    fn a_projection_counts_its_rows_and_numbers_them() {
        let error = Error::tool("no");
        let failed = call(Service::Edit, "a.rs".into(), Err(&error)).unwrap();
        let read = call(Service::Show, "a.rs".into(), Ok(None)).unwrap();
        let p = projection(vec![read, failed]).unwrap();
        assert_eq!(p.state, State::Failed);
        assert_eq!(
            json!(p.counts),
            json!({"running": 0, "succeeded": 1, "failed": 1, "cancelled": 0})
        );
        assert_eq!(p.rows[1].id, "call-2");
        assert!(projection(vec![]).is_none());
    }
}
