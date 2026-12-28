//! The Activity rows of the built-in verbs. A file or search row is quiet: the digest
//! counts it by its signal, and a client draws it as `verb · object`. A command row
//! shows its shell block, as the shell gallery of the contract does.

use crate::{Error, listing::Listing, page::Replay, search};
use serde_json::Value;
use vis_contract::{
    activity::{
        ContentShell, ContentShellOutput, ContentShellOutputStream, Evidence, Fallback,
        Presentation, Presenter, Projection, Resource, Row, Signal, State, Verdict,
    },
    foreign,
    shell::{ShellResult, ShellStatus},
};

/// Most output lines that a command row keeps, by the Activity schema.
const OUTPUT_LINES: usize = 400;
/// Most characters of one output line, by the Activity schema.
const LINE_CHARS: usize = 4096;

/// The row of one `show`, `edit` or `grep` call, or `None` for another verb.
pub(crate) fn call(replay: &Replay, error: Option<&Error>) -> Option<Row> {
    let path = || replay.arg(0).as_str().unwrap_or_default().to_owned();
    let (operation, signal, verb, object, file) = match replay.tool.as_str() {
        "show" => ("cat", Signal::Observation, "Read", path(), true),
        "edit" => ("patch", Signal::Mutation, "Edited", path(), true),
        "grep" => (
            "grep",
            Signal::Observation,
            "Searched",
            query(replay),
            false,
        ),
        _ => return None,
    };
    let mut row = quiet(operation, signal, verb, &object);
    if file && !object.is_empty() {
        row.resources = vec![Resource {
            r#type: "file".into(),
            id: object,
        }];
    }
    if let Some(error) = error {
        row.state = State::Failed;
        row.error_summary = Some(error.message.clone());
        row.evidence = vec![Evidence::Error {
            text: error.message.clone(),
        }];
    }
    Some(row)
}

/// The row of one `ls` call.
#[cfg_attr(not(feature = "native"), allow(dead_code))]
pub(crate) fn listing(listings: &[Listing]) -> Row {
    let paths: Vec<&str> = listings.iter().map(|l| l.path.as_str()).collect();
    quiet("ls", Signal::Observation, "Listed", &paths.join(", "))
}

/// The current row of one shell command. `output` has both streams in the order they came.
#[cfg_attr(not(feature = "native"), allow(dead_code))]
pub(crate) fn shell(result: &ShellResult, output: &str) -> Row {
    let command = result.command.trim();
    let verb = crate::shell::powershell::VERB;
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

/// The words a `grep` call looked for.
fn query(replay: &Replay) -> String {
    let spec = replay.arg(0).as_object().unwrap_or(&replay.options);
    let search::Options { query, .. } = foreign::view(spec);
    match query {
        Some(Value::String(text)) => text,
        Some(Value::Array(items)) => items
            .iter()
            .filter_map(Value::as_str)
            .collect::<Vec<_>>()
            .join(" | "),
        _ => String::new(),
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
    use serde_json::{Map, json};
    use vis_contract::activity::Content;

    #[test]
    fn a_refused_edit_is_a_failed_mutation() {
        let error = Error::tool("old text not found");
        let replay = Replay::new(
            "edit",
            vec![json!("a.rs"), json!("x"), json!("y")],
            Map::new(),
        );
        let row = call(&replay, Some(&error)).unwrap();
        assert_eq!((row.signal, row.state), (Signal::Mutation, State::Failed));
        assert_eq!(row.error_summary.as_deref(), Some("old text not found"));
    }

    #[test]
    fn a_search_names_its_query() {
        let spec = json!({"query": ["Raw execution", "raw_execution"], "paths": ["."]});
        let row = call(&Replay::new("grep", vec![spec], Map::new()), None).unwrap();
        let object = row.fallback.unwrap().object;
        assert_eq!(object.as_deref(), Some("Raw execution | raw_execution"));
    }

    // User report: `rg` with no match (exit 1) showed a failed mark and "1 failed".
    #[test]
    fn a_command_that_exits_nonzero_is_no_failed_row() {
        let ended = |command, exit| ShellResult {
            exit: Some(exit),
            ..crate::shell_tests::result("job-1", command, ShellStatus::Exited)
        };
        let row = shell(&ended("rg -n nope src", 1), "");
        assert_eq!(row.state, State::Succeeded);
        let shown = row.presentation.clone().unwrap();
        assert_eq!((shown.verdict, shown.outcome), (None, None));
        let [Content::Shell(block)] = shown.content.as_slice() else {
            panic!("a command shows one shell block");
        };
        assert_eq!(block.exit, Some(1));
        assert_eq!(projection(vec![row]).unwrap().counts.failed, 0);
        let passed = shell(&ended("git status", 0), "");
        assert_eq!(passed.state, State::Succeeded);
        assert_eq!(passed.presentation.unwrap().verdict, Some(Verdict::Passed));
    }

    #[test]
    fn a_command_keeps_its_last_lines_as_one_text() {
        let run = crate::shell_tests::result("job-1", "seq", ShellStatus::Exited);
        let shown = |output: &str| {
            let content = shell(&run, output).presentation.unwrap().content;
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
        let failed = call(
            &Replay::new("edit", vec![json!("a.rs")], Map::new()),
            Some(&Error::tool("no")),
        )
        .unwrap();
        let read = call(&Replay::new("show", vec![json!("a.rs")], Map::new()), None).unwrap();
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
