//! Where a block failed, for the model. Each runtime gives the same data, and only this file
//! makes text of it.
use super::Form;
use std::fmt::Write;
use vis_contract::{gateway::SourceSpan, runtime::OutsideCode};

const MAX_LINE_CHARS: usize = 200;

impl Form {
    /// The result text. A failed block also shows where it failed.
    pub(super) fn replay_text(&self) -> String {
        let result = self.result.replay_text();
        let detail = self.result.result_detail.as_ref();
        let Some(detail) = detail.filter(|_| self.result.error.is_some()) else {
            return result;
        };
        let outside = detail.outside.as_ref().map(outside);
        let line = detail.span.as_ref().and_then(|span| self.fault_line(span));
        [Some(result), outside, line]
            .into_iter()
            .flatten()
            .filter(|part| !part.is_empty())
            .collect::<Vec<_>>()
            .join("\n")
    }

    /// One line is enough here: the model has just written the block.
    fn fault_line(&self, span: &SourceSpan) -> Option<String> {
        let start = usize::try_from(span.start).ok()?;
        let end = usize::try_from(span.end).ok()?.min(self.code.len());
        let before = self.code.get(..start)?;
        let failed = self.code.get(start..end)?.trim_end();
        let first = before.matches('\n').count().saturating_add(1);
        let last = first.saturating_add(failed.matches('\n').count());
        let head = before.rfind('\n').map_or(0, |at| at.saturating_add(1));
        let line = self.code.get(head..)?.lines().next().unwrap_or_default();
        let shown: String = line.trim().chars().take(MAX_LINE_CHARS).collect();
        let place = if first == last {
            format!("at line {first}")
        } else {
            format!("at lines {first}-{last}")
        };
        Some(if shown.is_empty() {
            place
        } else {
            format!("{place}: {shown}")
        })
    }
}

/// The code outside the block, with a mark at the failed line. A file has the numbers that
/// `show` gives. In a helper of an earlier block they name nothing.
fn outside(code: &OutsideCode) -> String {
    let place = code
        .path
        .as_ref()
        .map(|path| format!("{path}:{}", code.line));
    let names: Vec<&str> = [&code.name, &place]
        .into_iter()
        .filter_map(Option::as_deref)
        .collect();
    let mut text = if names.is_empty() {
        "outside this block".to_owned()
    } else {
        format!("in {}", names.join(", "))
    };
    let rows: Vec<(u64, &str)> = (code.start_line..).zip(code.text.lines()).collect();
    let width = rows
        .last()
        .map_or(0, |(number, _)| number.to_string().len());
    for (number, row) in rows {
        let mark = if number == code.line { '>' } else { ' ' };
        let shown: String = row.chars().take(MAX_LINE_CHARS).collect();
        let written = if place.is_some() {
            write!(text, "\n{mark} {number:>width$}\u{2502} {shown}")
        } else {
            write!(text, "\n{mark} {shown}")
        };
        debug_assert!(written.is_ok(), "a String takes each write");
    }
    text
}

#[cfg(test)]
mod tests {
    use super::super::{Form, ToolResult};
    use vis_contract::{
        gateway::{FaultDetail, SourceSpan},
        runtime::OutsideCode,
    };
    use vis_llm_providers::canonical::ToolCall;

    fn failed(code: &str, start: u64, end: u64) -> String {
        shown(code, start, end, None)
    }

    fn shown(code: &str, start: u64, end: u64, outside: Option<OutsideCode>) -> String {
        Form {
            call: ToolCall {
                id: "call".into(),
                name: "py3".into(),
                input: serde_json::Value::Null,
            },
            code: code.into(),
            display_language: None,
            started_at: None,
            finished_at: 0,
            result: ToolResult {
                error: Some("Error: bad".into()),
                result_detail: Some(FaultDetail {
                    span: Some(SourceSpan { start, end }),
                    outside,
                }),
                ..ToolResult::default()
            },
        }
        .replay_text()
    }

    #[test]
    fn a_failed_block_names_its_line() {
        // The span counts bytes: \u{17c} has two.
        assert_eq!(
            failed("a = '\u{17c}'\nb = show(id=1)\n", 13, 23),
            "Error: bad\nat line 2: b = show(id=1)"
        );
    }

    #[test]
    fn a_failed_form_names_all_its_lines() {
        assert_eq!(
            failed("(def a 1)\n(let [b 0]\n  (/ a b))", 10, 31),
            "Error: bad\nat lines 2-3: (let [b 0]"
        );
    }

    #[test]
    fn a_span_outside_the_code_adds_nothing() {
        assert_eq!(failed("a", 9, 10), "Error: bad");
        assert_eq!(failed("\u{17c}", 1, 2), "Error: bad");
    }

    #[test]
    fn a_project_file_shows_its_lines_with_numbers() {
        let code = OutsideCode {
            name: Some("inner".into()),
            path: Some("lib.py".into()),
            ..OutsideCode::new(
                "def inner(row):\n    value = row['a']\n    return value".into(),
                9,
                10,
            )
        };
        assert_eq!(
            shown("inner({})", 0, 9, Some(code)),
            "Error: bad\nin inner, lib.py:10\n   9\u{2502} def inner(row):\n> 10\u{2502}     value = row['a']\n  11\u{2502}     return value\nat line 1: inner({})"
        );
    }

    #[test]
    fn a_helper_of_an_earlier_block_has_no_numbers() {
        let code = OutsideCode {
            name: Some("old".into()),
            ..OutsideCode::new("(defn old [x]\n  (nth x 9))".into(), 1, 2)
        };
        assert_eq!(
            shown("(old [])", 0, 8, Some(code)),
            "Error: bad\nin old\n  (defn old [x]\n>   (nth x 9))\nat line 1: (old [])"
        );
    }

    #[test]
    fn a_file_that_the_runtime_cannot_read_still_has_a_place() {
        let code = OutsideCode {
            path: Some("lib.clj".into()),
            ..OutsideCode::new(String::new(), 3, 3)
        };
        assert_eq!(
            shown("(f)", 0, 3, Some(code)),
            "Error: bad\nin lib.clj:3\nat line 1: (f)"
        );
    }
}
