//! The code that failed, for the model. Both runtimes give the same span.
use super::Form;

const MAX_LINE_CHARS: usize = 200;

impl Form {
    /// The result text. A failed block also names its failed line.
    pub(super) fn replay_text(&self) -> String {
        let mut text = self.result.replay_text();
        if self.result.error.is_some()
            && let Some(place) = self.fault_line()
        {
            if !text.is_empty() {
                text.push('\n');
            }
            text.push_str(&place);
        }
        text
    }

    fn fault_line(&self) -> Option<String> {
        let span = &self.result.result_detail.as_ref()?.span;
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

#[cfg(test)]
mod tests {
    use super::super::{Form, ToolResult};
    use vis_contract::gateway::{FaultDetail, SourceSpan};
    use vis_llm_providers::canonical::ToolCall;

    fn failed(code: &str, start: u64, end: u64) -> String {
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
                    span: SourceSpan { start, end },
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
}
