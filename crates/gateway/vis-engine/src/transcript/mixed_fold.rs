//! Project a committed literal only while the same gist is in working memory.
use super::{Content, Message, Scope, Visibility};
use crate::fold::OMITTED_GIST;
use serde_json::Value;
use std::ops::Range;

// A session tool declares one source parameter.
pub(super) fn source(input: &mut Value) -> Option<&mut String> {
    let mut fields = input.as_object_mut()?.iter_mut();
    let (_, Value::String(code)) = fields.next()? else {
        return None;
    };
    fields.next().is_none().then_some(code)
}

/// Both current steps and cached prior turns reach this point as tool pairs.
/// Only mutate the cloned request, after replacing the folded spans.
pub fn project_mixed_folds(messages: &mut [Message], visible: &Visibility<'_>, shown: &[bool]) {
    if visible.intents().is_empty() {
        return;
    }
    for i in 1..messages.len() {
        let (before, tail) = messages.split_at_mut(i);
        let (Some(prior), Some(result)) = (before.last_mut(), tail.first()) else {
            continue;
        };
        let result = &result.parts;
        let Some(span) = result.fold_span() else {
            continue;
        };
        let Some((turn, iteration)) = result.result_scope() else {
            continue;
        };
        let Some(gist) = visible.shown_gist(Scope { turn, iteration }, shown) else {
            continue;
        };
        let Some(Content::ToolResult {
            id,
            is_error: false,
            ..
        }) = result.first().map(|p| &p.content)
        else {
            continue;
        };
        let call = &mut prior.parts;
        let Some(index) = call
            .iter()
            .position(|part| matches!(&part.content, Content::ToolCall(c) if c.id == *id))
        else {
            continue;
        };
        if let Some(Content::ToolCall(c)) = call.get_mut(index).map(|part| &mut part.content)
            && let Some(code) = source(&mut c.input)
        {
            omit_literal(code, span, gist);
        }
    }
}

// The peer identifies the executing call. The host checks its byte range
// against the saved source and the actual visible commit, without parsing code.
fn omit_literal(code: &mut String, span: Range<usize>, gist: &str) {
    if gist.is_empty() || code.get(span.clone()) != Some(gist) {
        return;
    }
    let bytes = code.as_bytes();
    let before = bytes.get(..span.start).and_then(<[u8]>::last);
    if let Some(quote @ (b'\'' | b'"')) = before
        && bytes.get(span.end) == Some(quote)
    {
        code.replace_range(span, OMITTED_GIST);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_the_attested_occurrence_changes() {
        let gist = "Łódź; 'ok'\n# data";
        for q in ["'''", "\"\"\""] {
            let block = |body: &str| format!("print('🚲'); save({q}{gist}{q}); fold({q}{body}{q})");
            let mut code = block(gist);
            let start = code.rfind(gist).unwrap();
            omit_literal(&mut code, start..start + gist.len(), gist);
            assert_eq!(code, block(OMITTED_GIST));
        }
    }

    #[test]
    fn invalid_stale_and_unquoted_spans_change_nothing() {
        let source = "Łódź; 'Łódź'; 'Łódź\"";
        let gist = "Łódź";
        let start = source.find('\'').unwrap() + 1;
        let end = start + gist.len();
        let other = source.rfind(gist).unwrap();
        for range in [
            0..gist.len(),
            start + 1..end,
            start..end - 1,
            start..usize::MAX,
            usize::MAX..end,
            start..start,
            other..other + gist.len(),
        ] {
            let mut code = source.to_owned();
            omit_literal(&mut code, range, gist);
            assert_eq!(code, source);
        }
        let mut code = source.to_owned();
        omit_literal(&mut code, start..end, "stale");
        assert_eq!(code, source);
    }
}
