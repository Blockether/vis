//! Hide a committed fold call only while its gist is in working memory.
use super::{Content, Message, Scope, Visibility, fold_cut::cut};
use serde_json::Value;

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
        let (Some(prior), Some(result)) = (before.last_mut(), tail.first_mut()) else {
            continue;
        };
        let result = &mut result.parts;
        let Some(span) = result.fold_span() else {
            continue;
        };
        let Some((turn, iteration)) = result.result_scope() else {
            continue;
        };
        let Some(owner) = visible.shown_fold(Scope { turn, iteration }, shown) else {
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
            && code.get(span.clone()) == owner.gist.as_deref()
            && let Some(kept) = cut(code, &span).filter(|kept| !kept.trim().is_empty())
        {
            *code = kept;
            if let Some(Content::ToolResult { text, .. }) =
                result.first_mut().map(|part| &mut part.content)
            {
                tell(text, &owner.keys());
            }
        }
    }
}

/// The call is gone, so its result must say that the fold happened. A printed receipt does.
fn tell(text: &mut String, keys: &str) {
    if text.lines().any(|line| line.starts_with("folded ")) {
        return;
    }
    if !text.is_empty() {
        text.push('\n');
    }
    text.push_str(&format!("folded {keys}, summary is in working memory"));
}
