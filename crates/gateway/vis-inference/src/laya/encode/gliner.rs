//! Shared prompt rows and output checks for the pinned GLiNER decision graph.

use super::{Row, kind};
use tokenizers::Tokenizer;
use vis_gateway_core::ports::{DecisionQuestion, DecisionRefusal as Error};

fn encode(tokenizer: &Tokenizer, text: &str) -> Result<Vec<i64>, Error> {
    tokenizer
        .encode(text, false)
        .map(|row| row.get_ids().iter().map(|&id| i64::from(id)).collect())
        .map_err(|_| Error::InvalidBundle)
}

pub(crate) fn encode_state(tokenizer: &Tokenizer, state: &str) -> Result<Vec<i64>, Error> {
    let mut ids = Vec::new();
    let mut state = state.to_owned();
    if !state.ends_with(['.', '!', '?']) {
        state.push('.');
    }
    for word in words(&state) {
        ids.extend(encode(tokenizer, &word.to_lowercase())?);
    }
    Ok(ids)
}

pub(crate) fn row(
    tokenizer: &Tokenizer,
    maximum: usize,
    state: &[i64],
    question: &DecisionQuestion,
    options: &[(String, String)],
) -> Result<Row, Error> {
    let encode = |text: &str| encode(tokenizer, text);
    let mut ids = Vec::new();
    let mut markers = Vec::new();
    let question_kind = kind(question.kind).0;
    for part in [
        "(",
        "[P]",
        &format!("{question_kind}: {}", question.instructions),
        "(",
    ] {
        ids.extend(encode(part)?);
    }
    let mut label = |ids: &mut Vec<_>, text: &str| -> Result<(), Error> {
        if text.trim().is_empty() {
            return Err(Error::InvalidRequest);
        }
        markers.push(ids.len() as i64);
        let tag = encode("[L]")?;
        if tag.is_empty() {
            return Err(Error::InvalidBundle);
        }
        ids.extend(tag);
        ids.extend(encode(text)?);
        Ok(())
    };
    for (_, text) in options {
        label(&mut ids, text)?;
    }
    for part in [")", ")", "[SEP_STRUCT]", "(", "[P]", "action", "("] {
        ids.extend(encode(part)?);
    }
    label(&mut ids, "act")?;
    label(&mut ids, "escalate")?;
    for part in [")", ")", "[SEP_TEXT]"] {
        ids.extend(encode(part)?);
    }
    ids.extend_from_slice(state);
    if ids.is_empty() {
        return Err(Error::InvalidRequest);
    }
    if ids.len() > maximum {
        return Err(Error::InputTooLong {
            input_tokens: ids.len() as u64,
            max_input_tokens: maximum as u64,
        });
    }
    Ok(Row {
        ids,
        markers,
        kind: 0,
    })
}

fn space(c: char) -> bool {
    c.is_whitespace() || ('\u{001c}'..='\u{001f}').contains(&c)
}
fn word(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

fn words(mut text: &str) -> impl Iterator<Item = &str> {
    let mut user_end = 0_usize;
    std::iter::from_fn(move || {
        let trimmed = text.trim_start_matches(space);
        user_end = user_end.saturating_sub(text.len() - trimmed.len());
        text = trimmed;
        let c = text.chars().next()?;
        let size = if ["http://", "https://", "www."].iter().any(|p| {
            text.get(..p.len())
                .is_some_and(|head| head.eq_ignore_ascii_case(p))
                && text[p.len()..].chars().next().is_some_and(|n| !space(n))
        }) {
            text.find(space).unwrap_or(text.len())
        } else if let Some(size) = email_word(text, &mut user_end) {
            size
        } else if c == '@' {
            text[1..]
                .find(|c: char| !c.is_ascii_alphanumeric() && c != '_')
                .map_or(text.len(), |i| i + 1)
        } else if word(c) {
            let mut n = c.len_utf8();
            for (i, ch) in text.char_indices().skip(1) {
                if !word(ch) && !(ch == '-' && text[i + 1..].starts_with(word)) {
                    break;
                }
                n = i + ch.len_utf8();
            }
            n
        } else {
            c.len_utf8()
        };
        let (part, rest) = text.split_at(size);
        text = rest;
        user_end = user_end.saturating_sub(size);
        Some(part)
    })
}

fn email_word(text: &str, user_end: &mut usize) -> Option<usize> {
    let user = |c: char| c.is_ascii_alphanumeric() || "._%+-".contains(c);
    let host = |c: char| c.is_ascii_alphanumeric() || ".-".contains(c);
    if *user_end == 0 {
        *user_end = text.find(|c| !user(c)).unwrap_or(text.len());
    }
    let at = *user_end;
    if at == 0 || !text[at..].starts_with('@') {
        return None;
    }
    let domain = &text[at + 1..];
    let end = domain.find(|c| !host(c)).unwrap_or(domain.len());
    let host = &domain[..end];
    for (dot, _) in host.match_indices('.').rev() {
        let suffix = &host[dot + 1..];
        let letters = suffix
            .find(|c: char| !c.is_ascii_alphabetic())
            .unwrap_or(suffix.len());
        if dot != 0 && letters >= 2 {
            return Some(at + 1 + dot + 1 + letters);
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn gliner_words_keep_urls_emails_mentions_and_hyphens() {
        let text = "Café-au-lait HTTPS://例.test/abc a.b+tag@example.test @user, 世界.";
        assert_eq!(
            words(text).collect::<Vec<_>>(),
            [
                "Café-au-lait",
                "HTTPS://例.test/abc",
                "a.b+tag@example.test",
                "@user",
                ",",
                "世界",
                "."
            ]
        );
        let punctuation = "+".repeat(65_536);
        assert_eq!(words(&punctuation).count(), punctuation.len());
    }
}
