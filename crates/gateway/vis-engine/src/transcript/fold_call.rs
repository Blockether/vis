//! Recognize whole, committed calls. Leave expressions intact.
use super::{Form, fold_cut::cut};

impl Form {
    pub(super) fn fold_only(&self) -> bool {
        let result = &self.result;
        result.fold_count > 0
            && !result.is_error()
            && !result.fatal
            && !result.is_timeout
            && result.attachments.is_empty()
            && (calls(&self.code, result.fold_count)
                || result.fold_count == 1
                    && !result.is_repaired
                    && result.fold_span.as_ref().is_some_and(|span| {
                        cut(&self.code, span).is_some_and(|kept| kept.trim().is_empty())
                    }))
    }

    pub(super) fn receipt(&self) -> String {
        let text = self.result.replay_text();
        if let Some(receipts) = text.strip_prefix("folded ") {
            if self.result.fold_count == 1 {
                return receipt(receipts);
            }
            return receipts
                .split("\nfolded ")
                .map(receipt)
                .collect::<Vec<_>>()
                .join("\n");
        }
        text
    }
}

// Old receipts put the gist after the selector. The estimate has its own arrow.
fn receipt(text: &str) -> String {
    let Some((scope, rest)) = text.split_once(" → ").filter(|(s, _)| !s.contains(" · ")) else {
        return format!("folded {text}");
    };
    for mark in [" · estimated ", " · estimate unavailable"] {
        if let Some((_, audit)) = rest.rsplit_once(mark) {
            return format!("folded {scope}{mark}{audit}");
        }
    }
    format!("folded {scope}")
}

// Recognize only the literal call shapes shown in fold guidance and their
// printed forms. A commit count alone cannot distinguish a block doing more work.
fn calls(mut source: &str, count: u64) -> bool {
    for _ in 0..count {
        let Some(rest) = call(trivia(source)) else {
            return false;
        };
        source = rest.trim_start_matches([' ', '\t']);
        if let Some(rest) = source.strip_prefix(';') {
            source = rest;
        } else if !source.is_empty() && !source.starts_with(['#', '\n', '\r']) {
            return false;
        }
    }
    trivia(source).is_empty()
}

fn trivia(mut s: &str) -> &str {
    loop {
        s = s.trim_start();
        if !s.starts_with('#') {
            return s;
        }
        s = s.split_once(['\n', '\r']).map_or("", |(_, tail)| tail);
    }
}

pub(super) fn call(s: &str) -> Option<&str> {
    let printed = s
        .strip_prefix("print")
        .and_then(|s| s.trim_start().strip_prefix('('));
    let s = trivia(printed.unwrap_or(s)).strip_prefix("await")?;
    let s = s.strip_prefix(char::is_whitespace)?.trim_start();
    let s = s
        .strip_prefix("session.")
        .unwrap_or(s)
        .strip_prefix("fold_session")?;
    let mut s = s.trim_start().strip_prefix('(')?;
    loop {
        s = trivia(s);
        if let Some(arg) = s.strip_prefix("key").or_else(|| s.strip_prefix("gist")) {
            s = trivia(arg.trim_start().strip_prefix('=')?);
        }
        s = trivia(argument(s)?);
        if let Some(next) = s.strip_prefix(',') {
            s = trivia(next);
            if !s.starts_with(')') {
                continue;
            }
        }
        break;
    }
    let rest = s.strip_prefix(')')?;
    if printed.is_some() {
        trivia(rest).strip_prefix(')')
    } else {
        Some(rest)
    }
}

// A selector may be a list of strings. Long gists can use implicit string
// concatenation. Never descend into calls, interpolation or other expressions.
fn argument(mut s: &str) -> Option<&str> {
    let end = match s.as_bytes().first()? {
        b'(' => ')',
        b'[' => ']',
        _ => return strings(s),
    };
    s = trivia(s.get(1..)?);
    while !s.starts_with(end) {
        s = strings(s)?;
        let Some(next) = s.strip_prefix(',') else {
            break;
        };
        s = trivia(next);
    }
    s.strip_prefix(end)
}

fn strings(s: &str) -> Option<&str> {
    if let Some(rest) = s.strip_prefix("None") {
        return Some(trivia(rest));
    }
    let mut s = trivia(literal(s)?);
    while let Some(rest) = literal(s) {
        s = trivia(rest);
    }
    Some(s)
}

fn literal(s: &str) -> Option<&str> {
    let s = s.strip_prefix(['r', 'R', 'u', 'U']).unwrap_or(s);
    let quote = ["\"\"\"", "'''", "\"", "'"]
        .into_iter()
        .find(|q| s.starts_with(q))?;
    let delimiter = quote.chars().next()?;
    let mut s = s.strip_prefix(quote)?;
    loop {
        s = s.get(s.find([delimiter, '\\'])?..)?;
        if let Some(rest) = s.strip_prefix(quote) {
            return Some(rest);
        }
        let mut chars = s.chars();
        if chars.next()? == '\\' {
            chars.next()?;
        }
        s = chars.as_str();
    }
}

#[cfg(test)]
mod tests {
    use super::{calls, receipt};

    #[test]
    fn the_arrow_in_the_estimate_is_not_a_gist() {
        let audit = " · estimated reduction 5 tokens (10 → 5, before receipt)";
        for gist in ["", " → old\ngist · estimated 10"] {
            assert_eq!(
                receipt(&format!("t3/i1{gist}{audit}")),
                format!("folded t3/i1{audit}")
            );
        }
    }

    #[test]
    fn only_complete_literal_calls_match_the_commit_count() {
        let one = r#"await fold_session(key='t1', gist="""don't fake ")" in a gist""",)"#;
        let two =
            format!("# first\n{one}  # done\nprint(await fold_session(\n 't2', 'it\\'s done'))");
        assert!(calls(one, 1));
        assert!(calls("await fold_session(['t1', 't2'], 'done')", 1));
        assert!(calls("await fold_session('t1', None)", 1));
        assert!(!calls("await fold_session(['t1', work()], 'done')", 1));
        assert!(calls("await fold_session('t1', 'a'\n 'b')", 1));
        assert!(calls(
            "await fold_session('t1', gist=('a' # more\n 'b'))",
            1
        ));
        assert!(!calls("await fold_session('t1', 'a' f'{work()}')", 1));
        assert!(calls(&two, 2));
        assert!(!calls(&two, 1));
        assert!(!calls(&format!("{one} # comment\rwork()"), 1));
        assert!(!calls("await fold_session('t1', 'x'); print('other')", 1));
        assert!(!calls("await fold_session('t1', r'abc' + work())", 1));
    }
}
