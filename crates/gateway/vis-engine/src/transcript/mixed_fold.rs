//! Project a committed literal only while the same gist is in working memory.
use super::{Content, Message, Scope, Visibility};
use crate::fold::OMITTED_GIST;
use std::ops::Range;

/// Both current steps and cached prior turns reach this point as tool pairs.
/// Only mutate the cloned request, after replacing the folded spans.
pub fn project_mixed_folds(messages: &mut [Message], visible: &Visibility<'_>, shown: &[bool]) {
    if visible.intents().is_empty() {
        return;
    }
    for i in 1..messages.len() {
        let (before, tail) = messages.split_at_mut(i);
        let result = &tail[0].parts;
        if !result.single_fold() {
            continue;
        }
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
        let call = &mut before[i - 1].parts;
        let Some((index, range)) = call.iter().enumerate().find_map(|(index, part)| {
            let Content::ToolCall(c) = &part.content else {
                return None;
            };
            if c.id != *id {
                return None;
            }
            Some((index, literal_range(c.input.get("code")?.as_str()?, gist)?))
        }) else {
            continue;
        };
        if let Content::ToolCall(c) = &mut call[index].content
            && let Some(serde_json::Value::String(code)) = c.input.get_mut("code")
        {
            code.replace_range(range, OMITTED_GIST);
        }
    }
}

// Read two plain strings in a direct statement. Never search and replace
// occurrences of the gist in arbitrary user code.
fn literal_range(code: &str, gist: &str) -> Option<Range<usize>> {
    if gist.is_empty() || code.matches(gist).count() != 1 {
        return None;
    }
    let list = code.contains("fold-session");
    let name = if list { "fold-session" } else { "fold_session" };
    let (before, after) = code.split_once(name)?;
    if after.contains(name) || (list && code.contains("fold_session")) {
        return None;
    }
    let (prefix, head) = before.rsplit_once('\n').unwrap_or(("", before));
    if !closed_prefix(prefix.strip_suffix('\r').unwrap_or(prefix), list) {
        return None;
    }
    let mut args = after.trim_start();
    let printed = if list {
        match head {
            "(" => false,
            "(println (" => true,
            _ => return None,
        }
    } else {
        let head = head.strip_suffix("session.").unwrap_or(head);
        args = args.strip_prefix('(')?.trim_start();
        match head {
            "await " => false,
            "print(await " => true,
            _ => return None,
        }
    };
    let (key, rest) = quoted(args, list)?;
    if key.is_empty() {
        return None;
    }
    let rest = if list {
        rest.strip_prefix(char::is_whitespace)?
    } else {
        rest.trim_start().strip_prefix(',')?
    };
    let (text, rest) = quoted(rest.trim_start(), list)?;
    if text != gist {
        return None;
    }
    let end = code.len() - rest.len() - 1;
    let rest = rest.trim_start().strip_prefix(')')?;
    let rest = if printed {
        rest.trim_start().strip_prefix(')')?
    } else {
        rest
    };
    let tail = rest.trim_start_matches([' ', '\t']);
    if !tail.is_empty() && !tail.starts_with(['\n', '\r', ';']) && (list || !tail.starts_with('#'))
    {
        return None;
    }
    Some(end - text.len()..end)
}

fn quoted(s: &str, list: bool) -> Option<(&str, &str)> {
    let q = s.chars().next()?;
    if q != '"' && (list || q != '\'') {
        return None;
    }
    let (text, rest) = s[1..].split_once(q)?;
    (!text.contains(['\\', '\n', '\r'])).then_some((text, rest))
}

// Fail closed on continuations, reader macros and multiline literals. A
// matching line in a comment, string, function or nested form is not a call.
fn closed_prefix(prefix: &str, list: bool) -> bool {
    if prefix.contains("\"\"\"") || prefix.contains("'''") {
        return false;
    }
    for mut line in prefix.lines() {
        let mut depth = 0usize;
        while let Some(c) = line.chars().next() {
            match c {
                '"' | '\'' => {
                    let Some((_, rest)) = quoted(line, list) else {
                        return false;
                    };
                    line = rest;
                    continue;
                }
                '(' | '[' | '{' => depth += 1,
                ')' | ']' | '}' if depth > 0 => depth -= 1,
                ')' | ']' | '}' | '\\' | '#' | ';' | '\r' => return false,
                '`' | '~' | '@' | '^' if list => return false,
                _ => {}
            }
            line = &line[c.len_utf8()..];
        }
        if depth != 0 {
            return false;
        }
    }
    true
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_literal_is_the_only_span() {
        for code in [
            "await fold_session('t1/i1', 'Łódź'); work()",
            "work()\r\nprint(await fold_session(\n 't1/i1', 'Łódź')) # after",
            "await session.fold_session('t1/i1', 'Łódź')\nwork()",
            "(work)\n(fold-session \"t1/i1\" \"Łódź\") ; after",
            "(println (fold-session \"t1/i1\" \"Łódź\"))\n(work)",
        ] {
            let range = literal_range(code, "Łódź").unwrap();
            assert_eq!(&code[range], "Łódź");
            assert!(literal_range(code, "other").is_none());
            assert!(literal_range(code, "t1/i1").is_none());
        }
    }

    #[test]
    fn leave_ambiguous_source_intact_even_with_the_same_committed_gist() {
        for code in [
            "note = 'fact'\nawait fold_session('t1', note)",
            "await fold_session(scope, 'fact')",
            "await fold_session('t1', f'fact')",
            "await fold_session('t1', 'fact' + extra)",
            "await fold_session('t1', 'fact' 'more')",
            "await fold_session('t1', '''fact''')",
            "await fold_session('t1', 'fact'.format())",
            "await fold_session('t1', 'fact') or work()",
            "receipt = await fold_session('t1', 'fact')",
            "await helper('t1', 'fact')",
            "async def helper():\n    await fold_session('t1', 'fact')\nawait helper()",
            "if False:\n    await fold_session('t1','fact')\nawait helper()",
            "doc = '''it's\nawait fold_session('t1', 'fact')\n'''\nawait helper()",
            "work(\nawait fold_session('t1','fact')\n)",
            "x = \\\nawait fold_session('t1','fact')",
            "# await fold_session('t1','fact')\nawait helper()",
            "await fold_session('t1','fact')\nprint('fact')",
            "await fold_session('t1','fact')\nawait fold_session('t2','more')",
            "(fold-session \"t1\" (str \"fact\" x))",
            "(let [s \"fact\"] (fold-session \"t1\" s))",
            "(defn helper []\n(fold-session \"t1\" \"fact\")\n)",
            "(comment\n(fold-session \"t1\" \"fact\")\n)",
            "#_\n(fold-session \"t1\" \"fact\")",
            "'\n(fold-session \"t1\" \"fact\")",
            "(println (fold-session \"t1\" \"fact\") data)",
        ] {
            assert!(literal_range(code, "fact").is_none(), "{code}");
        }
    }
}
