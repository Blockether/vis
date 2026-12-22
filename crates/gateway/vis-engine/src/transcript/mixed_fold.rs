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
            let code = c.input.get("code")?.as_str()?;
            Some((index, literal_range(code, gist, &c.name)?))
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
fn literal_range(code: &str, gist: &str, tool: &str) -> Option<Range<usize>> {
    if gist.is_empty() || code.matches(gist).count() != 1 {
        return None;
    }
    let list = tool != "py3";
    let (name, other) = if list {
        ("fold-session", "fold_session")
    } else {
        ("fold_session", "fold-session")
    };
    let (before, after) = code.split_once(name)?;
    if after.contains(name) || code.contains(other) {
        return None;
    }
    let head = statement_head(before, list)?;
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
    let (text, rest, width) = gist_literal(rest.trim_start(), list)?;
    if text != gist {
        return None;
    }
    let end = code.len() - rest.len() - width;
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

fn gist_literal(value: &str, list: bool) -> Option<(&str, &str, usize)> {
    if !list {
        for delimiter in ["\"\"\"", "'''"] {
            if let Some(body) = value.strip_prefix(delimiter) {
                let (text, rest) = body.split_once(delimiter)?;
                return (!text.contains(['\\', '\r'])).then_some((text, rest, delimiter.len()));
            }
        }
    }
    let (text, rest) = quoted(value, list)?;
    Some((text, rest, 1))
}

fn quoted(s: &str, list: bool) -> Option<(&str, &str)> {
    let q = s.chars().next()?;
    if q != '"' && (list || q != '\'') {
        return None;
    }
    let (text, rest) = s[1..].split_once(q)?;
    (!text.contains(['\\', '\n', '\r'])).then_some((text, rest))
}

fn statement_head(before: &str, list: bool) -> Option<&str> {
    let (prefix, head) = before.rsplit_once('\n').unwrap_or(("", before));
    let prefix = prefix.strip_suffix('\r').unwrap_or(prefix);
    if !prefix.lines().all(|line| closed_line(line, list, false)) {
        return None;
    }
    // A semicolon starts a comment in list syntax. Only split a complete
    // top-level statement here, never a string, comment or one-line suite.
    if !list && let Some((line, head)) = head.rsplit_once(';') {
        if line.starts_with(char::is_whitespace) || !closed_line(line, false, true) {
            return None;
        }
        return Some(head.trim_start_matches([' ', '\t']));
    }
    Some(head)
}

// Fail closed on continuations, reader macros and multiline literals. A
// matching line in a comment, string, function or nested form is not a call.
fn closed_line(mut line: &str, list: bool, before_separator: bool) -> bool {
    if line.contains("\"\"\"") || line.contains("'''") {
        return false;
    }
    let mut depth = 0usize;
    while let Some(c) = line.chars().next() {
        match c {
            // Interpolation can reuse the outer quote inside an expression.
            'f' | 'F' | 't' | 'T' | 'r' | 'R' if !list && line[1..].starts_with(['"', '\'']) => {
                return false;
            }
            '"' | '\'' => {
                let Some((_, rest)) = quoted(line, list) else {
                    return false;
                };
                line = rest;
                continue;
            }
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' if depth > 0 => depth -= 1,
            ':' if before_separator && depth == 0 => return false,
            ';' if !list && depth == 0 => {}
            ')' | ']' | '}' | '\\' | '#' | ';' | '\r' => return false,
            '`' | '~' | '@' | '^' if list => return false,
            _ => {}
        }
        line = &line[c.len_utf8()..];
    }
    depth == 0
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
            "work();await fold_session('t1/i1', 'Łódź'); more()",
            "work(); more()\nawait fold_session('t1/i1', 'Łódź')",
            "work(';'); x = {'a': 1};\tprint(await session.fold_session('t1/i1', '''Łódź'''))",
            "work()\nawait fold_session('t1/i1', \"\"\"Łódź\"\"\")",
            "(work)\n(fold-session \"t1/i1\" \"Łódź\") ; after",
            "(println (fold-session \"t1/i1\" \"Łódź\"))\n(work)",
        ] {
            let tool = if code.starts_with('(') { "eval" } else { "py3" };
            let range = literal_range(code, "Łódź", tool).unwrap();
            assert_eq!(&code[range], "Łódź");
            assert!(literal_range(code, "other", tool).is_none());
            assert!(literal_range(code, "t1/i1", tool).is_none());
        }
    }

    #[test]
    fn preserve_delimiters_and_siblings_of_multiline_literals() {
        let gist = "Łódź; 'ok'\n# data\n\"more\" work";
        for quotes in ["'''", "\"\"\""] {
            let block = |body: &str| {
                format!("a(); b(); await fold_session('t1', {quotes}{body}{quotes}); c() # end")
            };
            let mut code = block(gist);
            let range = literal_range(&code, gist, "py3").unwrap();
            code.replace_range(range, OMITTED_GIST);
            assert_eq!(code, block(OMITTED_GIST));
        }
    }

    #[test]
    fn leave_ambiguous_source_intact_even_with_the_same_committed_gist() {
        for text in ["a\\d", "a\rb"] {
            let code = format!("work(); await fold_session('t1', '''{text}''')");
            assert!(literal_range(&code, text, "py3").is_none());
        }
        for code in [
            "note = 'fact'\nawait fold_session('t1', note)",
            "await fold_session(scope, 'fact')",
            "await fold_session('t1', f'fact')",
            "await fold_session('t1', 'fact' + extra)",
            "await fold_session('t1', 'fact' 'more')",
            "await fold_session('t1', f'''fact''')",
            "await fold_session('t1', r'''fact''')",
            "await fold_session('t1', '''fact''' + extra)",
            "await fold_session('t1', '''fact''' 'extra')",
            "await fold_session('t1', '''fact'''.format())",
            "await fold_session('t1', '''fact''') if ready else other",
            "await fold_session('t1', '''fact'')",
            "if False: work(); await fold_session('t1', 'fact')",
            "async def helper():\n    work(); await fold_session('t1', 'fact')",
            "if False: \\\nwork(); await fold_session('t1', 'fact')",
            "work() # note; await fold_session('t1', 'fact')",
            "print(\"text; await fold_session('t1', 'fact'); end\")",
            "s = '''doc; await fold_session('t1', 'fact'); end'''",
            "f'{d['; await fold_session(\"t1\", \"fact\"); ']}'",
            "work(\na(); await fold_session('t1', 'fact')\n)",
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
            for tool in ["py3", "eval"] {
                assert!(literal_range(code, "fact", tool).is_none(), "{code}");
            }
        }
        assert!(
            literal_range("(save) ; await fold_session('t1', 'fact')", "fact", "eval").is_none()
        );
    }
}
