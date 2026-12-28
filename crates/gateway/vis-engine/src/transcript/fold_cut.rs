//! Cut one attested fold call out of a block. Every doubt keeps the source whole.
use super::fold_call::call;
use std::ops::Range;

/// The block without the statement that holds the gist at `span`. Blank when it did nothing else.
pub(super) fn cut(code: &str, span: &Range<usize>) -> Option<String> {
    statement(code, span).or_else(|| lisp(code, span))
}

fn statement(code: &str, span: &Range<usize>) -> Option<String> {
    let before = code.get(..span.start)?;
    let starts = before
        .rmatch_indices([';', '\n'])
        .map(|(at, mark)| (at.saturating_add(1), mark == ";"))
        .chain([(0, false)]);
    for (at, inline) in starts {
        let mut source = code.get(at..)?;
        if inline {
            source = source.trim_start_matches([' ', '\t']);
        }
        let ends_after = |rest: &&str| code.len().saturating_sub(rest.len()) > span.end;
        let Some(rest) = call(source).filter(ends_after) else {
            continue;
        };
        let head = code.get(..at)?;
        // An indented call can be the only statement of its block.
        if source.starts_with([' ', '\t'])
            || depth(head, false)? != 0
            || head.trim_end().ends_with('\\')
        {
            return None;
        }
        let rest = rest.trim_start_matches([' ', '\t']);
        if !rest.is_empty() && !rest.starts_with([';', '#', '\n', '\r']) {
            return None;
        }
        if inline {
            let head = head.strip_suffix(';')?.trim_end_matches([' ', '\t']);
            let gap = if rest.starts_with('#') { "  " } else { "" };
            return Some(format!("{head}{gap}{rest}"));
        }
        let next = rest.strip_prefix(';').unwrap_or(rest);
        let next = next.trim_start_matches([' ', '\t']);
        let kept = if next.is_empty() || next.starts_with(['#', '\n', '\r']) {
            next.split_once('\n').map_or("", |(_, tail)| tail)
        } else {
            next
        };
        return Some(join(head, kept));
    }
    None
}

fn lisp(code: &str, span: &Range<usize>) -> Option<String> {
    let before = code.get(..span.start)?;
    // The outermost form decides: a call inside other work stays.
    let at = before
        .rmatch_indices('(')
        .map(|(at, _)| at)
        .find(|at| code.get(..*at).and_then(|head| depth(head, true)) == Some(0))?;
    let head = code.get(..at)?;
    if !head.is_empty() && !head.ends_with([' ', '\t', '\n', ')'])
        || head.trim_end().ends_with("#_")
    {
        return None;
    }
    let source = code.get(at..)?;
    let end = source
        .match_indices(')')
        .map(|(end, _)| end.saturating_add(1))
        .find(|end| source.get(..*end).and_then(|form| depth(form, true)) == Some(0))?;
    if at.saturating_add(end) <= span.end {
        return None;
    }
    let form = source.get(..end)?.strip_prefix('(')?.strip_suffix(')')?;
    let printed = ["println", "print", "prn"].into_iter().find_map(|name| {
        let rest = form.strip_prefix(name)?;
        rest.trim_start()
            .strip_prefix('(')?
            .trim_end()
            .strip_suffix(')')
    });
    let form = printed.unwrap_or(form);
    let form = form.strip_prefix("session/").unwrap_or(form);
    let arguments = form.strip_prefix("fold-session")?;
    let gist = span.start.checked_sub(at)?;
    let gist_end = span.end.checked_sub(at)?;
    let offset = source.find(arguments)?;
    let arguments_end = offset.checked_add(arguments.len())?;
    // The gist may hold any character. Around it, a paren or a reader macro is other work.
    let around = [
        source.get(offset..gist)?,
        source.get(gist_end..arguments_end)?,
    ];
    if around
        .iter()
        .any(|part| part.contains(['(', ')', '#', '@']))
    {
        return None;
    }
    let rest = source.get(end..)?;
    let line = rest.trim_start_matches([' ', '\t']);
    let owns_line = head.is_empty() || head.ends_with('\n');
    let kept = line
        .strip_prefix('\n')
        .filter(|_| owns_line)
        .unwrap_or(line);
    Some(join(head, kept))
}

fn join(head: &str, kept: &str) -> String {
    if kept.is_empty() {
        head.trim_end().to_owned()
    } else {
        format!("{head}{kept}")
    }
}

/// The open brackets at the end of the source. `None` inside a string or a comment.
fn depth(source: &str, lisp: bool) -> Option<usize> {
    let mut depth = 0_usize;
    let mut rest = source;
    while let Some(c) = rest.chars().next() {
        let tail = rest.get(c.len_utf8()..)?;
        rest = match c {
            '(' | '[' | '{' => {
                depth = depth.saturating_add(1);
                tail
            }
            ')' | ']' | '}' => {
                depth = depth.checked_sub(1)?;
                tail
            }
            '#' if !lisp => tail.split_once('\n')?.1,
            ';' if lisp => tail.split_once('\n')?.1,
            '\\' => tail.get(tail.chars().next().map_or(0, char::len_utf8)..)?,
            '"' => string(
                rest,
                if lisp {
                    "\""
                } else {
                    quote(rest, "\"\"\"", "\"")
                },
                lisp,
            )?,
            '\'' if !lisp => string(rest, quote(rest, "'''", "'"), false)?,
            _ => tail,
        };
    }
    Some(depth)
}

fn quote(source: &str, triple: &'static str, single: &'static str) -> &'static str {
    if source.starts_with(triple) {
        triple
    } else {
        single
    }
}

/// What follows the string at the start of the source.
fn string<'a>(source: &'a str, quote: &str, multiline: bool) -> Option<&'a str> {
    let mut rest = source.strip_prefix(quote)?;
    loop {
        if let Some(tail) = rest.strip_prefix(quote) {
            return Some(tail);
        }
        let mut chars = rest.chars();
        match chars.next()? {
            '\\' => {
                chars.next()?;
            }
            '\n' if !multiline && quote.len() == 1 => return None,
            _ => {}
        }
        rest = chars.as_str();
    }
}

#[cfg(test)]
mod tests {
    use super::cut;

    fn cuts(code: &str) -> Option<String> {
        let start = code.rfind("Łódź; ok").unwrap();
        cut(code, &(start..start + "Łódź; ok".len()))
    }

    #[test]
    fn a_statement_goes_and_the_other_code_stays() {
        for (code, kept) in [
            (
                "work()\nawait fold_session('t1', 'Łódź; ok')\nmore()",
                "work()\nmore()",
            ),
            (
                "work()\nprint(await fold_session('t1', '''Łódź; ok'''))  # note",
                "work()",
            ),
            (
                "await session.fold_session(\n  't1',\n  gist='Łódź; ok',\n); more()",
                "more()",
            ),
            ("await fold_session('t1', 'Łódź; ok');\nmore()", "more()"),
            ("a(); await fold_session('t1', 'Łódź; ok'); b()", "a(); b()"),
            (
                "a(); await fold_session('t1', 'Łódź; ok') # why\nb()",
                "a()  # why\nb()",
            ),
            (
                "if x:\n    a(); await fold_session('t1', 'Łódź; ok')\nb()",
                "if x:\n    a()\nb()",
            ),
            (
                "s = '''(\n'''  # (\nawait fold_session('t1', 'Łódź; ok')\nb(s)",
                "s = '''(\n'''  # (\nb(s)",
            ),
            ("await fold_session('t1', 'Łódź; ok')", ""),
            (
                "(work)\n(println (fold-session \"t1\" \"Łódź; ok\"))\n(more)",
                "(work)\n(more)",
            ),
            (
                "(work \\( \"(\") ; (\n(session/fold-session [\"t1\"] \"Łódź; ok\") (more)",
                "(work \\( \"(\") ; (\n(more)",
            ),
            ("(println (fold-session \"t1\" \"Łódź; ok\"))", ""),
        ] {
            assert_eq!(cuts(code).as_deref(), Some(kept), "{code}");
        }
    }

    #[test]
    fn a_call_inside_other_code_stays_whole() {
        for code in [
            "x = await fold_session('t1', 'Łódź; ok')",
            "if x: await fold_session('t1', 'Łódź; ok')\nmore()",
            "if x:\n    await fold_session('t1', 'Łódź; ok')\nmore()",
            "await fold_session('t1', 'Łódź; ok') or work()",
            "await fold_session(work(), 'Łódź; ok')",
            "print(await fold_session('t1', 'Łódź; ok'), work())",
            "gather(\nawait fold_session('t1', 'Łódź; ok')\n)",
            "x = \\\nawait fold_session('t1', 'Łódź; ok')",
            "(def x (fold-session \"t1\" \"Łódź; ok\"))",
            "(when x (fold-session \"t1\" \"Łódź; ok\"))",
            "(fold-session (work) \"Łódź; ok\")",
            "#_(fold-session \"t1\" \"Łódź; ok\")",
        ] {
            assert_eq!(cuts(code), None, "{code}");
        }
    }
}
