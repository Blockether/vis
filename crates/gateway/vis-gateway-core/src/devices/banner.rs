//! The same banner text goes to Companion and to push providers.

pub fn answer_banner(title: Option<&str>, answer: Option<&str>, failed: bool) -> (String, String) {
    let title = nonblank(title).unwrap_or("Vis");
    let prose = answer.map(markdown);
    let body = nonblank(prose.as_deref()).unwrap_or(if failed {
        "Turn failed."
    } else {
        "Turn finished."
    });
    (clip(title, 64), clip(body, 180))
}

/// The banner of a form with this title and description.
pub fn question_banner(title: Option<&str>, description: Option<&str>) -> (String, String) {
    let title = nonblank(title).map_or_else(
        || "Action needed".into(),
        |s| format!("Action needed — {s}"),
    );
    let body = nonblank(description).unwrap_or("Vis is waiting on your answer.");
    (clip(&title, 64), clip(body, 180))
}

fn nonblank(s: Option<&str>) -> Option<&str> {
    s.map(str::trim).filter(|s| !s.is_empty())
}

fn clip(s: &str, max: usize) -> String {
    let Some((end, _)) = s.char_indices().nth(max) else {
        return s.into();
    };
    let cut = s.get(..end).unwrap_or(s);
    let cut = cut
        .rfind(' ')
        .and_then(|i| cut.get(..i))
        .filter(|head| head.chars().count() > max / 2)
        .unwrap_or(cut);
    format!("{}…", cut.trim_end())
}

fn markdown(s: &str) -> String {
    let mut fenced = String::new();
    let mut rest = s;
    while let Some((before, after)) = rest.split_once("```") {
        let Some((_, tail)) = after.split_once("```") else {
            break;
        };
        fenced.push_str(before);
        fenced.push_str(" [code] ");
        rest = tail;
    }
    fenced.push_str(rest);
    let mut out = String::new();
    for line in fenced.lines() {
        let trim = line.trim_start();
        let indent = line.len() - trim.len();
        let marks = trim.bytes().take_while(|c| *c == b'#').count();
        let line = if indent <= 3 && (1..=6).contains(&marks) {
            trim.get(marks..).unwrap_or(trim).trim_start()
        } else if indent <= 3
            && let Some(s) = trim.strip_prefix('>')
        {
            s
        } else if indent <= 3
            && let Some(s) = trim.strip_prefix(['-', '*', '+'])
            && s.starts_with(char::is_whitespace)
        {
            out.push_str("• ");
            s.trim_start()
        } else {
            line
        };
        inline(line, &mut out);
        out.push(' ');
    }
    out.split_whitespace().collect::<Vec<_>>().join(" ")
}

fn inline(mut s: &str, out: &mut String) {
    let mut previous_is_word = false;
    while let Some(ch) = s.chars().next() {
        let (head, rest) = s.split_at_checked(ch.len_utf8()).unwrap_or((s, ""));
        if let Some(label) = s.strip_prefix('[').or_else(|| s.strip_prefix("!["))
            && let Some((label, link)) = label.split_once("](")
            && !label.contains(']')
            && let Some((_, after)) = link.split_once(')')
        {
            out.push_str(label);
            previous_is_word = false;
            s = after;
            continue;
        }
        let (mark, inside) = if let Some(text) = s.strip_prefix("**") {
            ("**", text)
        } else if ch == '`' || (!previous_is_word && matches!(ch, '*' | '_')) {
            (head, rest)
        } else {
            ("", rest)
        };
        if !mark.is_empty()
            && let Some((text, after)) = inside.split_once(mark)
            && (mark == "`"
                || (!text.is_empty()
                    && !text.contains(['*', '_'])
                    && (mark == "**"
                        || !after.starts_with(|c: char| c.is_alphanumeric() || c == '_'))))
        {
            out.push_str(text);
            previous_is_word = false;
            s = after;
            continue;
        }
        previous_is_word = ch.is_alphanumeric() || ch == '_';
        out.push(ch);
        s = rest;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn message_is_flat_and_keeps_link_labels() {
        assert_eq!(
            markdown(
                "# Hello **user**\n> a [test](https://example.com)\n- item `1`\n```text\nsecret code\n```"
            ),
            "Hello user a test • item 1 [code]"
        );
        assert_eq!(clip("one two three four five", 14), "one two three…");
        assert_eq!(clip("żółty koń", 7), "żółty…");
    }
}
