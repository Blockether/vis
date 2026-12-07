use crate::{Error, matcher};
use regex_automata::meta::Regex;

#[derive(Debug)]
pub struct Pattern(Regex);
impl Pattern {
    pub fn new(pattern: &str) -> Result<Self, Error> {
        let mut out = String::from("\\A(?:");
        let mut chars = pattern.chars().peekable();
        let mut group = false;
        let invalid = || Error::tool(format!("Invalid glob: {pattern}"));
        while let Some(c) = chars.next() {
            match c {
                '*' if chars.next_if_eq(&'*').is_some() => {
                    if chars.next_if_eq(&'/').is_some() {
                        out.push_str("(?:.*/)?");
                    } else {
                        out.push_str(".*");
                    }
                }
                '*' => out.push_str("[^/]*"),
                '?' => out.push_str("[^/]"),
                '{' if !group => {
                    out.push_str("(?:");
                    group = true;
                }
                '{' => return Err(invalid()),
                '}' if group => {
                    out.push(')');
                    group = false;
                }
                ',' if group => out.push('|'),
                '[' => {
                    out.push_str("[^");
                    let inverted = chars.next_if_eq(&'!').is_some();
                    if !inverted {
                        out.pop();
                    }
                    let mut close = false;
                    for c in chars.by_ref() {
                        if c == ']' {
                            close = true;
                            break;
                        }
                        if matches!(c, '[' | '\\' | '^' | '&' | '~') {
                            out.push('\\');
                        }
                        out.push(c);
                    }
                    if !close {
                        return Err(invalid());
                    }
                    out.push(']');
                }
                '\\' => regex_syntax::escape_into(
                    &chars.next().ok_or_else(invalid)?.to_string(),
                    &mut out,
                ),
                _ => regex_syntax::escape_into(&c.to_string(), &mut out),
            }
        }
        if group {
            return Err(invalid());
        }
        out.push_str(")\\z");
        matcher::build(&out, false).map(Self).ok_or_else(invalid)
    }

    pub fn matches(&self, name: &str) -> bool {
        self.0.is_match(name)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn patterns_keep_recursive_paths_and_unicode_characters() {
        let pat = Pattern::new(r"**/{note,log}?.[!x]\+").unwrap();
        for path in ["noteλ.a+", "sub/logå.b+"] {
            assert!(pat.matches(path), "{path}");
        }
        for path in ["noteλ.x+", "noteλζ.a+", "sub/note/.a+", "otherλ.a+"] {
            assert!(!pat.matches(path), "{path}");
        }
        assert!(Pattern::new("{one,{two,three}}").is_err());
        assert!(Pattern::new("bad[").is_err());
        assert!(Pattern::new(r"bad\").is_err());
    }
}
