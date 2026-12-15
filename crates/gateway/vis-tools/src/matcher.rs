use regex_automata::{MatchKind, meta, util::syntax};

// Keep the string-regex bounds for both file globs and user patterns.
pub(crate) fn build(pattern: &str, folded: bool) -> Option<meta::Regex> {
    meta::Regex::builder()
        .configure(
            meta::Regex::config()
                .match_kind(MatchKind::LeftmostFirst)
                .nfa_size_limit(Some(10 * 1024 * 1024))
                .hybrid_cache_capacity(2 * 1024 * 1024)
                .utf8_empty(true),
        )
        .syntax(syntax::Config::new().utf8(true).case_insensitive(folded))
        .build(pattern)
        .ok()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn patterns_keep_unicode_and_syntax_limits() {
        for (pattern, folded, yes, no) in [
            (r"^\p{Greek}+\b$", false, "αβ", "αa"),
            (r"^\d$", false, "٣", "a"),
            (r"^sum$", true, "ſum", "sum1"),
            (r"^å$", true, "Å", "A"),
            (r"^Å$", false, "Å", "å"),
            (r"^[a-z&&[^x]]$", false, "a", "x"),
            (r"(?m)^one$", false, "zero\none\ntwo", "one two"),
        ] {
            let re = build(pattern, folded).unwrap();
            assert!(re.is_match(yes), "{pattern}: {yes}");
            assert!(!re.is_match(no), "{pattern}: {no}");
        }
        for invalid in [r"(?=a)", r"(?-u:\xFF)", r"\w{99999999}", r"["] {
            assert!(build(invalid, false).is_none(), "{invalid}");
        }
    }
}
