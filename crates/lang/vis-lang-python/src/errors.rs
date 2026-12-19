//! Faults a language tool reports to the model.

use vis_extension::Error;

/// The arguments name work that cannot be done.
pub fn arguments(message: impl Into<String>) -> Error {
    Error::fault("invalid-arguments", message, None)
}

/// A program the tool needs is not installed.
pub fn missing(message: impl Into<String>) -> Error {
    Error::fault("tool-missing", message, None)
}

/// A program ran and failed for a reason other than a finding.
pub fn failed(message: impl Into<String>) -> Error {
    Error::fault("python-tool-failed", message, None)
}

/// A program outlived its deadline and was stopped.
pub fn timed_out(message: impl Into<String>) -> Error {
    Error::fault("tool-timeout", message, None)
}

/// The last `limit` characters of `text`, so a log never floods a result.
#[must_use]
pub fn tail(text: &str, limit: usize) -> String {
    if text.chars().count() <= limit {
        return text.to_owned();
    }
    let skip = text.chars().count() - limit;
    text.chars().skip(skip).collect()
}

/// `text` cut to `limit` characters with an ellipsis when it was longer.
#[must_use]
pub fn clip(text: &str, limit: usize) -> String {
    if text.chars().count() <= limit {
        return text.to_owned();
    }
    let keep = limit.saturating_sub(3);
    format!("{}...", text.chars().take(keep).collect::<String>())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_tail_keeps_the_end_and_a_clip_keeps_the_start() {
        assert_eq!(tail("abcdef", 3), "def");
        assert_eq!(tail("ab", 3), "ab");
        assert_eq!(clip("abcdef", 6), "abcdef");
        assert_eq!(clip("abcdef", 5), "ab...");
    }
}
