//! Naming rules for names that a model or a person types.

/// Suffixes that put a time unit in a parameter name.
const UNIT_SUFFIXES: &[&str] = &["_ms", "_s", "_sec", "_secs", "_seconds"];

/// Why a tool parameter name breaks the duration rule, or None when it follows it.
///
/// A parameter that a model or a person types takes a duration in seconds as a
/// float named `timeout`. Its name carries no unit.
#[must_use]
pub fn duration_parameter(name: &str) -> Option<String> {
    UNIT_SUFFIXES
        .iter()
        .any(|suffix| name.len() > suffix.len() && name.ends_with(suffix))
        .then(|| {
            format!(
                "Parameter {name} names a time unit. Take a duration in seconds as a float \
                 named timeout."
            )
        })
}

#[cfg(test)]
mod tests {
    use super::duration_parameter;

    #[test]
    fn unit_suffixes_are_refused() {
        for name in [
            "timeout_ms",
            "timeout_s",
            "wait_sec",
            "delay_secs",
            "ttl_seconds",
        ] {
            let message = duration_parameter(name).expect(name);
            assert!(
                message.contains(name) && message.contains("timeout"),
                "{message}"
            );
        }
    }

    #[test]
    fn plain_names_pass() {
        for name in [
            "timeout",
            "reply_timeout",
            "items",
            "_s",
            "ms",
            "status",
            "address",
        ] {
            assert_eq!(duration_parameter(name), None, "{name}");
        }
    }
}
