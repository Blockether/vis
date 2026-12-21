//! Keep loaded speech models between requests.
//!
//! A model load costs much more than one short request (seconds for a voice).
//! Each key keeps one loaded model. Requests for the same key take turns on it.
//! `sweep` drops a model that no request used for the idle time. Under memory
//! pressure it also drops each model that no request used for `PRESSURE_GRACE`.

use std::time::{Duration, Instant};

/// Under memory pressure, keep a model that a request used this recently:
/// the next request of a session would load it again.
const PRESSURE_GRACE: Duration = Duration::from_secs(60);

const DEFAULT_IDLE: Duration = Duration::from_secs(3600);

/// The idle unload choices for each model, keyed by its settings ID.
#[derive(Clone, Debug, Default)]
pub struct ModelIdle(std::collections::BTreeMap<String, Option<Duration>>);

impl ModelIdle {
    pub fn from_settings<'a>(rows: impl IntoIterator<Item = (&'a str, String)>) -> Self {
        Self(
            rows.into_iter()
                .map(|(id, choice)| {
                    let idle = match choice.as_str() {
                        "1 minute" => Some(Duration::from_secs(60)),
                        "5 minutes" => Some(Duration::from_secs(300)),
                        "15 minutes" => Some(Duration::from_secs(900)),
                        "never" => None,
                        _ => Some(DEFAULT_IDLE),
                    };
                    (id.to_owned(), idle)
                })
                .collect(),
        )
    }

    pub(crate) fn for_model(&self, id: &str) -> Option<Duration> {
        let key = format!("engine_idle_{}", id.to_ascii_lowercase().replace('-', "_"));
        self.0.get(&key).copied().unwrap_or(Some(DEFAULT_IDLE))
    }
}

/// Unload the least recently used speech models above the memory limit.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Limits {
    /// `None` has no limit.
    pub memory: Option<u64>,
}

impl Default for Limits {
    fn default() -> Self {
        Self {
            memory: Some(4 << 30),
        }
    }
}

impl Limits {
    /// Read the `speech_model_memory` choice.
    pub fn from_settings(memory: Option<&str>) -> Self {
        let default = Self::default();
        let memory = match memory {
            Some("no limit") => None,
            Some(text) => text
                .strip_suffix(" GB")
                .and_then(|gb| gb.parse::<u64>().ok())
                .map(|gb| gb << 30)
                .or(default.memory),
            None => default.memory,
        };
        Self { memory }
    }
}

/// `never` disables idle eviction, not eviction under memory pressure.
pub(crate) fn expired(
    now: Instant,
    used: Instant,
    limit: Option<Duration>,
    pressure: bool,
) -> bool {
    let idle = now.saturating_duration_since(used);
    (pressure && idle >= PRESSURE_GRACE) || limit.is_some_and(|limit| idle >= limit)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_the_setting_choices() {
        assert_eq!(Limits::from_settings(Some("2 GB")).memory, Some(2 << 30));
        assert_eq!(Limits::from_settings(Some("no limit")).memory, None);
        assert_eq!(Limits::from_settings(None), Limits::default());
        let idle = ModelIdle::from_settings([
            ("engine_idle_d3_edge", "1 minute".into()),
            ("engine_idle_zonos3_mini", "never".into()),
        ]);
        assert_eq!(idle.for_model("D3-Edge"), Some(Duration::from_secs(60)));
        assert_eq!(idle.for_model("zonos3-mini"), None);
        assert_eq!(idle.for_model("unconfigured"), Some(DEFAULT_IDLE));
    }
}
