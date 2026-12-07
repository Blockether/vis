//! Keep the terminal open while the gateway has no provider.

use super::{SettingsMsg, SettingsState};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Phase {
    #[default]
    Initial,
    Providers,
    Retrying,
    Waiting,
    Ready,
}

pub enum Action {
    None,
    Open(SettingsMsg),
    Retry,
    Warn(String),
}

impl Phase {
    /// Call only for a typed `NoProvider` failure. Other errors follow the host error path.
    pub fn missing(&mut self, session: Option<String>, providers_key: &str) -> Action {
        match self {
            Self::Initial => {
                *self = Self::Providers;
                Action::Open(SettingsState::no_provider(session))
            }
            Self::Retrying => {
                *self = Self::Waiting;
                Action::Warn(format!(
                    "No provider is configured yet. Press {providers_key} to add one, and this session starts right after you save it."
                ))
            }
            _ => Action::None,
        }
    }

    /// Retry after the first or a later Providers dialog closes, not after an unrelated dialog.
    pub fn providers_closed(&mut self) -> Action {
        if matches!(self, Self::Providers | Self::Waiting) {
            *self = Self::Retrying;
            Action::Retry
        } else {
            Action::None
        }
    }

    pub fn bound(&mut self) {
        *self = Self::Ready;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn first_failure_opens_providers_then_retries_on_close() {
        let mut phase = Phase::default();
        let Action::Open(SettingsMsg::Open { session, focus, .. }) =
            phase.missing(Some("session".into()), "C-x m p")
        else {
            panic!("No Providers dialog")
        };
        assert_eq!(session.as_deref(), Some("session"));
        assert_eq!(focus.as_deref(), Some("Providers"));
        assert!(matches!(phase.providers_closed(), Action::Retry));
        phase.bound();
        assert!(matches!(phase.providers_closed(), Action::None));
    }

    #[test]
    fn second_failure_warns_and_later_provider_changes_can_start_the_session() {
        let mut phase = Phase::default();
        phase.missing(None, "C-x m p");
        phase.providers_closed();
        let Action::Warn(notice) = phase.missing(None, "C-x m p") else {
            panic!("No notice")
        };
        assert!(notice.contains("Press C-x m p to add one"));
        assert!(matches!(phase.missing(None, "C-x m p"), Action::None));
        assert!(matches!(phase.providers_closed(), Action::Retry));
        assert!(matches!(phase.providers_closed(), Action::None));
    }
}
