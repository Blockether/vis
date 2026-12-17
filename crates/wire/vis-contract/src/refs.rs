//! Short references shown to models. One grammar, one letter per kind.
//!
//! `t5` a turn, `t5/i3` an iteration, `a2` a subagent task, `w1` a Council
//! watch, `p19` a shell process. Numbers start at 1 and have no leading zero.

use std::fmt;

/// The marker that a copied session id may carry. Input only: output a bare UUID.
pub const SESSION_MARKER: &str = "vis_session_id#";

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Ref {
    Turn(u64),
    Iteration { turn: u64, iteration: u64 },
    Agent(u64),
    Watch(u64),
    Process(u64),
}

impl Ref {
    /// Parse one short reference. Anything else, such as `council:t2`, is None.
    #[must_use]
    pub fn parse(text: &str) -> Option<Self> {
        let (letter, rest) = text.split_at_checked(1)?;
        match letter {
            "t" => match rest.split_once("/i") {
                Some((turn, iteration)) => Some(Self::Iteration {
                    turn: number(turn)?,
                    iteration: number(iteration)?,
                }),
                None => number(rest).map(Self::Turn),
            },
            "a" => number(rest).map(Self::Agent),
            "w" => number(rest).map(Self::Watch),
            "p" => number(rest).map(Self::Process),
            _ => None,
        }
    }
}

impl fmt::Display for Ref {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Turn(n) => write!(f, "t{n}"),
            Self::Iteration { turn, iteration } => write!(f, "t{turn}/i{iteration}"),
            Self::Agent(n) => write!(f, "a{n}"),
            Self::Watch(n) => write!(f, "w{n}"),
            Self::Process(n) => write!(f, "p{n}"),
        }
    }
}

fn number(text: &str) -> Option<u64> {
    let digits = !text.is_empty() && text.bytes().all(|b| b.is_ascii_digit());
    (digits && !text.starts_with('0'))
        .then(|| text.parse().ok())
        .flatten()
}

/// A session id typed by a model or a person: a bare UUID or one with the marker.
#[must_use]
pub fn session_id(text: &str) -> &str {
    let text = text.trim();
    text.get(..SESSION_MARKER.len())
        .filter(|p| p.eq_ignore_ascii_case(SESSION_MARKER))
        .and_then(|_| text.get(SESSION_MARKER.len()..))
        .unwrap_or(text)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_kind_round_trips() {
        for text in ["t5", "t5/i3", "a2", "w1", "p19"] {
            assert_eq!(Ref::parse(text).unwrap().to_string(), text);
        }
    }

    #[test]
    fn other_forms_are_not_refs() {
        for text in [
            "",
            "t",
            "t0",
            "a01",
            "council:t2",
            "A2",
            "x1",
            "t5/i",
            "t5/i0",
            "p-1",
            "w1 ",
        ] {
            assert_eq!(Ref::parse(text), None, "{text:?}");
        }
    }

    #[test]
    fn a_session_marker_is_stripped_on_input() {
        assert_eq!(session_id(" vis_session_id#abc "), "abc");
        assert_eq!(session_id("VIS_SESSION_ID#abc"), "abc");
        assert_eq!(session_id("abc"), "abc");
    }
}
