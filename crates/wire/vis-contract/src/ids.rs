//! Ids with their own types, so that a swap of two of them does not compile.

use crate::refs::Ref;
use serde::{Deserialize, Deserializer, Serialize, Serializer, de};
use std::fmt;

macro_rules! ids {
    ($($(#[$doc:meta])* $name:ident),* $(,)?) => {$(
        $(#[$doc])*
        #[derive(Clone, Debug, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
        #[serde(transparent)]
        pub struct $name(String);

        impl $name {
            #[must_use]
            pub fn as_str(&self) -> &str {
                &self.0
            }
        }

        impl From<String> for $name {
            fn from(id: String) -> Self {
                Self(id)
            }
        }

        impl From<&str> for $name {
            fn from(id: &str) -> Self {
                Self(id.to_owned())
            }
        }

        impl fmt::Display for $name {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                f.write_str(&self.0)
            }
        }
    )*};
}

ids! {
    BlockId,
    SessionId,
    StepId,
    TurnId,
    VoiceSessionId,
}

impl StepId {
    /// The step at `position` of the turn `turn`.
    #[must_use]
    pub fn at(turn: &str, position: u64) -> Self {
        Self(format!("{turn}:{position}"))
    }
}

impl BlockId {
    /// The tool call at `index` of the step `step`.
    #[must_use]
    pub fn at(step: &StepId, index: u64) -> Self {
        Self(format!("{step}:{index}"))
    }
}

/// The number of a child under its parent. The wire form is `a1`, as in `refs`.
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub struct AgentRef(u64);

impl AgentRef {
    /// `None` for zero: the first child is `a1`.
    #[must_use]
    pub const fn new(number: u64) -> Option<Self> {
        if number == 0 {
            None
        } else {
            Some(Self(number))
        }
    }

    #[must_use]
    pub const fn number(self) -> u64 {
        self.0
    }

    /// `None` for a text that is not a child reference.
    #[must_use]
    pub fn parse(text: &str) -> Option<Self> {
        match Ref::parse(text) {
            Some(Ref::Agent(number)) => Some(Self(number)),
            _ => None,
        }
    }
}

impl fmt::Display for AgentRef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Ref::Agent(self.0).fmt(f)
    }
}

impl Serialize for AgentRef {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.collect_str(self)
    }
}

impl<'de> Deserialize<'de> for AgentRef {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let text = String::deserialize(deserializer)?;
        Self::parse(&text)
            .ok_or_else(|| de::Error::custom(format_args!("{text:?} is not a child reference")))
    }
}
