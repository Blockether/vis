//! Records that the store port and the gateway share. A schema owns the ones that a client gets
//! as they are: see [`crate::gateway::Project`] and [`crate::gateway::Space`].

use crate::gateway::{ModelPref, SessionGoal, SessionOrigin, SpaceColor};
use serde::{Deserialize, Serialize};
use serde_json::Value;

/// Which projects, Spaces or sessions a list shows.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum ArchiveFilter {
    #[default]
    Exclude,
    Include,
    Only,
}

impl ArchiveFilter {
    /// Whether a row must be archived. `None` takes each row.
    #[must_use]
    pub const fn condition(self) -> Option<bool> {
        match self {
            Self::Exclude => Some(false),
            Self::Only => Some(true),
            Self::Include => None,
        }
    }
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct NewProject {
    /// `None` is the owner of the gateway.
    pub owner_id: Option<String>,
    pub name: String,
    pub color: Option<String>,
    pub root: Option<String>,
}

/// An absent field keeps its value.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct ProjectPatch {
    pub name: Option<String>,
    /// `Some(None)` clears the color.
    pub color: Option<Option<String>>,
    pub position: Option<i64>,
    pub archived: Option<bool>,
    pub root: Option<String>,
}

/// An absent field keeps its value.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct SpacePatch {
    pub name: Option<String>,
    pub color: Option<SpaceColor>,
    pub archived: Option<bool>,
}

/// A stored session. The gateway adds the live facts before a client gets it.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Session {
    pub id: String,
    #[serde(rename = "type")]
    pub kind: String,
    pub channel: String,
    pub runtime_id: String,
    pub external_id: Option<String>,
    pub title: Option<String>,
    pub goal: Option<SessionGoal>,
    pub model: Option<String>,
    pub version: i64,
    pub created_at: i64,
    pub owner_id: Option<String>,
    pub project_id: Option<String>,
    pub project_position: i64,
    /// The Spaces of the session, oldest membership first.
    pub space_ids: Vec<String>,
    pub favorite_rank: Option<i64>,
    pub archived_at: Option<i64>,
    pub origin: Option<SessionOrigin>,
    pub imported_from: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub project_name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model_pref: Option<ModelPref>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub forked_from: Option<ForkedFrom>,
}

/// The session, and the turn in it, that a fork continues.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ForkedFrom {
    pub session_id: String,
    pub turn_id: Option<String>,
}
