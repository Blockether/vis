//! Projects and Spaces: what the gateway asks the store to make, change or list. The records
//! that a client gets come from the schema: [`crate::gateway::Project`] and
//! [`crate::gateway::Space`].

use crate::gateway::SpaceColor;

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
