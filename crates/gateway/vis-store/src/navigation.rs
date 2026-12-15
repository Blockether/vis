use crate::prelude::*;

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ArchiveFilter {
    #[default]
    Exclude,
    Include,
    Only,
}

impl ArchiveFilter {
    pub fn condition(self) -> Option<bool> {
        match self {
            Self::Exclude => Some(false),
            Self::Only => Some(true),
            Self::Include => None,
        }
    }
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Project {
    pub id: String,
    pub owner_id: String,
    pub name: String,
    pub color: Option<String>,
    pub position: i64,
    pub created_at: i64,
    pub archived_at: Option<i64>,
    pub root: Option<String>,
    pub session_count: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct NewProject {
    pub owner_id: Option<String>,
    pub name: String,
    pub color: Option<String>,
    pub position: Option<i64>,
    pub root: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ProjectPatch {
    pub name: Option<String>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub color: Option<Option<String>>,
    pub position: Option<i64>,
    pub archived: Option<bool>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub root: Option<Option<String>>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SessionGroup {
    pub id: String,
    pub project_id: String,
    pub name: String,
    pub color: String,
    pub active_at: i64,
    pub created_at: i64,
    pub archived_at: Option<i64>,
    pub session_count: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct GroupPatch {
    pub name: Option<String>,
    pub color: Option<String>,
    pub archived: Option<bool>,
}
