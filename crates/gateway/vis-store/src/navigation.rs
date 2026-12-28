pub use vis_contract::{
    gateway::{Project, Space, SpaceColor},
    projects::{ArchiveFilter, NewProject, ProjectPatch, SpacePatch},
};

/// A project as the store keeps it. Its folder can belong to another person, so this is not
/// yet the [`Project`] that a client gets.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ProjectRecord {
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

impl ProjectRecord {
    /// The project for a client. The caller decides which folder that client may see.
    #[must_use]
    pub fn with_root(self, root: Option<String>) -> Project {
        Project {
            id: self.id,
            owner_id: self.owner_id,
            name: self.name,
            color: self.color,
            position: self.position,
            created_at: self.created_at,
            archived_at: self.archived_at,
            root,
            session_count: self.session_count,
        }
    }
}
