//! The gateway chooses its store backend once, at start.

use std::path::Path;
use vis_store as db;

/// The backend of a database argument.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum Backend<'a> {
    /// SQLite files in this directory.
    Sqlite(&'a str),
    /// SQLite in memory. Tests use it.
    SqliteMemory,
}

impl<'a> Backend<'a> {
    /// `:memory`, `:memory:` and `memory` select a store in memory. Each other value is a directory.
    pub(crate) fn parse(db: &'a str) -> Self {
        if is_memory(db) {
            Self::SqliteMemory
        } else {
            Self::Sqlite(db)
        }
    }

    /// Open the store. The log folder gets the rows that an upgrade moves out of the store.
    pub(crate) fn open(self, logs: &Path) -> db::Result<Box<dyn db::Store>> {
        Ok(match self {
            Self::Sqlite(dir) => {
                Box::new(vis_store_sqlite::SqliteStore::open_with_logs(dir, logs)?)
            }
            Self::SqliteMemory => Box::new(vis_store_sqlite::SqliteStore::memory()?),
        })
    }
}

/// Whether a database argument names a store in memory, with no files.
pub(crate) fn is_memory(db: &str) -> bool {
    matches!(db, ":memory" | ":memory:" | "memory")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_documented_memory_name_opens_no_directory() {
        for name in [":memory", ":memory:", "memory"] {
            assert_eq!(Backend::parse(name), Backend::SqliteMemory, "{name}");
        }
        assert_eq!(Backend::parse("/x/vis.mdb"), Backend::Sqlite("/x/vis.mdb"));
    }
}
