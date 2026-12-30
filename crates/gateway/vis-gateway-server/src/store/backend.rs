//! The gateway chooses its store backend once, at start. Each other part of the
//! gateway sees only `dyn vis_store::Store`.

#[cfg_attr(
    not(any(test, all(unix, feature = "identity-bootstrap"))),
    expect(dead_code, reason = "only an activated gateway serves Council files")
)]
pub(super) mod artifacts;
#[cfg(unix)]
pub(crate) use artifacts::Handle;

#[cfg(all(unix, feature = "identity-bootstrap"))]
pub(super) mod council;

#[cfg(all(unix, feature = "identity-bootstrap"))]
#[cfg_attr(
    not(test),
    expect(
        dead_code,
        reason = "Project grants stay private until authenticated routing is active"
    )
)]
pub(super) mod project;

#[cfg(all(
    test,
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
mod project_cases;

use std::io;
use vis_store as db;

/// A refusal marker only. It never authenticates an installation.
pub(crate) const LOCAL_ONLY: &str = ".vis-local-only";

pub(crate) fn require_ordinary(directory: &std::path::Path) -> io::Result<()> {
    match directory.join(LOCAL_ONLY).symlink_metadata() {
        Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(()),
        Err(e) => Err(e),
        Ok(_) => Err(io::Error::other(
            "LOCAL installation requires its protected launcher; legacy access refused",
        )),
    }
}

/// Check a database directory and the home that can contain it.
fn require_ordinary_tree(directory: &std::path::Path) -> io::Result<()> {
    require_ordinary(directory)?;
    directory.parent().map_or(Ok(()), require_ordinary)
}

/// Take the home for an ordinary start, or refuse a LOCAL installation.
/// Create an entry before the check: activation marks the home first and then
/// needs it to hold nothing else, so only one of the two can succeed.
pub(crate) fn reserve_home(home: &std::path::Path) -> io::Result<()> {
    std::fs::create_dir_all(home.join("gateway"))?;
    require_ordinary(home)
}

/// The backend names that `db_spec.backend` accepts.
pub(crate) const NAMES: [&str; 1] = ["sqlite"];

/// The backend of a database argument.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum Backend {
    /// SQLite files in this directory.
    Sqlite(String),
    /// SQLite in memory. Tests use it.
    SqliteMemory,
}

impl Backend {
    /// `:memory`, `:memory:` and `memory` select a store in memory. Each other value is a directory.
    pub(crate) fn parse(db: String) -> Self {
        if is_memory(&db) {
            Self::SqliteMemory
        } else {
            Self::Sqlite(db)
        }
    }

    /// The backend from `db_spec`. `--db` and `VIS_DB_PATH` win over `db_spec.path`.
    /// An unknown backend name stops the start.
    pub(crate) fn configured(
        spec: Option<&serde_json::Value>,
        db: &str,
        db_default: bool,
    ) -> io::Result<Self> {
        let field = |key| spec.and_then(|spec| spec.get(key)?.as_str());
        let name = field("backend").unwrap_or("sqlite");
        if !NAMES.contains(&name) {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                format!(
                    "db_spec.backend `{name}` is not known. Use one of: {}.",
                    NAMES.join(", ")
                ),
            ));
        }
        let backend = Self::parse(
            match field("path") {
                Some(path) if db_default => path,
                _ => db,
            }
            .to_owned(),
        );
        if let Self::Sqlite(directory) = &backend {
            require_ordinary(std::path::Path::new(directory))?;
        }
        Ok(backend)
    }

    /// The on-disk database used for startup and ownership migration.
    pub(crate) fn store_file(&self) -> Option<std::path::PathBuf> {
        match self {
            Self::Sqlite(dir) => Some(std::path::Path::new(dir).join("store.db")),
            Self::SqliteMemory => None,
        }
    }

    /// The database argument of this backend.
    pub(crate) fn path(&self) -> &str {
        match self {
            Self::Sqlite(dir) => dir,
            Self::SqliteMemory => ":memory:",
        }
    }

    /// Take the directory for ordinary use, or refuse a LOCAL installation.
    /// Create it before the check: activation marks its home first and then needs
    /// a new database directory, so only one of the two can succeed.
    pub(crate) fn reserve(&self) -> io::Result<()> {
        let Self::Sqlite(directory) = self else {
            return Ok(());
        };
        let directory = std::path::Path::new(directory);
        std::fs::create_dir_all(directory)?;
        require_ordinary_tree(&directory.canonicalize()?)?;
        // SQLite follows a link, so check the folder of the real file too.
        match directory.join("store.db").canonicalize() {
            Ok(file) => file.parent().map_or(Ok(()), require_ordinary_tree),
            // A link to a missing file can still reach a store that appears later.
            Err(e)
                if e.kind() == io::ErrorKind::NotFound
                    && !directory.join("store.db").is_symlink() =>
            {
                Ok(())
            }
            Err(e) => Err(e),
        }
    }

    /// Open the store. Each ordinary command and start comes through here.
    pub(crate) fn open(self) -> db::Result<Box<dyn db::Store>> {
        self.reserve()?;
        Ok(match self {
            Self::Sqlite(dir) => Box::new(vis_store_sqlite::SqliteStore::open(dir)?),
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
    use serde_json::json;

    #[test]
    fn each_documented_memory_name_opens_no_directory() {
        for name in [":memory", ":memory:", "memory"] {
            assert_eq!(Backend::parse(name.into()), Backend::SqliteMemory, "{name}");
        }
        assert_eq!(
            Backend::parse("/x/vis.mdb".into()),
            Backend::Sqlite("/x/vis.mdb".into())
        );
    }

    #[test]
    fn db_spec_names_the_backend_and_a_path_only_when_no_argument_does() {
        let spec = json!({"backend": "sqlite", "path": "/else/vis.mdb"});
        let open = |db, default| Backend::configured(Some(&spec), db, default).unwrap();
        assert_eq!(
            open("/h/vis.mdb", true),
            Backend::Sqlite("/else/vis.mdb".into())
        );
        assert_eq!(
            open("/arg/vis.mdb", false),
            Backend::Sqlite("/arg/vis.mdb".into())
        );
        assert_eq!(
            Backend::configured(None, "/h/vis.mdb", true).unwrap(),
            Backend::Sqlite("/h/vis.mdb".into())
        );
        let unknown = json!({"backend": "postgres"});
        let error = Backend::configured(Some(&unknown), "/h/vis.mdb", true).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::InvalidInput);
        assert!(error.to_string().contains("postgres"), "{error}");
    }
}
