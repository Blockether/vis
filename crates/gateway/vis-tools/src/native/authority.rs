use crate::{Access, Caller, Error, PathGrant, Policy, spelling};
use std::{
    io,
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_contract::runtime::FileErrorKind;
use vis_guest::Namespace;
use vis_guest::jail::files::{self, FileDoor};
use vis_policy::Access as FileAccess;

/// Canonical host paths for one session. Never read these paths from the guest.
#[derive(Clone, Debug)]
pub struct Scope {
    pub session: String,
    pub namespace: Namespace,
    pub root: PathBuf,
    pub scratch: Option<PathBuf>,
    pub home: PathBuf,
}

impl Scope {
    pub fn file_scope(&self) -> vis_policy::Scope<'_> {
        vis_policy::Scope {
            root: &self.root,
            scratch: self.scratch.as_deref(),
        }
    }

    pub fn accepts(&self, caller: &Caller) -> bool {
        self.session == caller.session && self.namespace == caller.namespace
    }
}

/// Check the host policy and held-file registry again on each file call.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct FileAuthority<'a> {
    pub scope: &'a Scope,
    pub live: &'a (dyn files::Authority + Send + Sync),
}

struct Live<'a>(&'a dyn files::Authority);
impl files::Authority for Live<'_> {
    fn policy(&self) -> Arc<vis_policy::Policy> {
        self.0.policy()
    }
    fn held(&self, path: &Path, identity: Option<files::Identity>) -> bool {
        self.0.held(path, identity)
    }
    fn gate(&self, access: FileAccess, path: &Path) -> Result<(), String> {
        self.0.gate(access, path)
    }
}

impl Policy for FileAuthority<'_> {
    fn tool(&self, caller: &Caller, _name: &str) -> Result<(), Error> {
        if self.scope.accepts(caller) {
            Ok(())
        } else {
            Err(Error::tool(
                "Worker is not authorized for this host session",
            ))
        }
    }

    fn path(&self, caller: &Caller, access: Access, requested: &str) -> Result<PathGrant, Error> {
        self.tool(caller, "")?;
        let door = FileDoor {
            scope: self.scope.file_scope(),
            home: &self.scope.home,
        };
        let display = spelling(requested);
        let file_access = if access == Access::Write {
            FileAccess::Write
        } else {
            FileAccess::Read
        };
        let resolved = door
            .resolve(&Live(self.live), Path::new(requested), file_access)
            .map_err(|error| map_error(&display, error))?;
        let path = resolved
            .target
            .to_str()
            .ok_or_else(|| Error::file(FileErrorKind::ValueError, "The path is not UTF-8."))?;
        Ok(PathGrant {
            path: path.into(),
            display,
        })
    }
}

fn map_error(display: &str, error: files::Error) -> Error {
    match error {
        files::Error::Permission { .. } => {
            Error::file(FileErrorKind::PermissionError, error.to_string())
        }
        files::Error::Changed(_) => Error::changed(display),
        files::Error::Io(e) => match e.kind() {
            io::ErrorKind::NotFound => Error::file(
                FileErrorKind::FileNotFoundError,
                format!("[Errno 2] No such file or directory: '{display}'"),
            ),
            io::ErrorKind::PermissionDenied => Error::file(
                FileErrorKind::PermissionError,
                format!("[Errno 13] Permission denied: '{display}'"),
            ),
            io::ErrorKind::NotADirectory => Error::file(
                FileErrorKind::NotADirectoryError,
                format!("[Errno 20] Not a directory: '{display}'"),
            ),
            io::ErrorKind::InvalidInput => Error::file(
                FileErrorKind::ValueError,
                format!("Invalid path: '{display}'"),
            ),
            _ => Error::file(FileErrorKind::OSError, format!("{display}: {e}")),
        },
    }
}
